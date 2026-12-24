#include <utility>
#include <vector>
#include <map>

#include "StFttClusterPointMaker.h"

// Every StEvent header is PACKAGE-QUALIFIED on purpose. A bare "StEvent.h"
// resolves through $STAR's flat include directory, and from there StEvent's own
// siblings (StEnumerations.h in particular) resolve as $STAR's copies too, so a
// local change to them is silently ignored in this translation unit and the
// library fails at dlopen rather than at compile time. Upstream star-sw#706.
#include "StEvent/StEvent.h"
#include "StEvent/StEnumerations.h"
#include "StEvent/StFttRawHit.h"
#include "StEvent/StFttCluster.h"
#include "StEvent/StFttPoint.h"
#include "StEvent/StFttCollection.h"

#include "StFttDbMaker/StFttDb.h"

#include "tables/St_g2t_fts_hit_Table.h"

#include "TRandom.h"

StFttClusterPointMaker::StFttClusterPointMaker( const char* name )
: StMaker( name ),
  mEvent( 0 ),          /// pointer to StEvent
  mDebug( false ),       /// print out of all full messages for debugging
  mUseGeantData( false ),
  mFttDb( nullptr )
{
    LOG_DEBUG << "StFttClusterPointMaker::ctor"  << endm;
}

//_____________________________________________________________
StFttClusterPointMaker::~StFttClusterPointMaker()
{  /* no op */ }

//_____________________________________________________________
Int_t
StFttClusterPointMaker::Init()
{
    return kStOk;
}

//_____________________________________________________________
Int_t
StFttClusterPointMaker::InitRun( Int_t runnumber )
{
    return kStOk;
}

//_____________________________________________________________
Int_t
StFttClusterPointMaker::FinishRun( Int_t runnumber )
{
    return kStOk;
}

//_____________________________________________________________
Int_t
StFttClusterPointMaker::Finish()
{
    return kStOk;
}

Int_t StFttClusterPointMaker::Make() {
    if ( mDebug ){
        LOG_INFO << "StFttClusterPointMaker::Make()" << endm;
    }

    mEvent = (StEvent*)GetInputDS("StEvent"); //get the event from stevent and make sure it exists
    if(mEvent) {
        if(mDebug){ LOG_DEBUG<<"Found StEvent"<<endm; }
    } else {
        LOG_WARN << "StFttClusterPointMaker::Make() - No StEvent found, cannot continue" << endm;
        return kStOk;
    }

    // GEANT MODE RETURNS BELOW, AND SKIPS TWO THINGS.
    //
    // (a) mFttDb is never looked up, so it stays nullptr for the whole job. That
    //     is safe only because MakeGeantPoints() asks the DB nothing: it takes
    //     the hit position straight from g2t in global cm and smears it with
    //     hardcoded constants. Anything added there that needs real geometry --
    //     a per-strip length, the pentagon offsets, the diagonal frame -- must
    //     do the dynamic_cast<StFttDb*> below FIRST, or it will dereference null
    //     on the first event.
    // (b) the already-has-points guard further down. In data the collection
    //     comes fresh from StEvent each event; in a sim chain another FTT point
    //     maker (StFttFastSimMaker, StFttPointMaker) can have run first, and
    //     this path would then append to its points instead of replacing them.
    //     Deliberately left alone: the two sim makers are not run together
    //     today, and changing what a sim chain does is not this PR's business.
    //
    // if set to use as a fast sim, bypass real data mode
    if (mUseGeantData) {

        if ( mEvent->fttCollection() == nullptr ){
            if (mDebug) { LOG_INFO << "Creating FttCollection" << endm; }
            StFttCollection *fttcollection = new StFttCollection();
            mEvent->setFttCollection(fttcollection);
        }

        mFttCollection=mEvent->fttCollection(); //get the ftt collection from the event and make sure it exists

        MakeGeantPoints(); // act as a slow-sim
        if (mDebug) { LOG_INFO << "Finished making geant points" << endm; }
        return kStOk;
    }

    

    mFttCollection=mEvent->fttCollection(); //get the ftt collection from the event and make sure it exists
    if(!mFttCollection) { return kStOk; }

    // "fttDb" is the dataset StFttDbMaker registers (new StFttDb("fttDb") + AddData).
    // This used to ask for "fttDbMkr" -- the MAKER's name -- and static_cast the result,
    // so mFttDb pointed at the wrong object. That was invisible for as long as
    // getGloablOffset_ClusterPoint() only read STATIC members, which need no valid
    // this; the moment it started reading per-quadrant instance arrays it returned
    // garbage positions and destroyed the FST->sTGC matching. dynamic_cast so a wrong
    // name fails loudly instead of silently.
    mFttDb = dynamic_cast<StFttDb*>(GetDataSet("fttDb")); //get the ftt database
    if ( !mFttDb ) {
        LOG_ERROR << "StFttClusterPointMaker::Make() - fttDb dataset not found, cannot continue" << endm;
        return kStErr;
    }

    // This maker OWNS the point collection: it appends one point per cluster,
    // so running on a collection that already holds points silently doubles
    // them. Normally there is nothing to drop (StEvent is new each event); it
    // happens when another point maker ran first, or in an afterburner that
    // rebuilds StEvent from a MuDst. Say so rather than doing it quietly.
    if ( mFttCollection->numberOfPoints() > 0 ) {
        LOG_WARN << "StFttClusterPointMaker: the FTT collection already holds "
                 << mFttCollection->numberOfPoints() << " point(s); dropping them. "
                 << "Another FTT point maker in the same chain?" << endm;
        mFttCollection->points().clear();
    }

    //clear cluster vector
    for (size_t i = 0; i < StFttDb::nRob; i++) {
        for (size_t j = 0; j < StFttDb::nStripOrientations; j++) {
            clustersPerRob[i][j].clear();
        }
    }

    //organize clusters by rob and orientation
    for ( StFttCluster* clu : mFttCollection->clusters() ) {
        // group clusters by rob (0-15, 4 quadrants of 4 sTGC planes -- rob(StFttCluster*)
        // is 0-based, unlike rob(StFttRawHit*); this array is sized [16] to match) and
        // strip orientation
        UChar_t rob = mFttDb->rob( clu );
        UChar_t orient = clu->orientation();
        if (mDebug){
            LOG_INFO << "rob = " << (int)rob << endm;
            LOG_INFO << "direction = " << (int)orient << endm;
            LOG_INFO << "cluster x = " << clu->x() << endm;
        }
        if ( rob >= StFttDb::nRob || orient >= StFttDb::nStripOrientations ) {
            LOG_WARN << "StFttClusterPointMaker: out-of-range rob=" << (int)rob
                     << " orientation=" << (int)orient << ", skipping cluster" << endm;
            continue;
        }
        clustersPerRob[ rob ][ orient ].push_back( clu );
    } // loop on cluster

    //loop over rob and make local points
    for (size_t i = 0; i < StFttDb::nRob; i++) {
        if (mDebug){
            LOG_INFO << "Now at ROB " << i << endm;
            LOG_INFO << "nCluster kFttVertical = " << clustersPerRob[ i ][ kFttVertical ].size() << endm; //vertical is vertical strips, clusters_x
            LOG_INFO << "nCluster kFttHorizontal = " << clustersPerRob[ i ][ kFttHorizontal ].size() << endm;
            LOG_INFO << "nCluster kFttDiagonalV = " << clustersPerRob[ i ][ kFttDiagonalV ].size() << endm;
            LOG_INFO << "nCluster kFttDiagonalH = " << clustersPerRob[ i ][ kFttDiagonalH ].size() << endm;
        }
        MakeLocalPoints((UChar_t)i);
    }

    //make the global points
    MakeGlobalPoints();
    if (mDebug) { LOG_INFO << "StFttClusterPointMaker made " << mFttCollection->numberOfPoints() << " points this event" << endm; }

    return kStOk;
}

//_____________________________________________________________
// The off-axis coordinate of a point built from ONE cluster.
//
// A strip measures a single coordinate. Along its own length the cluster
// carries no information beyond "somewhere in this row's band", so the band
// centre with sigma = length/sqrt(12) is the whole of what is known:
//
//     offAxis = YX_StripGroupEdge[row] + maxStripLength()/2
//
// The bands close exactly: row 0 strips are 160.8 mm long and
// YX_StripGroupEdge[1]-YX_StripGroupEdge[0] = 172.29-11.49 = 160.8 mm. The two
// diagonal loops use the same construct in their rotated frame, where the band
// offset is y' = +-maxStripLength()/2, and StFttSlowSimMaker::computeRowStrip()
// inverts this formula to get the row back from a local position.
//
// It is exact for the TAPERED strips too, not just the nominal ones. Where the
// next row out has no coverage (row 0 runs to x = 547 mm, row 1 to 502, row 2 to
// 314) the inner row's strips extend past the nominal band edge to the quadrant's
// outer 45 degree cut, which is why they are LONGER, not shorter. Check it in
// StFttDb's tables: for every off-nominal strip in a row,
//
//     YX_StripGroupEdge[row] + maxStripLength + stripCenter = const
//     ( 722.44 mm for row 0, 721.84 for row 1, 720.64 for row 2 )
//
// constant to the digit across all 14 / 59 / 43 of them. That closes only if the
// strip is anchored at its row's LOW edge and ends on the cut -- so edge + L/2 is
// the strip's own centre everywhere, and L/sqrt(12) its true uniform sigma, which
// correctly tightens to 13.6 mm for the shortest (47 mm) strips.
//
// NOT maxStripCenter(): that is the centre of the max-ADC strip along the
// MEASURED axis -- a single-strip, unweighted version of cluster x(), out of the
// same scMapXY table (StFttRawHit::mStripCenter, "centre of the strip along its
// MEASURED coordinate"). Using it here sets the off-axis coordinate equal to the
// on-axis one, which puts every point on the y = x diagonal and does not invert
// to a row. The per-strip resolution it appears to offer is resolution in the
// wrong direction.
//
// This needs StFttClusterMaker to fill maxStripLength() (PR #9); against plain
// main the field is -999 and the band centre comes out far negative.
double StFttClusterPointMaker::offAxis( int row, double maxStripLength ) const
{
    return mFttDb->YX_StripGroupEdge[row] + maxStripLength / 2.;
}

//_____________________________________________________________
void StFttClusterPointMaker::MakeLocalPoints(UChar_t Rob) {
    if (mDebug){
         LOG_INFO << "Making local points for ROB " << (int)Rob << endm;
    }

    //initialize
    StFttPoint* point;
    size_t nClusters_X = 0;size_t nClusters_Y = 0;size_t nClusters_DX = 0;size_t nClusters_DY = 0;

    // Which strip orientation feeds which coordinate. The orientation NAME
    // refers to the direction the strips RUN, not the coordinate they measure,
    // so VERTICAL strips measure X and HORIZONTAL strips measure Y.
    const int oX  = kFttVertical;
    const int oY  = kFttHorizontal;
    const int oDX = kFttDiagonalV;
    const int oDY = kFttDiagonalH;

    //set nClusters
    nClusters_X = clustersPerRob[(UChar_t)Rob][oX].size();
    nClusters_Y = clustersPerRob[(UChar_t)Rob][oY].size();
    nClusters_DX = clustersPerRob[(UChar_t)Rob][oDX].size();
    nClusters_DY = clustersPerRob[(UChar_t)Rob][oDY].size();

    if(mDebug)
    {
        LOG_INFO << "rob = " << (int)Rob << endm;
        LOG_INFO << "nClusterX = " << nClusters_X << " nClusterY = " << nClusters_Y << endm;
    }

    //loop over x clusters; clustersPerRob[Rob][kFttVertical][iClu_X]
    for (size_t iClu_X=0; iClu_X < nClusters_X; iClu_X++) {
        StFttCluster* clu_x = clustersPerRob[(UChar_t)Rob][oX][iClu_X];

        // Off-axis (along-strip) coordinate: the ROW BAND CENTRE. See the note on
        // offAxis() above -- the two diagonal loops below use the same construct in
        // their rotated frame, y' = +-maxStripLength()/2.
        const int rowX = clu_x->row();
        if ( rowX < 0 || rowX > 2 ) {
            LOG_WARN << "StFttClusterPointMaker: vertical cluster in row " << rowX
                     << " -- only rows 0-2 carry H/V strips, skipping" << endm;
            continue;
        }
        const double offAxisX = offAxis( rowX, clu_x->maxStripLength() );

        point = new StFttPoint();

        std::vector<std::vector<float>> covMatrix(2,std::vector<float>(2,0));
        covMatrix[0][0] = clu_x->sigma()*clu_x->sigma();
        covMatrix[1][1] = clu_x->maxStripLength()*clu_x->maxStripLength()/12.;
        covMatrix[0][1] = 0;
        covMatrix[1][0] = 0;

        point->setX( clu_x->x() );
        point->setY( offAxisX );
        point->setSigmaX(clu_x->sigma());
        point->setSigmaY(clu_x->maxStripLength()/sqrt(12));
        point->setSigmaXY(0);
        point->setCov(covMatrix);

        point->setQuadrant( clu_x->quadrant() );
        point->setPlane( clu_x->plane() );
        point->addCluster(clu_x,oX);

        mFttCollection->addPoint(point);
    }

    //loop over y clusters; clustersPerRob[Rob][kFttHorizontal][iClu_Y]
    for (size_t iClu_Y=0; iClu_Y < nClusters_Y; iClu_Y++) {
        StFttCluster* clu_y = clustersPerRob[(UChar_t)Rob][oY][iClu_Y];

        // Off-axis coordinate: the row band centre, exactly as in the vertical loop
        // above -- for HORIZONTAL strips the band axis is x, not y.
        const int rowY = clu_y->row();
        if ( rowY < 0 || rowY > 2 ) {
            LOG_WARN << "StFttClusterPointMaker: horizontal cluster in row " << rowY
                     << " -- only rows 0-2 carry H/V strips, skipping" << endm;
            continue;
        }
        const double offAxisY = offAxis( rowY, clu_y->maxStripLength() );

        point = new StFttPoint();

        std::vector<std::vector<float>> covMatrix(2,std::vector<float>(2,0));
        covMatrix[0][0] = clu_y->maxStripLength()*clu_y->maxStripLength()/12.;
        covMatrix[1][1] = clu_y->sigma()*clu_y->sigma();
        covMatrix[0][1] = 0;
        covMatrix[1][0] = 0;

        point->setX( offAxisY );
        point->setY( clu_y->x() );
        point->setSigmaX(clu_y->maxStripLength()/sqrt(12.));
        point->setSigmaY(clu_y->sigma());
        point->setSigmaXY(0);
        point->setCov(covMatrix);

        point->setQuadrant( clu_y->quadrant() );
        point->setPlane( clu_y->plane() );
        point->addCluster(clu_y,oY);

        mFttCollection->addPoint(point);
    }

    //loop over dx clusters; clustersPerRob[Rob][kFttDiagonalV][iClu_DX]
    for (size_t iClu_DX=0; iClu_DX<nClusters_DX; iClu_DX++){
        StFttCluster* clu_dx = clustersPerRob[(UChar_t)Rob][oDX][iClu_DX];

        point = new StFttPoint();

        // Same band-centre construct as the H/V loops (see offAxis() above), in the
        // rotated frame: x' is the measured coordinate, y' the band offset. Rows 3
        // and 4 are the two bands either side of the 45 degree axis, so the sign of
        // y' is the row. kFttDiagonalV negates on row 3; kFttDiagonalH (below)
        // negates on row 4 -- the opposite convention, and
        // StFttSlowSimMaker::computeRowStrip() inverts both that way.
        double x_prime = clu_dx->x();
        double y_prime = clu_dx->maxStripLength()/2.;
        if (clu_dx->row() == 3) {y_prime = -y_prime;}
        // row 4 keeps positive y_prime

        double xvar_prime = (clu_dx->sigma())*(clu_dx->sigma());
        double yvar_prime = clu_dx->maxStripLength()*clu_dx->maxStripLength()/12.;

        double x = mFttDb->D_StripGroupEdge[0]+(sqrt(2)/2)*(x_prime-y_prime);
        double y = mFttDb->D_StripGroupEdge[0]+(sqrt(2)/2)*(x_prime+y_prime);

        double C_diag = (xvar_prime + yvar_prime)/2;
        double C_off = (xvar_prime - yvar_prime)/2;

        std::vector<std::vector<float>> covMatrix(2,std::vector<float>(2,0));
        covMatrix[0][0] = C_diag;
        covMatrix[1][1] = C_diag;
        covMatrix[0][1] = C_off;
        covMatrix[1][0] = C_off;

        point->setX( x );
        point->setY( y );
        point->setSigmaX(sqrt(C_diag));
        point->setSigmaY(sqrt(C_diag));
        point->setSigmaXY(C_off);
        point->setCov(covMatrix);

        point->setQuadrant( clu_dx->quadrant() );
        point->setPlane( clu_dx->plane() );
        point->addCluster(clu_dx,oDX);

        mFttCollection->addPoint(point);
    }

    //loop over dy clusters; clustersPerRob[Rob][kFttDiagonalH][iClu_DY]
    for (size_t iClu_DY=0; iClu_DY<nClusters_DY; iClu_DY++){
        StFttCluster* clu_dy = clustersPerRob[(UChar_t)Rob][oDY][iClu_DY];

        point = new StFttPoint();

        // Band centre again, with the sign convention opposite to kFttDiagonalV
        // above -- see the note there.
        double x_prime = clu_dy->x();
        double y_prime = clu_dy->maxStripLength()/2.;
        // row 3 keeps positive y_prime
        if (clu_dy->row() == 4) {y_prime = -y_prime;}

        double xvar_prime = (clu_dy->sigma())*(clu_dy->sigma());
        double yvar_prime = clu_dy->maxStripLength()*clu_dy->maxStripLength()/12.;

        double x = mFttDb->D_StripGroupEdge[0]+(sqrt(2)/2)*(x_prime-y_prime);
        double y = mFttDb->D_StripGroupEdge[0]+(sqrt(2)/2)*(x_prime+y_prime);

        double C_diag = (xvar_prime + yvar_prime)/2;
        double C_off = (xvar_prime - yvar_prime)/2;

        std::vector<std::vector<float>> covMatrix(2,std::vector<float>(2,0));
        covMatrix[0][0] = C_diag;
        covMatrix[1][1] = C_diag;
        covMatrix[0][1] = C_off;
        covMatrix[1][0] = C_off;

        point->setX( x );
        point->setY( y );
        point->setSigmaX(sqrt(C_diag));
        point->setSigmaY(sqrt(C_diag));
        point->setSigmaXY(C_off);
        point->setCov(covMatrix);

        point->setQuadrant( clu_dy->quadrant() );
        point->setPlane( clu_dy->plane() );
        point->addCluster(clu_dy,oDY);

        mFttCollection->addPoint(point);
    }
}

void StFttClusterPointMaker::MakeGlobalPoints() {
    if (mDebug) { LOG_INFO << "Making global points" << endm; }
    for ( StFttPoint * p : mFttCollection->points() ){
        if (!p) {
            if (mDebug) {LOG_WARN << "StFttClusterPointMaker::MakeGlobalPoints - null point, skipping" << endm;}
            continue;
        }
        float x=p->x(); float y=p->y(); float z=0; //local coordinates
        float dx = 0, dy = 0, dz = 0; //offset to global coordiantes
        float sx = 1, sy = 1, sz = 1; //reflection to global coordinates

        // NOTE, deferred on purpose: this z is the PENTAGON CENTRE, not the gas
        // foil the measurement was made on. The two foils are 1.1682 cm apart,
        // so every point here is 0.5841 cm from where it was measured. Fixing
        // it needs StFttDb to offer the per-foil offset -- every point here
        // comes from a single cluster, so the orientation that addCluster()
        // recorded already says which foil -- and that belongs with the
        // StFttDb geometry work, not in a PR that only adds a maker.
        mFttDb->getGloablOffset_ClusterPoint( p->plane(), p->quadrant(), dx, sx, dy, sy, dz, sz );

        StThreeVectorD global;
        // Scale by 10 to convert from mm to cm, since the geometry is in mm but the points are in cm
        // Z is already in cm since it is just the offset
        global.set( ((x*sx)+dx)/10.0, ((y*sy)+dy)/10.0, z+dz );

        // Fix (2026-07-18): the covariance built in MakeLocalPoints()/MakeHVPoints()
        // (from maxStripLength() and cluster sigma(), both in mm, per
        // Row1_StripLength.txt) was never rescaled here even though position just
        // was (/10 above) -- so cov() stayed in mm^2 forever while everything
        // downstream (hsx/hsy in FwdTracker.h's findFttStripsNearProjectedState,
        // and GenFit's own hit-weighting via StFwdHitLoader.cxx's hitCov3) reads it
        // as if already cm^2. That's a 10x error on sigma (100x on variance) for
        // every FTT hit ever fit -- found while trying to fix the search-window's
        // off-axis gate (see jpsi/ftt_search_window.html) and discovering hsx was
        // ~10x too large to ever bind. Variance scales as length^2, so /100 here
        // to match position's /10.
        std::vector<std::vector<float>> new_cov(2,std::vector<float>(2,0));
        new_cov[0][0] = p->cov()[0][0] / 100.0;
        new_cov[1][1] = p->cov()[1][1] / 100.0;
        new_cov[0][1] = p->cov()[0][1] / 100.0;
        new_cov[1][0] = p->cov()[1][0] / 100.0;

        // The SCALAR accessors have to follow too. Rescaling cov() alone left
        // sigmaX()/sigmaY()/sigmaXY() in mm while cov() was already cm^2 -- the
        // same factor of 10 the comment above describes, just moved to whoever
        // reads the scalars instead of the matrix. sigmaX/sigmaY are lengths
        // (/10); sigmaXY is set from the off-diagonal variance C_off in
        // MakeLocalPoints, so it is a length^2 and takes /100 like the matrix.
        float sigXY = p->sigmaXY() / 100.0;
        if (p->quadrant() == 1 || p->quadrant() == 3) {
            sigXY = -sigXY;
            new_cov[0][1] = -new_cov[0][1];
            new_cov[1][0] = -new_cov[1][0];
        }
        p->setSigmaX( p->sigmaX() / 10.0 );
        p->setSigmaY( p->sigmaY() / 10.0 );
        p->setSigmaXY( sigXY );
        p->setCov(new_cov);

        if (mDebug) {
            LOG_INFO << "Global x: " << global.x() << " y: " << global.y() << " z: " << global.z() << endm;
        }

        p->setXYZ( global );

        if (mDebug) {
            LOG_INFO << "Point x: " << p->xyz().x() << " y: " << p->xyz().y() << " z: " << p->xyz().z() << endm;
            }
    }
}



void StFttClusterPointMaker::MakeGeantPoints() {
    if (mDebug) { LOG_INFO << "Making Geant points" << endm; }

    // Aug 1, 2025
    // Note: this function does not do exactly the same thing as in the data
    // instead of looking up the complex detector layout, it just randomizes the hit location within
    // the strip length and assigns uncertainty. This simulates the effect of long strips.
    
    // Get the Geant hits
    St_g2t_fts_hit *geantFtt = (St_g2t_fts_hit *)GetDataSet("geant/g2t_stg_hit");
    if (!geantFtt) {
        LOG_WARN << "geant/g2t_stg_hit is empty" << endm;
        return;
    }

    std::map<std::pair<int, int>, int> track_vol_count;
    std::vector<std::vector<float>> covMatrix(2,std::vector<float>(2,0));
    for (int i = 0; i < geantFtt->GetNRows(); i++) {
        if (mDebug) { LOG_INFO << "Processing geant hit " << i << "/" << geantFtt->GetNRows() << endm; }
        g2t_fts_hit_st *git = (g2t_fts_hit_st *)geantFtt->At(i);
        if (!git)
            continue; // invalid geant hit


        int track_id = git->track_p;
        int volume_id = git->volume_id;
        track_vol_count[ std::make_pair(track_id, volume_id) ] += 1;

        if ( track_vol_count[ std::make_pair(track_id, volume_id) ] > 1 ) {
            if (mDebug) { LOG_INFO << "Skipping hit on same track/vol" << endm; }
            continue; // skip hits from the same track on the same volume, since we are treating them as clusters and don't want to double count
        }
        int plane_id = (volume_id - 1) / 100;           // from 1 - 16. four chambers per station
        // extract tens (10, 20, 30, 40) and units (0-9) from volume_id
        // volume_id = 10*plane_id + quadrant_id + 1
        // where plane_id is 0-3 and quadrant_id is 0-9
        int quadrant_id = ((volume_id - (100 * plane_id)) / 10) - 1; // 0 - 3
        int orientation = volume_id % 2;
        // only use the hits on the front modules
        // we will use front as vertical strips and back as horizontal strips, but need to check if this is correct
        
        // printf("Track ID: %d, Volume ID: %d, Plane ID: %d, Quad ID: %d, Orientation: %d\n", track_id, volume_id, plane_id, quadrant_id, (orientation));

        float x = git->x[0];// + gRandom->Gaus(0, sigXY); // 100 micron blur according to approx sTGC reso
        float y = git->x[1];// + gRandom->Gaus(0, sigXY); // 100 micron blur according to approx sTGC reso
        float z = git->x[2];

        if (mDebug) {
            LOG_INFO << "Geant hit: track_id=" << track_id << " volume_id=" << volume_id
                     << " plane_id=" << plane_id << " quadrant_id=" << quadrant_id
                     << " orientation=" << orientation
                     << " x=" << x << " y=" << y << " z=" << z << endm;
        }
        auto point = new StFttPoint();
        point->setPlane(plane_id);
        point->setQuadrant(quadrant_id); // 0-3 for 4 quadrants
        point->setIdTruth(track_id);
        // point->setXYZ(StThreeVectorD(x, y, z));
        const double sigXY = 0.01; // 100 microns in cm, this is sigma in cluster measurement direction
        const double stripLength = 15.0; // cm, approximate length of the strip
        if (mDebug) { LOG_INFO << "Simulated point before smearing: x=" << x << " y=" << y << endm; }
        if ( orientation == 0 ) { // vertical strips
            // 100 microns in cms = 0.01 cm
            covMatrix[0][0] = sigXY * sigXY; // sigma^2 for x
            covMatrix[1][1] = (stripLength*stripLength)/12.; // along strips
            covMatrix[0][1] = 0;
            covMatrix[1][0] = 0;
            point->setX( x + gRandom->Gaus(0, sigXY) ); // add some noise
            point->setY( gRandom->Uniform(y - stripLength/2.0, y + stripLength/2.0) ); // randomize y within strip length
            // printf("Vertical Strip: x = %f, y = %f (geant x=%f, y=%f)\n", point->x(), point->y(), x, y);
        } else if ( orientation == 1 ) { // horizontal strips
            covMatrix[0][0] = (stripLength*stripLength)/12.; // along strips
            covMatrix[1][1] = sigXY * sigXY; // sigma^2 for y
            covMatrix[0][1] = 0;
            covMatrix[1][0] = 0;
            point->setX( gRandom->Uniform(x - stripLength/2.0, x + stripLength/2.0) ); // randomize x within strip length
            point->setY( y + gRandom->Gaus(0, sigXY) ); // add some noise
            // printf("Horizontal Strip: x = %f, y = %f (geant x=%f, y=%f)\n", point->x(), point->y(), x, y);
        } else {
            LOG_WARN << "Unknown orientation: " << orientation << endm;
            continue;
        }

        point->setCov(covMatrix);
        // The SCALAR accessors, to match MakeLocalPoints()/MakeGlobalPoints().
        // Nothing in StRoot reads sigmaX()/sigmaY()/sigmaXY() today -- the only
        // consumer of an FTT point's errors is StFwdHitLoader, which reads
        // cov(), and StMuFttPoint carries no error fields at all -- but their
        // default is -99, not 0, so a future reader would get a NEGATIVE sigma
        // here and a NaN out of the first sqrt rather than an obviously wrong
        // number. UNITS: unlike MakeLocalPoints these are already CENTIMETRES,
        // because g2t positions are cm and this path returns before
        // MakeGlobalPoints() does the mm->cm rescaling.
        point->setSigmaX( sqrt(covMatrix[0][0]) );
        point->setSigmaY( sqrt(covMatrix[1][1]) );
        point->setSigmaXY( covMatrix[0][1] ); // a covariance, not a sigma: no sqrt
        point->setXYZ(StThreeVectorD(point->x(), point->y(), z));

        mFttCollection->addPoint(point);

    } // loop on hits

    if (mDebug) { LOG_INFO << "Geant points: " << geantFtt->GetNRows() << " hits, "
                           << track_vol_count.size() << " unique track/volume" << endm; }
    // for ( auto kv : track_vol_count ){
    //     printf( "track=%d, vol=%d => count = %d\n", kv.first.first, kv.first.second, kv.second);
    // }

}