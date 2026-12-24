#ifndef STFTTCLUSTERPOINTMAKER_H
#define STFTTCLUSTERPOINTMAKER_H
#include <vector>

#include "StMaker.h"
// Not a forward declaration: clustersPerRob below is sized with
// StFttDb::nRob / nStripOrientations, so the definition has to be complete here.
#include "StFttDbMaker/StFttDb.h"

class StEvent;
class StFttCollection;
class StFttCluster;

class StFttClusterPointMaker: public StMaker {

public:
    StFttClusterPointMaker( const char* name = "stgcClusterPoint" );

    ~StFttClusterPointMaker();


    Int_t  Init();
    Int_t  InitRun( Int_t );
    Int_t  FinishRun( Int_t );
    Int_t  Finish();
    Int_t  Make();

    void setUseGeantData( bool useGeantData ) { mUseGeantData = useGeantData; }


    /** @brief Enable this maker's own verbose point dump (mDebug).
     * Distinct from StMaker::SetDebug(); mDebug was previously fixed to false
     * in the constructor with no way to turn it on, which made the point
     * coordinates impossible to inspect without editing the source.
    */
    void setPointDebug( bool d ) { mDebug = d; }

private:
    void MakeLocalPoints(UChar_t Rob);
    /// off-axis (along-strip) coordinate of a one-cluster point: the row
    /// band centre, mm quadrant-local. See the note in the .cxx.
    double offAxis( int row, double maxStripLength ) const;
    void MakeGlobalPoints();
    void MakeGeantPoints(); // act as a slow-sim
    //in the ClusterPointMaker there no ghost hit rejection since all the clusters will be saved

    StEvent*             mEvent;
    StFttCollection*     mFttCollection;
    Bool_t               mDebug;
    Bool_t               mUseGeantData; // if true, use the geant hits to make points
    StFttDb*             mFttDb;
    std::vector<StFttCluster *> clustersPerRob[StFttDb::nRob][StFttDb::nStripOrientations]; //save the cluster for per quadrant

    ClassDef( StFttClusterPointMaker, 1 )
};

#endif