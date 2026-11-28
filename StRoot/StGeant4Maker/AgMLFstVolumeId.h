#ifndef __AgMLFstVolumeId_h__
#define __AgMLFstVolumeId_h__

#include <StarVMC/StarAgmlLib/AgMLExtension.h>
#include <StMessMgr.h>

#include <TGeoManager.h>

/**
 * @class AgMLFstVolumeId
 * @brief A volume identifier for the Forward Silicon Tracker (FST).
 *
 * This class provides a unique integer identifier for each sensitive sensor
 * in the FST:
 *
 *     volume_id = 1000*disk + 10*(sector+1) + sensor
 *
 * with disk 4, 5, 6 (historical -- there are three disks), sensor 1 for the
 * inner sensor and 2, 3 for the two halves of the outer one, and sector the
 * phi sector, floor(phi / 30deg), emitted plus one so the digit stays 1-12.
 * It is the same id pams/sim/g2t/g2t_volume_id.g builds for the starsim path.
 *
 * TWO LAYOUTS place the sensitive volume FTUS, and their AGML copy numbers mean
 * different things, so both have to be decoded here -- the previous version of
 * this class implemented only the first and asserted on the second:
 *
 *   hierarchical  FstmGeo 1.0 (FSTMv1, FSTMon), FstmGeoS 1.1 (FSTMv1s)
 *                 FSTM/FSTD/FSTW/FTUS, so numbv is (FSTD copy, FSTW copy,
 *                 FTUS copy). FSTW carries no ncopy and is placed in two loops
 *                 of six, alphaz = 15+30*2*iwedge and 15+30*(2*iwedge+1)
 *                 (FstmGeo.xml:844-878), so the copy number interleaves phi;
 *                 and FSTD_5 carries its own 30 degree rotation
 *                 (FstmGeo.xml:825-827), which walks the middle disk on by one
 *                 sector.
 *   flat          FstmGeoM 1.2 (FSTMv1m, FSTMv2m), FstmGeoSM 1.3 (FSTMv1sm,
 *                 FSTMv2sm) -- the MISALIGNED geometries, the only ones that
 *                 carry <Misalign> tags. FTUS is placed directly in FSTM, 108
 *                 copies, ncopy = isensor + 3*iwedgem + 36*idisk, wedge at
 *                 alphaz = 75 - 30*iwedgem (FstmGeoM.xml:867-905). FSTD does
 *                 not exist and FSTW is off the path, so numbv has ONE entry.
 *
 * The two are told apart by the presence of FSTD, which only the hierarchical
 * layouts build (FstmGeoM.xml:40 and FstmGeoSM.xml:35 have it commented out).
 * That is a property of the geometry actually loaded rather than of a tag list,
 * so a new FSTM tag needs no change here. The alternative, the
 * StarGeometry::HasDetector() test AgMLTpcVolumeId uses, would need this header
 * to pull in StarGeo.h and enumerate the tags.
 */
class AgMLFstVolumeId : public AgMLVolumeId {
public:

  AgMLFstVolumeId() : mHierarchical(true) {

    mHierarchical = ( 0 != gGeoManager && 0 != gGeoManager->FindVolumeFast("FSTD") );

    if ( mHierarchical ) {
      LOG_INFO << "FST volume IDs configured for the hierarchical geometry "
               << "(FSTM/FSTD/FSTW/FTUS, FstmGeo or FstmGeoS)" << endm;
    }
    else {
      LOG_INFO << "FST volume IDs configured for the flat misaligned geometry "
               << "(FTUS in FSTM, FstmGeoM or FstmGeoSM)" << endm;
    }

  }

  virtual int id( int* numbv ) const {

    static const int mapping[] = { 2, 3, 1 };

    int disk   = 0;
    int sector = 0;
    int sensor = 0;

    if ( mHierarchical ) {

      disk = numbv[0];                               // 4, 5, 6
      assert( numbv[2]>0 && numbv[2]<=3 );
      sensor = mapping[ numbv[2]-1 ];

      const int copy = numbv[1];                     // FSTW copy, 1-12
      assert( copy>0 && copy<=12 );

      int slot = ( copy<=6 )? 2*(copy-1) : 2*(copy-7)+1;
      if ( 5==disk ) slot += 1;                      // FSTD_5 is rotated 30 deg
      sector = slot % 12;

    }
    else {

      const int copy = numbv[0];                     // FTUS copy, 1-108
      assert( copy>0 && copy<=108 );

      disk   = (copy-1)/36 + 4;
      sensor = (copy-1)%3 + 1;                       // 1 inner, 2/3 outer

      const int iwedgem = ((copy-1)/3) % 12;         // 0-11
      sector = (2 - iwedgem + 12) % 12;              // alphaz = 75 - 30*iwedgem

    }

    return 1000*disk + 10*(sector+1) + sensor;

  };

private:

  bool mHierarchical;   //!< FSTD present: numbv is (disk, wedge, sensor)

};


#endif
