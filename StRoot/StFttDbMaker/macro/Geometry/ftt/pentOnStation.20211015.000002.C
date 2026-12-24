// pentOnStation, iteration 2 = .000002 at 2021-10-15 00:00:02 (the 20211112 stamp this
// line used to carry was the retired local StarDb/Geometry/stgc lane, not this one).
// x/y are unchanged from .000001. What is new is t2, the PER-QUADRANT z.
//
// StgmGeo1.xml gives one z per station -- #707 used quadrant A's survey value for
// the whole plane -- while StFttDb keeps all four (idealPlaneZLocations_Quad*).
// Each pentagon is placed separately in AGML, so the difference belongs here:
//     t2 = StFttDb z(quad,station) - quadrant A z(station)
// Quadrant A is therefore 0 by construction. Largest term 2.9 mm (station 3, C).
// REQUIRES the float-zplane geometry (fe8ca6da33). t2 is measured against the
// un-truncated nominal 312.342/329.953/347.637/365.422; against a geometry built
// before that fix the nominal is 312.8385/330.8385/346.8385/364.8385 and these
// values are wrong by the truncation. This entry and that XML change are a matched
// pair -- a misalign table is only meaningful relative to the nominal it was
// measured against.
// per-quadrant offsets from FST->sTGC residuals. row = 4*station + k, k: 0=A 1=D 2=C 3=B (measured from the geometry, script/pentMap.C). correction = -(residual - global)
TDataSet *CreateTable() {
    if (!TClass::GetClass("St_Survey")) return 0;
Survey_st row;
St_Survey *tableSet = new St_Survey("pentOnStation",16);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 1;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 2.14005;
        row.t1   = 5.42847;
        row.t2   = 0.00000;
    memcpy(&row.comment,"Station=1(Disk=0),Pent=1(Quad=A,x>0,y>0) geo(+0.809,+3.634) + align(+1.331,+1.794)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 2;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -1.63522;
        row.t1   = 5.58097;
        row.t2   = -0.24400;
    memcpy(&row.comment,"Station=1(Disk=0),Pent=2(Quad=D,x<0,y>0) geo(-0.369,+3.670) + align(-1.266,+1.911)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 3;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -5.38896;
        row.t1   = 0.49957;
        row.t2   = -0.02500;
    memcpy(&row.comment,"Station=1(Disk=0),Pent=3(Quad=C,x<0,y<0) geo(-4.251,+2.460) + align(-1.138,-1.960)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 4;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 6.17080;
        row.t1   = 0.83872;
        row.t2   = -0.17700;
    memcpy(&row.comment,"Station=1(Disk=0),Pent=4(Quad=B,x>0,y<0) geo(+4.774,+2.524) + align(+1.397,-1.685)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 5;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 0.83400;
        row.t1   = 3.53300;
        row.t2   = 0.00000;
    memcpy(&row.comment,"Station=2(Disk=1),Pent=1(Quad=A,x>0,y>0) geo(+0.834,+3.533) ; NO V HITS - geometry term only\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 6;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -1.70095;
        row.t1   = 5.30477;
        row.t2   = -0.22200;
    memcpy(&row.comment,"Station=2(Disk=1),Pent=2(Quad=D,x<0,y>0) geo(-0.496,+3.540) + align(-1.205,+1.765)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 7;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -5.36845;
        row.t1   = 0.53878;
        row.t2   = -0.23000;
    memcpy(&row.comment,"Station=2(Disk=1),Pent=3(Quad=C,x<0,y<0) geo(-4.322,+2.442) + align(-1.046,-1.903)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 8;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 6.25320;
        row.t1   = 0.77101;
        row.t2   = 0.14100;
    memcpy(&row.comment,"Station=2(Disk=1),Pent=4(Quad=B,x>0,y<0) geo(+4.714,+2.437) + align(+1.539,-1.666)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 9;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 1.80094;
        row.t1   = 5.49835;
        row.t2   = 0.00000;
    memcpy(&row.comment,"Station=3(Disk=2),Pent=1(Quad=A,x>0,y>0) geo(+0.662,+3.703) + align(+1.139,+1.795)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 10;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -1.62918;
        row.t1   = 4.96723;
        row.t2   = -0.19300;
    memcpy(&row.comment,"Station=3(Disk=2),Pent=2(Quad=D,x<0,y>0) geo(-0.436,+3.655) + align(-1.193,+1.312)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 11;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -5.86228;
        row.t1   = 0.75165;
        row.t2   = -0.29100;
    memcpy(&row.comment,"Station=3(Disk=2),Pent=3(Quad=C,x<0,y<0) geo(-4.487,+2.537) + align(-1.375,-1.785)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 12;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 6.31182;
        row.t1   = 0.98047;
        row.t2   = -0.09400;
    memcpy(&row.comment,"Station=3(Disk=2),Pent=4(Quad=B,x>0,y<0) geo(+4.830,+2.461) + align(+1.482,-1.481)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 13;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 1.83265;
        row.t1   = 5.44656;
        row.t2   = 0.00000;
    memcpy(&row.comment,"Station=4(Disk=3),Pent=1(Quad=A,x>0,y>0) geo(+0.754,+3.601) + align(+1.079,+1.846)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 14;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -1.51442;
        row.t1   = 4.92617;
        row.t2   = 0.03300;
    memcpy(&row.comment,"Station=4(Disk=3),Pent=2(Quad=D,x<0,y>0) geo(-0.375,+3.516) + align(-1.139,+1.410)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 15;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = -5.35510;
        row.t1   = 0.64150;
        row.t2   = -0.11100;
    memcpy(&row.comment,"Station=4(Disk=3),Pent=3(Quad=C,x<0,y<0) geo(-4.391,+2.381) + align(-0.964,-1.739)\x00",1);
    tableSet->AddAt(&row);

    memset(&row,0,tableSet->GetRowSize());
        row.Id   = 16;
        row.r00  = 1.0;
        row.r01  = 0.0;
        row.r02  = 0.0;
        row.r10  = 0.0;
        row.r11  = 1.0;
        row.r12  = 0.0;
        row.r20  = 0.0;
        row.r21  = 0.0;
        row.r22  = 1.0;
        row.t0   = 6.21007;
        row.t1   = 1.00477;
        row.t2   = -0.01300;
    memcpy(&row.comment,"Station=4(Disk=3),Pent=4(Quad=B,x>0,y<0) geo(+4.849,+2.481) + align(+1.361,-1.476)\x00",1);
    tableSet->AddAt(&row);

return (TDataSet *)tableSet;
}
