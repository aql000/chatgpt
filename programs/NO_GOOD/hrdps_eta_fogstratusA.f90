    program fogstratus

!!!!      Authors : Ideas - Garry Toth and William Burrows ; coding  - William Burrows September 2018

!!! TO COMPILE: s.compile -src hrdps_eta_fogstratusA.f90 -optf='-fp-model source' -librmn -o hrdps_eta_fogstratusA

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! NOTES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! MUCH OF THE "INVERSION FOG" rules involve inver_seg4, inver_seg8, and inver_seg9 and  INV_tdiff (inversion temperature difference top-bottom .. determines inversion strength)


!!! TO RUN: run from script hrdps_eta_calc_fogstA

!! input: GZ,TT,ES,HU,UV,WD,QC2,PX at first 16 levels:(eta level=12000,11950,11850,11733, ..., 9272) 
!!        QC2 level 11950 (not available until DEC 14)
!!        SD level 1195; I0,I1 level 1199; I3, I4 level 0; I7, I9 level 1199
!!        PN,RT,RB,RR,SI,TM,LG,MG
!!        RN6 (6-hr accum. rainfall) (character id in subroutine get_rec is RN6)
!!        ES and TT from warmest part of the day (will be previous day for runs valid after 23Z of current day
!!        (get max TD from these)
!!        previous day's data: TT, ES valid at 18Z-24Z 
!! RS = RT - RR = snow rate


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! 0 = no test
! 1 = solar UPS max < 30 degrees
! 2 = solar UPS sun angle > 15 degrees
! 3 = no fog by UPS rules
! 4 = stratus by UPS rules
! 5 = fog by UPS rules
! 6 = fog possible, need other rules

! 1) UPS FOG (ups_fog) and MARINE FOG, latter not including Arctic Ice Fog

  !  VALUES: 0.5  No UPS fog forecast done: because solar angle < 30 deg during all of the most recent afternoon
  !          1.5  No UPS fog forecast done: solar angle may reach >= 30 during the most recent afternoon, 
  !               but solar angle at forecast time > 15 deg (a late morning situation)
  !          3.0  UPS method says NO FOG
  !          4.0  UPS method says STRATUS
  !          5.0  UPS method says FOG

! 2) ADVECTION FOG (advec_fog), LAND or COASTAL POINTS WITH WATER AND OFFSHORE FLOW ;  and SEA ICE POINTS or COASTAL POINTS WITH ICE

! 3) HU fog discriminator

! 4) LAND ADVECTION FOG (not done over marine areas) 4 values: 0.5, 1.5, 2.5, 3.5 for not evaluated/neither/stratus/fog

! 5) VISIBILITY (km): calculated from Gultepe equation , RH only try: 1 km contour

! 6) VISIBILITY:  calculated from Gultepe equation using QC2 and Nd : try 1 km contour

! 7) QC2 from GEM : Cloud water/ice variable at sigma = 0.995: try 0.016 contour

! 8) ICE FOG possible: values 0.0 = not possible, 1.0 = possible

! 9) ARCTIC SEA SMOKE: marine areas only, 3 values: 0.5 = not evaluated; 1.5 = not possible; 2.5 = possib;e
 
! SEG seg2_[1-3] applies to ups_fog2

!!!!!!!!!!!! "seg" discriminators !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! THE "SEG" VARIABLES ARE CHARACTER "PATH IDENTIFIERS TO USE LATER WHEN FINDING THE PATH TO A DECISION" most, but not all, will be concatenated (e.g. seg2_1 + seg2_2 + seg2_3)
! (look at what "seg" values apply) 

!!! SEG2_2 !!! THE "ROOT" rule discriminator
! seg2 starts with 1 for LAND   (p. 3)
!      starts with 2 for MARINE (p. 3)
!      is completed by land-coast-water-ice rules on p. 3 (i.e. 1.1, 1.2, 1.3, 1.4, 2.1, 2.2

!!!! SEG2_2_1 !!! the snow/nosnow alteration to give ups_fog2

!!! SEG2_2, SEG2_3, SEG2_4  !!! ONLY USED FOR UPS RULES
! seg2_2 can have various values ... it explains what UPS rule was applied 
! seg2_3 can have various values ... explains when a UPS forecast was modified
! seg2_4 = applies only over land points ... SOLAR ANGLE "NO UPS "  discriminator ... seg2_4='NUPS' if either 
!        the MAX afternoon sun angle was < 30 degrees (occurs at northern points - no afternoon heating), 
!        or the morning sun angle was already > 15 degrees at prog time (daytime heating has begun)

! SEG2_5 (applies only for PART 2: (Independent of UPS) -- the presence of snow or ice with certain temperatures (p. 8-9)

! SEG2_1 applies to UPS_FOG2  
! SEG2_2 applies to UPS_FOG2  
! SEG2_3 applies to UPS_FOG2  
! SEG2_4 "
! SEG2_5 "          UPS_FOG3 
! ADVEC_SEG2_1, ADVEC_SEG2_2, ADVEC_SEG2_3 , ADVEC_SEG2_4, ADVEC_SEG_5  apply to new advection fog (re-calculate seg2_1 from same rules as seg2_1 .. add "ns", "s" 
! INVER_SEG1 - INVER_SEG10 apply to inversion fog

! eta level numbers are:
!                        eta      sigma
! n=  1, vertical level= 12000 -> 1.0000
! n=  2, vertical level= 11950 ->  .9950
! n=  3, vertical level= 11850 ->  .9850
! n=  4, vertical level= 11733 ->  .9733
! n=  5, vertical level= 11606 ->  .9606
! n=  6, vertical level= 11467 ->  .9467 
! n=  7, vertical level= 11316 ->  .9316
! n=  8, vertical level= 11151 ->  .9151
! n=  9, vertical level= 10973 ->  .8973
! n= 10, vertical level= 10780 ->  .8780
! n= 11, vertical level= 10571 ->  .8571
! n= 12, vertical level= 10346 ->  .8346
! n= 13, vertical level= 10104 ->  .8104
! n= 14, vertical level= 9845  ->  .7845
! n= 15, vertical level= 9567  ->  .7567
! n= 16, vertical level= 9272  ->  .7272


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! END OF NOTES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

 implicit none

 integer, parameter :: nseg=15, maxaft=20, maxback=20, liste1_elem=100

 integer, parameter :: neta=16

 integer, parameter :: unit1=1, unit2=2, unit3=3, unit4=4, unit5=8, unit6=9, unit7=10
 
! nneta is the number of eta levels in the data set, neta is the number I actually will use

integer, dimension(neta) :: etalevs=(/12000,11950,11850,11733,11606,11467,11316,11151,10973,10780,10571,10346,10104,9845,9567,9272/)

integer :: i, j, k, n, ni, nj, nk, key, err, fstfrm, numaft, numback, nchg, write_stuff, ipn, nlvls, levexit
 
integer, dimension(liste1_elem) :: liste1

 real, dimension (neta) :: eta_lev_sigma

! input variables

 real,allocatable,dimension(:,:) ::  gz, tt, es, td, hu, uu, vv, uv, wd, px, ww, tt_prev6, es_prev6, td_prev6, px_prev6

 real,allocatable,dimension(:)   ::  qc2, qcrh, qc_fog, pn, dpn1, rn6, rt, rr, si, OL, sd, i0, i1, i3, i4, i7, i9, H, tm, lg, mg, cx, qc2_gm_per_m3,  &
                                      liquidI1, liquidI3, sknt, sftp, glacier, lats, lons, fv, dcx,  chai, chas, aias, com1_phrm1
 
 real, allocatable, dimension(:,:)   :: aftnoon_cx, back_cx
 
 real, allocatable, dimension(:,:,:) :: aftnoon_es, aftnoon_tt, aftnoon_px, back_tt, back_es, back_px

! constants 
 real ::  m_to_ft, ft_to_m, m_to_mm, pi, rad, rad_deg, rd, rv, cp, kappa, p0, grav, &
       nm_to_mtr, kt_to_mps, degC_toK, mps_to_mmphr, adcon, htagl

! variables calculated in this program when figuring out a "fog category" at a point

 integer :: count, RH_adjust

 integer, allocatable, dimension (:) :: ig, jg, mxaft_sun_loc, mxmorn_sun_loc, tx_loc, msl

 real :: fac1, fac2, tlcl, plcl, aft_tlcl, aft_plcl, TM_offset_L, TM_offset_R, TM_offset_UPSLOPE, pt5sm_to_km, onesm_to_km, twosm_to_km, threesm_to_km

 real, parameter :: OLthresh = 0.0, c1 = 0.0, c2 = -75.0, inver_c = 0.0, sd_thresh=3.0,  icerh_tthresh = -8.0, htAGL_thresh = 1200.0, esINV_thresh = 1.2, INVfrac_thresh=0.8

 real, allocatable, dimension(:) ::  gradmg, vdotgradmg, gradlg, vdotgradlg, vdotgradhu, vdotgradtm, vdotgradhu_true, SCL1, &
                                     ups_fog2, ups_fog3, ups_fog3_allsolar, &
                                     advec_fog2, advec_fog3, iedge1, HUGR, &
                                     HUAB, SDNO, arctic_sea_smoke, ice_fog, aft_td, mxaft_sun_angle, aft_tt_at_tx, inver_fog1, inver_fog2, & 
                                     inver_c2, combined_fcst_RB, visr_FST, lowlvlsat_fog

 real, allocatable, dimension(:) :: csrad, sifv

 real, dimension(10) :: comb

 real, allocatable, dimension(:) ::  thW, thW_prev6, thW_diff_aft, thW_diff_prev6, aft_thW, aft_td_at_tx, aft_px_at_tx, mxmorn_sun_angle, &
                                     thetaW_aft, tta, tes, tcx, tpx, tt_td_dif1 , tt_td_dif2 , tt_td_dif3 

 real, allocatable, dimension(:) :: div_gemgrid 

 real, allocatable, dimension(:) ::  px2, td2, td3, tt2K, tt_aftK, td_aftK, foo

 real, allocatable, dimension(:) ::  scl2

 integer, dimension(1000) :: ichg, jchg, chgto

 integer, allocatable, dimension(:,:) :: ij_count

 integer, allocatable, dimension(:) :: tmp, tmpcon, tmp_land, tmp_conds, tmp_lalo1, tmp_lalo2, tmp_ak

 real, allocatable, dimension(:,:) :: d2mg, d2lg, d2uu, d2vv, d2uu_995, d2vv_995, d2gradmg, d2gradlg, d2uv, d2wd, d2uutrue, d2vvtrue, temp_array, d2scl2, d2hu, d2tm

! derived variables needed for tests in "where constructs"
 real,allocatable,dimension(:) ::   hu3m2, hu_995, td1mi0, td1mi7, gz1, ww1, uv1, uu1, vv1, wd1, tt1, tt2, es1, es2, td1, rh1, rh2, uu2, vv2, RB, Tx, Tx1, Tx2, Tx3, Tx4, Tx5, tx6, correc_2ab, &
                                    RS, llv, vis_rh, Nd_default, Nd_1, vis_Nd1,  Nd_2, vis_Nd2, IXFG, tt_lt_tx5
 
! variables for upper air predictors:
  real :: decr, diff1, diff2,con1, con2, con3, uij,uip1j,uim1j,uijp1,uijm1 , vij,vip1j,vim1j,vijp1,vijm1 , huij,huip1j,huim1j,huijp1,huijm1, sum_MFC, sum_RH, sum_TA, fogval
 integer :: bottom_k, ijc, vertlevs, ML_use
 integer, allocatable, dimension(:) ::  eta_ML, MLX, eta_INVbot, eta_INVtop
 real, allocatable, dimension(:) ::  ML_TA, MLdep, MFC2, MFCij, ML_MFC_mean, rh, ML_RH_mean, ML_TA_mean, INV_tdiff, INV_bot_ht, INV_top_ht, INV_depth, inversion, &
                                     tdiff_compare,  WW_ML_top, CFST

 real, dimension (11) :: INV_tdiff_thresh1 = (/1.0,1.0,1.1,1.2,1.3,1.5,1.7,1.9,2.1,2.3,2.5/) 
 real, dimension (11) :: INV_tdiff_thresh4 = (/2.5,2.5,2.6,2.7,2.8,3.0,3.2,3.4,3.6,3.8,4.0/)

 real, dimension (2) :: ta

 real tb, ua, e_ice, es_ice
 
! RB threshold variables

 real RBthLi,  RBthL,  RBthLd,  RBthMi,  RBthM,  RBthMd


! variables for RH wrt ice:

 real, allocatable, dimension(:) :: e_wat1, e_wat2, e_ice_sat1, e_ice_sat2, rh1_ice, rh2_ice 


! these are the path identification variables (I can't make them 2-D because "where" construct won't work
 character (len=30), allocatable, dimension(:) :: seg2_1, seg2_2, seg2_3, seg2_4, seg2_5

! use seg2_1 instead of advec_seg2_1

 character (len=30), allocatable, dimension(:) :: advec_seg2_1, advec_seg2_2, advec_seg2_3, advec_seg2_4, advec_seg2_5

 character (len=15), allocatable, dimension(:) :: inver_seg1, inver_seg2, inver_seg3, inver_seg4, inver_seg5, inver_seg6, inver_seg7, &
                     inver_seg8, inver_seg9, inver_seg10

! make inver_seg11 character*30 so you can call subroutine lower_stratus
 character (len=30), allocatable, dimension(:) :: inver_seg11

 character (len=1) :: dopatch

!! the following GEM MODEL PARAMETERS AND OTHER PARAMETERS ARE READ IN THRU THE NAMELIST FILE:

 integer                      :: runtime, progtime, prev6_hr, aft_lev, prev6_lev
 integer, dimension (maxaft)  :: aftnoonhr
 integer, dimension (maxback) :: backhr
 real                         :: grid_res, twogrid
  
!#####################  NEW VARIABLES OUTPUT FOR CART ANALYSIS/FORECAST  #################

real, allocatable, dimension(:) :: rb32,hl14,llw,ml_huadv,uv2,fs,nt

!!! for opening files
character(len=200) :: name
integer :: fnom,fstouv, narg


NAMELIST / FOG_PARAMS / grid_res, runtime, progtime, prev6_hr, prev6_lev, aft_lev, aftnoonhr, backhr

eta_lev_sigma(1)=1.0000
eta_lev_sigma(2)=.9950
eta_lev_sigma(3)=.9850
eta_lev_sigma(4)=.9733
eta_lev_sigma(5)=.9610
eta_lev_sigma(6)=.9467
eta_lev_sigma(7)=.9320
eta_lev_sigma(8)=.9160
eta_lev_sigma(9)=.8980
eta_lev_sigma(10)=.8790
eta_lev_sigma(11)=.8590
eta_lev_sigma(12)=.8360
eta_lev_sigma(13)=.8120
eta_lev_sigma(14)=.7870
eta_lev_sigma(15)=.7590
eta_lev_sigma(16)=.7300

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  end of declarations section !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!! ! open the input and output data files

! call open ( unit1,unit2,unit3,unit4,unit5,unit8 )
! $program_dir/rdps_eta_fogstratusA -prog $prog_file -aftn $aftn_prog -back $back_prog -naml ${fog_namelist_file} -outt $fcst_file -otmp $tmp_fcst_file

 narg=command_argument_count()

! etaprog file
 call get_command_argument(1,name)
 key=fnom(unit1,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit1,'RND')
 write(6,'("etaprog file for unit1=",a)') adjustl(adjustr(name))

! PROGTMP file
 call get_command_argument(2,name)
 key=fnom(unit2,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit2,'RND')
 write(6,'("PROGTMP file for unit2=",a)') adjustl(adjustr(name))

! aftn_prog file
 call get_command_argument(3,name)
 key=fnom(unit3,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit3,'RND')
 write(6,'("aftn_prog file for unit3=",a)') adjustl(adjustr(name))

! back_prog file
 call get_command_argument(4,name)
 key=fnom(unit4,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit4,'RND')
 write(6,'("back_prog file for unit4=",a)') adjustl(adjustr(name))

! namelist file
call get_command_argument(5,name)
open(unit=unit5,file=adjustl(adjustr(name)),status='OLD',action='READ')
write(6,'("namlelist file for unit5=",a)') adjustl(adjustr(name))

! main output file
 call get_command_argument(6,name)
 key=fnom(unit6,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit6,'RND')
 write(6,'("output file for unit6=",a)') adjustl(adjustr(name))

! temporary output file to read into GarryPatch program
 call get_command_argument(7,name)
 key=fnom(unit7,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit7,'RND')
 write(6,'("output file for unit7=",a)') adjustl(adjustr(name))

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! read the NAMELIST variables ... these are parameters for FOG that the program needs

aftnoonhr=0
   backhr=0

read(unit5,NML=FOG_PARAMS,end=100)

numaft=0
if (aftnoonhr(1).ne.999) numaft = minloc(aftnoonhr,1) -1 
numback=0
if (backhr(1).ne.999)    numback = minloc(backhr,1) -1 

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!####### CJM edit - comment out write stmt, causing problems with compile due to continuation stmts.  Put in a simple unformatted write
! 100 write(6,*)grid_res, runtime, progtime, prev6_hr, prev6_lev, aft_lev, aftnoonhr, backhr, numaft, numback    
 100 write(6,'("GEM grid resolution=", f6.1, ", runtime=", i4, ", progtime=", i4 , ", prev6_hr=",i4, &
               ", prev6_lev=" ,i3, ", aft_lev=",i3, ", aftnoonhr=", 20i3,                                 &
               ", backhr=", 20i4, ", number aftnoon hours=" ,i3, ", number back hours=",i3)')             &
               grid_res, runtime, progtime, prev6_hr, prev6_lev, aft_lev, aftnoonhr, backhr, numaft, numback

call flush(6)

call assign_constants(m_to_ft, ft_to_m, m_to_mm, pi, rad, rad_deg, rd, rv, cp, kappa, p0, grav, &
                       nm_to_mtr, kt_to_mps, degC_toK,  mps_to_mmphr)

 ! conversion factor for temperature advection in deg/hr (1 nm = 1852 m):
adcon = 1852.0/(2.0*grid_res*1000.0)  ! adcon=0.061733333 for twogrid=30 km

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! allocate space for allocatable arrays: get array dimensions for ni, nj, print out neta levels in sub. getdim

 call getdim(unit1,ni,nj,nk,liste1_elem,liste1,neta,etalevs)

 write(6,'("ni=",i6,", nj=",i6,", nk=",i2,", neta=",i4, /,"etalevs=", 10i9,/,10x,10i9)') &
       ni, nj, nk, neta, (etalevs(i),i=1,neta)
           
 allocate (gz(neta,ni*nj), tt(neta,ni*nj),  es(neta,ni*nj), td(neta,ni*nj), hu(neta,ni*nj), & 
           uu(neta,ni*nj), vv(neta,ni*nj),  uv(neta,ni*nj), wd(neta,ni*nj), px(neta,ni*nj), ww(neta,ni*nj), stat=err)

 allocate (tt_prev6(prev6_lev,ni*nj), es_prev6(prev6_lev,ni*nj), td_prev6(prev6_lev,ni*nj), px_prev6(prev6_lev,ni*nj), stat=err)

 allocate (qc2(ni*nj), qcrh(ni*nj), qc_fog(ni*nj), pn(ni*nj), dpn1(ni*nj), rn6(ni*nj), rt(ni*nj), rr(ni*nj), si(ni*nj), &
           OL(ni*nj), sd(ni*nj), i0(ni*nj), i1(ni*nj),  i3(ni*nj), i4(ni*nj), i7(ni*nj), i9(ni*nj), H(ni*nj),  &
           tm(ni*nj), lg(ni*nj), mg(ni*nj), cx(ni*nj), fv(ni*nj),  dcx(ni*nj), com1_phrm1(ni*nj), stat=err)

 allocate (sknt(ni*nj), sftp(ni*nj), glacier(ni*nj), lats(ni*nj), lons(ni*nj),  chai(ni*nj), chas(ni*nj), AIAS(ni*nj), stat=err)

 allocate (qc2_gm_per_m3(ni*nj), liquidI1(ni*nj), liquidI3(ni*nj), stat=err)

 allocate (aftnoon_tt(maxaft,aft_lev,ni*nj), aftnoon_es(maxaft,aft_lev,ni*nj), & 
           aftnoon_px(maxaft,aft_lev,ni*nj), &
           back_px(maxback,aft_lev,ni*nj), back_tt(maxback,aft_lev,ni*nj), back_es(maxback,aft_lev,ni*nj), stat=err)

 allocate (aftnoon_cx(maxaft,ni*nj), back_cx(maxback,ni*nj), thetaW_aft(ni*nj), &
          mxaft_sun_angle(ni*nj), mxaft_sun_loc(ni*nj), mxmorn_sun_loc(ni*nj), mxmorn_sun_angle(ni*nj), &
          aft_tt_at_tx(ni*nj), aft_td_at_tx(ni*nj), aft_px_at_tx(ni*nj), thW(ni*nj), thW_prev6(ni*nj), aft_thW(ni*nj), stat=err)

 allocate (px2(ni*nj), tt2K(ni*nj), tt_aftK(ni*nj), td_aftK(ni*nj), stat=err)

 allocate (tx_loc(ni*nj), msl(ni*nj), foo(ni*nj), stat=err)

 allocate (tta(maxback), tes(maxback), tpx(maxback), tcx(maxback),  aft_td(maxback), stat=err)

 allocate (rs(ni*nj), ig(ni*nj), jg(ni*nj), stat=err)

 allocate (ups_fog2(ni*nj), ups_fog3(ni*nj), ups_fog3_allsolar(ni*nj), &
           advec_fog2(ni*nj), advec_fog3(ni*nj), HUGR(ni*nj), HUAB(ni*nj), &
           SDNO(ni*nj), iedge1(ni*nj), arctic_sea_smoke(ni*nj), ice_fog(ni*nj), gradmg(ni*nj), vdotgradmg(ni*nj),  &
           vdotgradtm(ni*nj), gradlg(ni*nj), vdotgradlg(ni*nj), SCL1(ni*nj), vdotgradhu(ni*nj), vdotgradhu_true(ni*nj),stat=err)

 allocate (combined_fcst_RB(ni*nj),visr_FST(ni*nj), stat=err)

 allocate ( inver_fog1(ni*nj), inver_fog2(ni*nj), inver_c2(ni*nj), lowlvlsat_fog(ni*nj), stat=err)

 allocate (scl2(ni*nj),d2scl2(NI,NJ), stat=err)

 allocate ( d2mg(NI,NJ), d2lg(NI,NJ), d2uu(NI,NJ), d2vv(NI,NJ), d2uv(NI,NJ), d2wd(NI,NJ), d2gradmg(NI,NJ), d2gradlg(NI,NJ), d2hu(NI,NJ), &
           d2uu_995(NI,NJ), d2vv_995(NI,NJ), d2tm(NI,NJ), d2uutrue(NI,NJ), d2vvtrue(NI,NJ), ij_count(NI,NJ), tmp(NI*NJ),  tmpcon(NI*NJ), &
	   tmp_land(NI*NJ), tmp_conds(NI*NJ), tmp_lalo1(NI*NJ), tmp_lalo2(NI*NJ), tmp_ak(NI*NJ), stat=err)

 allocate ( MFC2(NI*NJ), div_gemgrid(NI*NJ), stat=err) 

 allocate (td1mi0(ni*nj), td1mi7(ni*nj), hu3m2(ni*nj), hu_995(ni*nj), ww1(ni*nj), uv1(ni*nj), uu1(ni*nj), vv1(ni*nj), wd1(ni*nj), uu2(ni*nj), vv2(ni*nj), &
           es1(ni*nj), es2(ni*nj), gz1(ni*nj), tt1(ni*nj), tt2(ni*nj), td1(ni*nj), td2(ni*nj), td3(ni*nj), llv(ni*nj), rh1(ni*nj), rh2(ni*nj), Nd_default(ni*nj),  rb(ni*nj), &
           Nd_1(ni*nj),  Nd_2(ni*nj), vis_rh(ni*nj), vis_Nd1(ni*nj), vis_Nd2(ni*nj), IXFG(ni*nj), stat=err)

 allocate (tx(ni*nj), tx1(ni*nj), correc_2ab(ni*nj), tx2(ni*nj), tx3(ni*nj), tx4(ni*nj), tx5(ni*nj),  tx6(ni*nj), tt_lt_tx5(ni*nj), stat=err)

 allocate (seg2_1(ni*nj), seg2_2(ni*nj), seg2_3(ni*nj), seg2_4(ni*nj),  seg2_5(ni*nj), stat=err)

 allocate  ( advec_seg2_1(ni*nj), advec_seg2_2(ni*nj),  advec_seg2_3(ni*nj), advec_seg2_4(ni*nj), advec_seg2_5(ni*nj), stat=err)

 allocate  (inver_seg1(ni*nj), inver_seg2(ni*nj), inver_seg3(ni*nj),  inver_seg4(ni*nj), inver_seg5(ni*nj), inver_seg6(ni*nj), inver_seg7(ni*nj), & 
            inver_seg8(ni*nj), inver_seg9(ni*nj),  inver_seg10(ni*nj), inver_seg11(ni*nj), stat=err)
 
 allocate (tt_td_dif1(ni*nj), tt_td_dif2(ni*nj), tt_td_dif3(ni*nj), stat=err)

 allocate ( MLX(ni*nj), inversion(ni*nj), eta_INVbot(ni*nj), eta_INVtop(ni*nj), eta_ML(ni*nj), WW_ML_top(ni*nj),  MLdep(ni*nj), ML_RH_mean(ni*nj), ML_MFC_mean(ni*nj), ML_TA_mean(ni*nj), &
            INV_tdiff(ni*nj), INV_bot_ht(ni*nj), INV_top_ht(ni*nj), INV_depth(ni*nj),  tdiff_compare(ni*nj), CFST(ni*nj), RH(neta), MFCij(neta), ML_TA(neta), stat=err)

 allocate ( csrad (ni*nj), sifv (ni*nj), stat=err)

 allocate ( e_wat1 (ni*nj), e_wat2 (ni*nj), e_ice_sat1 (ni*nj), e_ice_sat2 (ni*nj), rh1_ice (ni*nj), rh2_ice (ni*nj),stat=err)


!#####################  VARIABLES OUTPUT FOR CART ANALYSIS/FORECAST  #################

 allocate (rb32(ni*nj), hl14(ni*nj), llw(ni*nj), ml_huadv(ni*nj), uv2(ni*nj), fs(ni*nj), nt(ni*nj), stat=err)

! call flush(6)
 write(6,'("memory space successfully allocated")')
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!
! save i, j of each ni*nj point (this is a sloppy way, but no mistakes!)
! save ni*nj point for each i and j 
count=0
do j=1,nj
do i=1,ni
 count=count+1
 ig(count)=i
 jg(count)=j
 ij_count(i,j)=count
enddo
enddo
!!!!!!!!!!!!!!!!!!!!!!!!!


! read the current prog's data

 call get_rec ( progtime, gz,tt,es,hu,uu,vv,uv,wd,px,qc2,ww,pn,dpn1,rn6,rt,rr,si,OL,sd,i0,i1,i3,i4,i7,i9,H,tm,lg,mg,cx,rb,glacier, &
              lats, lons, fv, dcx, chai, chas, com1_phrm1, dopatch,  &
              tt_prev6, es_prev6, px_prev6, prev6_hr, prev6_lev, fs, nt,        &
              unit1, unit2, ni,nj,neta,etalevs,aft_lev, &
              unit3, aftnoon_tt,aftnoon_es,aftnoon_px,aftnoon_cx,maxaft,aftnoonhr, & 
              unit4, back_cx,back_tt,back_es,back_px,maxback,backhr, ig,jg,ij_count )

!write(6,'(/," START, WRITE OUT PN, DPN .. DEBUG",/)')
!do ipn=1,ni*nj
! write(6,'("ipn=",i6,", ig(ipn)=",i4,", jg(ipn)=",i4,", PN(ipn)=",f6.1,", DPN(ipn)=",f6.1)') ipn,ig(ipn),jg(ipn),pn(ipn),dpn1(ipn)
!enddo
!write(6,'(/," END, WRITE OUT PN .. DEBUG",/)')
!!!!!!!!!!!!!!!!!!!!!!!!!

! convert gz units from dam to m (gz = geopotential height of eta surfaces)
 gz = gz * 10.0

!call flush(6)
write(6,'("START CALCULATIONS TO DETERMINE FOG CLASSIFICATION")')

!do i=1000,1100
!  write(6,'("i=",i7,", mg(i)=",f6.1)') i,  mg(i)
!enddo
! debug:
write(6,'("max(mg)=",f6.1,", max(lg)=",f6.1)') maxval(mg), maxval(lg)
print *, ' '

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! START CALCULATIONS TO DETERMINE FOG CLASSIFICATION

! original levels list was re-ordered in DECREASING ORDER, new level numbers are:
! n=  1, vertical level= 12000 -> 1.0000
! n=  2, vertical level= 11950 ->  .9950
! n=  3, vertical level= 11850 ->  .9850
! n=  4, vertical level= 11733 ->  .9733
! n=  5, vertical level= 11606 ->  .9606
! n=  6, vertical level= 11467 ->  .9467 
! n=  7, vertical level= 11316 ->  .9316
! n=  8, vertical level= 11151 ->  .9151
! n=  9, vertical level= 10973 ->  .8973
! n= 10, vertical level= 10780 ->  .8780
! n= 11, vertical level= 10571 ->  .8571
! n= 12, vertical level= 10346 ->  .8346
! n= 13, vertical level= 10104 ->  .8104
! n= 14, vertical level= 9845  ->  .7845
! n= 15, vertical level= 9567  ->  .7567
! n= 16, vertical level= 9272  ->  .7272

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!PRELIMINARY CALCULATIONS


! do some basic calculations and conversions of units

! convert cosine of sun angle to degrees above the horizon (CX is cosine of solar angle, which is the angle from high noon)
         cx = 90.0 - acos(cx) * rad_deg
    back_cx = 90.0 - acos(back_cx) * rad_deg
 aftnoon_cx = 90.0 - acos(aftnoon_cx) * rad_deg


!!! DON'T convert wind speeds from knots to meter per second (some rules need winds in knots)
! UU=UU*kt_to_mps
! VV=VV*kt_to_mps
! UV=UV*kt_to_mps

! dewpoint: deg C
td = tt - es
td_prev6 = tt_prev6 - es_prev6

! convert RR, RN6, RT from m/sec to mm/hr
RR = RR*mps_to_mmphr
RT = RT*mps_to_mmphr
RN6 = RN6*m_to_mm

! vertical humidity gradient eta=.995 - eta=1.0:
 hu3m2 = hu(3,:) - hu(2,:)  ! difference: hu(.985) - hu(.995)
hu_995 = hu(2,:)

! convert TM, I0, i7, and I9 from degK to degC
i0 = i0 - degC_toK
i7 = i7 - degC_toK
i9 = i9 - degC_toK
TM = TM - degC_toK

! geopotential height at the surface
 gz1 = gz(1,:)
! TT degC at levels eta=1&2, TT in degK at eta=2; es at eta=1&2:
 tt1=tt(1,:)
 tt2=tt(2,:)
 es1=es(1,:)
 es2=es(2,:)
tt2K=tt(2,:) + degC_toK

! surface and next level dewpoint degC
td1 = td(1,:)
td2 = td(2,:)
td3 = td(3,:)

! calculate rh1 and rh2 with respect to water:
   llv = 4.186 * (597.0 - 0.57*tt1)
   rh1 = exp ( llv/rv * (1.0 / (tt1 + degC_toK) - 1.0 / (td1 + degC_toK) ) )*100. ! Dutton, p. 274
   llv = 4.186 * (597.0 - 0.57*(tt2K-degC_toK))
   rh2 = exp ( llv/rv * (1.0 / tt2K - 1.0 / (td2 + degC_toK) ) )*100.             ! Dutton, p. 274

! calculate rh wrt ice at levels 1 and 2  rh1_ice, rh2_ice: (formulas from Gary Toth - T and Td in deg C )
 
    rh1_ice = exp ( 17.67 * td1/(tt1 + 243.5) - 22.40 * tt1/(tt1+271.9) ) *100.0
  
    rh2_ice = exp ( 17.67 * td2/(tt2 + 243.5) - 22.40 * tt2/(tt2+271.9) ) *100.0

    DO n = 1,ni*nj
     if (rh2_ice(n) > 99.5) rh2_ice(n)=99.5 
    enddo 

! surface dewpoint - i0(level 1) td(sfc) and - i7 in degC (I0 and I7 are in degC):
td1mi0 = td(1,:) - i0
td1mi7 = td(1,:) - i7

! tt - td differences sfc TT and TD at levels near it  at 1.0, .995, .985 [deg C]
tt_td_dif1 = tt(1,:) - td(1,:)
tt_td_dif2 = tt(1,:) - td(2,:)
tt_td_dif3 = tt(1,:) - td(3,:)


! liquid I1 and I3 variables

liquidI1 = 0.0
liquidI3 = 0.0

where  (I0 > 0.0) liquidI1 = I1
where (tt1 > 0.0) liquidI3 = I3


! windspeed eta=1 
uv1 = uv(1,:)
uu1 = uu(1,:)
vv1 = vv(1,:)
wd1 = wd(1,:)

! windspeed eta=2 
uu2 = uu(2,:)
vv2 = vv(2,:)

! vertical motion at eta=1
ww1=ww(1,:)

! THETAW 
! calculate thetaW at level .995 at current time and T-6 hrs
! use Bolton (1980) eq. 15 to get temp (degK) at lcl:

  thW_prev6 = -999.9

! this won't work with a "where" or "forall block due to "call thetaw" (I tried) .. this code is fast so doesn't matter:
 
DO n = 1,ni*nj

  fac1 = 1.0/ ( td(2,n)+degC_toK - 56.0)
  fac2 = alog( (tt(2,n)+degC_toK) / (td(2,n)+degC_toK) ) / 800.0 
  tlcl = 56.0 + 1.0 / ( fac1 + fac2 )
  plcl = px(2,n) * ( tlcl / (tt(2,n)+degC_toK) )**(1.0/kappa)

  call thetaW (tlcl,plcl,1000.0,thW(n)) ! thW will be in deg K, convert to degrees C
  thW(n) = thW(n) - degC_toK

! previous 6 hrs (just do if SD >= sd_thresh since getting theta everywhere can eat up a lot of CPU time

  if ( SD(n) >= sd_thresh ) then
   fac1 = 1.0/ ( td_prev6(2,n)+degC_toK - 56.0)
   fac2 = alog( (tt_prev6(2,n)+degC_toK) / (td_prev6(2,n)+degC_toK) ) / 800.0 
   tlcl = 56.0 + 1.0 / ( fac1 + fac2 )
   plcl = px_prev6(2,n) * ( tlcl / (tt_prev6(2,n)+degC_toK) )**(1.0/kappa)

   call thetaW (tlcl,plcl,1000.0,thW_prev6(n)) ! thW will be in deg K, convert to degrees C:
   thW_prev6(n) = thW_prev6(n) - degC_toK
!   write(6,'("n=",i6,", tlcl=",g13.2,", plcl=",g13.2,", thW_prev6(n)=",g13.2)') n, tlcl, plcl,thW_prev6(n)
!   call flush(6)
  endif

enddo


! STABILITY RATIO:  (comment on p. 11: we won't use SR, instaed we'll use the equivalent variable RB (which is 10 * SR))
! 

!do i=1,ni*nj
! ta(1) = ( tt(1,i) + tt(2,i) ) / 2.0
! ta(2) = tt(8,i)
! tb = maxval (ta,1)
! ua = (uv(1,i) + uv(2,i) ) / 2.0
! SR(i) = (tb - tt(1,i) ) / (ua*ua)
! write (6,'("i=",i6,", tt(1-2,i)=",2f7.1,", ta(1)=",f7.1,", ta(2)=",f7.1,", tb=",f7.1,", uv(1-2,i)=",2f7.1,", ua=",f7.1,", SR=",g13.4,", RB=",g13.4)') &
!        i, tt(1,i), tt(2,i), ta(1), ta(2), tb, uv(1,i), uv(2,i), ua, SR(i), RB(i)
!enddo


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!definition of RB thresholds!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
! RB is the Richardson number, and can be used, following Baker et al's UPS paper, to differentiate between F and ST
!
! We will use a total of 6 RB threshold values:
!
! 	RBthLi	RB "th"reshold over "L"and or other solid surface, "i"ncreased from the basic value
!	RBthL	RB "th"reshold over "L"and or other solid surface   basic value over land or solid surfaces
!	RBthLd	RB "th"reshold over "L"and or other solid surface  "d"ecreased from the basic value
!	RBthMi	RB "th"reshold over "M"arine surfaces	"i"ncreased from the basic value
!	RBthM	RB "th"reshold over "M"arine surfaces	basic value over marine surfaces
!	RBthMd	RB "th"reshold over "M"arine surfaces	"d"ecreased from the basic value
!
!!!!!!!!!!!!!!!!!!!!!!!!!!end of section on definition of RB thresholds!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!assign RB threshold variable values!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

RBthLi = 0.40
RBthL  = 0.25
RBthLd = 0.10

RBthMi = 0.15
RBthM  = 0.10
RBthMd = 0.05

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!end of section in which RB threshold values are assigned!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!!!!!!!!!!! arrays needed for land and coast determination:
! make 2-d arrays from mg, lg, uu(sfc), vv(sfc) to use for tests below, then store the grad functions to be used in the tests

!!!! NOTE: twogrid is not converted below from km to m, and uu, vv are left in kt (except in divergence calculation)
!          since only the sign of vdotgradmg & vdotgradlg is checked 

count=0
do j=1,nj
do i=1,ni
 count=count+1
 d2mg(i,j) = mg(count)
 d2lg(i,j) = lg(count)
 d2uu(i,j) = uu1(count)
 d2vv(i,j) = vv1(count)
 d2uu_995(i,j) = uu2(count)
 d2vv_995(i,j) = vv2(count)
 d2hu(i,j) = hu(2,count)

 d2uv(i,j) = uv(2,count)
 d2wd(i,j) = wd(2,count)
 d2uutrue(i,j) = - d2uv(i,j) * sin (d2wd(i,j) * rad) 
 d2vvtrue(i,j) = - d2uv(i,j) * cos (d2wd(i,j) * rad) 

 d2tm(i,j) = tm(count)

! write(6,'("i=",i4,", j=",i4,", uv=",f7.1,", wd=",f7.1,", d2uutrue=",f7.1,", d2vvtrue=",f7.1,", d2uu_995=",f7.1,", d2vv_995=",f7.1)') &
!       i, j, d2uv(i,j), d2wd(i,j), d2uutrue(i,j), d2vvtrue(i,j), d2uu_995(i,j), d2vv_995(i,j)
enddo
enddo

! calculate grad(MG), and V.grad(mg)
gradmg=0.
vdotgradmg=0.
gradlg=0.
vdotgradlg=0.
vdotgradhu=0.

count=0
twogrid=2.0*grid_res
do j=1,NJ
 do i=1,NI
   count=count+1
    if (i>1.and.i<NI) then
     if (j>1.and.j<NJ) then
     gradmg(count)  = abs( (d2mg(i+1,j) - d2mg(i-1,j))/twogrid ) + abs( (d2mg(i,j+1) - d2mg(i,j-1) )/twogrid )
     d2gradmg(i,j) = gradmg(count)
     gradlg(count) = abs( (d2lg(i+1,j) - d2lg(i-1,j))/twogrid ) + abs( (d2lg(i,j+1) - d2lg(i,j-1) )/twogrid )
     d2gradlg(i,j) = gradlg(count)
    endif
  endif
enddo
enddo

fac1 = kt_to_mps /(twogrid*10**3)  ! conversion factor: winds are knots, twogrid is in km

count=0
do j=1,NJ
  do i=1,NI
    count=count+1
     if (j>1.and.j<NJ) then
     if (i>1.and.i<NI) then

   vdotgradlg(count) = d2uu(i,j)* ( d2lg(i+1,j) - d2lg(i-1,j) ) +  d2vv(i,j)*( d2lg(i,j+1) - d2lg(i,j-1) )
   vdotgradmg(count) = d2uu(i,j)* ( d2mg(i+1,j) - d2mg(i-1,j) ) +  d2vv(i,j)*( d2mg(i,j+1) - d2mg(i,j-1) )


! write(6,'("i=",i6,", ig=",i4,", jg=", i4, ", uu=",f6.1,", vv=",f6.1,", MG(i+1,j)=",f5.1,", MG(i-1,j)=",f5.1,", MG(i,j+1)=",f5.1,", MG(i,j-1)=",f5.1,&
!         ",  vdotgradmg=",f7.1,", x-comp=",f7.1,", y-comp=",f7.1)') &
!           i, ig(count), jg(count), d2uu(i,j), d2vv(i,j), d2MG(i+1,j), d2MG(i-1,j), d2MG(i,j+1), d2MG(i,j-1), vdotgradmg(count), &
!           d2uu(i,j)* ( d2mg(i+1,j) - d2mg(i-1,j) ),  d2vv(i,j)*( d2mg(i,j+1) - d2mg(i,j-1))

    vdotgradhu(count) =  d2uu_995(i,j)*(d2hu(i+1,j) - d2hu(i-1,j)) / twogrid  +  d2vv_995(i,j) *(d2hu(i,j+1) - d2hu(i,j-1)) / twogrid 

    ! V dot grad(TM) (surface variable): 

   vdotgradtm(count) = d2uu(i,j)* ( d2tm(i+1,j) - d2tm(i-1,j) ) / twogrid +  d2vv(i,j)*( d2tm(i,j+1) - d2tm(i,j-1) ) / twogrid

! experiment with divergence calculation
!    div_true(count)    = (d2uutrue(i+1,j) - d2uutrue(i-1,j)) * FAC1 + (d2vvtrue(i,j+1) - d2vvtrue(i,j-1)) * FAC1
    div_gemgrid(count) = (d2uu_995(i+1,j) - d2uu_995(i-1,j)) * FAC1 + (d2vv_995(i,j+1) - d2vv_995(i,j-1)) * FAC1
!  write(6,'("i=",i4,", j=",i4,", div_true=",g13.3,", div_gemgrid=",g13.3,", difference=",g13.3)') i, j, div_true(count), div_gemgrid(count), div_true(count) - div_gemgrid(count) 
  endif
  endif
enddo
enddo


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! INVERSION FOG CALCULATIONS !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! 

! GET "well-mixed" WATER VAPOUR DEPTH  ... look for height of well-mixed water vapour in boundary layer .. height where mixing ratio
! decreases by some fixed value, say 10% of value in current level

write(6,'("calculate water vapor depth and inversion top, bottom")')

! call flush(6)

MLdep=0.0
DECR=.10 ! set the value to define top of well-mixed layer (look at cross-sections to define this)
bottom_k=2 ! start  checking vertical hu difference at level .995 (k=2)
! bottom_k=1 ! start  checking vertical hu difference at level 1.000 (k=1)
! top k is called eta_ML(i) .. set it to level bottom_k everywhere since we check at sigma=.995

eta_ML = bottom_k
eta_INVbot = neta-4 ! if eta_INVbot comes out at neta-5 (11),  this means NO INVERSION .. default is 12
eta_INVtop = neta-4 ! if eta_INVbot comes out at neta-5 (11),  this means NO INVERSION .. default is 12

! record eta level at top of mixed layer ... if eta_ML = bottom_k then there is o inversion at all 

do i=1,ni*nj

! find level of top of moist layer (eta_ML) and inversion bottom, top

 do k=bottom_k,neta-5
  diff1 = hu(k+1,i) - hu(bottom_k,i)
  diff2 = hu(k+2,i) - hu(bottom_k,i)

  if (hu(bottom_k,i)>0.0) then
  if (abs(diff1)/hu(bottom_k,i) > DECR .AND. diff1 < 0.0  .AND. abs(diff2)/hu(bottom_k,i) > 1.5*DECR .AND. diff2 < 0.0   ) then
    MLdep(i) = gz(k,i) - gz(bottom_k,i)
    eta_ML(i) = k
    
!  write(6,'("ig=",i6,", jg=",i6,", hu(k+2),hu(k+1),hu(k)=",3g12.4,", diff1,diff2=",2g12.4, &
!       ", diff1/hu(k,bottom_k),diff2/hu(k,bottom_k)=", 2g12.4, ", gz(k),gz(bottom_k),MLdep=",3f7.1,", ML_toplev=",i2,", eta_lev_sigma_top=",f6.4)') &
!       ig(i),jg(i),hu(k+2,i),hu(k+1,i),hu(k,i), diff1,diff2, diff1/hu(bottom_k,i),diff2/hu(bottom_k,i), &
!       gz(k,i), gz(bottom_k,i), MLdep(i), eta_ML(i), eta_lev_sigma(k)

    exit
  end if
 
endif

 enddo

! find level of inversion bottom .. don't check tt(k+2,i) - tt(k,i) in case it's a 1-level inversion
do k = bottom_k, neta -5
 if (tt(k+1,i) - tt(k,i) > 0.0) then 
  eta_INVbot(i) = k
  exit
 endif
enddo

! find level of inversion top ... make sure tt decreases for the next 2 layers
if (eta_INVbot(i) < neta-5 .and. eta_INVbot(i) .ne. 0 ) then
 eta_INVtop(i) = neta - 5
 do k=eta_INVbot(i), neta -5
  if (tt(k+1,i) - tt(k,i) > 0.0) then 
    cycle
  elseif  (tt(k+1,i) - tt(k,i) <= 0.0 .and. tt(k+2,i) - tt(k+1,i) <= 0.0 ) then 
    eta_INVtop(i) = k
    exit
  endif
 enddo
endif ! if (eta_INVbot(i) < neta-5 .and. eta_INVbot(i) .ne. 0) ) then

!  write(6,'(" i=",i6,", H=",f7.1,", eta_INVbot=",i3,",  eta_INVtop=",i3,",  eta_ML=",i3)') i,H(i),eta_INVbot(i),  eta_INVtop(i),  eta_ML(i)
!  call flush(6)

enddo ! do i=1,ni*nj

! if H <= 600 m:
! compute the MOISTURE FLUX CONVERGENCE at EACH LEVEL OVER THE MOIST LAYER and take the mean over the moist layer
! compute the mean relative humidity up to a max of the first 3 levels of the moist layer, or 2 or 1 level if < 3 levels in ML
! determine if temp difference from top of moist layer to top of inversion is at least 2 deg C (regardless of how many levels 
!    above the top of the ML the inversion top is)


! initialize variables :

 
 MLx = 0 ! MLx will be set to 1 IF RH >= 85% anywhere in the well-mixed layer
inver_fog1 = 0.0
inversion = 0.0
INV_tdiff = -10.0
 ML_MFC_mean = 0.0
  ML_RH_mean = 0.0
 WW_ML_top = 0.0  ! mean WW from inversion bottom to top
 
do j = 1,nj
do i = 1,ni
  
 ijc = ij_count(i,j)

! initialize inversion bottom and top height to -1.0
 INV_bot_ht(ijc) = -1.0
 INV_top_ht(ijc) = -2.0


  if ( i > 1 .and. i < NI .and. j > 1 .and. j < NJ ) then
       MFCij = 0.0
        rh  =  0.0
    vertlevs = 0
     sum_MFC = 0.0
      sum_RH = 0.0
    ML_TA = 0.0
    
    do k = bottom_k, eta_ML(ijc)   ! bottom_k is set = 2

       vertlevs = vertlevs+1

       uij = uu(k,ij_count(i,j))
     uip1j = uu(k,ij_count(i+1,j))
     uim1j = uu(k,ij_count(i-1,j))
     uijp1 = uu(k,ij_count(i,j+1))
     uijm1 = uu(k,ij_count(i,j-1))

       vij = vv(k,ij_count(i,j))
     vip1j = vv(k,ij_count(i+1,j))
     vim1j = vv(k,ij_count(i-1,j))
     vijp1 = vv(k,ij_count(i,j+1))
     vijm1 = vv(k,ij_count(i,j-1))

       huij = hu(k,ij_count(i,j))
     huip1j = hu(k,ij_count(i+1,j))
     huim1j = hu(k,ij_count(i-1,j))
     huijp1 = hu(k,ij_count(i,j+1))
     huijm1 = hu(k,ij_count(i,j-1))

! write (6,'(" I AM HERE 0")') 
! call flush(6)

! compute moisture convergence at this level: -u d(hu)/dx -v d(hu)/dy  - hu [du/dx + dv/dy]
! winds are in knots, twogrid=30 km, hu is in kg/kg (i.e. 10**3 g/kg)  
    MFCij(k) = -uij * ( huip1j - huim1j ) / twogrid  -vij * (huijp1 -  huijm1) / twogrid  &
               -huij * ( uip1j - uim1j ) / twogrid   -huij * (vijp1 -  vijm1) / twogrid    

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! save MFC and write it out at level 2 for Garry to look
! note that bottom_k=2
   if (k==bottom_k) MFC2(ijc) = MFCij(k)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!! compute ML_TA= -V dot grad(T) ... use "hu" variable names as above since don't need them again:
! winds are in knots, twogrid=30 km (=30000 m), tt is in deg K  ... convert wind to m/hr, then get ML_TA in "deg/hr"
! 1 nm = 1852 m  conversion=1852/1000 for deg/hr and twogrid in km
             huij = tt(k,ij_count(i,j))
     huip1j = tt(k,ij_count(i+1,j))
     huim1j = tt(k,ij_count(i-1,j))
     huijp1 = tt(k,ij_count(i,j+1))
     huijm1 = tt(k,ij_count(i,j-1))

   ML_TA(k) =  -uij * adcon * ( huip1j - huim1j )  -vij * adcon * (huijp1 -  huijm1)
     
! compute relative humidity at this level: wrt water:  rh(k) = exp ( llv/rv * (1.0 / tt2K - 1.0 / (td2 + degC_toK) ) )*100.0 ! Dutton, p. 274
   if (tt(k,ijc) > icerh_tthresh) then
     con1 = 4.186 * (597.0 - 0.57*tt(k,ijc))/rv  ! llv given by Dutton p. 269 after eq. (22)
 !    write(6,'(" rh calc tt >-8: tt(k,ijc)=",f8.1)') tt(k,ijc)
 !    call flush(6) 
     rh(k) = exp ( con1 * ( 1.0 / ( tt(k,ijc) + degC_toK)  - 1.0 / (tt(k,ijc) -es(k,ijc) + degC_toK) ) )*100.0  ! Dutton, p. 274
     
   elseif ( tt(k,ijc) <= icerh_tthresh ) then  ! get rh(k) wrt ice: 

 !    write(6,'(" rh calc tt <-8: tt(k,ijc)=",f8.1,", td(k,ijc)=",f8.1)') tt(k,ijc), td(k,ijc)
 !    call flush(6) 
 ! the following for rh(k) GIVES TOO HIGH VALUES FOR COLD TEMPERATURES ... looks like frost point temperature is built into the formula:
 !     rh(k) =  exp ( 17.67 * td(k,ijc)/(tt(k,ijc) + 243.5) - 22.40 * tt(k,ijc)/(tt(k,ijc)+271.9) ) *100.0 
 
 !      con1 =  11.4816 - 2705.21/(td(k,ijc)+degC_toK)  
 !      con2 =  (td(k,ijc)+degC_toK)**-(0.32286)

       con1 =  11.4816 - 2705.21/(0.95*td(k,ijc)+degC_toK)  
       con2 =  (0.95*td(k,ijc)+degC_toK)**(-0.32286)
       con3 =  10.0** con1
 !      write(6,'("e_ice: con1=",g13.5,", con2=",g13.5,", con3=",g13.5)') con1, con2, con3
       e_ice = con3 * con2

       con1 =  11.4816 - 2705.21/(tt(k,ijc)+degC_toK)  
       con2 =  (tt(k,ijc)+degC_toK)**(-0.32286)
       con3 =  10.0** con1
!       write(6,'("es_ice: con1=",g13.5,", con2=",g13.5,", con3=",g13.5)') con1, con2, con3
       es_ice = con3 * con2

 !      call flush(6)  
 !       e_ice = 10.0**(( 11.4816 - (2705.21/(td(k,ijc)+degC_toK)))) * (td(k,ijc)+degC_toK)**(-0.32286)
 !      es_ice = 10.0**(( 11.4816 - (2705.21/(tt(k,ijc)+degC_toK)))) * (tt(k,ijc)+degC_toK)**(-0.32286)
       rh(k) = e_ice/es_ice * 100.0
 !      write(6,'(" rh calc tt <-8: rh(k)=",g13.3)') rh(k)
 !     call flush(6)  
   endif

      
    if (tt(k,ijc) >= -10.) then 
     if (rh(k) >= 87.5)  MLx(ijc) = 1 ! at least 1 level in the well-mixed layer has RH >= 87.5%
    elseif (tt(k,ijc) < -10. .and. tt(k,ijc) >= -15. ) then 
     if (rh(k) >= 97.0)  MLx(ijc) = 1 ! at least 1 level in the well-mixed layer has RH >= 97%
    elseif (tt(k,ijc) < -15. ) then 
     if (rh(k) >= 99.0)  MLx(ijc) = 1 ! at least 1 level in the well-mixed layer has RH >= 99%
    endif

!       write(6,'("  ML_MFC: ij_count=",i6,", I=",i4,", J=",i4,", K=",i3,",  MFCij(k)=",g13.3,", RH(k)=",f7.1)') ij_count(I,J), I, J, K, MFCij(k), RH(k)
!       call flush(6)

  enddo ! do k = bottom_k, eta_ML(ijc) 

! DO WE HAVE AND INVERSION?
! WE KNOW ETA LEVEL AT : (1) ML top (2) inversion base (3) inversion top
! SET A THRESHOLD THAT INVERSION BOTTOM MUST BE NO MORE THAN 3 levels ABOVE TOP OF THE MOIST LAYER ( decoupled if > 3 levels higher)
! (the bottom may lower the next hour and there will be fog then, or it may not lower)

! write (6,'(" I AM HERE 1")') 
! call flush(6)
 
if (eta_INVbot(ijc) <= 11 .AND. eta_INVbot(ijc ) -  eta_ML(ijc) <= 3 ) then

! save the vertical motion at the top of the moist layer
 WW_ML_top(ijc) = WW(eta_ML(ijc),ijc)

 inversion(ijc)  = 1
! compute INV_bot_ht and INVtop_ht in "m above eta = 2" 
 INV_bot_ht(ijc) = gz(eta_INVbot(ijc),ijc) - gz(bottom_k,ijc)  
 INV_top_ht(ijc) = gz(eta_INVtop(ijc),ijc) - gz(bottom_k,ijc)  
 INV_depth(ijc)  = INV_top_ht(ijc) - INV_bot_ht(ijc)

 INV_tdiff(ijc) = tt(eta_INVtop(ijc),ijc) - tt(eta_INVbot(ijc),ijc)

! set the inversion temp. difference threshold to compare INV_tdiff(ijc) with, based on location of INV_bot_ht(ijc) .. allow a smaller
! difference the closer an inversion is based to the lowest level (bottom_k=bottom_k for now)
! vary the threshold inversion temperature difference according to dewpoint 
  tdiff_compare(ijc) = INV_tdiff_thresh4(eta_INVbot(ijc))
  if (td2(ijc) >= 16.0 ) tdiff_compare(ijc) = INV_tdiff_thresh1(eta_INVbot(ijc))
! if (tt1(ijc) <= -8.0 ) tdiff_compare(ijc) = INV_tdiff_thresh5(eta_INVbot(ijc))  

! compute ML_RH_mean and ML_MFC_mean in lowest 3 levels OF MOIST LAYER (or less if top is < 3) of ML 
!  NOTE THAT AN INVERSION CAN START  ABOVE THE MOIST LAYER
 
 ML_MFC_mean(ijc) = 0.0
  ML_RH_mean(ijc) = 0.0

 ML_use = 3
 if (vertlevs == 2) then
   ML_use = 2 
 elseif (vertlevs == 1) then
   ML_use = 1
 endif

 sum_MFC = 0.0
  sum_RH = 0.0
 sum_TA = 0.0
 do k = bottom_k, 1 + ML_use ! MFC and RH start at k=bottom_k in loop above
    sum_MFC = sum_MFC +  MFCij(k)
     sum_RH =  sum_RH +  rh(k)
     sum_TA =  sum_TA +  ML_TA(k) ! ML_TA is moist-layer temperature advection (NOT air temperature)
 enddo

! compute the mean MFCij and RH in the <=3 ML levels
! typical MFC value is around 10**-3 to 10**-4 ... scale ML_MFC_mean by multiplying by 1000.0 :
 ML_MFC_mean(ijc) = 1000.0 * sum_MFC / float(ML_use)
 ML_RH_mean(ijc) = sum_RH / float(ML_use)
 ML_TA_mean(ijc) = sum_TA / float(ML_use) 

!! adjust ML_RH if ML_TA is > 1 deg/hr (i.e. warm advection > 1 deg/hr)
    RH_adjust=0
! if (ML_TA_mean(ijc) > 0.0 .and. TD2(ijc) > 16.0 ) then
 if (ML_TA_mean(ijc) > 0.0 .and. THW(ijc) > 17.0 ) then
    ML_RH_mean(ijc) = ML_RH_mean(ijc) + 25.0  ! add 25%
    if (ML_RH_mean(ijc) > 100.0) ML_RH_mean(ijc) = 100.0
    RH_adjust=1
 endif
 
! write a bunch of diagnostic statements:

! if (  ML_RH_mean(ijc) >= 85.0 .and. inversion(ijc) == 1) then
! write(6,'("UA: ij_count=",i6,", IG=",i3,", JG=",i3,", H=",f7.1,", inversion=", f4.0,", eta_ML=",i3, &
!          ", eta_INVbot=",i3,", eta_INVtop", i3,", vertlevs=",i3,", ML_use=",i2,/,"  ", &
!          " INV_Ttop=",f7.1,", INV_Tbot=",f7.1 ", INV_tdiff=",f7.2, ",  tdiff_compare=",f7.1,", INV_bot_ht=",f7.1, ", INV_top_ht=",f7.1,", INV_depth=", f7.1 &
!          ", ML_MFC_mean(ijc)=",g13.3,", ML_RH_mean=", f7.1,", ML_TA_mean=", f7.2", WW_ML_top=", g13.4)') &

!       ijc, ig(ijc), jg(ijc), H(ijc), inversion(ijc), eta_ML(ijc), eta_INVbot(ijc), eta_INVtop(ijc), vertlevs, ML_use, &
!       tt(eta_INVtop(ijc),ijc), tt(eta_INVbot(ijc),ijc), INV_tdiff(ijc), tdiff_compare(ijc), INV_bot_ht(ijc), INV_top_ht(ijc), INV_depth(ijc), &
!       ML_MFC_mean(ijc), ML_RH_mean(ijc), ML_TA_mean(ijc), WW_ML_top(ijc)  

! if (RH_adjust == 1) write(6,'("   !!! ML_RH_mean was increased by 25% due to warm advection in the moist layer")')

! if ( eta_INVtop(ijc) <= 11 .and. eta_INVbot(ijc) > eta_ML(ijc) ) write (6,&
!   '("  NOTE: Inv_above_ML: ijc=",i6,", this inversion, beginning at k=",i3," STARTS ABOVE THE MOIST LAYER, whose top is at k=",i3)' ) ijc,eta_INVbot(ijc), eta_ML(ijc)
!   call flush(6)
! if ( eta_INVtop(ijc) <= 11 .and. eta_INVtop(ijc) - eta_INVbot(ijc) == 0 ) &
!    write (6,'("  NOTE 1LevInv:, ijc=",i6,": THIS IS A 1-LEVEL INVERSION, LOCATED AT eta level ",i3)' ) ijc,  eta_INVbot(ijc)
!   call flush(6)
! if ( eta_INVtop(ijc) <= 11 .and. eta_INVtop(ijc) - eta_INVbot(ijc) == 1 ) &
!    write (6,'("  NOTE 2LevInv: ijc=",i6,": THIS IS A 2-LEVEL INVERSION, LOCATED FROM eta levels ",i3," to ",i3)' ) ijc,  eta_INVbot(ijc),  eta_INVtop(ijc)
!    call flush(6)

! endif ! if (  ML_RH_mean(ijc) >= 85.0 .and. inversion(ijc) == 1) then

endif ! if (eta_INVbot(ijc) <= 11 .AND. eta_INVbot(ijc ) -  eta_ML(ijc) <= 3 ) then

endif  !  if ( i > 1 .and. i < NI .and. j > 1 .and. j < NJ ) then

enddo ! do i = 1,ni

! write (6,'(" I AM HERE 2")') 
! call flush(6)

enddo ! do j = 1,nj

! STOP

! deallocate (gz, wd, uu, vv, es, stat=err)

!print *, ' '
write (6,'(" I AM HERE 3")') 
print *, 'count=', count
call flush(6)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12
!!! SPECIFIC CALCULATIONS


! initialize identification "segments" 
  seg2_1='                             '
  seg2_2='                             '
  seg2_3='                             '
  seg2_3 = '/E'
  seg2_4='                             '
  seg2_5='                             '

  advec_seg2_1='                             '
  advec_seg2_2='                             '
  advec_seg2_3='                             '
 
  advec_seg2_4='                             '
  advec_seg2_5='                             '

  inver_seg1='              '
  inver_seg2='              '
  inver_seg3='              '
  inver_seg4='              '
  inver_seg5='              '
  inver_seg6='              '
  inver_seg7='              '
  inver_seg8='              '
  inver_seg9='              '
  inver_seg10='              '
  inver_seg11='                             '

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1
! DEFINE SOLID SURFACE POINTS (p.4)

! land
where (mg >= 0.7  )
 seg2_1='1.1'
 advec_seg2_1='1.1'
 inver_seg1='1.1'
endwhere

! icy or ice-covered sea
where (mg < 0.3 .and. lg >= 0.5)
 seg2_1 = '1.2'
 advec_seg2_1 = '1.2'
 inver_seg1='1.2'
endwhere

! coast with icy offshore
where ( (mg < 0.7 .and. mg >= 0.3) .and. lg >= 0.5 )
 seg2_1 = '1.3'
 advec_seg2_1 = '1.3'
 inver_seg1='1.3'
endwhere

! coast with open water and offshore flow
where ( (mg < 0.7 .and. mg >= 0.3) .and. lg < 0.5 .and. -vdotgradmg > 0.0 )
 seg2_1 = '1.4'
 advec_seg2_1 = '1.4'
 inver_seg1='1.4'
endwhere

sftp = 0.0
sknt = -100.0

!! AS OF 9 SEP 2016 GLACIER IS NOWHERE TO BE FOUND IN ETA-COORD PROG OR ANAL FILES

! land, no snow
!where (mg >= 0.7  .and. sd < sd_thresh .and. glacier < 0.5)
where (mg >= 0.7  .and. sd < sd_thresh)
 sftp = 1.0
 sknt = I0
endwhere

! land, no snow
!where (mg >= 0.7  .and. sd >= sd_thresh .and. glacier < 0.5)
where (mg >= 0.7  .and. sd >= sd_thresh)
 sftp = 2.0
 sknt = I0
endwhere

! coast with open water 
!where ( (mg >= 0.3 .and. mg < 0.7) .and. lg <= 0.5 .and. glacier < 0.5 )
where ( (mg >= 0.3 .and. mg < 0.7) .and. lg <= 0.5 )
  sftp = 3.0
  sknt = TM
endwhere

! coast with sea ice
!where ( (mg >= 0.3 .and. mg < 0.7) .and. lg >= 0.5 .and. glacier < 0.5 )
where ( (mg >= 0.3 .and. mg < 0.7) .and. lg >= 0.5)
  sftp = 4.0
  sknt = I7
endwhere

! sea ice
!where ( mg < 0.3 .and. lg >= 0.5 .and. glacier < 0.5 )
where ( mg < 0.3 .and. lg >= 0.5 )
  sftp = 5.0
  sknt = I7
endwhere

! open water
!where ( mg < 0.3 .and. lg < 0.5 .and. glacier < 0.5 )
where ( mg < 0.3 .and. lg < 0.5 )
  sftp = 6.0
  sknt = TM
endwhere

! glacier
!where ( glacier >= 0.5 )
!  sftp = 7.0
!  sknt = I9
!endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! DEFINE LIQUID SURFACE POINTS

where (mg < 0.3 .and. lg < 0.5 )
 seg2_1='2.1'
 inver_seg1 = '2.1'
endwhere

tmp = 0

! islandy area with offshore flow:
where ( mg >= 0.3 .and. mg < 0.7 .and. lg <= 0.5 .and. -vdotgradmg <= 0.0 )
 tmp =1 
endwhere

where ( tmp==1 )
 seg2_1='2.2'
 inver_seg1 = '2.2'
endwhere

where ( tmp==1 .and. ww1  < -1.0 )
 seg2_1='2.2p'
endwhere

where ( tmp==1 .and. ww1  >= -1.0 )
 seg2_1='2.2np'
endwhere
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! the COAST variable SCL1:
! where ( mg < 0.9 .and. mg >=0.1 ) ! compute new variable "coast" (old defn., for temporary look at the coast)
 
SCL1 = 0.0

where ( mg < 0.3 )
 SCL1 = 1.0
elsewhere ( mg >= 0.3 .and. mg <= 0.7 ) 
 SCL1 = 2.0
elsewhere ( mg > 0.7)
 SCL1 = 3.0
endwhere


! THIS FILE IS OLD AND IS LOST, AND I DON'T KNOW WHAT IT DOES (LIKELY NOT MUCH!) 
! read in some modifications to the coast done by Garry
!open(unit=8,file='/data2/fog_project/Mod_points_V2.txt',status='old',action='read',iostat=err)

! leave initiialization in
! scl2=0.0
! d2scl2=0.0

!nchg=0
!do i=1,1000
! read(8,*,iostat=err) ichg(i), jchg(i), chgto(i)
! if (err /= 0) exit
! nchg=i
! write(6,'("i=",i4,", ichg(i)=",i4, ", jchg(i)=",i4,", chgto(i)=",i2)')  ichg(i), jchg(i), chgto(i)
!enddo
 
count=0
do j=1,nj
do i=1,ni
 count=count+1
 d2scl2(i,j) = scl1(count)
enddo
enddo

!do i=1,nchg
! d2scl2(ichg(i),jchg(i)) = float(chgto(i))
!enddo

!count=0
!do j=1,nj
!do i=1,ni
! count=count+1
! scl2(count) = d2scl2(i,j)
!enddo
!enddo


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 1: identify "fog unlikely" grid points  !! includes whole area, land and marine 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!! value = 3.0 means point analyzed, and found to have NO FOG; value = 5.0 means point analyzed and FOG MIGHT OCCUR under suitable conditions

 HUGR = 0.0 
      HUAB = 0.0 

where  ( hu3m2 >=  - 0.0001 )
 HUGR = 5.0 
endwhere

! where  (hu(2,:) >= .0005)
where  (hu(2,:) >= .0040)
 HUAB = 5.0 
endwhere

! PART 1a: NEGATIVE VERTICAL GRADIENT OF HUMIDITY  p. 7
 where ( hu3m2 < - 0.0001 )
  HUGR = 3.0
    seg2_2 = '.1.x/E'
    ups_fog2 = 3.0
    ups_fog3 = 3.0
  advec_fog2 = 3.0
  advec_fog3 = 3.0
 endwhere

! PART 1b: TO LITTLE AVAILABLE MOISTURE  p. 8
! where ( hu(2,:) < .0005)
 where ( hu(2,:) < .0040)
  HUAB = 3.0
  seg2_2 = '.2.x/E'
    ups_fog2 = 3.0
    ups_fog3 = 3.0
  advec_fog2 = 3.0
  advec_fog3 = 3.0
 endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 2: (Independent of UPS) RULES FOR THE EFFECT OF THE PRESENCE OF SNOW/ICE WITH A TEMPERATURES RANGE AROUND FREEZING p. 8--9
 
! SDNO: !!! NOTE: in ecr output we also give "SDNO" the 4-letter name "SDNO"

!! NOTE: IN DEC 2010 WE TOOK OUT ALL USE OF SDNO=3 IN ALL RULES BECASUE OF THE TT1>= -8 COMPONENT 

! value = 1.0 is the default, rule not applied (will have seg2_5='.SDNO1'
!       = 2.0 means NO FOG
!       = 3.0 means FOG

SDNO = 1.0


         ! COASTAL LIQUID SURFACES
! 1.

where ( index(seg2_1,'2.2') > 0 .and. sd < sd_thresh )
 SDNO = 1.0
 seg2_5 = '.SDNO1'
endwhere

! 2.
where ( index(seg2_1,'2.2') > 0  .and. sd >= sd_thresh  .and. tt1 <= -8.0)
 SDNO = 2.0
 seg2_5 = '.SDNO2.x/E'
endwhere

where (  index(seg2_1,'2.2') > 0 .and. sd >= sd_thresh .and. (tt1 > -8.0 .and. tt1 < 5.0) )
 SDNO = 3.0
 seg2_5 = '.SDNO3'
endwhere

where (  index(seg2_1,'2.2') > 0  .and. sd >= sd_thresh .and. tt1 >= 5.0  .and. ( thW - thW_prev6 >= 1.0 .OR. -vdotgradhu > 0.0) )
 SDNO = 3.0
 seg2_5 = '.SDNO3'
endwhere

where (  index(seg2_1,'2.2') > 0  .and. sd >= sd_thresh .and. tt1 >= 5.0 .and. ( thW - thW_prev6 < 1.0 .AND. -vdotgradhu <= 0.0 ) )
 SDNO = 2.0
 seg2_5 = '.SDNO2.x/E'
endwhere


          ! SOLID SURFACES
tmp = 0
where ( index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 )
 tmp= 1
endwhere

! 1. 
where (  tmp == 1 .and. sd < sd_thresh )
 SDNO = 1.0
 seg2_5 = '.SDNO1'
endwhere

! 2.
where ( (tmp == 1 .and. sd >= sd_thresh) .and. tt1 <= -8.0 )
 SDNO = 2.0
 seg2_5 = '.SDNO2.x/E'
endwhere

where ( ( tmp == 1 .and. sd >= sd_thresh) .and. (tt1 > -8.0 .and. tt1 < 5.0 ) )
 SDNO = 3.0
 seg2_5 = '.SDNO3'
endwhere

where ( ( tmp == 1 .and. sd >= sd_thresh ) .and. tt1 >= 5.0 .and. ( thW - thW_prev6 >= 1.0 .OR. -vdotgradhu > 0. ) )
 SDNO = 3.0
 seg2_5 = '.SDNO3'
endwhere

where ( (tmp == 1 .and. sd >= sd_thresh ) .and. tt1 >= 5.0 .and. ( thW - thW_prev6 < 1.0 .and. -vdotgradhu <= 0.) )
 SDNO = 2.0
 seg2_5 = '.SDNO2.x/E'
endwhere

! calculate the csrad array
csrad = 0.0

tmp=0
!where ( mg>=0.7 .OR. (mg < 0.3 .AND. lg > 0.5) .OR. (mg>= 0.3 .AND. mg < 0.7 .AND. lg >= 0.5) .and. sdno /= 2.0)
where ( mg>=0.7 .OR. (mg < 0.3 .AND. lg > 0.5) .OR. (mg>= 0.3 .AND. mg < 0.7 .AND. lg >= 0.5) )
 tmp=1
endwhere


! where (tmp==1 .AND. THW > 5.0 .AND. THW < 16.0 .AND. es2 <= 5.0 .AND. SI <= -60.0  .AND. (I3 >= 0.7 .OR. I1 >= 0.3 .OR. I4 >= 1.0) .AND. FV < -2.0 .AND. RB < RBthL )

where (tmp==1 .AND. gz1 < 650. .AND. THW > 5.0 .AND. THW < 16.0 .AND. es2 <= 5.0 .AND. SI <= -60. .AND. FV < -2.0 .AND. RB < RBthL .and. uv1 >= 0. .and. uv1 <= 6. )
 csrad = 4.0
endwhere

where (tmp==1 .AND. gz1 >= 650. .AND. THW > 5. .AND. THW < 16. .AND. es2 <= 5. .AND. SI <= -80. .AND. FV < -2. .AND. RB < RBthL .and. uv1 >= 0. .and. uv1 <= 6.)
 csrad = 4.0
endwhere
 
where (tmp==1 .AND. THW >= 16.0 .AND. es2 <= 10.0 .AND. SI <= -50.0 .AND. FV < -1.0 .AND. RB < RBthL  .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 4.0
endwhere  

where (tmp==1 .AND. THW <= 5.0 .AND. es2 <= 3.0 .AND. SI <= -100.0 .AND. FV < -2.0 .AND. RB < RBthL  .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 4.0
endwhere

where (tmp==1 .AND. dpn1 >= 0.2 .AND. dpn1 <= 0.7 .AND. SI <= -75.0 .AND. FV < -2.0 .AND. RB < RBthL .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 4.0
endwhere


! where (tmp==1 .AND. THW > 5.0 .AND. THW < 16.0 .AND. es2 <= 5.0 .AND. SI <= -60.0 .AND. (I3 >= 0.7 .OR. I1 >= 0.3 .OR. I4 >= 1.0) .AND. FV < -2.0 .AND. RB >= RBthL )

where (tmp==1 .AND. gz1 < 650. .AND. THW > 5. .AND. THW < 16. .AND. es2 <= 5. .AND. SI <= -60. .AND. FV < -2. .AND. RB >= RBthL  .and. uv1 >= 0. .and. uv1 <= 6. )
 csrad = 5.0
endwhere

where (tmp==1 .AND. gz1 >= 650. .AND. THW > 5. .AND. THW < 16. .AND. es2 <= 5. .AND. SI <= -80. .AND. FV < -2. .AND. RB >= RBthL  .and. uv1 >= 0. .and. uv1 <= 6. )
 csrad = 5.0
endwhere 

where (tmp==1 .AND. THW >= 16.0 .AND. es2 <= 10.0 .AND. SI <= -50.0 .AND. FV < -1.0 .AND. RB >= RBthL  .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 5.0
endwhere  

where (tmp==1 .AND. THW <= 5.0 .AND. es2 <= 3.0 .AND. SI <= -100.0 .AND. FV < -2.0 .AND. RB >= RBthL  .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 5.0
endwhere

where (tmp==1 .AND. dpn1 >= 0.2 .AND. dpn1 <= 0.7 .AND. SI <= -75.0 .AND. FV < -2.0 .AND. RB >= RBthL .and. uv1 >= 0. .and. uv1 <= 6.0 )
 csrad = 5.0
endwhere

!!!! override all above rules if GEM RH1 is <95% and surface elevation is > 500 m
where ( gz1 > 500.0 .and. RH1 < 95.0)  
 csrad = 3.0
 seg2_3 = '.rh.lt.95.x/E'
endwhere 

! NEW VARIABLE FOR ID'ING INTERSECTION OF FV AND SI
sifv = 0.0
where (tmp==1 .AND. FV < -2.0 .AND. SI < -75.0) sifv=1.0


!!!!!!!!!!! KEEP FOR REFERENCE !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! PART 3a !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! UPS SECTION !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!11
!!  THERE ARE 2 FOG FIELDS FORECAST: ups_fog1 (the old way of calculating a forecast) (!!! UPS_FOG1 WAS ELIMINATED !!!)
!!                                   ups_fog2 (the NEW way of calculating a forecast)

!!  !!! for MARINE areas ups_fog1 = ups_fog2
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1

ups_fog2 = 0.0
thetaW_aft = -999.0
tx=-999.0


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! THE "THREE SCENARIOS SECTION" TO CALCULATE THE CROSSOVER TEMPERATURE TX


! FIND THE "max-solar angle in the most recent afternoon" and crossover temperature (tx) AT EACH GRID POINT
! DO SUN-ANGLE-DEPENDENT CALCULATIONS AND AFTERNOON THETAW CALCULATIONS
! most recent afternoon's min dewpoint: only need if max sun angle was > 30 deg, and then only for period from there to sunset 
! save maxaft_sun_angle to test later with cx of current forecast for ups_fog=1.5 case

! NOTE: afnoonhr and backhr files include the current time so I don't have to add it to arrays here for searches involving solar angle

! FIRST SCENARIO: day afternoon: goes 18Z - 03Z  ... only backhr to be processed ... "afternnon" is in the backhr file, morning check is not needed

if (aftnoonhr(1) .eq. 999 .and. backhr(1) .ne. 999) then

 write(6,'(" start aftnoonhr=999 section")')

    mxmorn_sun_angle = 999.9
      mxmorn_sun_loc = 999

     mxaft_sun_angle = maxval(back_cx,1)
       mxaft_sun_loc = maxloc(back_cx,1)


! GET THE UPS "CROSSOVER TEMPERATURE (tx)" AND OTHER FIELDS NEEDED FOR COMPUTING THETAW TO ACCOUNT FOR AIRMASS CHANGE

!!! CAUTION:  I wasted 2 days trying to get "forall" and "where" blocks to work in the next loop, but to no avail: LEAVE CODE AS IS
!! NOTE: the do-loop code layout is repeated in the next 2 sections - it is not put into a subroutine because minval and minloc only seem 
!        to work in the main program, not in a subroutine. This should not be the case but I don't know the reason.

msl=mxaft_sun_loc

 do n=1,ni*nj
    tta=0.0
    tes=0.0
    aft_td=0.0
    tta(1:numback-msl(n)+1) =  back_tt(msl(n):numback,2,n)
    tes(1:numback-msl(n)+1) =  back_es(msl(n):numback,2,n)
    tpx(1:numback-msl(n)+1) =  back_px(msl(n):numback,2,n)
    tcx(1:numback-msl(n)+1) =  back_cx(msl(n):numback,n)
    aft_td = tta - tes ! want td at sigma=0.995

    if (maxval(tcx(1:numback-msl(n)+1),1) >=15.0) then
          tx(n) = minval(aft_td(1:numback-msl(n)+1),1,(tcx >=15.0))
      tx_loc(n) = minloc(aft_td(1:numback-msl(n)+1),1,(tcx >=15.0))
    elseif (maxval(tcx(1:numback-msl(n)+1),1) <15.0) then ! this is the Arctic case: the max solar angle never rises above 15 deg ... it gets dealt with later
          tx(n) = minval(aft_td(1:numback-msl(n)+1),1)    ! just assign the min td value as tx
      tx_loc(n) = minloc(aft_td(1:numback-msl(n)+1),1)

    endif
    aft_tt_at_tx(n) = tta(tx_loc(n))
    aft_td_at_tx(n) = tta(tx_loc(n)) - tes(tx_loc(n))  ! this will be the same number as tx, but tx may change later in UPS method
    aft_px_at_tx(n) = tpx(tx_loc(n))

!   write(6,'("n=",i7," finding TX: msl(n)=",i3,", numback=",i3,", tx=",f7.1,",  tx_loc=",i3, &
! ", aft_[tt,td,px]_at_tx", 2f6.1,f7.1)') n, msl(n), numback, tx(n), tx_loc(n), aft_tt_at_tx(n), aft_td_at_tx(n), aft_px_at_tx(n)
!   write(6,'(3x,"tta = ",20f6.1)') tta(1:numback-msl(n)+1)
!   write(6,'(3x,"tes = ",20f6.1)') tes(1:numback-msl(n)+1)
!   write(6,'(3x,"ATD = ",20f6.1)') aft_td(1:numback-msl(n)+1)
!   write(6,'(3x,"tcx = ",20f6.1)') tcx(1:numback-msl(n)+1)
!   write(6,'(3x,"tpx = ",20f7.1)') tpx(1:numback-msl(n)+1)
!  endif
! call flush(6)

enddo

endif

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! SECOND SCENARIO: night at all grid points (03Z - 09Z  ... only aftnoonhr to be processed


if (aftnoonhr(1) .ne. 999 .and. backhr(1) .eq. 999) then

 write(6,'(" start backhr=999 section")')

    mxmorn_sun_angle = 999.9
      mxmorn_sun_loc = 999

      mxaft_sun_angle = maxval(aftnoon_cx,1)
        mxaft_sun_loc = maxloc(aftnoon_cx,1)

! GET THE UPS "CROSSOVER TEMPERATURE (tx)" AND OTHER FIELDS NEEDED FOR COMPUTING THETAW TO ACCOUNT FOR AIRMASS CHANGE

!!! CAUTION:  I wasted 2 days trying to get "forall" and "where" blocks to work in the next loop, but to no avail: LEAVE CODE AS IS

msl=mxaft_sun_loc

 do n=1,ni*nj
    tta=0.0
    tes=0.0
    aft_td=0.0
    tta(1:numaft-msl(n)+1) =  aftnoon_tt(msl(n):numaft,2,n)
    tes(1:numaft-msl(n)+1) =  aftnoon_es(msl(n):numaft,2,n)
    tpx(1:numaft-msl(n)+1) =  aftnoon_px(msl(n):numaft,2,n)
    tcx(1:numaft-msl(n)+1) =  aftnoon_cx(msl(n):numaft,n)
    aft_td = tta - tes ! want td at sigma=0.995

    if (maxval(tcx(1:numaft-msl(n)+1),1) >=15.0) then
          tx(n) = minval(aft_td(1:numaft-msl(n)+1),1,(tcx >=15.0))
      tx_loc(n) = minloc(aft_td(1:numaft-msl(n)+1),1,(tcx >=15.0))
    elseif (maxval(tcx(1:numaft-msl(n)+1),1) <15.0) then ! this is the Arctic case: the max solar angle never rises above 15 deg ... it gets dealt with later
          tx(n) = minval(aft_td(1:numaft-msl(n)+1),1)    ! just assign the min td value as tx
      tx_loc(n) = minloc(aft_td(1:numaft-msl(n)+1),1)
    endif

    aft_tt_at_tx(n) = tta(tx_loc(n))
    aft_td_at_tx(n) = tta(tx_loc(n)) - tes(tx_loc(n))  ! this will be the same number as tx, but tx may change later in UPS method
    aft_px_at_tx(n) = tpx(tx_loc(n))

!   write(6,'("n=",i7," finding TX: msl(n)=",i3,", numaft=",i3,", tx=",f7.1,",  tx_loc=",i3, &
! ", aft_[tt,td,px]_at_tx", 2f6.1,f7.1)') n, msl(n), numaft, tx(n), tx_loc(n), aft_tt_at_tx(n), aft_td_at_tx(n), aft_px_at_tx(n)
!   write(6,'(3x,"tta = ",20f6.1)') tta(1:numaft-msl(n)+1)
!   write(6,'(3x,"tes = ",20f6.1)') tes(1:numaft-msl(n)+1)
!   write(6,'(3x,"ATD = ",20f6.1)') aft_td(1:numaft-msl(n)+1)
!   write(6,'(3x,"tcx = ",20f6.1)') tcx(1:numaft-msl(n)+1)
!   write(6,'(3x,"tpx = ",20f7.1)') tpx(1:numaft-msl(n)+1)
!  endif
! call flush(6)

enddo


endif

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! THIRD SCENARIO: night at some, but not all, grid points (both aftnoonhr and backhr files have hours to be read)
! check if morning has ended with "backhr progs"

if (aftnoonhr(1) .ne. 999 .and. backhr(1) .ne. 999) then

    write(6,'(" start UPS section with both aftnoonhr and backhr files present")')

    mxmorn_sun_angle = maxval(back_cx,1)
      mxmorn_sun_loc = maxloc(back_cx,1)

      mxaft_sun_angle = maxval(aftnoon_cx,1)
            mxaft_sun_loc = maxloc(aftnoon_cx,1)


! GET THE UPS "CROSSOVER TEMPERATURE (tx)" AND OTHER FIELDS NEEDED FOR COMPUTING THETAW TO ACCOUNT FOR AIRMASS CHANGE
 
!!! CAUTION:  I wasted 2 days trying to get "forall" and "where" blocks to work in the next loop, but to no avail: LEAVE CODE AS IS
!!! the code below works and is pretty fast ... it is the result of many hours of hard work ...
!   the index range (1:numaft-msl(n)+1) was very tricky to spot! 

msl=mxaft_sun_loc

 do n=1,ni*nj   
    tta=0.0
    tes=0.0
    aft_td=0.0
    tta(1:numaft-msl(n)+1) =  aftnoon_tt(msl(n):numaft,2,n)
    tes(1:numaft-msl(n)+1) =  aftnoon_es(msl(n):numaft,2,n) 
    tpx(1:numaft-msl(n)+1) =  aftnoon_px(msl(n):numaft,2,n)
    tcx(1:numaft-msl(n)+1) =  aftnoon_cx(msl(n):numaft,n)
    aft_td = tta - tes !!! want td at sigma=0.995
  
  if (maxval(tcx(1:numaft-msl(n)+1),1) >=15.0) then

          tx(n) = minval(aft_td(1:numaft-msl(n)+1),1,(tcx >=15.0))
      tx_loc(n) = minloc(aft_td(1:numaft-msl(n)+1),1,(tcx >=15.0))
    elseif (maxval(tcx(1:numaft-msl(n)+1),1) <15.0) then ! this is the Arctic case: the max solar angle never rises above 15 deg ... it gets dealt with later
          tx(n) = minval(aft_td(1:numaft-msl(n)+1),1)    ! just assign the min td value as tx 
      tx_loc(n) = minloc(aft_td(1:numaft-msl(n)+1),1)    
    endif
    aft_tt_at_tx(n) = tta(tx_loc(n))
    aft_td_at_tx(n) = tta(tx_loc(n)) - tes(tx_loc(n))  ! this will be the same number as tx, but tx may change later in UPS method
    aft_px_at_tx(n) = tpx(tx_loc(n))

!   write(6,'("n=",i7," finding TX: msl(n)=",i3,", numaft=",i3,", tx=",f7.1,",  tx_loc=",i3, &
! ", aft_[tt,td,px]_at_tx", 2f6.1,f7.1)') n, msl(n), numaft, tx(n), tx_loc(n), aft_tt_at_tx(n), aft_td_at_tx(n), aft_px_at_tx(n)
!   write(6,'(3x,"tta = ",20f6.1)') tta(1:numaft-msl(n)+1)
!   write(6,'(3x,"tes = ",20f6.1)') tes(1:numaft-msl(n)+1)
!   write(6,'(3x,"ATD = ",20f6.1)') aft_td(1:numaft-msl(n)+1)
!   write(6,'(3x,"tcx = ",20f6.1)') tcx(1:numaft-msl(n)+1)
!   write(6,'(3x,"tpx = ",20f7.1)') tpx(1:numaft-msl(n)+1)

!  endif
! call flush(6)

enddo



endif ! ENDIF FOR THE "THIRD SCENARIO", and last of  THE "THREE SCENARIOS SECTION" TO GET CROSSOVER TEMPERATURE tx
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!! CALCULATE afternoon THETAW
!
! use Bolton (1980) eq. 15 to get temp (degK) at lcl:

! this won't work with a where or forall block due to "call thetaw" (I tried) .. this code is fast so doesn't matter

 do n = 1,ni*nj

  fac1 = 1.0/ (aft_td_at_tx(n)+degC_toK - 56.0)
  fac2 = alog( (aft_tt_at_tx(n)+degC_toK) / (aft_td_at_tx(n)+degC_toK) ) / 800.0 
  aft_tlcl = 56.0 + 1.0 / ( fac1 + fac2 )

  aft_plcl = aft_px_at_tx(n) * ( aft_tlcl / (aft_tt_at_tx(n)+degC_toK) )**(1.0/kappa)
  call thetaW (aft_tlcl,aft_plcl,1000.0,aft_thW(n))  ! aft_thW will be in deg K, convert to degrees C
  aft_thW(n) = aft_thW(n) - degC_toK

!  call flush(6)


!  write(6,'("3rd UPS scenario: n=",i6,", ig=",i4,", jg=",i4, ", mxmorn_sun_angle =",f6.1,", mxaft_sun_angle =",f6.1,&
!            ", tx=",f7.1," aft_thetaW=",f7.1,", current thetaW=",f7.1 ,", diff=",f5.1)') &
!            n, ig(n), jg(n), mxmorn_sun_angle(n), mxaft_sun_angle(n), tx(n), thW(n)-degC_toK, aft_thW(n)-degC_toK, thW(n)-aft_thW(n)

enddo

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! MODIFICATIONS TO THE CROSS-OVER TEMPERATURE pp 11-12

! first modification (Tugwood correction) (top, p. 11) 

where (tx <  2.0) 
  tx1 = tx
elsewhere (tx >= 2.0 .and. tx <  5.0) 
  tx1 = tx
elsewhere (tx >= 5.0) 
  tx1 = tx  
endwhere


! second modification (for lakes and ice)  (p. 11) 

tx2 = tx1 + (10.0 / 3.0 - 10.0 * MG / 3.0) * (1.0 - LG)


! third modification ( 6-hr liquid precipitation) (top, p.10) (NOTE: in this program rn6 means "RN6", the accumulated rainfall in the last 6-hrs

  tx3 = tx2
where ( rn6 < 0.1 )
 tx3 = tx2
elsewhere ( rn6 >= 0.1 .and. rn6 < 1.0 ) 
  tx3 = tx2 + 0.5
elsewhere ( rn6 >= 1.0 .and. rn6 < 5.0 ) 
  tx3 = tx2 + 1.5
elsewhere ( rn6 >= 5.0 .and. rn6 < 10.0 ) 
  tx3 = tx2 + 2.5
elsewhere ( rn6 >= 10.0 ) 
  tx3 = tx2 + 3.5
endwhere

! fourth modification (upslope flow) (middle, p. 12)
 
  tx4 = tx3
where (ww1 < -1.0) 
  tx4 = tx3 + 2.0
endwhere


! fifth modification (thetaW change): increase tx4 if current thW is higher, decrease it if colder  (bottom, p. 12)

 tx5 = tx4 + thW - aft_thW
 
! modify TX5 for higher terrain and outgoing long wave radiation .. use tx6 as a dummy variable to keep tx5 clean til the rules are done
 
!!! The following corrections attempt to compensate for low bias in eta=1 temp at night in higher terrain

tx6 = tx5 

where  (gz1 > 500.0 .and. gz1 <= 1000.0 .and. FV < 0.0) tx6 = tx5 - 4.0

where ( (gz1 > 1000.0 .and. FV < 0.0 ) .OR. ( gz1 > 500.0 .and. gz1 <= 1000.0 .and. FV < -2.0) ) tx6 = tx5 - 5.0

where (gz1 > 1000.0 .and.  FV < -2.0) tx6 = tx5 - 6.0

!do n=1,ni*nj
!  write(6,'("n=",i6,", ig=",i4,", jg=",i4,": gz1=",f7.1,", tx5=",f7.1,", tx6=",f7.1)') n, ig(n), jg(n), gz1(n), tx5(n), tx6(n)
!enddo


tx5 = tx6

! also look at td at eta = .995 (td2)
 
 
! for research, save a field where tt is < tx5

tt_lt_tx5 = 0.0

where (tt1 <= tx5) 
  tt_lt_tx5 = 1.0
endwhere

!do n=1,ni*nj
! if (tt1(n) <= tx5(n)) then
!  write(6,'("n=",i6,", ig=",i4,", jg=",i4,": tt1=",f7.1,", tx5=",f7.1,", tt_lt_tx5=",f7.1)') n, ig(n), jg(n), tt1(n), tx5(n), tt_lt_tx5(n)
! endif
!enddo



!!!!!!!! NOW, APPLY UPS RULES USING THE MODIFED CROSSOVER TEMPERATURE !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! NOTE: don't worry about afternoon solar angle < 30.0 until just before the MARINE section, then apply the "blank-out" there ..
!       save a variable ups_fog_allsolar there so you can see what is happening


! IDENTIFY WHERE SATURATION WILL NOT OCCUR (tt1 > tx5)  (top,  p. 13 )

 ups_fog2 = 0.0
 
 
!! PART3b NEW UPS SECTIONS: UPS_FOG2 CALCULATIONS INCORPORATING OTHER FACTORS p 20-28 !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!! THIS REPACED UPS_FOG1 

! initialize identification "segments" to what you have above for ups_fog1, then change below where needed

! p. 21
where (tt1 > tx5 ) ! no condensation >> no fog
  ups_fog2 = 3.0
     seg2_2 = '.nT.x/E'
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!!!!!!!!!!!!! ! DOWNSLOPE FLOW: (NO FOG, regardless of anything else)

where ( (index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 ) .and. ww1 > 1.0 .and. tt1 <= tx5 )
   ups_fog2 = 3.0
     seg2_2 = '.T.D.x/E'
endwhere



! SOLID SURFACE POINTS (p.21-23)

! "NS" BRANCH:

! saturation, and tx1 <= tx5, continue: p. 21-23 
tmp = 0
where ( (index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 ) .AND.  tt1 <= tx5 .AND. SD < sd_thresh)
 tmp = 1
endwhere

where ( tmp == 1  .AND. ( liquidI1 > 0.3 .OR. liquidI3 >= 0.8 .OR. (HUGR == 5.0 .AND. HUAB == 5.0 ) ) )
  seg2_2 = '.ns.T.4' 
endwhere

where ( tmp == 1  .AND. liquidI1 < 0.3 .AND. liquidI3 < 0.8  .AND. (HUGR == 3.0 .OR. HUAB == 3.0 ) ) 
 ups_fog2 = 3.0
 seg2_2 = '.ns.T.3.x/E' 
endwhere


! "SN" BRANCH: p. 23-24

tmp = 0
where ( (index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 )  .AND.  tt1 <= tx5 .AND. SD >= sd_thresh )
 tmp = 1
endwhere

! where ( tmp == 1 .AND. ( (HUGR == 5.0 .AND. HUAB == 5.0 ) .OR. I4 > 1.0 .OR. SDNO == 3.0 ) ) 
where ( tmp == 1 .AND. ( ( HUGR == 5.0 .AND. HUAB == 5.0 ) .OR. I4 > 1.0 ) ) 
 seg2_2 = '.sn.T.6'
endwhere

!where ( tmp == 1 .AND. ( (HUGR == 3.0 .OR. HUAB == 3.0 ) .OR. I4 <= 1.0 .AND. SDNO .NE. 3.0 ) )
where ( tmp == 1 .AND. ( (HUGR == 3.0 .OR. HUAB == 3.0 ) .OR. I4 <= 1.0 ) )
 ups_fog2 = 3.0 
 seg2_2 = '.sn.T.5.x/E'
endwhere

tmp = 0
where ( (index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 )  .AND.  tt1 <= tx5 )
 tmp = 1
endwhere

!where ( tmp == 1 .AND. ( (HUGR == 5.0 .AND. HUAB == 5.0 ) .OR. I4 > 1.0 .OR. SDNO == 3.0 ) ) 
where ( tmp == 1 .AND. ( (HUGR == 5.0 .AND. HUAB == 5.0 ) .OR. I4 > 1.0 ) ) 
 seg2_2 = '.T.6'
endwhere

!where ( tmp == 1 .AND. ( (HUGR == 3.0 .OR. HUAB == 3.0 ) .OR. I4 <= 1.0 .AND. SDNO .NE. 3.0 ) )
where ( tmp == 1 .AND. ( (HUGR == 3.0 .OR. HUAB == 3.0 ) .OR. I4 <= 1.0 ) )
 ups_fog2 = 3.0 
 seg2_2 = '.T.5.x/E'
endwhere



!!!!!!!!!!!! APPLICATION of the STABILITY RATIO CONSIDERING SKIN TEMPERATURE (with or without SNOW)  (begins on p. 25)

! NEUTRAL VERTICAL MOTION p 25-26

tmp = 0
where ( ( (index(seg2_1,'1.1') >0 .and. index(seg2_2,'.ns.T.4') > 0)  .OR. (index(seg2_1,'1.1') > 0 .and. index(seg2_2,'.sn.T.6') > 0)   &
     .OR. (index(seg2_1,'1.4') >0 .and. index(seg2_2,'.ns.T.4') > 0)  .OR. (index(seg2_1,'1.4') > 0 .and. index(seg2_2,'.sn.T.6') > 0  ) ) &
     .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) )
 tmp = 1
endwhere

where ( tmp == 1 .AND. I0 < tx5 - 3.0 .and. RB >= RBthLd )
   ups_fog2 = 5.0
   seg2_3 = '.N.g1.rbg1+.f'
endwhere

where ( tmp == 1 .AND. I0 < tx5 - 3.0 .and. RB < RBthLd )
   ups_fog2 = 4.0
   seg2_3 = '.N.g1.rbg1-.t'
endwhere


where ( tmp == 1 .AND. (I0 >= tx5 -3.0 .and. I0 < tx5 +3.0) .and. RB >= RBthL )
   ups_fog2 = 5.0
   seg2_3 = '.N.g2.rbg2+.f'
endwhere

where ( tmp == 1 .AND. (I0 >= tx5 - 3.0 .and. I0 < tx5 +3.0) .and. RB < RBthL )
   ups_fog2 = 4.0
   seg2_3 = '.N.g2.rbg2-.t'
endwhere

where ( tmp == 1 .AND. I0 > tx5 +3.0 .and. RB >= RBthLi )
   ups_fog2 = 5.0
   seg2_3 = '.N.g3.rbg3+.f'
endwhere

where ( tmp == 1 .AND. I0 > tx5 +3.0 .and. RB < RBthLi )
   ups_fog2 = 4.0
   seg2_3 = '.N.g3.rbg3-.t'
endwhere


! UPSLOPE FLOW and STABLE/UNSTABLE for LAND points OR COAST POINTS WITH OFFSHORE FLOW AND OPEN WATER (middle, p. 26 )
! tt1 is already < tx5 to get to this point (the T.4 and T.6 rules)

tmp = 0
where ( ( (index(seg2_1,'1.1') >0 .and. index(seg2_2,'.ns.T.4') > 0)  .OR. (index(seg2_1,'1.1') > 0 .and. index(seg2_2,'.sn.T.6') > 0)   &
     .OR. (index(seg2_1,'1.4') >0 .and. index(seg2_2,'.ns.T.4') > 0)  .OR. (index(seg2_1,'1.4') > 0 .and. index(seg2_2,'.sn.T.6') > 0  ) ) &
     .AND. ww1 <= -1.0 )
  tmp = 1
endwhere

where (tmp == 1 .and. OL >= OLthresh )
   ups_fog2 = 5.0
   seg2_3 ='.P.s.f/E'
endwhere

where ( tmp == 1 .AND. OL < OLthresh )
   ups_fog2 = 3.0
   seg2_3 ='.P.u.x/E'
endwhere


!!! RULES INCORPORATING CONSIDERATION OF SKIN TEMPERATURE (variable I7) WITH OR WITHOUT SNOW
! SEA ICE and COASTAL POINTS WITH ICE

! p. 27-28: NEUTRAL VERTICAL MOTION

tmp = 0
where ( ( (index(seg2_1,'1.2')>0 .and. index(seg2_2,'.T.6') > 0) .OR. (index(seg2_1,'1.3')>0 .and. index(seg2_2,'.T.6') > 0 ) ) &
          .AND.  (ww1 >= -1.0 .and. ww1 <= 1.0) )
 tmp = 1
endwhere

where ( tmp == 1 .AND.  I7 < tx5 - 3.0 .and. RB >= RBthLd )
  ups_fog2 = 5.0
     seg2_3 = '.N.i1.rbi1+.f'
endwhere

where ( tmp == 1 .AND.  I7 < tx5 - 3.0 .and. RB < RBthLd )
  ups_fog2 = 4.0
     seg2_3 = '.N.i1.rbi1-.t'
endwhere

where ( tmp == 1 .AND. (I7 >= tx5 - 3.0 .and. I7 < tx5 +3.0) .and. RB >= RBthL )
  ups_fog2 = 5.0
     seg2_3 = '.N.i2.T.rbi2+.f'
endwhere

where ( tmp == 1 .AND. (I7 >= tx5 - 3.0 .and. I7 < tx5 +3.0) .and. RB < RBthL )
  ups_fog2 = 4.0
     seg2_3 = '.N.i2.T.rbi2-.t'
endwhere

where ( tmp == 1 .AND. I7 > tx5 +3.0 .and. RB >= RBthLi )
  ups_fog2 = 5.0
     seg2_3 = '.N.i3.rbi3+.f'
endwhere

where ( tmp == 1 .AND. I7 > tx5 +3.0 .and. RB < RBthLi )
  ups_fog2 = 4.0
     seg2_2 = '.N.i3.rbi3-.t'
endwhere


! UPSLOPE FLOW and STABLE/UNSTABLE , for SEA ICE and COAST POINTS WITH ICE (middle, p. 26 and repeated 28)
! tt1 is already < tx5 to get to this point (the T.4 and T.6 rules)

tmp = 0
where ( ( (index(seg2_1,'1.2')>0 .and. index(seg2_2,'.T.6') > 0) .OR. (index(seg2_1,'1.3')>0 .and. index(seg2_2,'.T.6') > 0 ) ) &
      .AND.  ww1 <= -1.0 )
  tmp = 1
endwhere

where ( tmp == 1 .AND. OL >= OLthresh )
  ups_fog2 = 5.0
     seg2_3 = '.P.s.f/E'
endwhere

where ( tmp == 1 .AND. OL < OLthresh )
  ups_fog2 = 3.0
     seg2_3 = '.P.u.x/E'
endwhere

!!!! override all above rules if GEM RH1 is <95% and surface elevatiion is > 500 
where ( gz1 > 500.0 .and. RH1 < 95.0)  
 ups_fog2 = 3.0
 seg2_3 = '.rh.lt.95.x/E'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!!!!!!!!!!!!!!!!!!!! MARINE SECTION  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! PART 1 MARINE  !!! MARINE IS THE SAME FOR ups_fog1 and ups_fog2 so seg2_2=seg1_2 and seg2_3=seg1_3

! LIQUID SURFACE POINTS !! THERE IS NO UPS FOG HERE BUT USE SAME VALUES FOR FOG/ST/NOFOG AND CALL IT "UPS_FOG1"
!! INDEPENDENT OF sfc temp (low temp arctic conditions where sfc temp < -30 over water or < -35 over land are another separate calculation)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!! CHECKS ON ABSOLUTE VALUE OF HUMIDITY and VERTICAL PROFILE of HUMIDITY WERE DONE WAY ABOVE IN "PART 1" (identify "fog unliklely" grid points )  

! NON-UPSLOPE CASES NOT ONSHORE FLOW, WITH ASCENT



!-----------------------------------------------------------------------------------------------------
! Basic rules
where  ( (index(seg2_1,'2.1') > 0 .OR. index(seg2_1,'2.2np') > 0 ) .and. Td1 < TM )
             ups_fog2 = 3.0
    seg2_2 = '.3.Td1.x/E'
endwhere

tmp = 0
where  ( (index(seg2_1,'2.1') > 0 .OR. index(seg2_1,'2.2np') > 0) )
 tmp = 1
endwhere

where  ( tmp == 1 .and. ( (Td1 >= TM .and. Td1 < TM + 2.0 ) .and. rh2 >= 90.0 ) .and. RB < RBthM )
             ups_fog2 = 4.0
  seg2_2 = '.3.Td2.RH90+.rbt-.t/E'
endwhere

where  (  tmp == 1 .and. ( (Td1 >= TM .and. Td1 < TM + 2.0 ) .and. rh2 >= 90.0) .and. RB >= RBthM )
             ups_fog2 = 5.0
  seg2_2 = '.3.Td2.RH90+.rbt+.f/E'
endwhere

where  (  tmp == 1 .and. ( (Td1 >= TM .and. Td1 < TM + 2.0 ) .and. rh2 < 90.0 ) )
             ups_fog2 = 3.0
  seg2_2 = '.3.Td2.RH90-.x/E'
endwhere

where  (  tmp == 1 .and. ( Td1 >= TM + 2.0 .and. rh2 >= 90.0) )
             ups_fog2 = 5.0
  seg2_2 = '.3.Td3.RH90+.f/E'
endwhere

where  (  tmp == 1 .and. ( Td1 >= TM + 2.0 .and. rh2 < 90.0) )
             ups_fog2 = 3.0
  seg2_2 = '.3.Td3.RH90-.x/E'
endwhere
!---------------------------------------------------------------------------------------------

!relaxed rules in presence of low level convergence

tmpcon = 0
where  (div_gemgrid  <  -.0002  )
 tmpcon = 1
endwhere

tmp = 0
where  ( (index(seg2_1,'2.1') > 0 .OR. index(seg2_1,'2.2np') > 0) )
 tmp = 1
endwhere

where  ( tmp == 1  .and. tmpcon == 1 .and. Td1 < TM - 2. )
             ups_fog2 = 3.0
    seg2_2 = '.3.Td1.x/E'
endwhere

where  ( tmp == 1 .and. tmpcon == 1  .and. ( (Td1 >= TM - 2. .and. Td1 < TM ) .and. rh2 >= 88.0 ) .and. RB < RBthM )
             ups_fog2 = 4.0
  seg2_2 = '.3.Td2.RH90+.rbt-.t/E'
endwhere

where  (  tmp == 1 .and. tmpcon == 1  .and. ( (Td1 >= TM - 2. .and. Td1 < TM ) .and. rh2 >= 88.0) .and. RB >= RBthM )
             ups_fog2 = 5.0
  seg2_2 = '.3.Td2.RH90+.rbt+.f/E'
endwhere

where  (  tmp == 1 .and. tmpcon == 1  .and. ( (Td1 >= TM - 2. .and. Td1 < TM ) .and. rh2 < 88.0 ) )
             ups_fog2 = 3.0
  seg2_2 = '.3.Td2.RH90-.x/E'
endwhere

where  (  tmp == 1 .and. tmpcon == 1  .and. ( Td1 >= TM  .and. rh2 >= 88.0) )
             ups_fog2 = 5.0
  seg2_2 = '.3.Td3.RH90+.f/E'
endwhere

where  (  tmp == 1 .and. tmpcon == 1  .and. ( Td1 >= TM .and. rh2 < 88.0) )
             ups_fog2 = 3.0
  seg2_2 = '.3.Td3.RH90-.x/E'
endwhere
!--------------------------------------------------------------------------------------------------------
!-----------------------------------------------------------------------------------------------------------


! UPSLOPE CASES -  ONSHORE FLOW WITH ASCENT (p. 48)

!--------------------------------------------------------------------------------------------------------------
! Basic rules
where  ( index(seg2_1,'2.2p') > 0 .and. td1 < TM - 3.0 )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td4.x/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. ( td1 >= TM - 3.0 .and. td1 < TM + 3.0 ) .and. OL >= OLthresh )
           ups_fog2 = 5.0
  seg2_2 = '.3.Td5.s.f/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. ( td1 >= TM - 3.0 .and. td1 < TM + 3.0 ) .and. OL < OLthresh )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td5.u.x/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. td1 >= TM + 3.0 .and. OL >= OLthresh )
  ups_fog2 = 5.0
  seg2_2 = '.2.Td6.s.f/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. td1 >= TM + 3.0 .and. OL < OLthresh )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td6.u.x/E'
endwhere

!-------------------------------------------------------------------------------------------------------------

! relaxed rules in the presence of low level convergence

tmpcon = 0
where  (div_gemgrid  <  -.0002  )
 tmpcon = 1
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. tmpcon == 1  .and. td1 < TM - 4.0 )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td4.x/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. tmpcon == 1  .and. ( td1 >= TM - 4.0 .and. td1 < TM + 2.0 ) .and. OL >= OLthresh )
           ups_fog2 = 5.0
  seg2_2 = '.3.Td5.s.f/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. tmpcon == 1  .and. ( td1 >= TM - 4.0 .and. td1 < TM + 2.0 ) .and. OL < OLthresh )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td5.u.x/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. tmpcon == 1  .and. td1 >= TM + 2.0 .and. OL >= OLthresh )
  ups_fog2 = 5.0
  seg2_2 = '.2.Td6.s.f/E'
endwhere

where  ( index(seg2_1,'2.2p') > 0 .and. tmpcon == 1  .and. td1 >= TM + 2.0 .and. OL < OLthresh )
           ups_fog2 = 3.0
  seg2_2 = '.3.Td6.u.x/E'
endwhere
!-------------------------------------------------------------------------------------------------------------



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 2 MARINE !! DO THIS BELOW AFTER THE ICE EDGE FOG VARIABLE THAT FOLLOWS THE ADVECTION SECTION SINCE IT IS APPENDED TO ADVEC2 !!
!! ARCTIC SEA SMOKE

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!! make new variables, initialized to ups_fog2 and advec_fog2
         ups_fog3 = ups_fog2

!! WE DON'T USE ups_fog2 any more below this point

!!!!!!!!!!!!!!!!!!!!!!!!! RULES THAT APPLY EVERYWHERE FOR UPS FOG (NOT AADVECTION FOG) !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!!! !!!PRECIPITATION!!!  FALLING AT FORECAST TIME

!! NO MODS FOR RR < 2.0 and RT - RR < 2.0 

!! RAIN FALLING HEAVIER THAN 2 mm/hr, regardless of RT-RR .. stratus ceiling will build down to fog
!! rule is simple ... anywhere there was UPS stratus forecast, change it to fog if RR > 2 mm/hr


!! RAIN FALLING HEAVIER THAN 2 mm/hr, regardless of RT-RR .. stratus ceiling will build down to fog
!! rule is simple ... anywhere there was UPS stratus forecast, change it to fog if RR > 2 mm/hr

where ( RR >= 2.0 .and. ups_fog3 == 4.0)
   seg2_3 = '.r1.f/E'
 ups_fog3 = 5.0
endwhere

!! SNOW FALLING WHEN RR < 2 mm/hr will "sweep out" fog, and visibility goes up

where ( RR < 2.0 .and. RT - RR >= 2.0 .and. ups_fog3 == 5.0)
    seg2_3 = '.rw2.t/E'
  ups_fog3 = 4.0
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!! FOG FORMED FROM RADIATIONAL COOLING OF STRATUS TOPS W/O PRECIP OR FROM RAIN MOISTENING A ST LAYER NEAR THE GROUND
!!!!! AND CAUSING THE CLOUD BASE TO LOWER TO THE GROUND 


!do i = 1,ni*nj

!  if (ups_fog2(i) == 4.0) then
!   call lower_stratus (7, rn6(i),tt(1:7,i),SI(i), seg2_4(i), ups_fog3(i))
! endif

!enddo 

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!! MASK OUT UPS SOLAR ANGLE CHECKS OVER LAND (NOT WATER) 

ups_fog3_allsolar = ups_fog3

!  the following apply everywhere OVER LAND

 where ( ( mg >= 0.3 .OR. LG >= 0.5 ) .AND. mxmorn_sun_angle > 15.0 .and. mxmorn_sun_angle .ne. 999.9 )
      seg2_4 = 'NUPS'
   ups_fog3 = 2.0
 endwhere

 where (  ( mg >= 0.3 .OR. LG >= 0.5 ) .AND. mxaft_sun_angle .lt. 30.0 ) ! low sun angle (occurs at northern grid points)
      seg2_4 = 'NUPS'
   ups_fog3 = 1.0
 endwhere



!**************************************************************************************************************************
!******************************************************************************************************************************

!! PART 4: ADVECTION FOG SECTION 


!!! LAND or ( COASTAL POINTS WITH WATER AND OFFSHORE FLOW ) 
!!! advec_fog2 = 0.0 (point not evaluated - justify, or look for a bug here)
!!! keep advection fog values the same as ups fog values:
!!! advec fog2 = 3.0 no fog
!!! advec_fog2 = 4.0 stratus
!!! advec_fog2 = 5.0 fog

!! NOTE: THERE"S NO MARINE ADVECTION FOG 

where  (index(seg2_1,'2.1') > 0 .OR. index(seg2_1,'2.2np') > 0 .OR. index(seg2_1,'2.2p') > 0 )
 advec_fog2 = 3.0
endwhere

!! identify with advec_seg21, advec_seg22, advec_seg23 ... sometimes advec_seg22 will be empty if there is a /E in advec_seg21, but there will be times when advec_seg22 has .A.4 or .A.6, and these will need advec_seg23


!*************************************************************************************************

!!!! PART 4: SOLID POINTS p. 28-38

!-----------------------------------------------------------------------------------------------------

!!! LAND or ( COASTAL POINTS WITH WATER AND OFFSHORE FLOW )

! keep advection fog values the same as ups fog values
!!! advec fog2 = 3.0 no fog
!!! advec_fog2 = 4.0 stratus
!!! advec_fog2 = 5.0 fog

!------------------------------------------------------------------------------------------------------

!!!!!!!!!!!!! ! DOWNSLOPE FLOW: (bottom, p. 14) (NO FOG, regardless of anything else)

where ( ( (index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 .OR. index(seg2_1,'1.4') > 0 ) ) .and. ww1 > 1.0 )
       advec_fog2 = 3.0
     advec_seg2_1 = '.D.x/E'
endwhere


!----------------------------------------------------------------------------------------------------
!-----------------------------------------------------------------------------------------------------


!! LAND POINTS OR COASTAL POINTS WITH OPEN WATER AND OFFSHORE FLOW, !! AND NO SNOW !! p. 29-30

! p 28

! In this section, td1mi0 thresholds used are 1.0 and 4.0

tmp = 0
where ( ( index(seg2_1,'1.1') >0 .OR.  index(seg2_1,'1.4') >0 ) .and. SD < sd_thresh .and. td1mi0 > 4.0 )
 tmp = 1
endwhere

where ( tmp == 1 .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
 advec_fog2 = 5.0
 advec_seg2_2 = '.ns.A+.HU+.f/E'
endwhere

where ( tmp == 1  .AND. (HUGR == 3.0 .OR. HUAB == 3.0 ) )
 advec_fog2 = 3.0
 advec_seg2_2 = '.ns.A+.HU-.x/E'
endwhere

  where (  ( index(seg2_1,'1.1') >0 .OR.  index(seg2_1,'1.4') >0 ) .and. SD < sd_thresh .and. td1mi0 < 1.0  )
  advec_fog2 = 3.0
 advec_seg2_2 = '.ns.A-.x/E'
endwhere

tmp = 0
! where ( ( (index(seg2_1,'1.1') >0 .OR. index(seg2_1,'1.4') >0 ) .and. SD < sd_thresh ) .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 5.0 ) )
where ( ( (index(seg2_1,'1.1') >0 .OR. index(seg2_1,'1.4') >0 ) .and. SD < sd_thresh ) .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 4.0 ) )
 tmp = 1
endwhere

where ( tmp == 1 .AND. (liquidI1 >= 0.3 .OR. liquidI3 >= 0.8) .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
! advec_fog2 = 5.0   Dec15, 2010 - GMT commented this out - not nec. here because will be treated farther down
! F or ST are possible, move forward via the value of advec_seg2_2 
 advec_seg2_2 = '.ns.A.4'
endwhere

where ( tmp == 1 .AND. liquidI1 < 0.3 .AND. liquidI3 < 0.8 .OR. (HUGR == 3.0 .OR. HUAB == 3.0 ) )
  advec_fog2 = 3.0
 advec_seg2_2 = '.ns.A.3.x/E'
endwhere


! override this if the GEM RH at level 2 is below 85%

!where (rh1 < 95.0) 
! advec_fog2 = 3.0 
! advec_seg2_2 = '.rh.lt.95.x/E'
!endwhere

! enter an extra condition for temp .LE. -8)

!where (TT1 <= -8.0  .and.  ( RH2 < 85.  .or.  QC2  .lt. 0.000016 ) )
! advec_fog2 = 3.0 
! advec_seg2_2 = '.rh.lt.95.x/E'
!endwhere

!-------------------------------------------------------------------------------------------------------
!-------------------------------------------------------------------------------------------------------

! 2. "LAND POINTS WITH SNOW" OR "COASTAL POINTS WITH OPEN WATER AND OFFSHORE FLOW" !! AND SNOW !!

! In this section, td1mi0 thresholds used are 1.0 and 4.0 


tmp = 0
!where ( (index(seg2_1,'1.1') >0 .OR. index(seg2_1,'1.4') > 0)  .AND. SD >= sd_thresh .AND. tt1 > -8.0 )
where ( (index(seg2_1,'1.1') >0 .OR. index(seg2_1,'1.4') > 0)  .AND. SD >= sd_thresh )
 tmp = 1
endwhere

where (  tmp == 1 .AND. td1mi0 < 1.0 )
 advec_fog2 = 3.0
 advec_seg2_2 = '.sn.A-.T+.x/E'
endwhere

where ( tmp == 1 .AND. td1mi0 > 4.0 .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
 advec_fog2 = 5.0
 advec_seg2_2 = '.sn.A+.HU+.T+.f/E'
endwhere

where (  tmp == 1 .AND. td1mi0 > 4.0 .AND. (HUGR == 3.0 .OR. HUAB == 3.0 )  )
 advec_fog2 = 3.0
 advec_seg2_2 = '.A+.HU-.T+.x/E'
endwhere

! where (  tmp == 1 .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 4.0) .AND. ( ( I4 > 1.0 .OR. SDNO == 3.0) .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) ) )
where (  tmp == 1 .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 4.0) .AND.  ( I4 > 1.0  .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) ) )
! F and ST are possible, move forward via the value of advec_seg2.2
 advec_seg2_2 = '.sn.A.6.T+'
endwhere

! where ( tmp == 1  .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 4.0) .AND. ( ( I4 <= 1.0 .AND. SDNO .NE. 3.0) .OR.  (HUGR == 3.0 .OR. HUAB == 3.0 ) ) )
where ( tmp == 1  .AND. (td1mi0 >= 1.0 .and. td1mi0 <= 4.0) .AND.  ( I4 <= 1.0 .OR.  (HUGR == 3.0 .OR. HUAB == 3.0 ) ) )
 advec_fog2 = 3.0
 advec_seg2_2 = '.sn.A.5.T+.x/E'
endwhere

! enter the extra condition for temp .LE. -8)

!where (TT1 <= -8.0  .and.  ( RH2 < 85.  .or.  QC2  .lt. 0.000016 ) )
! advec_fog2 = 3.0 
! advec_seg2_2 = '.rh.lt.95.x/E'
!endwhere


!--------------------------------------------------------------------------------------------------------


! "SEA ICE POINTS" OR "COASTAL POINTS WITH ICE"

! In this section, td1mi7 thresholds used are 1.0 and 4.0 

tmp = 0
!where ( (index(seg2_1,'1.2') >0 .OR. index(seg2_1,'1.3') > 0) .AND. tt1 > -8.0 )
where ( (index(seg2_1,'1.2') >0 .OR. index(seg2_1,'1.3') > 0) )
 tmp = 1
endwhere

where (  tmp == 1 .AND. td1mi7 < 1.0 )
 advec_fog2 = 3.0
 advec_seg2_2 = '.sn.B-.T+.x/E'
endwhere

where ( tmp == 1 .AND. td1mi7 > 4.0 .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
 advec_fog2 = 5.0
 advec_seg2_2 = '.sn.B+.HU+.T+.f/E'
endwhere

where (  tmp == 1 .AND. td1mi7 > 4.0 .AND. (HUGR == 3.0 .OR. HUAB == 3.0 )  )
 advec_fog2 = 3.0
 advec_seg2_2 = '.B+.HU-.T+.x/E'
endwhere

! where (  tmp == 1 .AND. (td1mi7 >= 1.0 .and. td1mi7 <= 4.0) .AND. SDNO == 3.0 .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
where (  tmp == 1 .AND. (td1mi7 >= 1.0 .and. td1mi7 <= 4.0) .AND. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
! F and ST are possible, move forward via the value of advec_seg2_2
 advec_seg2_2 = '.sn.B.6.T+'
endwhere

! where ( tmp == 1  .AND. (td1mi7 >= 1.0 .and. td1mi7 <= 4.0) .AND. SDNO .NE. 3.0  .OR. (HUGR == 3.0 .OR. HUAB == 3.0 ) )
where ( tmp == 1  .AND. (td1mi7 >= 1.0 .and. td1mi7 <= 4.0) .OR. (HUGR == 3.0 .OR. HUAB == 3.0 ) )
 advec_fog2 = 3.0
 advec_seg2_2 = '.sn.B.5.T+.x/E'
endwhere


! enter the extra condition for temp .LE. -8)

!where (TT1 <= -8.0  .and.  ( RH2 < 85.  .or.  QC2  .lt. 0.000016 ) )
! advec_fog2 = 3.0 
! advec_seg2_2 = '.rh.lt.95.x/E'
!endwhere



!----------------------------------------------------------------------------------------------------------
!----------------------------------------------------------------------------------------------------------


!!!!!!!!!!!! MODIFIED ADVECTION FOG RULES CONSIDERING SKIN TEMPERATURE  (with or without SNOW)

!-----------------------------------------------------------------------------------------------------------
!-----------------------------------------------------------------------------------------------------------


! FOR LAND POINTS OR COASTAL POINTS WITH OPEN WATER AND OFFSHORE FLOW, with or without snow

!-------------------------------------------------------------------------------------------------------------

! NEUTRAL VERTICAL MOTION   -1.0 <= ww1 <= 1.0   BEGIN

tmp = 0
!where ( ( index(seg2_1,'1.1') > 0 .OR.  index(seg2_1,'1.4') > 0 ) .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) & 
!         .AND. ( index(advec_seg2_2,'.ns.A.4')>0 .OR. index(advec_seg2_2,'.sn.A.6')>0 ) )
! Dec15, 2010 GMT found a bug in the above where statement - corrected statement is below

where ( ( index(seg2_1,'1.1') > 0 .OR.  index(seg2_1,'1.4') > 0 ) .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) & 
         .AND. ( index(advec_seg2_2,'.ns.A.4')>0 .OR. index(advec_seg2_2,'.sn.A.6.T+')>0 ) )
 tmp = 1
endwhere

where ( tmp == 1 .AND. I0 < tx5 - 3.0   .AND. RB >= RBthLd )
     advec_fog2 = 5.0
   advec_seg2_3 = '.N.g1.rbg1+.f/E'
endwhere

where ( tmp == 1 .AND. I0 < tx5 - 3.0   .AND. RB < RBthLd )
     advec_fog2 = 4.0
   advec_seg2_3 = '.N.g1.rbg1-.t/E'
endwhere

where ( tmp == 1 .AND. I0 > tx5 +3.0  .AND. RB >= RBthLi )
     advec_fog2 = 5.0
   advec_seg2_3 = '.N.g3.rbg3+.f/E'
endwhere

where ( tmp == 1 .AND. I0 > tx5 +3.0  .AND. RB < RBthLi )
     advec_fog2 = 4.0
   advec_seg2_3 = '.N.g3.rbg3-.t/E'
endwhere

where ( tmp == 1 .AND. ( I0 >= tx5 - 3.0 .and. I0 <= tx5 +3.0)  .AND. RB >= RBthL )
     advec_fog2 = 5.0
   advec_seg2_3 = '.N.g2.rbg2+.f/E'
endwhere

where ( tmp == 1 .AND. ( I0 >= tx5 - 3.0 .and. I0 <= tx5 +3.0)  .AND. RB < RBthL )
     advec_fog2 = 4.0
   advec_seg2_3 = '.N.g2.rbg2-.t/E'
endwhere

! NEUTRAL VERTICAL MOTION  -  END


!----------------------------------------------------------------------------------------------------------------------

! UPSLOPE FLOW  ww1 < -1.0     -  BEGIN

tmp = 0

where ( ( index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 ) .AND. (index(advec_seg2_2,'.ns.A.4') > 0  .OR. index(advec_seg2_2,'.sn.A.6.T+' ) > 0 ) .AND. ww1 < -1.0  )  
   tmp = 1
endwhere

where ( tmp == 1 .AND. OL >= OLthresh )
   advec_fog2 = 5.0
   advec_seg2_3 = '.p.s.f/E'
endwhere

where ( tmp == 1 .AND. OL < OLthresh )
   advec_fog2 = 3.0
   advec_seg2_3 = '.p.u.x/E'
endwhere

! UPSLOPE FLOW  -  END

!----------------------------------------------------------------------------------------------------------------------



!******************************************************************************************************************

! SEA ICE OR COASTAL POINTS WITH ICE  pp 36-37

!---------------------------------------------------------------------------------------------------------------------

! NEUTRAL VERTICAL MOTION   -1.0 <= ww1 <= 1.0    BEGIN

tmp = 0
where ( ( index(seg2_1,'1.2') > 0 .OR.  index(seg2_1,'1.3') > 0) .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) .AND. (index(advec_seg2_2,'.B.6.T-')>0 .OR. index(advec_seg2_2,'.B.6.T+')>0 )) 
  tmp = 1
endwhere

where ( tmp == 1 .AND. I7 < tx5 - 3.0  .AND. RB >= RBthLd )
   advec_fog2 = 5.0
   advec_seg2_3 = '.B.6.N.i1.rbi1+.f/E'
endwhere

where (  tmp == 1 .AND. I7 < tx5 - 3.0  .AND. RB < RBthLd )
   advec_fog2 = 4.0
   advec_seg2_3 = '.B.6.N.i1.rbi1-.t/E'
endwhere

where (  tmp == 1 .AND. ( I7 >= tx5 - 3.0 .and. I7 <= tx5 +3.0)  .AND. RB >= RBthL )
   advec_fog2 = 5.0
   advec_seg2_3 = '.B.6.N.i2.rbi2+.f/E'
endwhere

where (  tmp == 1 .AND. ( I7 >= tx5 - 3.0 .and. I7 <= tx5 +3.0)  .AND. RB < RBthL )
   advec_fog2 = 4.0
   advec_seg2_3 = '.B.6.N.i2.rbi2-.t/E'
endwhere

where (  tmp == 1 .AND. I7 > tx5 +3.0  .AND. RB >= RBthLi )
   advec_fog2 = 5.0
   advec_seg2_3 = '.B.6.N.i3.rbi3+.f/E'
endwhere

where (  tmp == 1 .AND. I7 > tx5 +3.0  .AND. RB < RBthLi     &
         .AND. (index(advec_seg2_2,'.B.6.T-')>0 .OR. index(advec_seg2_2,'.B.6.T+')>0 )  ) 
   advec_fog2 = 4.0
   advec_seg2_3 = '.B.6.N.i3.rbi3-.t/E'
endwhere

! NEUTRAL VERTICAL MOTION  -  END

!----------------------------------------------------------------------------------------------------------------------

! UPSLOPE FLOW  ww1 < -1.0      -  BEGIN

tmp = 0

where ( ( index(seg2_1,'1.2') > 0 .OR.  index(seg2_1,'1.3') > 0 ) .AND. (index(advec_seg2_2,'.sn.B.6.T+' ) > 0 ) .AND. ww1 < -1.0 )
    tmp = 1
endwhere

where (  tmp == 1  .AND. OL >= OLthresh )
   advec_fog2 = 5.0
   advec_seg2_3 = '.B.6.p.s.f/E'
endwhere

where (  tmp == 1 .AND. OL < OLthresh )
   advec_fog2 = 3.0
   advec_seg2_3 = '.B.6.p.u.x/E'
endwhere

! UPSLOPE FLOW  -  END

!----------------------------------------------------------------------------------------------------------------------
!----------------------------------------------------------------------------------------------------------------------

! END PART 4, ADVECTION FOG (NOTE: ADVECTION FOG is advec_fog2 )


!*************************************************************************************************************************
!*************************************************************************************************************************


! PART 5   ICE EDGE FOG FROM ADVECTION IN OPEN WATER  p. 38  ! 3.0 = NO FOG, 5.0 = FOG (there's no stratus from this rule)

iedge1 = 3.0

tmp = 0
where ( mg < 0.3 .and. (lg >= 0.5 .and. lg <= 0.95) .and. -vdotgradlg <= 0.0 .and. (HUGR == 5.0 .AND. HUAB == 5.0 ) )
 tmp = 1
endwhere

where ( tmp == 1 .AND. td1 > i7 )
 iedge1 = 5.0
endwhere

! append the ice edge variable to ADV2. Only modify advec_fog2 if there will be fog, otherwise leave it since it could be 
! ST for another reason or would already be "no fog" anyway for other reasons that could trump this one 

where (iedge1 == 5.0)
 advec_fog2 = 5.0
 advec_seg2_5 = '.ICEDGE.f/E'
elsewhere (iedge1 == 3.0)
 advec_seg2_5 = '.ICEDGE.x/E'
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 2 MARINE !! ARCTIC SEA SMOKE p. 50 APPEND TO advec_fog2

!! THESE RULES DO NOT SUPERSEDE PREVIOUS RULES, BUT ARE SEPARATE FIELDS
!! Arctic sea smoke = 0 for no sea smoke and 1.0 for sea smoke

arctic_sea_smoke = 3.0

where ( ( ( mg >= 0.3 .and. mg < 0.7) .and. lg <= 0.5 .and. -vdotgradmg >= 0.0 ) .and. TT1 < TM - 15.0 )
!where ( ( ( mg >= 0.3 .and. mg < 0.7) .and. lg <= 0.5 .and. -vdotgradmg >= 0.0 ) .and. TT1 < TM - 10.0 )

 arctic_sea_smoke = 6.0
! advec_fog2 = 5.0
 advec_seg2_5 = '.ARCSEASMK.f/E'

endwhere

!where ( ( mg < 0.3 .and. ( lg > 0.05 .and. lg <= 0.5 ) .and. -vdotgradlg >= 0.0 ) .and. TT1 < TM - 10.0 )
where ( ( mg < 0.3 .and. ( lg > 0.05 .and. lg <= 0.5 ) .and. -vdotgradlg >= 0.0 ) .and. TT1 < TM - 15.0 )

 arctic_sea_smoke = 6.0
! advec_fog2 = 5.0
 advec_seg2_5 = '.ARCSEASMK.f/E'

endwhere

write(6,'("I AM HERE 4 ")')
call flush(6)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!! FOG FORMED FROM RADIATIONAL COOLING OF STRATUS TOPS W/O PRECIP OR FROM RAIN MOISTENING A ST LAYER NEAR THE GROUND
!!!!! AND CAUSING THE CLOUD BASE TO LOWER TO THE GDOUND 


advec_fog3 = advec_fog2

!! RAIN FALLING HEAVIER THAN 2 mm/hr, regardless of RT-RR .. stratus ceiling will build down to fog
!! rule is simple ... anywhere there was UPS stratus forecast, change it to fog if RR > 2 mm/hr

where ( RR >= 2.0 .and. advec_fog3 == 4.0)
   advec_seg2_3 = '.r1.f/E'
 advec_fog3 = 5.0
endwhere

!! SNOW FALLING WHEN RR < 2 mm/hr will "sweep out" fog, and visibility goes up

where ( RR < 2.0 .and. RT - RR >= 2.0 .and. advec_fog3 == 5.0)
    advec_seg2_3 = '.rw2.t/E'
  advec_fog3 = 4.0
endwhere


!do i = 1,ni*nj
  
!  if (advec_fog3(i) == 4.0) then
!   call lower_stratus (7, rn6(i),tt(1:7,i),SI(i), advec_seg2_4(i), advec_fog3(i))
! endif

!enddo 


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 6: ISMAIL'S RH TECHNIQUE p. 39

!where ( tt2 > icerh_tthresh )
 vis_rh = -0.0177*rh2*rh2 + 1.462 * rh2 + 30.8 ! where rh2 units are %; this gets vis_rh in km
!elsewhere ( tt2 <= icerh_tthresh )
! vis_rh = -0.0177*rh2_ice*rh2_ice + 1.462 * rh2_ice + 30.8 ! where rh2 units are %; this gets vis_rh in km
!endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1
! PART 7: ISMAIL'S LWC and Nd TECHNIQUE  p. 39-40

vis_Nd1 = 100.0


! Nd_2 section:  WE DO NOT USE THESE IN THE COMBINED FORECAST

! compute qc2 at sigma=.995 (ip1=95366840) in gm/m^3
  px2=px(2,:)

  qc2_gm_per_m3 = qc2 / (rd * 10**3  * tt2K) * ((10**5)*px2)   ! NOTE: this eqn. uses Rd = 287.04 J/Kg/deg, hence the 10**3 factor after rd

  Nd_1 =-1.0 

where (tt1 .gt. -8.0 .and. qc2 .gt. 0.0000000001)
  Nd_1 = -0.071 * tt1 * tt1 + 2.213 * tt1 + 141.56 ! t in deg C
endwhere

where (LG < 0.5) Nd_1 = Nd_1 / 2.0 ! set Nd to 1/2 over water areas

where (tt1 .gt. -8.0 .and. qc2 .gt. 0.0000000001)
     foo =  (qc2_gm_per_m3 * Nd_1) **0.6473
  vis_Nd1 = 1.002 / foo
endwhere



vis_Nd2 = 100.0

where (MG >= 0.3 .or. (MG < 0.3 .and. LG >= 0.5) ) Nd_2 = 80.0
where (MG < 0.3 .and. LG < 0.5 ) Nd_2 = 200.0

where (tt1 .gt. -8.0 .and. qc2 .gt. 0.0000000001)
     foo =  (qc2_gm_per_m3 * Nd_2) **0.6473
  vis_Nd2 = 1.002 / foo
endwhere



! do n=1,ni*nj
!   write(6,'("n=",i6,", tt1=",f6.1, ", tt2K=",f7.1,", px2=",f7.1, ", qc2=",g14.4, ", qc2_gm_per_m3=",g14.4,", foo=",g14.4, ", Nd_default=",g14.4,&
!             ", Nd_1=",g14.4,", vis_Nd1=", g14.4,", vis_RH=", g14.4)') & 
!              n, tt1(n), tt2K(n), px2(n), qc2(n), qc2_gm_per_m3(n), foo(n), Nd_default(n), Nd_1(n), vis_Nd1(n), vis_rh(n)
! enddo


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1

! PART 8: p.  41 (we write out QC2 when subroutine "ecr" is called)


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! PART 9: "ANTHRPOGENETIC ICE FOG POSSIBLE" AREA  p. 41
! ice_fog=0.0 for no fog or 1.0 for fog

ice_fog= 0.0

where (tt1 <= -35.0 .and. UV1 <= 3.0)
 ice_fog = 1.0
endwhere

where (tt1 <= -41.0 .and. UV1 <= 3.0)
 ice_fog = 2.0
endwhere


! ICE CRYSTAL FOG AT TEMPS < -10.0 !!! but not ANTHRPOGENETIC ICE FOG 
IXFG = 0.0

! where ( rh2_ice >= 95.0 .and. tt1 <= -8.0  .and. qc2 .gt. 0.0000000001 ) IXFG = 1.0
! where ( rh2_ice >= 99.0 .and. tt1 <= -10.0  ) IXFG = 1.0
where (  qc2 .gt. .00005 .and. tt1 <= -10.0  ) IXFG = 1.0

write(6,'("I AM HERE 5")')
call flush(6)


! calculate another ice fog variable:


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! PART 10: INVERSION TYPE 1 FOG 

! when an inver_seg has a /E in it, that path is finished
! build up path ID with inver_seg1-8 .. can concatenate inver_segs in a DO loop (concatenation won't work directly with arrays)

! these rules applly over ALL points (LAND or WATER) except where specifically stated
! do some general PATH ID assignments first

inver_fog1 = 0.0

!!!! SET PATH IDENTIFIERS (and set areas of NO FOG under some conditions) :
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! NO-SNOW / SNOW
where ( SD < sd_thresh ) 
  inver_seg2 = '.ns'
elsewhere ( SD >= sd_thresh ) 
!  inver_seg2 = '.sn'
   inver_seg2 = '.ns'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! SURFACE VERTICAL MOTION

! (1) DOWNSLOPE ...> NO FOG ANYWHERE
where (ww1 > 1.0 )
   inver_fog1 = 3.0
  inver_seg4 = '.d.x/E'
endwhere

! (2) UPSLOPE AND STABILITY   
where (ww1 < -1.0 .and. OL >= OLthresh ) 
  inver_seg4 = '.p.OL+'
elsewhere (ww1 < -1.0 .and. OL < OLthresh ) 
  inver_seg4 = '.p.OL-'
endwhere

! (3) NEUTRAL
where ( ww1 >= -1.0 .and. ww1 <= 1.0 ) inver_seg4 = '.N'


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! MOIST LAYER 

! identify 1-level moist layers based at ground-level 
 where (eta_ML == bottom_k)
  inver_seg5 = '.ML2'
elsewhere ( eta_ML > bottom_k )
 inver_seg5 = '.MLn'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! TEMPERATURE DIFFERENCE IN lowest 3 levels of INVERSION: 

where ( INV_tdiff >= tdiff_compare )
  inver_seg6 = '.T+u.'
elsewhere ( INV_tdiff < tdiff_compare ) 
    inver_fog1 = 3.0
  inver_seg6 =  '.T-u'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! INVERSION BOTTOM ABOVE LEVEL 11 

where ( inversion == 0 )
  inver_seg7 = '.NO_INVER.'
!   inver_fog1 = 3.0
elsewhere (inversion == 1)
  inver_seg7 = '.YES_INVER.'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! 

! HUMIDITY IN MOIST LAYER: 

! (1)  dry at all levels in well-mixed layer (RH < 85%) -> NO FOG ... use inver_seg5 here because Garry has put it 
!      in the same position as ML2 and MLnm in the path ID's

where (MLx == 0) 
 inver_seg5 = '.MLx/E'
 inver_fog1 = 3.0
endwhere

! (2) moist cases:

! thetaW <= 17.0  (NOTE: THW was calculated above from level 2 TT and TD)

where ( ML_RH_mean >= 97.0 )
 inver_seg8 = '.RHm_97+'
endwhere

where ( ML_RH_mean < 87.5  .and. THW <= 17.0 .and. THW > 0.0 )
 inver_seg8 = '.RHm_90-.x/E'
 inver_fog1 = 3.0
endwhere

 ! the next 2 ID's are needed for UPSLOPE flow
where ( (ML_RH_mean >= 82.5 .and. ML_RH_mean <= 87.5) .AND. ww1 < -1.0 .and. THW <= 17.0 )
 inver_seg8 = '.RHm_85-90'
endwhere

where ( ML_RH_mean > 87.5  .AND. ww1 < -1.0 .and. THW <= 17.0  )
 inver_seg8 = '.RHm_90+'
endwhere

where ( ML_RH_mean > 90.0  .AND. ww1 < -1.0 .and. THW > 17.0  )
 inver_seg8 = '.RHm_90+'
endwhere

where ( ML_RH_mean >= 87.5 .and. ML_RH_mean < 97.0  .and. THW <= 17.0  )
 inver_seg8 = '.RHm_90-97'
endwhere

! thetaW > 17.0
where ( ML_RH_mean >= 90.0 .and. ML_RH_mean <= 97.0  .and. THW > 17.0  )
 inver_seg8 = '.RHm_90-97'
endwhere

where ( ML_RH_mean < 90.0  .and. THW > 17.0 )
 inver_seg8 = '.RHm_90-.x/E'
 inver_fog1 = 3.0
endwhere

 ! the next 2 ID's are needed for UPSLOPE flow
where ( (ML_RH_mean >= 85.0 .and. ML_RH_mean <= 90.0) .AND. ww1 < -1.0 .and. THW > 17.0 )
 inver_seg8 = '.RHm_85-90'
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! MFC IN MOIST  LAYER: 

where     ( ML_MFC_mean > 0.0 )
 inver_seg9 = '.MFC+'
elsewhere ( ML_MFC_mean <= 0.0 )
 inver_seg9 = '.MFC-'
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!   INV_tdiff is temp difference top-bottom .. it is this that determines the strength of an inversion. 
! UPSLOPE FOG/ST RULES (DOWNSLOPE FLOW WAS TAKEN CARE OF ABOVE):

! (1) STABLE UPSLOPE FLOW: (these rules are independent of RB)

tmp = 0
where (  INV_tdiff >= tdiff_compare .AND. ww1 < -1.0 )
 tmp = 1    
endwhere

where ( tmp == 1 .AND.  ML_RH_mean > 90.0  .AND. index(inver_seg4, '.p.OL+') > 0 )
 inver_fog1 = 5.0
 inver_seg10 = '.f/E'
endwhere

where (  tmp == 1 .AND. (index(inver_seg8,'.RHm_85-90') > 0 .OR. index(inver_seg8,'.RHm_90+') > 0 )  .AND. index(inver_seg9,'.MFC+') > 0 .AND. index(inver_seg4, '.p.OL+') > 0 ) 
 inver_fog1 = 5.0
 inver_seg10 = '.f/E'
endwhere

! (2) UNSTABLE UPSLOPE FLOW:

where ( tmp == 1 .AND. ML_RH_mean > 90.0  .AND. index(inver_seg4, '.p.OL-') > 0 )
 inver_fog1 = 4.0
 inver_seg10 = '.t/E'
endwhere

where ( tmp == 1 .AND. (index(inver_seg8,'.RHm_85-90') > 0 .OR. index(inver_seg8,'.RHm_90+') > 0 ) .AND. index(inver_seg9,'.MFC+') > 0 .AND. index(inver_seg4, '.p.OL-') > 0 ) 
 inver_fog1 = 4.0
 inver_seg10 = '.t/E'
endwhere

where ( tmp == 1 .AND. ( index(inver_seg8,'.RHm_85-90') > 0 .OR. index(inver_seg8,'.RHm_90+') > 0 ) .AND. index(inver_seg9,'.MFC-') > 0 .AND. index(inver_seg4, '.p.OL-') > 0 ) 
 inver_fog1 = 3.0
 inver_seg10 = '.x/E'
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! NEUTRAL VERTICAL MOTION RULES FOR ALL POINTS

! RH 90-97 and MFC < 0

where ( INV_tdiff > tdiff_compare .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) .AND. &
      index(inver_seg8,'.RHm_90-97') > 0 .AND. index(inver_seg9,'.MFC-') > 0 )  
   inver_fog1 = 3.0
   inver_seg10 = '.x/E'
endwhere



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! NEUTRAL VERTICAL MOTION RULES FOR LAND, OPEN WATER, SEA ICE, AND COASTAL POINTS
!  FOR THE REMAINDER OF POINTS "RB" checks are made to separate fog from stratus)
tmp = 0

where (  INV_tdiff > tdiff_compare .AND. ( ww1 >= -1.0 .and. ww1 <= 1.0) .AND. &
         ( index(inver_seg8,'.RHm_97+') > 0 .OR. ( index(inver_seg8,'.RHm_90-97') > 0 .AND. index(inver_seg9,'.MFC+') > 0 ) ) )
 tmp = 1
endwhere

! g1 and i1 rules
where ( tmp == 1  .AND. RB >= RBthLd .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND. I0 < TD1-3.0) .OR.  &
                                           ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND. I7 < TD1-3.0) ) )
   inver_fog1 = 5.0
  inver_seg10 =   '.g1.rbg1+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthLd .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND. I0 < TD1-3.0) .OR.  &
                                          ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND. I7 < TD1-3.0) ) )
  inver_fog1 = 4.0
 inver_seg10 = '.g1.rbg1-.t/E'
endwhere


! g2 and i2 rules
where ( tmp == 1  .AND. RB >= RBthL .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND.  (I0 >= TD1-3.0 .AND. I0 <= TD1+3.0) ) .OR.  &
                                           ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND.  (I7 >= TD1-3.0 .AND. I7 <= TD1+3.0) ) ) )
     inver_fog1 = 5.0
   inver_seg10 = '.g2.rbg2+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthL .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND.  (I0 >= TD1-3.0 .AND. I0 <= TD1+3.0) ) .OR.  &
                                          ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND.  (I7 >= TD1-3.0 .AND. I7 <= TD1+3.0) ) ) )
    inver_fog1 = 4.0
   inver_seg10 = '.g2.rbg2-.t/E'
endwhere


! g3 and i3 rules
where ( tmp == 1  .AND. RB >= RBthLi .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND. I0 > TD1+3.0) .OR.  &
                                           ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND. I7 > TD1+3.0) ) )
    inver_fog1 = 5.0
 inver_seg10 =   '.g3.rbg3+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthLi .AND. ( ( (index(inver_seg1,'1.1') > 0 .OR.  index(inver_seg1,'1.4') > 0 ) .AND. I0 > TD1+3.0) .OR.  &
                                          ( (index(inver_seg1,'1.2') > 0 .OR.  index(inver_seg1,'1.3') > 0 ) .AND. I7 > TD1+3.0) ) )
    inver_fog1 = 4.0
 inver_seg10 =   '.g3.rbg3-.t/E'
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!! LIQUID POINTS : open water or coastal points with open water and offshore flow
! when making path ID's use inver_seg1, inver_seg3, ... (don't need inver_seg2)
 

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! NEUTRAL VERTICAL MOTION, ALL POINTS, : 2.1 and 2.2
! "tmp" here is the same as already defined above for land and coast points

! s1 rule
where ( tmp == 1  .AND. RB >= RBthMd .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1 > TM + 2.0 ) )
   inver_fog1 = 5.0
  inver_seg10 =   '.s1.rbs1+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthMd .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1 > TM + 2.0 ) )
   inver_fog1 = 4.0
  inver_seg10 =   '.s1.rbs1-.t/E'
endwhere

! s2 rule
where ( tmp == 1  .AND. RB >= RBthM .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1  >= TM .and. TD1 <= TM + 2.0 ) )
   inver_fog1 = 5.0
  inver_seg10 =   '.s2.rbs2+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthM .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1  >= TM .and. TD1 <= TM + 2.0 ) )
   inver_fog1 = 4.0
  inver_seg10 =   '.s2.rbs2-.t/E'
endwhere

! s3 rule
where ( tmp == 1  .AND. RB >= RBthMi .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1 < TM ) )
   inver_fog1 = 5.0
  inver_seg10 =   '.s3.rbs3+.f/E'
endwhere

where ( tmp == 1  .AND. RB < RBthMi .AND. ( (index(inver_seg1,'2.1') > 0 .OR.  index(inver_seg1,'2.2') > 0 ) .AND. TD1 < TM ) )
   inver_fog1 = 4.0
  inver_seg10 =   '.s3.rbs3-.f/E'
endwhere


! set Garry's constant c2
inver_c2 = 50.0
where ( sftp == 3.0 .or. sftp == 6.0)
 inver_c2 = 100.0
endwhere


!----------------------------------------------
! This section was a first attempt at accounting for inversion fog overforecasting in cold or cool airmasses.
! It was removed since it did not work well
! See the next section below for a new set of rules designed to account for this
! for cold airmasses - T < -10 - no F/ST if too dry or if low level divergence 
! for cool airmasses - T >= 0. and %T <= -10.  ... no F/ST if too dry  
! typical small value of divergence/convergence is -5.0*10**-5
!
!where ( THW <= 0.0  .and.  ML_RH_mean < 90.0 )
!where ( (THW <= -10.0  .and.  ( ML_RH_mean < 89.0  .or.  div_gemgrid  >= 0.0 ) ) .or. ( THW <= 0. .and. THW > -10. .and. ML_RH_mean < 89. ) ) 
! inver_seg8 = '.RHm_90-.x/E'
! inver_fog1 = 3.0
!endwhere
!---------------------------------------------


!---------------------------------------------
! Nov 26, 2010 - Garry notes that the invervion fog routine is giving too much fog in cold airmasses
! 'Cold' is around T <= -8C - this is roughly consistent with a transition to mostly ice crystal fog rather than liquid fog
! It seems that it is 'harder' to get ice crystal fogs at colder temperatures than it is to get liquid fogs
! We recognized this before when first developing the rules - our attempt to account for this is in the section immediately above
! We removed that section probably because we noticed some situations in which they removed too much fog
! Here is another attempt to create appropriate rules, after looking at a bunch of cases at the end of Nov, 2010
! The rule is that if the TT1 is cold ( <= -8 ) then we forecast inversion fog only if RH2 >= 90  OR  QC2 >= .000016 .
! where (TT1 <= -8.0  .and.  ( RH2 < 85.  .or.  QC2  .lt. 0.000016 ) )
! Dec 2 2010 - the rule in the above line proved too restrictive in today's case over the Prairies, particularly SK and ND.
! Looks like we should take advantage of the mean RH in the mixed layer for inversion fog, so the modified rule is as below
! It states that there is no inversion fog is that mean RH is too dry.  
!
where (TT1 <= -8.0 .and. ( (gz1 <= 1000. .and. ML_RH_mean < 90.) .or. (gz1 > 1000. .and. ML_RH_mean < 94. ) ) )
 inver_seg8 = '.RHm_90-.x/E'
 inver_fog1 = 3.0
endwhere
!----------------------------------------------------

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!! INVERSION FOG FORMED FROM RADIATIONAL COOLING OF STRATUS TOPS W/O PRECIP OR FROM RAIN MOISTENING A ST LAYER NEAR THE GROUND
!!!!! AND CAUSING THE CLOUD BASE TO LOWER TO THE GDOUND

do i = 1,ni*nj

  fogval = inver_fog1(i)
  if (fogval == 4.0) then
   call lower_stratus (7, rn6(i),tt(1:7,i),SI(i), inver_seg11(i), inver_fog1(i))
 endif

enddo
 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! calculate thetaW difference from prev afternoon so can write it out 

allocate ( thW_diff_aft(ni*nj), thW_diff_prev6(ni*nj), stat=err)

thW_diff_aft   = thW - aft_thW
thW_diff_prev6 = thW - thW_prev6

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! COLD FRONT STRATUS
! FRONTAL STRATUS (WARM OR COLD)
 cfst = 0.0

where ( (ML_TA_mean <= -0.4 .OR. vdotgradhu >= 0.0005) .AND. RT >=1.0 .AND. tt1 >= -10.0 ) cfst = 4.0

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! "SATURATED" LAYER-NEAR-THE-SURFACE-FOG

lowlvlsat_fog = 3.0

do i=1,ni*nj

if (es(1,i) < 0.125 .and. TT(1,i) - TT(2,i) < 0.4 .and.  TT(2,i) - TT(3,i) < 0.8 ) then
!if (es(1,i) < 0.125) then
  lowlvlsat_fog(i) = 5.0 
  cycle
endif

if ( es(2,i) < es(1,i) .and. es(2,i) < 0.125 .and. TT(1,i) - TT(2,i) < 0.4 .and.  TT(2,i) - TT(3,i) < 0.8 ) then
  lowlvlsat_fog(i) = 5.0 
  cycle
endif

if ( es(3,i) < es(2,i) .and. es(3,i) < 0.125  ) then
  lowlvlsat_fog(i) = 4.0 
  cycle
endif

if ( es(4,i) < es(3,i) .and. es(4,i) < 0.125 ) then
  lowlvlsat_fog(i) = 4.0 
  cycle
endif

if ( es(5,i) < es(4,i) .and. es(5,i) < 0.125 ) then
  lowlvlsat_fog(i) = 4.0 
  cycle
endif

enddo


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! visR rules

pt5sm_to_km = 0.5/0.62137
onesm_to_km = 2.0 * 0.5/0.62137 !!! we had 4.0 * 0.5, but changed it 03 Aug in a mod to 2.0 * 0.5
twosm_to_km = 4.0 * 0.5/0.62137
threesm_to_km = 6.0 *0.5/0.62137
 
visr_FST = 0.0

! this section is new (Nov 26, 2010) - it removes the special rules of the section above, and uses a calculated visibility of 3sm or
! less over land as input to VISR

! tmp_land will be for land  areas

tmp_land = 0
  where ( index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0  .OR. index(seg2_1,'1.3') > 0 .OR. &
          index(seg2_1,'2.2') > 0 .OR. index(seg2_1,'2.2p') > 0 .OR. index(seg2_1,'2.2np') > 0  )
    tmp_land = 1
  endwhere

! tmp_conds is for the vis_rh calculation for n sm or less (n could be various values)

tmp_conds = 0

 where ( vis_rh <= pt5sm_to_km )
   tmp_conds = 1
 endwhere
 
! the next commands assign fog or stratus to land points

tmp = 0
  where ( tmp_land == 1 .and. tmp_conds == 1 )
! where ( tmp_land == 1 .and. tmp_conds == 1  .AND. SDNO /= 2.0  )
     tmp= 1
     visr_FST = 5.0
  endwhere

where (tmp == 1 .AND. RB < RBthL )
   visr_FST = 4.0
endwhere

! marine (as opposed to the land in the tmp_land variable above:

where ( (index(seg2_1,'2.2') > 0 .OR.  index(seg2_1,'2.1') > 0)  .AND. vis_rh <= pt5sm_to_km ) visr_FST = 5.0

where ( index(seg2_1,'2.2') > 0 .AND. vis_rh <= pt5sm_to_km .AND. RB < RBthL )
   visr_FST = 4.0
endwhere

where ( index(seg2_1,'2.1') > 0 .AND. vis_rh <= pt5sm_to_km .AND. RB < RBthM )
   visr_FST = 4.0
endwhere


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! add the solar and IR flux at the ground for this hour
AIAS = CHAS + CHAI

          ! SOLID SURFACES
tmp = 0
where ( index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 )
 tmp= 1
endwhere

! additional csrad rule based on AIAS and RH2 (may work for some of the E coast rad'n F cases we missed)
where ( tmp == 1 .and. AIAS <= -250000.  .and.  RH2 >= 94.)  
 csrad = 5.0
! seg2_3 = '.rh.lt.95.x/E'
endwhere 

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! NEW QCRH variable suggested by GT 20 Dec 2010 to cover fog missed by all other rules in Montreal area morning of 20 Dec 2010

QCRH = 0.0
where (QC2 >= 0.000016 .and. RH2 >= 92.0 .and. THW >= -6.0 ) 
 QCRH = 1.0
 QC_fog = 5.0
endwhere

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! INVERSION TYPE-2 FOG
! look for layer starting at level 2 up to 1300 m AGL where >= 7 out of 10 levels have T-Td <=1.3 (is ~90% RH)

inver_fog2 = 0.0

do i=1,ni*nj
 nlvls = 0
 do k = 2, 16 
  htAGL= gz(k,i) - GZ(1,I)
  if (htAGL > htAGL_thresh) exit
  levexit = k
  if (es(k,i) <= esINV_thresh) nlvls = nlvls + 1
 enddo
 if ( float(nlvls)/float(levexit) >= INVfrac_thresh ) inver_fog2(i) = 4.0 
enddo

!------------------------------------------------
!new section Dec 24, 2010 to be checked by Bill

tmp = 0
where ( (index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0 ))
  tmp = 1
endwhere

! change ST to F for land points where  RB >=  RBthL , the basic land threshold
where ( tmp == 1  .and.  inver_fog2 == 4.0  .and.  RB >= RBthL )
  inver_fog2 = 5.0
endwhere

tmp = 0
where ( index(seg2_1,'2.1') > 0 .OR. index(seg2_1,'2.2') > 0 )
  tmp = 1
endwhere

! change ST to F for marine points where  RB >=  RBthM , the basic land threshold
where ( tmp == 1  .and.  inver_fog2 == 4.0  .and.  RB >= RBthM )
  inver_fog2 = 5.0
endwhere

!---------------end new section-----------------


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!! INVERSION FOG FORMED FROM RADIATIONAL COOLING OF STRATUS TOPS W/O PRECIP OR FROM RAIN MOISTENING A ST LAYER NEAR THE GROUND
!!!!! AND CAUSING THE CLOUD BASE TO LOWER TO THE GDOUND

do i = 1,ni*nj

  fogval = inver_fog2(i)
  if (fogval == 4.0) then
   call lower_stratus (7, rn6(i),tt(1:7,i),SI(i), inver_seg11(i), inver_fog2(i))
 endif

enddo
 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! MAKE COMBINED FORECAST

combined_fcst_RB = 0.0

do i = 1,ni*nj

 comb(1) = ups_fog3_allsolar(i)
 comb(2) = advec_fog3(i)
 comb(3) = inver_fog1(i)
 comb(4) = csrad(i)
 comb(5) = cfst(i)
 comb(6) = visr_FST(i)
 comb(7) = arctic_sea_smoke(i)
 comb(8) = lowlvlsat_fog(i)
 comb(9) = qc_fog(i) ! this is written out as QCRH
 comb(10) = inver_fog2(i)
 combined_fcst_RB(i) = maxval(comb)

! define areas where fog is most probable, through a final RB check for RB > upper thresholds for land and water and coast

! Use a final threshold of the fog probable area of 0.25 over solid surface areas

!where ( index(seg2_1, '2.1') > 0  .or.  index(seg2_1, '2.2') > 0 )
! tmp = 1
!endwhere

! Use a final threshold for the fog probable area of 0.10 over marine areas or coastal areas
!IF ( combined_fcst_RB(i) = 5.0   .and.   RB(i) > 0.10  .and. tmp = 1 ) combined_fcst_RB(i) = 6.0

enddo

! Use a final threshold of the fog probable area of 0.25 over solid surface areas

where ( ( index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.2') > 0 .OR. index(seg2_1,'1.3') > 0  .OR. index(seg2_1,'1.4') > 0 ) &
         .and.  combined_fcst_RB == 5.0   .and.   RB > 0.25 )
   combined_fcst_RB = 6.0
endwhere

! Use a final threshold for the fog probable area of 0.02 over marine areas or coastal areas

where ( ( index(seg2_1, '2.1') > 0  .or.  index(seg2_1, '2.2') > 0 ) .and. combined_fcst_RB == 5.0  .and.  RB > 0.02 ) 
   combined_fcst_RB = 6.0
endwhere 	 

!! DO THIS PATCH LATER ... NEED ARRAYS DONE HERE:  combined_fcst_RB, ML_RH_mean, cx, dcx, tmp, lats, lons
!! WRITE combined_fcst_RB, cx, dcx, tmp TO tmp_fcst_file, ... 
!! in next FORTRAN program GET  ML_RH_mean FROM INITIAL FCST FILE WRITTEN HERE, GET lats, lons FROM SAME $progfile you read here
!! in fogstratus_10km_B.ftn90 you will do the patch below and write the final output of combined_fcst_RB to the final fcst_file
 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! DO GARRY'S MORNING FOG EXTENSION PATCH
! CX is converted above to degrees above the horizon ( cx = 90. - acos(cx)* radeg )
! This patch is done for land points only
! Also the extension has the correct RB applied for the given forecast hour, to allow changes in the balance between F and ST (e.g a fog area extended forward in
! time will retain its shape, but the points could change to ST points, depending on the RB values from hour to hour)

tmp = 0

!! BUG FIX 29 July 2013: don't do the patch over icey or ice-covered sea (it clear ST/FG in ice-covered Arctic ocean - this is wrong):
! where  (  index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. index(seg2_1,'1.2') > 0  .OR. index(seg2_1,'1.3') > 0 .OR. &
!         index(seg2_1,'2.2') > 0 .OR. index(seg2_1,'2.2p') > 0 .OR. index(seg2_1,'2.2np') > 0    )
where  (  index(seg2_1,'1.1') > 0 .OR. index(seg2_1,'1.4') > 0 .OR. &
         index(seg2_1,'2.2') > 0 .OR. index(seg2_1,'2.2p') > 0 .OR. index(seg2_1,'2.2np') > 0 )
  tmp= 1
endwhere

! where (tmp == 1 .AND. RB < RBthL .AND. com1_phrm1 > 3.0) com1_phrm1 = 4.0

! where (tmp == 1 .AND. RB >= RBthL .AND. com1_phrm1 > 3.0) com1_phrm1 = 5.0

! where (tmp == 1 .AND. RB >= RBthL .AND. com1_phrm1 > 3.0) com1_phrm1 = 6.0

!!! OLD, DON'T DO: where ( dopatch=='y' .and. lats < 50.0 .and. lons > 264.0 .and. cx >= 5.7392 .and. cx <= 30.0 .and. dcx > 0.0 &
!!!                        .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1

!for higher values of ML_RH_mean, extend the forecast more (up to 35 deg sun angle above horizon,or the max if less than 35 deg)  

! where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ML_RH_mean >= 97.5 .and. cx <= 35.0 .and. dcx > 0.0    &
!         .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1   

! for lower values of ML_RH_mean, or for zero values (corresponding to no inversion), extend the forecast less (up to 25 deg sun angle above the horizon,
!    or the max if less than 25 deg)

! where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ( ML_RH_mean < 92.5 .OR. ML_RH_mean == 0.0) .and. cx <= 25.0 .and. & 
!         dcx > 0.0 .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1
	
!for intermediate values of ML_RH_mean, extend the forecast the same way as originally (up to 30 deg sun angle above horizon, 
!    or the max if less than 25 deg)  

! where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ( ML_RH_mean >= 92.5 .and. ML_RH_mean < 97.5 ) .and. cx <= 30.0 .and. dcx > 0.0    &
!         .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1 	


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
 call ecr_tmp(unit1, unit7, liste1_elem, ni, nj, nk, combined_fcst_RB, cx, dcx, tmp, lats, lons)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

write_stuff=0

if (write_stuff==1) then

!!!!!!! WRITE OUT INFO AT EACH GRID POINT (very good tactic for debungling the code)

!####### CJM edit - comment out write stmt - causing problems with compile due to line continuations

! do n= 1,ni*nj
!   write(6,'("FINAL: n=",i6,", ig=",i4,", jg=",i4, ", seg2_1=",a, ", seg2_2=",a,", seg2_3=",a, ", seg2_4=",a,", seg2_5=",a, ", hu3m2=", g12.5, ",  HUGR =",f7.1,", HUAB =",f5.1,/, &
!   ", arctic_ss=",f7.1,", iedge1=",f7.1,", ice_fog=",f7.1,", qc2=",g14.4,", vis_rh=",f7.1,", vis_Nd1=", g14.4,/,"   TT1,TX5,thW,aft_thW,thW_prev6=",5g13.3,/, &
!   ", td2=",f7.1,", tt2=",f7.1, "  , td1=",f7.1,", TD1mI0=",f7.1,", TD1mI7=",f7.1,", TM=",f7.1,", rh2=",f7.1,", rh2_ice=",f7.1,", IXFG=",f7.1,", RB=",f7.1, ", OL=",f7.1,", ww1=",g13.4, &
!   ", MG=",f7.1, ", LG=",f7.1,", SD=",f7.4, ", SDNO=",f7.1, ", -VDOTGRADMG=",f7.1, /, & 
!   "  , ups_fog2=",f7.1,", seg2_1=",a, ", seg2_2=",a,", seg2_3=",a,", I0=",f7.1,", I7=",f7.1,", liquidI1=",f7.1,", liquidI3=",f7.1,", I4=",f7.1, /, &
!   "  , advec_fog2=",f7.1, ", advec_seg2_1=",a,", advec_seg2_2=",a,", advec_seg2_3=",a,", advec_seg2_4=",a,/, & 
!   "  , (index(seg2_1,''''1.1'''')=",i2,", index(seg2_1,''''1.4''''=",i2,", index(seg2_1,''''1.2'''')=",i2, /,&
!   "  , ups_fog3=",f7.1,", advec_fog3=",f7.1,", seg2_5=",a,", advec_seg5=",a)') &
!   n, ig(n), jg(n), trim(seg2_1(n)), trim(seg2_2(n)), trim(seg2_3(n)), trim(seg2_4(n)), trim(seg2_5(n)), hu3m2(n), HUGR(n), HUAB(n), &
!   arctic_sea_smoke(n), iedge1(n), ice_fog(n), qc2(n), vis_rh(n), vis_Nd1(n), tt1(n), tx5(n), thW(n), aft_thW(n), thW_prev6(n), &
!   td2(n), tt2(n), td1(n), td1mi0(n), td1mi7(n), TM(n), rh2(n), rh2_ice(n), IXFG(n), RB(n), OL(n), ww1(n), MG(n), LG(n),SD(n),SDNO(n), -VDOTGRADMG(n), &
!   ups_fog2(n), trim(seg2_1(n)), trim(seg2_2(n)),trim(seg2_3(n)), I0(n), I7(n), liquidI1(n), liquidI3(n), I4(n), advec_fog2(n), &
!   trim(advec_seg2_1(n)), trim(advec_seg2_2(n)), trim(advec_seg2_3(n)), trim(advec_seg2_4(n)), index(seg2_1(n),'1.1'), index(seg2_1(n),'1.4'),  &
!   index(seg2_1(n),'1.2'), ups_fog3(n), advec_fog3(n),  trim(seg2_5(n)), trim(advec_seg2_5(n))
 
!   write(6,'("  inver_fog1=",f5.1,", inver_seg1=",a,", inver_seg2=",a,", inver_seg3=",a,", inver_seg4=",a,", inver_seg5=",a,", inver_seg6=",a,", inver_seg7=",a,& 
!            ", inver_seg8=",a,/,", inver_seg9=",a,", inver_seg10=",a,", inver_seg11=",a, /,  &
!             "  , H=",f7.1, ", eta_ML=",I3,", etaINVbot=",i3,", etaINV_top=",i3, ", INV_tdiff=",f7.1,", tdiff_compare=",f4.1,",INV_bot_ht=",f7.1, ", INV_depth=",f7.1, ", ML_MFC_mean=",g13.4, ", ML_RH_mean=",f7.1,/, &
!             ", MLx=",i3, ", sknt=",f7.1,", sftp=",f7.1,", inver_c2=",f4.0,", dpn1=",f8.2,", lowlvlsat_fog=",f4.0,", cx=",f8.4, ", dcx=",f5.2,", AI=",f8.4, ", AS=",f5.2 ", AIAS=",f5.2 )') &
!      inver_fog1(n),trim(inver_seg1(n)),trim(inver_seg2(n)),trim(inver_seg3(n)),trim(inver_seg4(n)),trim(inver_seg5(n)),trim(inver_seg6(n)),trim(inver_seg7(n)),trim(inver_seg8(n)), &
!      trim(inver_seg9(n)),trim(inver_seg10(n)), trim(inver_seg11(n)), H(n), eta_ML(n), eta_INVbot(n), eta_INVtop(n), &
!      INV_tdiff(n), tdiff_compare(n), INV_bot_ht(n), INV_depth(n), ML_MFC_mean(n), ML_RH_mean(n), MLx(n), sknt(n), inver_c2(n), sftp(n), dpn1(n), lowlvlsat_fog(n), cx(n), dcx(n), CHAI(n), CHAS(n), AIAS(n)

!   write(6,'("  combined_fcst_RB=",f7.0)') combined_fcst_RB(n)
   
 
! enddo

write(6,*)
write(6,*)'DIAGNOSTICS CURRENTLY COMMENTED OUT!'
write(6,*)

endif

write(6,'("I AM HERE 6")')
call flush(6)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!





!#####################  NEW VARIABLES OUTPUT FOR CART ANALYSIS/FORECAST  #################

 call bulk_Ri32(ni,nj,neta,uu,vv,hu,gz,tt,px,rb32)
 call hydrolapse(ni,nj,neta,tt,es,hl14)
 call llwind(ni,nj,neta,uu,vv,llw)
 call huadv(ni,nj,neta,eta_ML,uu,vv,ml_huadv,ij_count)
     
 uv2 = uv(2,:)



!#####################  NEW CART VARIABLES APPEAR AT END  #################

 call ecr (progtime, unit1, unit6, liste1_elem, neta, ni, nj, nk, &
  advec_fog2, advec_fog3, ups_fog2, ups_fog3, lowlvlsat_fog, &
  HUGR, HUAB, ice_fog, arctic_sea_smoke, RB, & 
  mg, gradmg, vdotgradmg,  vdotgradlg, vdotgradhu,  vdotgradtm, SCL1, SCL2, qc2, tt1, tt2K-degC_toK, td1, td2, &
  rh1, rh2, rh1_ice, rh2_ice, hu_995,hu3m2, Nd_default, Nd_1, vis_rh, vis_Nd1, vis_Nd2, td1mi0, td1mi7, RR, RT, RN6, RS, tx, tx1, tx2, tx3, tx4, tx5, &
  SI, SD, qc2_gm_per_m3, tt_lt_tx5, SDNO, ups_fog3_allsolar, &
  pn, dpn1, iedge1, thW, thW_diff_aft, thW_diff_prev6, es1, es2, tt_td_dif1, tt_td_dif2, tt_td_dif3, i0, i1, i3, i4, i7, glacier, lg, H, &
  inversion, ML_MFC_mean, MFC2, ML_RH_mean, ML_TA_mean, INV_tdiff, INV_bot_ht, INV_depth, inver_fog1, combined_fcst_RB, csrad, sifv, visr_FST, IXFG, &
  FV, UV1, WW_ML_top, CFST, div_gemgrid, TM, mxaft_sun_angle, AIAS, QCRH, INVER_FOG2, rb32, hl14, llw, ml_huadv, MLdep, uu2, vv2, uv2, ww1, fs, nt, &
  eta_INVtop, eta_INVbot, eta_ML, CX, OL, lats, lons)


 err=fstfrm(unit1)
 err=fstfrm(unit2)
 err=fstfrm(unit3)
 err=fstfrm(unit4)
 err=fstfrm(unit6)
 err=fstfrm(unit7)
 
 close (unit=unit5)
  
!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

CONTAINS 

  subroutine assign_constants(m_to_ft, ft_to_m, m_to_mm, pi, rad, rad_deg, rd, rv, cp, kappa, p0, grav, &
                              nm_to_mtr, kt_to_mps, degC_toK,  mps_to_mmphr)

! assign values for constants

  implicit none
  real  :: m_to_ft, ft_to_m, m_to_mm, pi, rad, rad_deg, rd, rv, cp, kappa, p0, grav, &
            nm_to_mtr, kt_to_mps, degC_toK, mps_to_mmphr

  m_to_ft = 3.2808
  ft_to_m = 1./3.2808
  m_to_mm = 1.0E3 
 
  pi=3.141592653589793
  rad=pi/180.
  rad_deg = 180./pi

  rd=0.28704
  rv= 1.6078 *Rd ! Rv=1.6078* Rd
  cp=1.00488 ! 
  kappa=rd/cp
  p0=1000.    ! mb (hPa)
 
  grav=9.80665 ! gravity, meter per sec-2
  nm_to_mtr=1852.    ! nautical miles to meters
  kt_to_mps= 1852./3600.

  degC_toK = 273.16

  mps_to_mmphr= 3.6E6  ! meters per sec to mm per hour (for precip rate): 1 meter = 10**3 mm, 1 sec = 1/(3600*10**3 hr)

  return

  end subroutine assign_constants

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12


     subroutine open(unit1, unit2, unit3, unit4, unit5, unit8)
  
     implicit none

     integer, parameter :: ncle=6

     character (len=128), dimension(ncle) ::  def1, val, cles 

     integer :: npos, unit1, unit2, unit3, unit4, unit5, unit8, key, ni, nj

     integer :: wkoffit,fnom,fstouv,fstinf

     cles = (/'prog.','aftn.', 'back.','naml.','outt.','otmp.'/)
     def1 = (/'undef','undef','undef','undef','undef','undef'/)
      val = (/'undef','undef','undef','undef','undef','undef'/)

     unit1=1   
     unit2=2
     unit3=3
     unit4=4
     unit5=9
     unit8=8

!     print*, 'subroutine open was called'      

!     * process parameters on the caller control card 
     npos = 1
     call ccard ( cles, def1, val, ncle, npos )
     write(6,*) 'keys should go into val (not def1) when program is working right: def1=',def1, 'val=',val

     if(val(1).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key -prog $prog_file (see script calc_fog for name of $prog_file)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Current runs prog data is on unit : ",i2," => ",a)') unit1,val(1)
     endif
 
     if(val(2).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key -aftn $aftn_prog (see script calc_fog for name of $aftnoon_day_prog)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Previous day prog data for getting max TD is on unit : ",i2," => ",a)') unit2,val(2)
     endif

    if(val(3).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key -back $back_prog (see script calc_fog for name of $back_prog)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Back hour prog data will be on unit : ",i2," => ",a)') unit3,val(3)
     endif

    if(val(4).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key -out $naml (see script calc_fog for name of $naml)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Fog and Vis output data will be on unit : ",i2," => ",a)') unit8,val(4)
     endif

    if(val(5).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key -out $outfile (see script calc_fog for name of $outfile)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Fog and Vis output data will be on unit : ",i2," => ",a)') unit4,val(5)
     endif

    if(val(6).eq.'undef')then
        print*,'=============================================================================='
        print*,'You must use key like -otmp $tmpfile (see script calc_fog for name of $outfile)'
        print*,'=============================================================================='
        call exit(1)
     else
        print*,'=============================================================================='
        write(6,'("Temporary output data will be on unit : ",i2," => ",a)') unit5,val(6)
     endif

      key=fnom(unit1,'+'//val(1),'RND',0)         
      key=fstouv(unit1,'RND')
      key=fnom(unit2,'+'//val(2),'RND',0)         
      key=fstouv(unit2,'RND')
      key=fnom(unit3,'+'//val(3),'RND',0)         
      key=fstouv(unit3,'RND')
      key=fnom(unit4,'+'//val(5),'RND',0)         
      key=fstouv(unit4,'RND')
      key=fnom(unit5,'+'//val(6),'RND',0)         
      key=fstouv(unit5,'RND')

      open(unit8,file=val(4),status='OLD')


     print *, 'leaving sub. open ... files were successfully opened'

    return

      end subroutine open

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

 subroutine getdim(unit1,ni,nj,nk,liste1_elem,liste1,nneta,etalevs) 

      implicit none

      integer :: n, nneta, neta, unit1, unit2, liste1_elem
      integer, dimension(nneta) :: etalevs
      integer, dimension(liste1_elem) :: liste1, hetalevs

! standard variable names needed for working with fst files
     integer dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
             swa,lng,dltf,ubc,extra1,extra2,extra3
 
      integer fstprm, fstinl

      character (len=12) :: etiket
      character  (len=4) :: nomvar
      character  (len=2) :: typvar
      character  (len=1) :: grtyp 

!     print*, 'subroutine get_dim was called'      

! generic call to fstinl
      key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','GZ',liste1,neta,liste1_elem)
      if(neta.lt.1)then
         print*,'Cannot find any "GZ" record in unit1 input file .. check your input records : '
         call exit(6)
      else
         print*,'Number of levels found by calling fstinl=',neta
      endif

      write(6,'("! find values of eta levels found by calling fstinl:")')
      do n=1,neta
       key=fstprm(liste1(n),dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
           ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3,           &
           ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)
       hetalevs(n)=ip1
       write(6,'("n=",i3,", etalevel(n)=",i8)') n, hetalevs(n)
      enddo

      write(6,'("! values of eta levels read in from MAIN:")')
      do n=1,nneta
       write(6,'("n=",i3,", vertical level=",i8)') n, etalevs(n)
      enddo

!!!!
! don't need similar info for aftn_prog and backhr_prog files, since ip2 values were in with NAMELIST as aftnoonhr, backhr

      return

      end subroutine getdim

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

 subroutine get_rec ( progtime, gz,tt,es,hu,uu,vv,uv,wd,px,qc2,ww,pn,dpn1,rn6,rt,rr,si,OL,sd,i0,i1,i3,i4,i7,i9,H,tm,lg,mg,cx,rb,glacier, &
              lats, lons, fv, dcx,  chai, chas, com1_phrm1, dopatch, &
              tt_prev6, es_prev6, px_prev6, prev6_hr, prev6_lev, fs, nt,        &
              unit1, unit2, nni,nnj,neta,etalevs,aft_lev      , &
              unit3, aftnoon_tt,aftnoon_es,aftnoon_px,aftnoon_cx,maxaft,aftnoonhr, & 
              unit4, back_cx,back_tt,back_es,back_px,maxback,backhr, ig,jg,ij_count )


     implicit none 

     integer :: ierr, nhours, datev, neta, aft_lev, progtime, prev6_lev, prev6_hr
     integer :: i, n, unit1, unit2, unit3, unit4, maxaft, maxback, ipn, nni, nnj

!     integer, dimension(2) :: ip_val = (/93423264,95366840/)
     integer, dimension(2) :: ip_val = (/12000,11950/)

     integer, dimension(3) :: QDlev= (/95369337,95361878,95350439/)

     integer, dimension (maxaft)  :: aftnoonhr     
     integer, dimension (maxback) :: backhr     

     integer, dimension(neta) :: etalevs

     integer :: dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
                swa,lng,dltf,ubc,extra1,extra2,extra3
 
     integer :: fstprm, fstlir

     integer, dimension(nni*nnj) :: ig, jg
     integer, dimension(nni,nnj) :: ij_count

     character (len=12) :: etiket
     character  (len=4) :: nomvar
     character  (len=2) :: typvar
     character  (len=1) :: grtyp, dopatch 

     real, dimension (neta,nni*nnj) :: gz, tt, es, hu, uu, vv, uv, wd, px, ww

     real, dimension (prev6_lev,nni*nnj) :: tt_prev6, es_prev6, px_prev6

     real, dimension (nni*nnj) :: qc2, pn, dpn1, rn6, rt, rr, si, OL, sd, i0,i1,i3,i4,i7,i9, H, dcx, com1_phrm1
     
     real, dimension (nni*nnj,3) :: qd

     real, dimension (nni*nnj) :: tm, lg, mg , cx, rb, glacier, lats, lons, fv, temp, chai, chas
 
     real, dimension (maxaft,aft_lev,nni*nnj)  ::  aftnoon_tt, aftnoon_es, aftnoon_px

     real, dimension (maxback,aft_lev,nni*nnj) ::  back_tt, back_es, back_px

     real, dimension (maxback,nni*nnj) ::  back_cx, aftnoon_cx

     
!#######  CART VARIABLES TO BE READ IN THEN OUTPUT
     real, dimension (nni*nnj) :: fs, nt

!     print*, 'subroutine get_rec was called'      

!     ierr=fstprm(liste1,dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
!        ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
!        ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)
     
!     nhours=npas*deet/3600.
!     call incdatr(datev,dstmp,nhours)
     print*, 'from unit 1, datev = ', datev, ', prog hours=', nhours

       ip2 = progtime

       dopatch = 'n'
       com1_phrm1=9999.9

! REMEMBER, ni, nj, nk are OUTPUTS from fstlir (NOT INPUTS)

     do n=1,neta

!       call flush(6)

       ip1=etalevs(n)

       print *, 'reading GZ from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','GZ')
       if(ierr.le.0)go to 200
       gz(n,:)=temp

       print *, 'reading TT from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','TT')
       if(ierr.le.0)go to 200
       tt(n,:)=temp

       print *, 'reading ES from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','ES')
       if(ierr.le.0)go to 200
       es(n,:)=temp

       print *, 'reading HU from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','HU')
       if(ierr.le.0)go to 200
       hu(n,:)=temp

       print *, 'reading UU from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','UU')
       if(ierr.le.0)go to 200
       uu(n,:)=temp

       print *, 'reading VV from unit1, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','VV')
       if(ierr.le.0)go to 200
       vv(n,:)=temp

       call flush(6)

       print *, 'reading UV from unit2, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','UV')
       if(ierr.le.0)go to 200
       uv(n,:)=temp

       print *, 'reading WD from unit2, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','WD')
       if(ierr.le.0)go to 200
       wd(n,:)=temp

       print *, 'reading PX from unit2, at level ', etalevs(n)
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','PX')
       if(ierr.le.0)go to 200
       px(n,:)=temp

       print *, 'reading WW from unit1, at level ', etalevs(n)
       ierr=fstlir(temp,unit1,ni,nj,nk,-1,' ',ip1,-1,-1,' ','WW')
       if(ierr.le.0) go to 200
       ww(n,:)=temp


     enddo

       ip2 = progtime

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!       print *, 'reading QD from unit2
!       ierr=fstlir(qc2(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','QC')
!       if(ierr.le.0)go to 200
! in HRDPS, QD is the equivalent of the QC field ... it is only available in the HRDPS "model" file
! read in QD at first + 2nd level + 3rd level (surface level is not there for QD)
! for ETA LEVELS. 11950 is at 0.9950 sig
! for QD at 11950 id FORTRAN prgm, you could say QD995=QD997 + (0.995000-0.997497)/(0.997497-0.990038)*(QD990-QD997)
! stagrid:   hybrid      eta   :
! 95369337   0.997497 hy 11950
! 95361878   0.990038 hy 
! 95350439   0.978599 hy

       QD=0.0
       DO n=1,2
        ip1=QDlev(n)       
        ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','QD')
        if(ierr.le.0)go to 200
        QD(:,n)=temp
       END DO

       QC2=QD(:,1) + (0.995000-0.997497)/(0.997497-0.990038)*(QD(:,2)-QD(:,1)) 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
 
       ip1=0

       print *, 'reading PN from unit1 at level ', ip1
       ierr=fstlir(pn(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','PN')
       if(ierr.le.0)go to 200

       dpn1 = 0.0

  if (progtime > 1) then !!! dpn1 is not available at t=1hr because there is no t=00 hr prog

        print *, 'reading DPN1 from unit2 at level ', ip1
        ierr=fstlir(dpn1(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','DPN1')
        if(ierr.le.0) go to 200

!!!!!!!!!!!!!!!!!!!!!!!!!
!write(6,'(/," GET_REC, WRITE OUT PN ... DEBUG",/)')
!do ipn=1,ni*nj
! write(6,'("ipn=",i6,", ig(ipn)=",i4,", jg(ipn)=",i4,", PN(ipn)=",f6.1,", DPN(ipn)=",f6.1)') ipn,ig(ipn),jg(ipn),pn(ipn),dpn1(ipn)
!enddo
!write(6,'(/," END, WRITE OUT PN ... DEBUG",/)')
!!!!!!!!!!!!!!!!!!!!!!!!!

!!!!!!!!! DO GARRY'S MORNING PATCH LATER IN A SUBSEQUENT RUN
        ! print *, 'reading COM1 from previous hour from unit1 at level ', ip1
!        ierr=fstlir( com1_phrm1(1),unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','COM1')
!        dopatch='y'
!        if(ierr.le.0) then
!          write(6,'("WARNING: PREVIOUS HOUR COM FORECAST NOT FOUND, DO NOT DO TOTH MORNING FOG PATCH")')
!          dopatch='n'
           ! go to 200
!        endif
  endif

       print *, 'reading RN6 from unit2 at level ', ip1
       ierr=fstlir(RN6(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','RN6') ! RN6 is the 6-hr accumulated rain. call it "RN6" in program
       if(ierr.le.0)go to 200

       print *, 'reading RT from unit1 at level ', ip1
       ierr=fstlir(rt(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','RT')
       if(ierr.le.0)go to 200

       print *, 'reading RB from unit2 at level ', ip1
       ierr=fstlir(rb(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','RB')
       if(ierr.le.0)go to 200

       print *, 'reading RR from unit1 at level ', ip1
       ierr=fstlir(rr(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','RR')
       if(ierr.le.0)go to 200

       print *, 'reading SI from unit1 at level ', ip1
       ierr=fstlir(si(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','SI')
       if(ierr.le.0)go to 200

!!! OL no longer there get IO (inverse monin-obukhov length)  print *, 'reading OL from unit1 at level ', ip1
!       ierr=fstlir(OL(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','OL')
 
       print *, 'reading IO from unit1 at level ', ip1
       ip1=1195
       ierr=fstlir(temp(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','IO')
       if(ierr.le.0)go to 200
       OL=0.0
       where (temp .ne. 0.0) OL=1./temp

       print *, 'reading SD from unit1 at level ', ip1
       ierr=fstlir(sd(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','SD')
       if(ierr.le.0)go to 200

       print *, 'reading FV from unit1 at level ', ip1
       ierr=fstlir(FV(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','FV')
       if(ierr.le.0)go to 200

       ip1=1199
       print *, 'reading I0 from unit1 at level ', ip1
       ierr=fstlir(i0(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I0')
       if(ierr.le.0)go to 200

        print *, 'reading I7 from unit1 at level ', ip1
       ierr=fstlir(i7(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I7')
       if(ierr.le.0)go to 200

        print *, 'reading I9 from unit1 at level ', ip1
       ierr=fstlir(i9(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I9')
       if(ierr.le.0)go to 200

       print *, 'reading I1 from unit1 at level ', ip1
       ierr=fstlir(i1(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I1')
       if(ierr.le.0)go to 200

       ip1=0

       print *, 'reading I3 from unit1 at level ', ip1
       ierr=fstlir(i3(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I3')
       if(ierr.le.0)go to 200

       print *, 'reading I4 from unit1 at level ', ip1
       ierr=fstlir(i4(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','I4')
       if(ierr.le.0)go to 200

        print *, 'reading CX from unit2 at level ', ip1
       ierr=fstlir(cx(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','CX')
       if(ierr.le.0)go to 200

       if (progtime <49) then !!! dcx is not available at t=1hr becasue there is no t=00 hr prog
        print *, 'reading DCX from unit2 at level ', ip1       
         ierr=fstlir(dcx(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','DCX')
         if(ierr.le.0) then
           write(6,'("WARNING: DCX FORECAST NOT FOUND, DO NOT DO TOTH MORNING FOG PATCH")')
           dopatch='n'
           ! go to 200
         endif
       endif

        print *, 'reading CHAS from unit2 at level ', ip1       
         ierr=fstlir(chas(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','CHAS')
         if(ierr.le.0)go to 200

        print *, 'reading CHAS from unit2 at level ', ip1       
         ierr=fstlir(chai(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','CHAI')

!       print *, 'reading H from unit1 at level ', ip1
       ierr=fstlir(H(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','H')
       if(ierr.le.0)go to 200


!#######  VARIABLES FOR CART ANALYSIS  ##########
!  These are just read in then output through subroutine fstecr

         ierr=fstlir(fs(1),unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','FS')
         if(ierr.le.0)go to 200
	 
         ierr=fstlir(nt(1),unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','NT')
         if(ierr.le.0)go to 200	 
	 
!####################################################


       print *, 'reading TM from unit1 at level ', ip1
       ierr=fstlir(tm(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','TM')
       if(ierr.le.0)go to 200

       ip2=0

       print *, 'reading GL from unit2 at level ', ip1
       ierr=fstlir(lg(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','GL')
       if(ierr.le.0)go to 200

       print *, 'reading MG from unit2 at level ', ip1
       ierr=fstlir(mg(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','MG')
       if(ierr.le.0)go to 200

!! AS OF 9 SEP 2016 GLACIER IS NOWHERE TO BE FOUND IN ETA-COORD PROG OR ANAL FILES
glacier=0.0
!       print *, 'reading GLACIER from unit1 at level ', ip1
!       ierr=fstlir(glacier(1),unit1,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','2F')
!       if(ierr.le.0)go to 200

       print *, 'reading GRID LATS from unit2 at level ', ip1
       ierr=fstlir(lats(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','LA')
       if(ierr.le.0)go to 200

       print *, 'reading GRID LONS from unit2 at level ', ip1
       ierr=fstlir(lons(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','LO')
       if(ierr.le.0) go to 200

! read previous 6 hr data. It's at 2  levels defined by "val" 
 
      do i= 1, prev6_lev

       ip1 = ip_val(i)
       ip2 = prev6_hr
!       if ( prev6_hr <=0) ip2 = progtime ! just use the accumulated rainfall that you have in the prog for hr<= 6hrs and use it as "prev6 rainfall"
       if ( prev6_hr <=0) ip2 = 0 ! just use the accumulated rainfall from hr=0 that you have in the prog for hr<= 6hrs and use it as "prev6 rainfall"

       write(6,'("reading TT from unit",i2,", ip1=",i6,", ip2=",i3)')  unit2, ip1, ip2
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','TT')
       if(ierr.le.0) go to 200
       tt_prev6(i,:)=temp

       write(6,'("reading ES from unit",i2,", ip1=",i6,", ip2=",i3)')  unit2, ip1, ip2
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','ES')
       if(ierr.le.0) go to 200
       es_prev6(i,:)=temp

       write(6,'("reading PX from unit",i2,", ip1=",i6,", ip2=",i3)')  unit2, ip1, ip2
       ierr=fstlir(temp(1),unit2,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','PX')
       if(ierr.le.0) go to 200
       px_prev6(i,:)=temp

       enddo


! read "recent afternoon" file:
     
      do n=1,maxaft

       ip2=aftnoonhr(n)

       if (aftnoonhr(n) .eq. 999 .or. aftnoonhr(n) .eq. 0) exit 

       do i=1,aft_lev

       ip1=ip_val(i)

       write(6,'("reading aftnoonhr TT from unit",i2", at time ",i3,", ip1=",i6,", ip2=",i3)') unit3, aftnoonhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit3,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','TT')
       if(ierr.le.0) go to 200
       aftnoon_tt(n,i,:)=temp

       write(6,'("reading aftnoonhr ES from unit",i2,", at time ",i3,", ip1=",i6,", ip2=",i3)') unit3, aftnoonhr(n),ip1, ip2
       ierr=fstlir(temp(1),unit3,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','ES')
       if(ierr.le.0) go to 200
       aftnoon_es(n,i,:)=temp

       write(6,'("reading aftnoonhr PX from unit",i2,", at time ",i3,", ip1=",i6,", ip2=",i3)') unit3, aftnoonhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit3,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','PX')
       if(ierr.le.0) go to 200
       aftnoon_px(n,i,:)=temp

      enddo

       ip1=0
       write(6,'("reading aftnoonhr CX from unit",i2,", at time ",i3,", ip1=",i3,", ip2=",i3)') unit3, aftnoonhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit3,ni,nj,nk,-1,' ',-1,ip2,-1,' ','CX')
       if(ierr.le.0) go to 200
       aftnoon_cx(n,:)=temp

     enddo


! read "backhr" file:
 
      do n=1,maxback

       ip2=backhr(n)

       if (backhr(n) .eq. 999 .or. backhr(n) .eq. 0) exit 

       do i=1,aft_lev  ! aft_lev and "back_lev are always the same value

       ip1=ip_val(i)

       write(6,'("reading backhr TT from unit",i2,", at time ",i3,", ip1=",i6,", ip2=",i3)') unit4, backhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit4,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','TT')
       if(ierr.le.0) go to 200
       back_tt(n,i,:)=temp

       write(6,'("reading  backhr ES from unit",i2,", at time ",i3,", ip1=",i6,", ip2=",i3)') unit4, backhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit4,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','ES')
       if(ierr.le.0) go to 200
       back_es(n,i,:)=temp

       write(6,'("reading  backhr PX from unit",i2,", at time ",i3,", ip1=",i6,", ip2=",i3)') unit4,  backhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit4,ni,nj,nk,-1,' ',ip1,ip2,-1,' ','PX')
       if(ierr.le.0) go to 200
       back_px(n,i,:)=temp

       enddo

       ip1=0
       write(6,'("reading  backhr CX from unit",i2,", at time ",i3,", ip1=",i3,", ip2=",i3)') unit4, backhr(n), ip1, ip2
       ierr=fstlir(temp(1),unit4,ni,nj,nk,-1,' ',-1,ip2,-1,' ','CX')
       if(ierr.le.0) go to 200
       back_cx(n,:)=temp

     enddo

     call flush(6)
    
     write(6,'(" HRDPS prog files successfully read")')
  
     return

 200  print*,'Cannot find field, ip1=', ip1
      print*,'Stopping, call exit(9)'
      call exit(9)

      end subroutine get_rec

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

subroutine thetaW (t_sat,p_sat,p0,tW)

!!! find thetaw of a saturated parcel

!!! uses Bluestein Vol 1 eq. 4.3.112, p. 215 ... ITERATIVE formula .. converges for atmospheric ranges of thetaw

! input: t_sat (degK), p_sat (mb), p0 (mb) (usually 1000.)
! output: thetaW degK

!!!! Bolton's eqns expect T_sat in degC, p_sat in mb
!  rd=287.04    Joule / kg / degK
! cpd = 1005.7  Joule / kg / degK
! epsilon=0.622
! lv(T) = 2.501 - 0.00237*T Joule (kg)-1 (Bolton eq. 2, MWR, 1980 p 1046-1053)
! p0 is 1000 mb for thetaw, but you could put another value if you want

implicit none

integer, parameter :: itmax=500
integer :: i, incset, incsethi

real :: p0, tk, tinc, inc, dif, lastdif, lasttw

real :: t_sat, p_sat, es_sat, rs_sat, lv_sat, tW

real :: es_tw, rs_tw, lv_tw, LHS, RHS

real :: Rd = 287.04, Cpd = 1005.7, epsilon = 0.622, degC_toK = 273.15

intent (IN)  :: t_sat,p_sat,p0

intent (OUT) :: tW

es_sat = 6.112 * exp( 17.67*(T_sat -degC_toK) / (T_sat -degC_toK + 243.5) ) ! saturation vapour pressure at pcl, T in degC (Bolton, eq. 10)
rs_sat = epsilon * es_sat / (p_sat - es_sat)             ! saturation water vapour mixing ratio at pressure pma(i-1)
lv_sat = (10.0**6) * (2.501 - 0.00237*(T_SAT -degC_toK))       ! latent heat of water vapour, T in degC (Bolton, eq. 2)

RHS = Rd/Cpd * alog(1000.0/p_sat) +  lv_sat/Cpd * rs_sat / t_sat

! check difference "dif": if less than 0, add tinc, if > 0 subtract tinc

tw = t_sat + (p0-p_sat) / 100.0 *8.0 ! T diff is roughly 5 degC per 100mb difference from 1000 to p_sat
inc=.1 ! first guess
tinc=inc
dif = 1.0
incset=1

do i=1,itmax

lastdif = dif


es_tw =  6.112 * exp( 17.67*(tw - degC_toK) / (tw -degC_toK + 243.5) )
rs_tw =  epsilon * es_tw / (p0 - es_tw)
lv_tw =  (10.0**6) * (2.501 - 0.00237*(tw -degC_toK))

LHS = alog(tw / t_sat) + lv_tw / Cpd*rs_tw / tw

dif = LHS - RHS

!write(6,'("i=",i4,", RHS,LHS,dif=",3g14.4,", tw=",f7.2') i, RHS, LHS, dif, tw

if ( abs(dif) < 0.4e-03 ) then
! write(6,'(" exit now, dif=",g14.5)') dif
 exit
endif


if (abs(dif) < 1.0e-03) then
 ! tweak the increment value
 if (incset==1) then
  incset=2
  inc = tinc/2.0
! write(6,'(" getting close, set inc=tinc/2.0: dif = ",g14.5)') dif
 elseif (incset==2) then
  inc = tinc/4.0
!  write(6,'(" getting close, set inc=tinc/4.0: dif = ",g14.5)') dif
 endif
endif

if (abs(dif)==abs(lastdif)) then
 if (incsethi==1) then  ! handle some really high thetaw's
  incsethi=2
  inc = tinc/2.0
 elseif (incsethi==2) then
  inc = tinc/4.0
 endif
endif

if (dif < 0.0 .and. abs(dif) .le. abs(lastdif)) then
  tw = tw + inc
  cycle

elseif (dif > 0.0 .and. dif .le. lastdif ) then
  tw = tw - inc
  cycle

endif

enddo

! write(6,'("iteration converged: no. iterations=",i4,", tw=",f8.2," deg K,",f8.2," deg C" )') i, tw, tw - degC_toK
! if ( i > 100) write(6,'("WARNING: > 100 ITERATIONS to get thetaW,  # = ",i4", thetaW=",f8.2," deg K, or ",f8.2," deg C")') i, tw, t w - degC_toK
! print *, ' '

end subroutine thetaW 

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

SUBROUTINE lower_stratus (neta, rn6, tt, si, seg, fogval)

! this is called only when ups or advec rules have already determined that stratus is present
! objective: see if stratus should be lowered to fog at a grid point

implicit none

integer neta, i, levmin, levmax

character (len=30) :: seg

real :: rn6, si, fogval, tmin, tmax

real, dimension(neta) :: tt

intent  (IN) :: neta, rn6, tt, si

intent (OUT) :: seg, fogval

fogval = 4.0
seg = 'STRATUS_NOT_LOWERED_TO_FOG'
  

! CASE A: radiational cooling of stratus tops W/O RAIN

 if (rn6 < 0.001 ) then
    call get_tmax_tmin ( neta, 2, 5, tt, tmax, tmin, levmax, levmin )
    if (tmax - tmin >= 6.0 .AND. levmax > levmin .AND. SI <= 0.0 ) then 
      fogval = 5.0
      seg =  'STRATUS_LOWERED_TO_FOG:NORAIN'
    endif
 return


! CASE B: light rain (rn6 >= .001 and rn6 < 6 mm/6hr) 

 elseif ( rn6 >= 0.001 .AND. rn6 < 6.0) then
    call get_tmax_tmin ( neta, 2, 6, tt, tmax, tmin, levmax, levmin )
    if (tmax - tmin >= 2.15 .AND. levmax > levmin ) then 
      fogval = 5.0
      seg =  'STRATUS_LOWERED_TO_FOG:R-'
    endif
 return


! CASE C: moderate to heavy rain (>= 6.0 mm/6hr)

 elseif ( rn6 >= 6.0) then
    call get_tmax_tmin ( neta, 2, 7, tt, tmax, tmin, levmax, levmin )
    if ( (tmax - tmin >= 2.15 .AND. levmax > levmin ) .OR.  (tmax - tmin >= 0.5 .AND. levmax > levmin + 3 ) )  then 
      fogval = 5.0
      seg =  'STRATUS_LOWERED_TO_FOG:R/R+'
    endif
 return

endif

end subroutine lower_stratus

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

  SUBROUTINE get_tmax_tmin ( neta, levbeg, levend, tt, tmax, tmin, levmax, levmin )
! calculate tmax, tmin, level of tmax, level of tmin
! tt is in deg C
 
  implicit none
  integer neta, i, levbeg, levend, levmin, levmax
  real :: tmax, tmin
  real, dimension (neta) :: tt

  intent (IN) ::  neta, levbeg, levend, tt
  intent (OUT) ::  tmax, tmin, levmax, levmin 

  levmin = neta + 1
  levmax = 1
  tmin =  100.0
  tmax = -100.0

 do i = levbeg, levend
  if ( tt(i) >= tmax) then ! ">=" gets highest level for levmax if there's a tie
   tmax = tt(i)
   levmax = i
  endif
  if ( tt(i) <= tmin) then ! "<=" gets lowest level for levmin if there's a tie
    tmin = tt(i)
    levmin = i
  endif
 enddo

return
end subroutine get_tmax_tmin

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

SUBROUTINE ecr (progtime, unit1, unit6, liste1_elem, neta, nni, nnj, nnk, &
  advec_fog2, advec_fog3, ups_fog2, ups_fog3, lowlvlsat_fog, &
  HUGR, HUAB, ice_fog, arctic_sea_smoke, RB, & 
  mg, gradmg, vdotgradmg,  vdotgradlg, vdotgradhu,  vdotgradtm, SCL1, SCL2, qc2, tt1, tt2, td1, td2, &
  rh1, rh2, rh1_ice, rh2_ice, hu_995, hu3m2, Nd_default, Nd_1, vis_rh, vis_Nd1, vis_Nd2, td1mi0, td1mi7, RR, RT, RN6, RS, tx, tx1, tx2, tx3, tx4, tx5, &
  SI, SD, qc2_gm_per_m3, tt_lt_tx5, SDNO, ups_fog3_allsolar, &
  pn, dpn1, iedge1, thW, thW_diff_aft, thW_diff_prev6, es1, es2, tt_td_dif1, tt_td_dif2, tt_td_dif3, i0, i1, i3, i4, i7, glacier, lg, H, &
  inversion, ML_MFC_mean, MFC2, ML_RH_mean, ML_TA_mean, INV_tdiff, INV_bot_ht, INV_depth, inver_fog1, combined_fcst_RB, csrad, sifv, visr_FST, IXFG, &
  FV, UV1, WW_ML_top, CFST, div_gemgrid, TM, mxaft_sun_angle, AIAS, QCRH, INVER_FOG2,rb32,hl14,llw,ml_huadv,MLdep,uu2,vv2,uv2,ww1,fs,nt, &
  eta_INVtop,eta_INVbot,eta_ML, CX, OL, lats, lons)


     implicit none

     integer :: progtime, ierr, unit1, unit6, neta, nneta, nni, nnj, nnk, liste1_elem

     integer, dimension(liste1_elem) :: liste1

     integer :: dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
                swa,lng,dltf,ubc,extra1,extra2,extra3
 
     integer :: fstinl, fstprm, fstecr

     character (len=12) :: etiket
     character  (len=4) :: nomvar
     character  (len=2) :: typvar
     character  (len=1) :: grtyp 
 
  real, dimension(nni*nnj)  :: advec_fog2, advec_fog3, ups_fog2, ups_fog3, lowlvlsat_fog, &
         HUGR, HUAB, ice_fog, arctic_sea_smoke, sr, rb, SI, mg, &
         gradmg, vdotgradmg,  vdotgradlg, SCL1, work, qc2, tt1, tt2, hu_995,hu3m2, td1, td2, &
         rh1, rh2, rh1_ice, rh2_ice, td1mi0, td1mi7, &
         RR, RT, RS, RN6, Nd_default, Nd_1, vis_rh, vis_Nd1, vis_Nd2, tx, tx1, tx2, tx3, tx4, tx5, sn, sd, qc2_gm_per_m3, &
         tt_lt_tx5, SDNO, pn, dpn1,ups_fog3_allsolar, &
         iedge1, scl2, vdotgradhu, thW, thW_diff_aft, thW_diff_prev6, vdotgradhu_true, div_gemgrid, es1, es2, &
         tt_td_dif1, tt_td_dif2, tt_td_dif3, vdotgradtm, i0, i1, i3, i4, i7, glacier, LG, H, inversion, ML_MFC_mean, MFC2, ML_RH_mean, ML_TA_mean, &
         INV_tdiff, INV_bot_ht, INV_depth, inver_fog1, combined_fcst_RB, csrad, sifv, visr_FST, IXFG, FV, UV1, WW_ML_top, CFST, TM, &
         mxaft_sun_angle, AIAS, QCRH, INVER_FOG2,rb32,hl14,llw,ml_huadv,MLdep,uu2,vv2,uv2,ww1,fs,nt,reta_INVtop,reta_INVbot,reta_ML, CX, OL, lats, lons


!########## WRITE OUT MODEL VERTICAL LEVEL VARS FOR CART ANALYSIS ##########

  integer, dimension(nni*nnj) :: eta_INVtop,eta_INVbot,eta_ML
    
    reta_INVtop = float(eta_INVtop)
    reta_INVbot = float(eta_INVbot)
    reta_ML = float(eta_ML)

!###########################################################################
     
     
! query a field on unit1 to get GEM parameter values
      key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','GZ',liste1,nneta,liste1_elem)
      ierr=fstprm(liste1(1),dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
        ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
        ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)

! write fields:

     ip1=12000

    ierr=fstecr(ups_fog2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UPF2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ups_fog3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UPF3','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ups_fog3_allsolar(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UPA3','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)


     ierr=fstecr(advec_fog2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'ADV2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(advec_fog3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'ADV3','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
  
    ierr=fstecr(inver_fog1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'INF1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
  
    ierr=fstecr(inver_fog2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'INF2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(lowlvlsat_fog(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'LLSF','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! write this out in subsequent run after Garry's patch goes in, except for prog hour=1 because there's no patch then (prog hr=0 is not done)

if (progtime==1) then
    ierr=fstecr(combined_fcst_RB(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'COM1','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)
endif
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
 
    ierr=fstecr(pn(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'PN','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(dpn1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'DPN1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(HUGR(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'HUGR','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(HUAB(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'HUAB','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ice_fog(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'IFOG','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(IXFG(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'IXFG','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(arctic_sea_smoke(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'ASMK','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
 
    ierr=fstecr(rh1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RH1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
  
    ierr=fstecr(rh2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RH2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(rh1_ice(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RHI1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
  
    ierr=fstecr(rh2_ice(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RHI2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

   ierr=fstecr(tt1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TT1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(tt2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TT2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(es1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'ES1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(td1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TD1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
 
    ierr=fstecr(es2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'ES2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(td2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TD2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

   ierr=fstecr(rb(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RB','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(gradmg(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'GRMG','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(SCL1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SCL1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(SCL2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SCL2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(mg(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'MG','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(glacier(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'2F','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(iedge1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'IEG1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(vdotgradmg(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VDGM','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(vdotgradlg(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VDGL','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

! V dot grad (TM)
    ierr=fstecr(vdotgradtm(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VGTM','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

   ierr=fstecr(tx(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(tx1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tx2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tx3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX3','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tx4(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX4','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tx5(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TX5','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tt_lt_tx5(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TLX5','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(si(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SI','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    sn = rt - rr

    ierr=fstecr(sn(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SN','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(sd(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SD','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(SDNO(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SDNO','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(rr(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RR','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(rn6(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RN6','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(rt(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RT','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(rs(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RS','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(vis_rh(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VISR','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(vis_Nd1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VSN1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
 
    ierr=fstecr(vis_Nd2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VSN2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
 
    ierr=fstecr(Nd_1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'NdFG','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(Nd_default(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'Nd','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(vdotgradhu(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VGHU','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

!!!!!!!!!!!!!! experimental fields
!    ierr=fstecr(vdotgradhu_true(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
!          nj,nnk,ip1,ip2,ip3,typvar,'VGHt','FOG',grtyp, &
!          ig1,ig2,ig3,ig4,datyp,.true.)

!    ierr=fstecr(div_true(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
!          nj,nnk,ip1,ip2,ip3,typvar,'DIVt','FOG',grtyp, &
!          ig1,ig2,ig3,ig4,datyp,.true.)

!    ierr=fstecr(div_gemgrid(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
!          nj,nnk,ip1,ip2,ip3,typvar,'DIVg','FOG',grtyp, &
!          ig1,ig2,ig3,ig4,datyp,.true.)

!!!!!!!!!!!!!! experimental fields

    ierr=fstecr(thW_diff_aft(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TWDA','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(thW_diff_prev6(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TWD6','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

!!!!!!!!! current thW calculated from level 2 (.995)
    ierr=fstecr(thW(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'THW2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)


! 3 TT - TD differences: sfc, .995, .985
    ierr=fstecr(tt_td_dif1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'DIF1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(tt_td_dif2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'DIF2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(tt_td_dif3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'DIF3','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    call flush(6)

!   ip1=95366840
   ip1=11950

    ierr=fstecr(qc2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'QC2','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(qc2_gm_per_m3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'QC2G','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(QCRH(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'QCRH','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

! ISBA fields

!   ip1=59868832
   ip1=1199
    ierr=fstecr(i0(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'I0','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(i1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'I1','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

     ierr=fstecr(i7(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'I7','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

  ip1=0 
    ierr=fstecr(i3(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'I3','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(i4(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'I4','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(LG(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'LG','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(H(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'H','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(INVERSION(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'INVR','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ML_MFC_mean(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'MFCM','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(MFC2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'MFC2','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ML_RH_mean(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'RHML','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(ML_TA_mean(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'TAML','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(INV_tdiff(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'INDT','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(INV_bot_ht(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'IBOT','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(INV_depth(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'IDEP','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

call flush(6)

! other fields !! DO NOT SET VALUES FOR IP3 DIFFERENT FROM OTHER IP3 VALUES ABOVE OR fstecr BOMBS (IT WAS A SHITTY PROBLEM TO DEBUG TOO!)
!  ip1=95356840
!  ip3=95356840
    ierr=fstecr(hu3m2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'H3M2','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

!  ip1=95366840
!  ip3=0
    ierr=fstecr(hu_995(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
         nj,nnk,ip1,ip2,ip3,typvar,'HU2','FOG',grtyp, &
         ig1,ig2,ig3,ig4,datyp,.true.)

!  ip1=93423264 

    ierr=fstecr(csrad(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'CSRD','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(mxaft_sun_angle(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SUNA','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(sifv(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'SIFV','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(visr_FST(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VRFS','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(FV(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'FV','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(CFST(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'CFST','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr( div_gemgrid (1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'DIV2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(AIAS(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'AIAS','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ip1=0
    ierr=fstecr(UV1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UV1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(WW_ML_top(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'WWML','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
 



!################# NEW CART DATABASE VARIABLES #####################	  
	  
	  
    ierr=fstecr(rb32(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'RB32','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(hl14(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'HL14','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)	  
	  
    ierr=fstecr(llw(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'LLW','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  	  	  
    ierr=fstecr(ml_huadv(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'HUAD','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)  
	  
    ierr=fstecr(MLdep(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'MLDP','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(uu2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UU2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)	
	  
    ierr=fstecr(vv2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'VV2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)	
	  	    	  
    ierr=fstecr(uv2(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'UV2','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)	
	  
    ierr=fstecr(ww1(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'WW1','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  		  
    ierr=fstecr(fs(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'FS','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(nt(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'NT','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(reta_INVtop(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'INMT','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(reta_INVbot(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'INMB','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(reta_ML(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'MLMT','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(CX(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'CX','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
    ierr=fstecr(OL(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'OL','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  	  	  	  
    ierr=fstecr(lats(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'LA','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)

    ierr=fstecr(lons(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'LO','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  	  	  	  


!####################################################################

	  	
    ip2=0 ! at this point ip1=ip2=ip3=0

    ierr=fstecr(TM(1),work,-nbits,unit6,dstmp,deet,npas,ni, &
          nj,nnk,ip1,ip2,ip3,typvar,'TM','FOG',grtyp, &
          ig1,ig2,ig3,ig4,datyp,.true.)
	  
	  
	  	    	    
call flush(6)


   return

 end subroutine

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

subroutine ecr_tmp (unit1, unit7, liste1_elem, nni, nnj, nnk, combined_fcst_RB, cx, dcx, tmp, lats, lons)

implicit none

integer :: ierr, unit1, unit7, neta, nneta, nni, nnj, nnk, liste1_elem
integer, dimension(liste1_elem) :: liste1
integer :: dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
           swa,lng,dltf,ubc,extra1,extra2,extra3
integer :: fstinl, fstprm, fstecr

integer, dimension(nni*nnj) :: tmp

character (len=12) :: etiket
character  (len=4) :: nomvar
character  (len=2) :: typvar
character  (len=1) :: grtyp 

real, dimension(nni*nnj)  :: work, combined_fcst_RB, cx, dcx, rtmp, lats, lons

! query a field on unit1 to get GEM parameter values
key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','GZ',liste1,nneta,liste1_elem)
ierr=fstprm(liste1(1),dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
     ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
     ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)

! write fields:

ip1=0
ip2=0
ip3=0

rtmp=float(tmp)

ierr=fstecr(combined_fcst_RB(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'COM0','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)
ierr=fstecr(cx(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'CX','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)
ierr=fstecr(dcx(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'DCX','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)
ierr=fstecr(rtmp(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'TMP','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)
ierr=fstecr(lats(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'LA','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)
ierr=fstecr(lons(1),work,-nbits,unit7,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'LO','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)

end subroutine

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!




!##########################  SUBROUTINES FOR NEW CART VARIABLES  ##############################


        subroutine bulk_Ri32(ni,nj,neta,uu,vv,hu,gz,tt,px,rb32)
	 
!  This subroutine calculates the bulk Richardson number between model level 2 (first dynamic level) and level 3
!  Uses formula for bulk_Ri found on p. 177 "Introduction to Boundary Layer Meteorology" (Stull)

	integer, intent(in) :: ni,nj,neta
	real, intent(in) :: uu(neta,ni*nj),vv(neta,ni*nj),hu(neta,ni*nj)
	real, intent(in) :: gz(neta,ni*nj),tt(neta,ni*nj),px(neta,ni*nj)
	real, intent(out) :: rb32(ni*nj)
			
	integer :: i
	real :: g,rd,cp,p0,gamma,delta,kts_to_ms,c_to_k 
	real :: theta_d2,theta_d3,theta_v2,theta_v3
	real :: dtheta_v,atheta_v,d_uu,d_vv,d_gz,d_uv2


!  Set parameters
        g = 9.80665           ! m/s2
	rd = 287.04           ! J/kg/K
	cp = 1004.88          ! J/kg/K
	p0 = 1000.0           ! mb
	kts_to_ms = 0.514444          
	delta = 0.60776868
	c_to_k = 273.16 
	
        gamma = rd / cp
	
  
!  Loop over gridpoints    
        do i = 1,ni*nj
           
	   theta_d2 = (tt(2,i) + c_to_k) * (p0 / px(2,i)) ** gamma   
	   theta_d3 = (tt(3,i) + c_to_k) * (p0 / px(3,i)) ** gamma	
	   theta_v2 = theta_d2 * (1. + delta * hu(2,i)/1000.)
	   theta_v3 = theta_d3 * (1. + delta * hu(3,i)/1000.)
	   
	   dtheta_v = theta_v3 - theta_v2
	   
	   d_uu = (uu(3,i) - uu(2,i)) * kts_to_ms
	   d_vv = (vv(3,i) - vv(2,i)) * kts_to_ms
	   
	   atheta_v = (theta_v3 + theta_v2) / 2.
	   
	   d_gz = gz(3,i) - gz(2,i)
	   
	   d_uv2 = (d_uu * d_uu) + (d_vv * d_vv)
	   
	   rb32(i) = (g * dtheta_v * d_gz) / (atheta_v * d_uv2)
	   
	   if (rb32(i) < -10.0) rb32(i) = -10.0
	   if (rb32(i) > 5.0) rb32(i) = 5.0
	   
!	   if (i == 20) then
!    	       write(40,'(i2,8f12.6)')iobs,theta_d2,theta_d3,theta_v2,theta_v3,hu(iobs,2),hu(iobs,3),uu(iobs,2),vv(iobs,2)
!	       write(40,'(i2,9f12.6)')iobs,px(iobs,2),tt(iobs,2),d_uu,d_vv,d_uv2,d_gz,atheta_v,gz(iobs,2),rb(iobs)
!	       end if
	       	   
	   end do
	   
	   
	   return
	   
	   end subroutine bulk_Ri32


!###############################################################
!###############################################################



	subroutine hydrolapse(ni,nj,neta,tt,es,hl14)	

!  This subroutine calculates hydrolapse rate (using dewpoints) between model leve1 1 and 4

	integer, intent(in) :: ni,nj,neta
	real, intent(in) :: tt(neta,ni*nj),es(neta,ni*nj)
	real, intent(out) :: hl14(ni*nj)
		
	real :: td1(ni*nj),td4(ni*nj)
	integer :: i
	
!  Calculate dewpoint
	td1 = tt(1,:) - es(1,:)
	td4 = tt(4,:) - es(4,:)
	
!  Calculate hydrolapse
	hl14 = td1 - td4

!  For debug
!	do i = 500,2000,500
!	    write(40,'(a,i4,4f14.7')'Stn: ',i,tt(i,1),es(i,1),tt(i,4),es(i,4)
!	    write(40,'(a,i4,f14.7)')'Stn: ',i,hl14(i)	
!	    end do


	
	return
	
	end subroutine hydrolapse



!###############################################################
!###############################################################



	subroutine llwind(ni,nj,neta,uu,vv,llw)

!  This subroutine extracts the maximum low-level wind from model levels 6 - 8


	integer, intent(in) :: ni,nj,neta
	real, intent(in) :: uu(neta,ni*nj),vv(neta,ni*nj)
	real, intent(out) :: llw(ni*nj)

	real :: wspd(3,ni*nj)
	integer :: i

		
!  Calculate windspeed at the three levels in question
	wspd = sqrt(uu(6:8,:)*uu(6:8,:) + vv(6:8,:)*vv(6:8,:))
		
!  Calculate maximum wind at each gridpoint	
	llw = maxval(wspd,1)
	
!  For debug
!	do i = 500,2000,500
!	    write(40,'(a,i4,6f14.7')'Stn: ',i,uu(i,6),uu(i,7),uu(i,8),vv(i,6),vv(i,7),vv(i,8)
!	    write(40,'(a,i4,f14.7)')'Stn: ',i,llw(i)
!	    end do
	
	
	
		
	return
	
	end subroutine llwind


!###############################################################
!###############################################################
	     
	     
	     
        subroutine huadv(ni,nj,neta,eta_ML,uu,vv,ml_huadv,ij_count)

!  This subroutine calculates average specific humidity advection in the lowest 3 (or less) moisture layers

	integer, intent(in) :: ni,nj,neta
	integer, intent(in) :: eta_ML(ni*nj)
	integer, intent(in) :: ij_count(ni,nj)
	real, intent(in) :: uu(neta,ni*nj),vv(neta,ni*nj)
	real, intent(out) :: ml_huadv(ni*nj)
			
	integer :: i,j,k,num_levs,count
	real :: grid_res,twogrid
	real :: hu_tmp,hu_dx,hu_dy
	
	
	
	grid_res = 10.
        twogrid = 2.0 * grid_res
	
	
	ml_huadv = 0.
	count = 0
	do j = 1,nj		
	  do i = 1,ni
	  
	    count = count + 1
	    if ( i > 1 .and. i < ni .and. j > 1 .and. j < nj ) then
	    
	    
	        num_levs = 0
	        if (eta_ML(count) > 0) then
	    
	            if (eta_ML(count) > 3) then
	                num_levs = 3
	            else
	                num_levs = eta_ML(count)
	            endif
	        
	            hu_tmp = 0.
	            do k = 1, num_levs
		        hu_dx = hu(k,ij_count(i+1,j)) - hu(k,ij_count(i-1,j))
		        hu_dy = hu(k,ij_count(i,j+1)) - hu(k,ij_count(i,j-1))	    
	                hu_tmp = hu_tmp - uu(k,count) * hu_dx / twogrid - vv(k,count) * hu_dy / twogrid
		        end do     			        
		
	            ml_huadv(count) = hu_tmp / real(num_levs)
	    
	        else
	            ml_huadv(count) = 0.
		
	            end if  ! if eta_ML(i) > 0
		    
		    
		end if  ! if i < 1 ....	
	    
	    
	     end do
	   end do
	    		
	 return
	 
	 end subroutine huadv
	 
	 
!###############################################################
!###############################################################
	
	
	
 end program fogstratus

