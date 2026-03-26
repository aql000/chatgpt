program compute_RB_eta

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! NOTES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! compute the boundary-layer bulk-Richardson number
! called from /home/wrb657/FOGST_FCST/rdps/scripts/calc_RB_eta
! ref: /home/wrb657/CONVEC_FCST/rdps/programs/NEW2021_rdps_convec_eta.ftn90
  
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!! TO COMPILE FINAL: s.compile -src compute_RB_eta.f90 -optf='-fp-model source' -librmn -o compute_RB_eta

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! END OF NOTES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

 implicit none

integer, parameter ::liste1_elem=100
integer, dimension(liste1_elem) :: liste1
integer :: key, ierr, fnom, fstfrm, fstinl, fstlir, ip1, fstprm, fstecr, fstouv, narg

integer :: i, j, k, n, ni, nj, nk, nni, nnj, nnk, neta, unit1=1, unit2=2
integer :: dstmp,deet,npas,nbits,datyp,ip2,ip3,ig1,ig2,ig3,ig4,swa,lng,dltf,ubc,extra1,extra2,extra3

! etalevs:  12000 is sig 1.0; 11950 is sig 0.9950
integer, dimension(2) :: etalevs=(/12000,11950/)

!!! for opening files:
character(len=200) :: name

character (len=12) :: etiket
character  (len=4) :: nomvar
character  (len=2) :: typvar, var
character  (len=1) :: grtyp

real,allocatable,dimension(:,:) :: GZ, PX
real, allocatable, dimension(:) :: TTC, TTK2, UV, ES, HU, J8, J9, RB, temp, work
real, allocatable, dimension(:) :: e2, r2, theta2, thetaV2, theta1, thetaV1, dq, qbar, dtheta, thetabar, thetaVbar, delthetaV, dgz
real, allocatable, dimension(:) :: numerator, denominator 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! constants

 real :: m_to_ft, ft_to_m, m_to_mm, pi, rad, radeg, rd, rv, cp, kappa, p0, grav, &
         nm_to_mtr, kt_to_mps, mps_to_kt, degC_toK, mps_to_mmphr, epsilon

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!! END, VARIABLE DECLARATION SECTION

! open input and output files:
narg=command_argument_count()

call get_command_argument(1,name)
key=fnom(unit1,adjustl(adjustr(name)),'RND',0)
key=fstouv(unit1,'RND')
write(6,'("etaprog file for unit1=",a)') adjustl(adjustr(name))

call get_command_argument(2,name)
key=fnom(unit2,adjustl(adjustr(name)),'RND',0)
key=fstouv(unit2,'RND')
write(6,'("etaprog file for unit2=",a)') adjustl(adjustr(name))

! get horizontal dimensions of fst fields
key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','GZ',liste1,neta,liste1_elem)
if(neta.lt.1)then
 print*,'Cannot find any "GZ" record in unit1 input file .. check your input records : '
 call exit(6)
else
   write(6,'("for GZ: ni=",i6,", nj=",i6,", ni*nj=",i9,", nk=",i2,", neta=",i4, /,"etalevs=", 10i9)') &
       ni, nj, ni*nj, nk, neta, (etalevs(i),i=1,neta) 
endif

! allocate space for fst input fields

allocate(temp(ni*nj), GZ(3,ni*nj), PX(2,ni*nj), TTC(ni*nj), TTK2(ni*nj), ES(ni*nj), HU(ni*nj), UV(ni*nj), J8(ni*nj), J9(ni*nj), RB(ni*nj), stat=ierr)
allocate (e2(ni*nj), r2(ni*nj), theta2(ni*nj), thetaV2(ni*nj), theta1(ni*nj), thetaV1(ni*nj), dq(ni*nj), qbar(ni*nj), dtheta(ni*nj), &
          thetabar(ni*nj), thetaVbar(ni*nj), delthetaV(ni*nj), dgz(ni*nj), stat=ierr)
allocate (numerator(ni*nj), denominator(ni*nj), stat=ierr) 


call assign_constants ( m_to_ft, ft_to_m, m_to_mm, pi, rad, radeg, rd, rv, epsilon, cp, kappa, p0, grav, &
                         nm_to_mtr, kt_to_mps, mps_to_kt, degC_toK,  mps_to_mmphr )

!!!!!!!!!!!!!!!!!!!!! read input fields
! REMEMBER, ni, nj, nk are OUTPUTS from fstlir (NOT INPUTS)
DO I=1,neta
   ip1=etalevs(i)
   var='GZ'
! write(6,'("reading GZ from unit1, at etalevel=",)') etalevs(i)
   ierr=fstlir(temp(1),unit1,nni,nnj,nnk,-1,' ',ip1,-1,-1,' ','GZ')
   call flush(6)
   if(ierr.le.0)go to 200
   GZ(i,:)=temp
 ! write(6,'("reading PX from unit1, at etalevel=",)') etalevs(i)
   var='PX'
   ierr=fstlir(temp(1),unit1,nni,nnj,nnk,-1,' ',ip1,-1,-1,' ','PX')
   if(ierr.le.0)go to 200
   PX(i,:)=temp
ENDDO

ierr=fstlir(TTC(1),unit1,nni,nnj,nnk,-1,' ',-1,-1,-1,' ','TT')
   if(ierr.le.0)go to 200
   ierr=fstlir(UV(1),unit1,nni,nnj,nnk,-1,' ',-1,-1,-1,' ','UV')
   if(ierr.le.0)go to 200
   ierr=fstlir(HU(1),unit1,nni,nnj,nnk,-1,' ',-1,-1,-1,' ','HU')
   if(ierr.le.0)go to 200
   ierr=fstlir(J8(1),unit1,nni,nnj,nnk,-1,' ',-1,-1,-1,' ','J8')
   if(ierr.le.0)go to 200
   ierr=fstlir(J9(1),unit1,nni,nnj,nnk,-1,' ',-1,-1,-1,' ','J9')
   if(ierr.le.0)go to 200
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! start calculations
! get theta (potl. temp) at lowest thermodynamic level:
!   e = 6.112 * exp ( 17.62 * (ttC - es) / (( ttC - es) + 243.12) ) ! vapour pressure [mb, same as hPa]
! mixgratio = 622.0 * e / ( px - e) ! water vapour mixing ratio [g/kg]
! r = 0.622 * e / (px - e) ! r = mixgratio, unit is [kg/kg]
! theta = ttK * (1000.0 / px) ** ( 0.2854 *(1.0 - 0.28 *  r ) ) ! Bolton eq. 7, with TTk in Kelvin, r here in KG/KG (don't need 10**-3 factor)
! thetaV = (1.0 + 0.609 * r) * theta ! virtual potential temperature, r in [kg/kg]
! grav=9.80665 ! m per sec**2
! degC_toK = 273.15
! convert gz units from dam to m (gz = geopotential height of eta surfaces): gz=10.0*gz
! J8 is surface temperature degK
! J9 is surface mixing ratio [kg/kg]
   
GZ = 10.0 * GZ      ! convert gz (dam) to gz (m)
UV = UV * kt_to_mps ! convert UV (kt) to UV (mps)

! lowest level:
ttK2   = TTC + degC_toK
theta2 = ttK2*(1000.0/PX(2,:))** kappa
!thetaV2=(1. + epsilon*hu)*theta2
thetaV2 = theta2 * ((1.0 + (hu/epsilon))/(1.0 + hu))  ! CCMEP formulation, uses exact formula rather than approximation 

! surface
theta1 = J8*(1000.0/PX(1,:))** kappa
!thetaV1=(1. + epsilon*J9)*theta1
thetaV1 = theta1 * ((1.0 + (J9/epsilon))/(1.0 + J9))  ! CCMEP formulation, as above

dgz=GZ(2,:)-GZ(1,:)

RB = (grav/(thetaV1 + (0.5*(thetaV2 - thetaV1)))) * ((thetaV2 - thetaV1) * dgz / (UV * UV))

where (RB < -10.0) RB = -10.0
where (RB > 5.0) RB = 5.0


do i=1,100
!do i=1,ni*nj
   write(6,'("i=",i8,",theta2=",g13.5,", theta1=",g13.5,", thetaV2=",g13.5,", thetaV1=",g13.5,", thetaVbar=",g15.7,", r2=",g15.7,", HU=",g15.7,", J9=",g15.7,", TTK2=",f6.1,", J8=",f6.1)') &
        i,theta2(i),theta1(i),thetaV2(i),thetaV1(i),thetaVbar(i), r2(i),HU(i),J9(i),TTK2(i),J8(i)
   write(6,'(10x,"PX(1)=",f7.1,", PX(2)=",f7.1,", J8=",f7.1,", TTK2=",f7.1,", dgz=",g13.5,",numerator=",g15.7,", denominator=",g15.5,", RB=",g15.7)') &
        PX(1,i), PX(2,i), J8(i), TTK2(i), dgz(i), numerator(i), denominator(i), RB(i)
enddo

! query the first member of liste1 to get RDPS parameter values  

ierr=fstprm(liste1(1),dstmp,deet,npas,nni,nnj,nnk,nbits,datyp,ip1, &
     ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
     ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)
write(6,'("nbits=",i6)') nbits

! ierr=fstecr(RB(1),work,-nbits,unit2,dstmp,deet,npas,ni, &
ierr=fstecr(RB(1),work,-64,unit2,dstmp,deet,npas,ni, &
     nj,1,ip1,ip2,ip3,typvar,'RB','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)

    
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!   
GO TO 201
   
200  print*,'Cannot find field, ip1=', ip1, ', VAR=', var
      print*,'Stopping, call exit(9)'
      call exit(9)

201   CONTINUE

ierr=fstfrm(unit1)
ierr=fstfrm(unit2)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
CONTAINS

subroutine assign_constants(m_to_ft, ft_to_m, m_to_mm, pi, rad, radeg, rd, rv, epsilon, cp, kappa, p0, grav, &
                              nm_to_mtr, kt_to_mps, mps_to_kt, degC_toK,  mps_to_mmphr)
! assign values for constants

  implicit none

  real :: m_to_ft, ft_to_m, m_to_mm, pi, rad, radeg, rd, rv, cp, kappa, p0, grav, &
          nm_to_mtr, kt_to_mps, mps_to_kt, degC_toK,   mps_to_mmphr, epsilon

  m_to_ft = 3.2808
  ft_to_m = 1.0/3.2808
  m_to_mm = 1.0E3
  pi=3.141592653589793
  rad = pi/180.0
  radeg = 180.0/pi
  rd=0.28705 ! Joules per gm-degK
!!!!!!!!! MOD 01 NOV 2012
!  rv= 1.6078 *Rd
  rv= 0.46151  ! Joules per gm-degK
!!!!!!!!! MOD 01 NOV 2012

  cp=1.00546  ! Joules per gm-degK specific heat of DRY air

  kappa=rd/cp
  p0=1000.0
  grav=9.80616 ! m per sec**2
  nm_to_mtr=1852.0
  kt_to_mps= 1852.0 / 3600.0
  mps_to_kt= 3600.0 / 1852.0
  degC_toK = 273.15
  mps_to_mmphr= 3.6E6

  epsilon=0.62196
!  epsilon = rd / rv
!  epsilon = 0.609  ! this is what Ayrton Zadra's formula has

  return
  end subroutine assign_constants

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  
END PROGRAM



