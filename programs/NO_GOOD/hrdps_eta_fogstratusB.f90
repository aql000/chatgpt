program fogstratus


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!! DO GARRY's MORNING PATCH ... NEED ARRAYS FROM rdps_eta_fogstratusA.ftn90 : combined_fcst_RB, ML_RH_mean, cx, dcx, tmp, lats, lons
!! WROTE combined_fcst_RB, cx, dcx, tmp TO tmp_fcst_file, ... 
!! in this  program GET  ML_RH_mean FROM INITIAL FCST FILE, GET lats, lons FROM SAME $prog file you read in rdps_eta_fogstratusA.ftn90
!! in rdps_eta_fogstratusB.90 you do the patch below and write the final output of combined_fcst_RB to another tmp file to be appended to the final fcst_file
 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! DO GARRY'S MORNING FOG EXTENSION PATCH
! CX is converted above to degrees above the horizon ( cx = 90. - acos(cx)* radeg )  ... DCX is the 1-hr change of sun-angle CX
! This patch is done for land points only
! Also the extension has the correct RB applied for the given forecast hour, to allow changes in the balance between F and ST (e.g a fog area extended forward in
! time will retain its shape, but the points could change to ST points, depending on the RB values from hour to hour)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!!! TO COMPILE: s.compile -src hrdps_eta_fogstratusB.f90 -optf='-fp-model source' -librmn -o hrdps_eta_fogstratusB

! in hrdps_eta_fogstB:   ${programdir}/hrdps_eta_fogstratusB ${fcst_file} ${tmp_fcst_file} ${prev_fcst_file} ${out_file} ${xhr}

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! NOTES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


real, parameter :: RBthL = 0.25
integer, parameter :: liste1_elem=100
integer, parameter :: unit1=1, unit2=2, unit3=3, unit4=4

integer :: prog_time, err

integer, allocatable, dimension(:) :: tmp
integer, dimension(liste1_elem) :: liste1
real,allocatable,dimension(:) :: ftmp, tmp_fcst_RB, combined_fcst_RB, com1_phrm1, cx, dcx, ML_RH_mean, lats, lons 
character (len=1) :: dopatch='y'

!!! for opening files
character(len=200) :: name
integer :: fnom,fstouv, narg

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! open files and variables

 call get_command_argument(1,name)
 key=fnom(unit1,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit1,'RND')
 write(6,'(" Current hour fog output data is on unit1=",a)') adjustl(adjustr(name))

 call get_command_argument(2,name)
 key=fnom(unit2,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit2,'RND')
 write(6,'("Temporary COM0 file for this hour is on unit2=",a)') adjustl(adjustr(name))

 call get_command_argument(3,name)
 key=fnom(unit3,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit3,'RND')
 write(6,'("Previous hour COM1 field is on unit3=",a)') adjustl(adjustr(name))

 call get_command_argument(4,name)
 key=fnom(unit4,adjustl(adjustr(name)),'RND',0)
 key=fstouv(unit4,'RND')
 write(6,'("Patched fog fcst data will be on unit4=",a)') adjustl(adjustr(name))

! projection hours
 call get_command_argument(5,name)
 read(name,*) prog_time
 write(6,'("The prog time is ",i3)') prog_time

call flush(6)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

call getdim(unit1,ni,nj,nk,liste1_elem,liste1,neta) 
write(6,'("sub getdim says: ni=",i6,", nj=",i6,", nk=",i2,", neta=",i4)') ni, nj, nk, neta
call flush(6)
 
allocate (ftmp(ni*nj),tmp(ni*nj), tmp_fcst_RB(ni*nj), combined_fcst_RB(ni*nj), com1_phrm1(ni*nj), &
          cx(ni*nj), dcx(ni*nj), ML_RH_mean(ni*nj), lats(ni*nj), lons(ni*nj), stat=err) 

write(6,'("call to get_rec")') 
call flush(6)

call get_rec( prog_time, unit1, unit2, unit3, ni, nj, ftmp, com1_phrm1, tmp_fcst_RB, cx, dcx, ML_RH_mean, lats, lons)

write(6,'("return from get_rec")') 
call flush(6)

combined_fcst_RB = tmp_fcst_RB

if (prog_time > 1) then

tmp=int(ftmp)

where (tmp == 1 .AND. RB < RBthL .AND. com1_phrm1 > 3.0) com1_phrm1 = 4.0

where (tmp == 1 .AND. RB >= RBthL .AND. com1_phrm1 > 3.0) com1_phrm1 = 5.0

! for higher values of ML_RH_mean, extend the forecast more (up to 35 deg sun angle above horizon,or the max if less than 35 deg)  

where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ML_RH_mean >= 97.5 .and. cx <= 35.0 .and. dcx > 0.0    &
        .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1   

! for lower values of ML_RH_mean, or for zero values (corresponding to no inversion), extend the forecast less (up to 25 deg sun angle above the horizon,
!    or the max if less than 25 deg)

where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ( ML_RH_mean < 92.5 .OR. ML_RH_mean == 0.0) .and. cx <= 25.0 .and. & 
        dcx > 0.0 .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1
	
! for intermediate values of ML_RH_mean, extend the forecast the same way as originally (up to 30 deg sun angle above horizon, 
!    or the max if less than 25 deg)  

where ( tmp==1 .and. dopatch=='y' .and. cx >= 5.7392 .and. ( ML_RH_mean >= 92.5 .and. ML_RH_mean < 97.5 ) .and. cx <= 30.0 .and. dcx > 0.0    &
        .and. combined_fcst_RB==3.0 .and. com1_phrm1 > 3.0 )  combined_fcst_RB = com1_phrm1 	

write(6,'("call to ecr")') 
call flush(6)

call ecr(unit1,unit4,liste1_elem,ni,nj,nk,combined_fcst_RB)

endif

 err=fstfrm(unit1)
 err=fstfrm(unit2)
 err=fstfrm(unit3)
 err=fstfrm(unit4)

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

CONTAINS 

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

subroutine getdim(unit1,ni,nj,nk,liste1_elem,liste1,neta) 

implicit none

integer :: n, nneta, neta, unit1, unit2, liste1_elem
integer, dimension(liste1_elem) :: liste1

! standard variable names needed for working with fst files
integer dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
        swa,lng,dltf,ubc,extra1,extra2,extra3
 
integer fstprm, fstinl, key

 character (len=12) :: etiket
 character  (len=4) :: nomvar
 character  (len=2) :: typvar
 character  (len=1) :: grtyp 

!     print*, 'subroutine getdim was called'      

! generic call to fstinl
key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','PN',liste1,neta,liste1_elem)
if(neta.lt.1)then
   print*,'Cannot find any "PN" record in unit1 input file .. check your input records : '
   call exit(6)
else
print*,'Number of levels found by calling fstinl=',neta
endif

end subroutine getdim

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

subroutine get_rec(prog_time, unit1, unit2, unit3, nni, nnj, ftmp, com1_phrm1, tmp_fcst_RB, cx, dcx, ML_RH_mean, lats, lons)

implicit none 

integer :: prog_time, unit1, unit2, unit3, fstlir, ierr, nni, nnj

integer :: dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
           swa,lng,dltf,ubc,extra1,extra2,extra3
 
real, dimension (nni*nnj) :: ftmp, com1_phrm1, tmp_fcst_RB, cx, dcx, ML_RH_mean, lats, lons

character (len=4) :: vrbl

write(6,'("enter sub get_rec")')
call flush(6)

! REMEMBER, ni, nj, nk are OUTPUTS from fstlir (NOT INPUTS)


!       print *, 'reading RHML from unit1 at level ', ip1
vrbl='RHML'
ierr=fstlir(ML_RH_mean(1),unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','RHML')
if(ierr.le.0) go to 200
write(6,'("RHML WAS READ")')
call flush(6)

vrbl='COM0'
ierr=fstlir(tmp_fcst_RB(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','COM0')
if(ierr.le.0) go to 200
write(6,'("COM0 WAS READ")')
call flush(6)

vrbl='  CX'
ierr=fstlir(cx(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','CX')
if(ierr.le.0) go to 200
write(6,'("CX WAS READ")')
call flush(6)

vrbl=' DCX'
ierr=fstlir(dcx(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','DCX')
if(ierr.le.0) go to 200
write(6,'("DCX WAS READ")')
call flush(6)

vrbl='FTMP'
ierr=fstlir(ftmp(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','TMP')
if(ierr.le.0) go to 200
write(6,'("TMP WAS READ")')
call flush(6)

vrbl='LATS'
ierr=fstlir(lats(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','LA')
if(ierr.le.0) go to 200
write(6,'("LA WAS READ")')
call flush(6)

vrbl='LONS'
ierr=fstlir(lons(1),unit2,ni,nj,nk,-1,' ',-1,-1,-1,' ','LO')
if(ierr.le.0) go to 200
write(6,'("LO WAS READ")')
call flush(6)

vrbl='PCOM'
ierr=fstlir(com1_phrm1(1),unit3,ni,nj,nk,-1,' ',-1,-1,-1,' ','COM1')
if(ierr.le.0) go to 200
write(6,'("COM1 WAS READ")')
call flush(6)

write(6,'("INPUT files were successfully read")')
call flush(6)
  
return

200  print*,'Cannot find field, ip1=', ip1
     print*,'Stopping, call exit(9)'
     call exit(9)
call flush(6)

end subroutine get_rec

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

subroutine ecr(unit1,unit4,liste1_elem,nni,nnj,nnk,combined_fcst_RB)

implicit none

integer :: ierr, unit1, unit4, neta, nneta, nni, nnj, nnk, liste1_elem, key
integer, dimension(liste1_elem) :: liste1
integer :: dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1,ip2,ip3,ig1,ig2,ig3,ig4, &
           swa,lng,dltf,ubc,extra1,extra2,extra3
integer :: fstinl, fstprm, fstecr
character (len=12) :: etiket
character  (len=4) :: nomvar
character  (len=2) :: typvar
character  (len=1) :: grtyp 

real, dimension(nni*nnj)  :: work, combined_fcst_RB

! query a field on unit1 to get GEM parameter values
key=fstinl(unit1,ni,nj,nk,-1,' ',-1,-1,-1,' ','PN',liste1,nneta,liste1_elem)
ierr=fstprm(liste1(1),dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
     ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
     ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)

! write COM1 field:
ierr=fstecr(combined_fcst_RB(1),work,-nbits,unit4,dstmp,deet,npas,ni, &
     nj,nnk,ip1,ip2,ip3,typvar,'COM1','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)

end subroutine ecr

!=====7==1=========2=========3==========4=========5=========6=========7=========8=========9=========10========11========12

end program


