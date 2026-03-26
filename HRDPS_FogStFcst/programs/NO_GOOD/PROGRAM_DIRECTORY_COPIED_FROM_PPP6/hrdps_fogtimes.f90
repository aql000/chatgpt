program fogtimes

! reference: l /apps/user/burrowsb/winter_programs/CMC_WINTERFCSTRUNS/snow_accum-at-points.ftn90

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!! NOTE

!     Author : Bill Burrows April 2021

! read the "fog progs" file ${work_dir}/fogtimprogs_${RDPS_run} and calulate fog onset, dissipation times and duration
! Here's what Chris Wielke suggests:
! for 00Z runs progs go from 001-042:
!    001-018 for "tonight (or, "today")", 019-42 for "tomorrow night"
! for 12Z runs progs go from 006-048:
!    006-030 for "tonight", 031-048 for "tomorrow night"

! to compile: s.compile -src hrdps_fogtimes.f90 -optf='-fp-model source' -librmn -o hrdps_fogtimes 

! to run: ${program_dir}/hrdps_fogtimes ${work_dir}/fogtimprogs_${HRDPS_run}  ${work_dir}/fogtimcalc 

! /apps/user/burrowsb/fog_programs/deveL_fogtimes ./fogtimprogs_2014120312 ./fogtimcalc 12

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

implicit none
integer, parameter :: maxevents=20, liste1_elem=100
integer :: i,j, k, m, n, ni, nj, nk, nni, nnj, nnk, nlev, gni, gnj, gnk
integer :: narg, key, ierr, fnom, fstouv, fstfrm, fstinl, fstlir, ip1, fstprm, fstecr, runh, daynum, nprog
integer, dimension(liste1_elem) :: liste1
 
integer :: dstmp,deet,npas,nbits,datyp,ip2,ip3,ig1,ig2,ig3,ig4,swa,lng,dltf,ubc,extra1,extra2,extra3

character (len=12) :: etiket
character  (len=4) :: nomvar
character  (len=2) :: typvar
character  (len=1) :: grtyp
 
real, allocatable, dimension(:) :: temp, work
real, allocatable, dimension(:,:) :: fogprogs

integer, allocatable, dimension(:,:) :: fog
integer, allocatable, dimension(:) :: tempfog, fog_events
integer, allocatable, dimension(:) :: fog_onset, fog_disip, fog_dur, onset_colr, disip_colr
integer, allocatable, dimension(:) :: fcst

integer :: end, beg, event, kstart, kend, kmax, ddur, dur, numevents, newnum
integer, dimension(maxevents) :: fend, fbeg, fdur, newfbeg, newfend, didevent
integer, allocatable, dimension(:) :: hrlist

character(len=200) :: name

real, allocatable, dimension(:) :: fog_beg, fog_end, fog_len

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1
! open files
narg=command_argument_count()
call get_command_argument(1,name)
 key=fnom(1,adjustl(adjustr(name)),'RND',0)
 key=fstouv(1,'RND')
call get_command_argument(2,name)
 key=fnom(2,adjustl(adjustr(name)),'RND',0)
 key=fstouv(2,'RND')
call get_command_argument(3,name)
 read(name,*) runh
call get_command_argument(4,name)
 read(name,*) daynum

if (runh==12 .and. daynum==1) then  ! tonight
 nprog=25 ! 006-030 hr (18Z today - 18Z tomorrow)
 allocate(hrlist(nprog), stat=ierr)
 do i=1,nprog
  hrlist(i)=5+i
 enddo
elseif (runh==12 .and. daynum==2) then  ! tomorrow night
 nprog=19 ! 030-048 hr (18Z tomorrow - 12Z next day
 allocate(hrlist(nprog), stat=ierr)
 do i=1,nprog
  hrlist(i)=29+i
 enddo

elseif (runh==0 .and. daynum==1) then ! tonight
 nprog=18 ! 001-018 hr (01-18Z today)
 allocate(hrlist(nprog), stat=ierr)
 do i=1,nprog
  hrlist(i)=i
 enddo
elseif (runh==0 .and. daynum==2) then ! tomorrow night
 nprog=25 ! 018-042 hr (18Z today - 18Z tomorrow)
 allocate(hrlist(nprog), stat=ierr)
 do i=1,nprog
  hrlist(i)=17+i
 enddo

endif

allocate (fcst(nprog),stat=ierr) 

write(6,'("runh=",i3,", daynum=",i2,", nprog=",i3,", hrlist=",25i3)') runh, daynum, nprog,hrlist(1:nprog)

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1

! get NI, NJ
key=fstinl(1,ni,nj,nk,-1,' ',-1,-1,-1,' ','COM1',liste1,nlev,liste1_elem)
if(nlev.lt.1)then
   print*,'Cannot find any "COM1" record in unit1 input file .. check your input records : '
   call exit(6)
else
   write(6,'("NI=",i4,", NJ=",i4,", NK=",i4,", nlev=",i3)') ni, nj, nk, nlev
   write(6,'("liste1(1)=",i100)') liste1(1)
endif
call flush(6)

allocate ( fogprogs(nprog,ni*nj),  fog_onset(ni*nj), fog_disip(ni*nj), fog_dur(ni*nj), fog_events(ni*nj), stat=ierr)
allocate ( onset_colr(ni*nj), disip_colr(ni*nj), stat=ierr)
allocate ( fog_beg(ni*nj), fog_end(ni*nj), fog_len(ni*nj), stat=ierr)
allocate ( tempfog(ni*nj), fog(nprog,ni*nj), temp(ni*nj), work(ni*nj), stat=ierr)

do k=1,nprog

print *, 'reading COM1 for prog hour ',hrlist(k),' from unit 1'
call flush(6)
ip2=hrlist(k)
ierr=fstlir(temp(1),1,gni,gnj,gnk,-1,' ',-1,ip2,-1,' ','COM1')
write(6,'("ierr=",i7)') ierr
call flush(6)
if(ierr.le.0) then
  write(6,'(" cannot find field COM1 for ip2=",i3,", stop")') ip2
  call exit(9)
endif
fogprogs(k,:)=temp ! you don't really need this, but leave for now
tempfog=0
where(temp==6.0) tempfog=1
fog(k,:)=tempfog
enddo

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

! do separate tallies for today and tomorrow
! get fog onset, dissipation times, and duration

fog_onset=0
fog_disip=0
fog_dur=0
onset_colr=0
disip_colr=0

do i=1,ni*nj

fcst=fog(:,i) ! fog at nprog times

if (maxval(fcst)==0) then
 cycle

else  ! there is fog 

write(6,'("i=",i9,", fcst=",26i2)') i, fcst

event=0
fbeg=0 ! for each event
fend=0 ! for each event
fdur=0 ! for each event
numevents=0

kstart=1
do j=1,maxevents
event=j

!do k=kstart,nprog-1 !  fcst=fog(:,i) ! fog at nprog times, i.e. for day 2 there are 19 prog times
do k=kstart,nprog-1 !  fcst=fog(:,i) ! fog at nprog times, i.e. for day 2 there are 19 prog times
 if (fcst(k)==0) then
!   write(6,'("j=",i3,", k=",i3,", fbeg(j)=",i3)') j,k,fbeg(j)
   cycle
elseif(fcst(k)==1) then
!   write(6,'("j=",i3,", k=",i3,", fbeg(j)=",i3)') j,k,fbeg(j)
  if (fbeg(j)==0) then
   fbeg(j)=k ! this is the beginning hour index of the event
   endif
 endif
enddo

if (fbeg(j)==0) exit ! there are no more events for do j=1,maxevents

do k=fbeg(j),nprog-1
 if (k < nprog-1) then

  if (fcst(k+1)==0) then
    if (fend(j)==0) then
     fend(j)=k+1
     exit
    endif
  endif ! if (fcst(k+1)==0) then
  
  elseif(k==nprog-1) then
    if (fend(j)==0) fend(j)=k+1
 endif  ! if (k < nprog) then
enddo  ! do k=1,prog

write(6,'( "event=",i2,", beg=",i3,", end=",i3)') event, fbeg(j), fend(j)

kstart=fend(j)
numevents=j
if (kstart >= nprog-1) exit

enddo ! do j=1,maxevents

write (6,'("number of events=",i8)') numevents

!!!!!!!!!!!!!!!!!!
if ( numevents > 1) then

write (6,'("number of events=",i8, ", join events that are only 1 hour apart")') numevents

newnum=0
newfbeg=0
newfend=0
didevent=0
do k=1,numevents-1
if ( fbeg(k+1)-fend(k) >1 .and. didevent(k)==0) then ! no change
  newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k)
  didevent(k)=1
!  write(6,'("I AM HERE 1, k=",i3)') k
  write(6,'("newnum=",i9,", k=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 thenendif 

if ( fbeg(k+1)-fend(k)==1 .and. didevent(k)==0 ) then
    newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k+1)
  didevent(k)=1
  didevent(k+1)=1
!  write(6,'("I AM HERE 2, k=",i6)') k
  write(6,'("newnum=",i9,", k=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 then
enddo ! do k=1,numevents

if (didevent(numevents)==0) then
 newnum=newnum+1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)
 write(6,'("newnum=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,newfbeg(newnum),newfend(newnum)
endif

elseif (numevents == 1) then

 newnum=1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)

endif ! if ( numevents > 1) then
!!!!!!!!!!!!!!!!!!

! check if some of the "new" joined events are only 1 hour apart
! SEE i=163

!numevents=newnum
if (numevents >0) numevents=newnum
fbeg=newfbeg
fend=newfend

if (numevents>1) then

write(6,'("! check if some of the newly joined events are only 1 hour apart, and join those")')

newnum=0
newfbeg=0
newfend=0
didevent=0

do k=1,numevents-1
if ( fbeg(k+1)-fend(k) >1 .and. didevent(k)==0) then ! no change
  newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k)
  didevent(k)=1
!  write(6,'("I AM HERE 1, k=",i6)') k
  write(6,'("recheck: newnum=",i9,", k=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 thenendif 

if ( fbeg(k+1)-fend(k)==1 .and. didevent(k)==0 ) then
    newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k+1)
  didevent(k)=1
  didevent(k+1)=1
!  write(6,'("I AM HERE 2, k=",i6)') k
  write(6,'("recheck: newnum=",i9,", k=",i9,", newfbeg=",i6,", newfend=",i6)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 then
enddo ! do k=1,numevents

if (didevent(numevents)==0) then
 newnum=newnum+1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)
 write(6,'("recheck: newnum=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,newfbeg(newnum),newfend(newnum)
endif

elseif (numevents == 1) then

 newnum=1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)

endif ! 2nd check: if (newnum  > 1) then
!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!

! check if some of the "new" joined events are only 1 hour apart
! SEE i=163

!numevents=newnum
if (numevents >0) numevents=newnum
fbeg=newfbeg
fend=newfend

if (numevents>1) then

write(6,'("! check if some of the newly joined re-check events are only 1 hour apart, and join those")')

newnum=0
newfbeg=0
newfend=0
didevent=0

do k=1,numevents-1
if ( fbeg(k+1)-fend(k) >1 .and. didevent(k)==0) then ! no change
  newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k)
  didevent(k)=1
  write(6,'("I AM HERE 1, k=",i6)') k
  write(6,'("recheck 2: newnum=",i9,", k=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 thenendif 

if ( fbeg(k+1)-fend(k)==1 .and. didevent(k)==0 ) then
    newnum=newnum+1
  newfbeg(newnum)=fbeg(k)
  newfend(newnum)=fend(k+1)
  didevent(k)=1
  didevent(k+1)=1
  write(6,'("I AM HERE 2, k=",i9)') k
  write(6,'("recheck 2: newnum=",i9,", k=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,k,newfbeg(newnum),newfend(newnum)
endif ! if ( fbeg(k+1)-fend(k) ==1 .and. didevent(k)==0 then
enddo ! do k=1,numevents

if (didevent(numevents)==0) then
 newnum=newnum+1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)
 write(6,'("recheck 2: newnum=",i9,", newfbeg=",i9,", newfend=",i9)') newnum,newfbeg(newnum),newfend(newnum)
endif

elseif (numevents == 1) then

 newnum=1
 newfbeg(newnum)=fbeg(numevents)
 newfend(newnum)=fend(numevents)

endif ! 3rd check: if (newnum  > 1) then
!!!!!!!!!!!!!!!!!!


!!!!!!!!!!!!!!!!!!
! find the beg and end times and max duration for multiple events
dur=0
ddur=0
do k=1,newnum
 ddur=newfend(k) - newfbeg(k) 
 if (ddur>dur) then
  dur=ddur
  fog_onset(i)=newfbeg(k)
  fog_disip(i)=newfend(k)
  fog_dur(i)=dur
!  if (fcst(nprog)==1) fog_dur(i)=dur+1  ! if fog at end of period, add 1 hr because fend wasn't end +1, as it is if fog ended earlier than k=nprog
 endif
enddo
!  translate the beg and end times into 1-13 so we can use Chris' color chart in script fogtiming_make_images
call colr(runh,daynum,fog_onset(i),fog_disip(i),onset_colr(i),disip_colr(i))
write (6,'("i=",i9,", fog_onset=",i9,", fog_disip=",i9,", fog_dur=",i9," hours, onset_colr=",i9,", disip_colr=",i9)') &
            i, fog_onset(i), fog_disip(i), fog_dur(i), onset_colr(i), disip_colr(i) 

endif ! if (maxval(fcst)==0) then


enddo ! do i=1,ni*nj


! write out standard file of the colors arrays to plot images with

write(6,'("I AM HERE 1")')
call flush(6)
! query the first member of liste1 to get GEM parameter values

fog_beg=float(onset_colr)
fog_end=float(disip_colr)
fog_len=float(fog_dur)

ierr=fstprm(liste1(1),dstmp,deet,npas,ni,nj,nk,nbits,datyp,ip1, &
     ip2,ip3,typvar,nomvar,etiket,grtyp,ig1,ig2,ig3, &
     ig4,swa,lng,dltf,ubc,extra1,extra2,extra3)

write(6,'("I AM HERE 2")')
call flush(6)
ierr=fstecr(fog_beg,work,-nbits,2,dstmp,deet,npas,ni, &
     nj,1,ip1,ip2,ip3,typvar,'FBEG','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)


write(6,'("I AM HERE 3")')
call flush(6)
ierr=fstecr(fog_end(1),work,-nbits,2,dstmp,deet,npas,ni, &
     nj,1,ip1,ip2,ip3,typvar,'FEND','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)


write(6,'("I AM HERE 4")')
call flush(6)
ierr=fstecr(fog_len(1),work,-nbits,2,dstmp,deet,npas,ni, &
     nj,1,ip1,ip2,ip3,typvar,'FDUR','FOG',grtyp, &
     ig1,ig2,ig3,ig4,datyp,.true.)


ierr=fstfrm(1)
ierr=fstfrm(2)

contains

subroutine colr(runh,daynum,fog_onset,fog_disip,onset_colr,disip_colr)
!  translate the beg and end times into 1-13 so we can use Chris' color chart in script fogtiming_make_images

implicit none

integer runh,daynum,fog_onset,fog_disip,onset_colr,disip_colr

onset_colr=0
disip_colr=0

if (runh==0 .and. daynum==1) then  ! times 20-25 won't occur for day 1, but will for day 2 and for all 12Z runs

if (fog_onset==1) then
  onset_colr=4 ! 01Z (purple)
elseif (fog_onset==2 .or. fog_onset==3) then
  onset_colr=5 ! 02Z or 03Z
elseif (fog_onset==4 .or. fog_onset==5) then 
  onset_colr=6 ! 04Z or 05Z
elseif (fog_onset==6 .or. fog_onset==7) then
  onset_colr=7 ! 06Z or 07Z
elseif (fog_onset==8 .or. fog_onset==9) then
  onset_colr=8 ! 08Z or 09Z
elseif (fog_onset==10 .or. fog_onset==11) then 
  onset_colr=9 ! 10Z or 11Z
elseif (fog_onset==12 .or. fog_onset==13) then 
  onset_colr=10! 12Z or 13Z
elseif (fog_onset==14 .or. fog_onset==15) then 
  onset_colr=11! 14Z or 15Z
elseif (fog_onset==16 .or. fog_onset==17) then 
  onset_colr=12! 16Z or 17Z
elseif (fog_onset==18 .or. fog_onset==19) then 
  onset_colr=1 ! 18Z day 1 (lt grey)
endif

if (fog_disip==1) then
  disip_colr=4 ! 01Z (purple)
elseif (fog_disip==2 .or. fog_disip==3) then
  disip_colr=5 ! 02Z or 03Z
elseif (fog_disip==4 .or. fog_disip==5) then 
  disip_colr=6 ! 04Z or 05Z
elseif (fog_disip==6 .or. fog_disip==7) then
  disip_colr=7 ! 06Z or 07Z
elseif (fog_disip==8 .or. fog_disip==9) then
  disip_colr=8 ! 08Z or 09Z
elseif (fog_disip==10 .or. fog_disip==11) then 
  disip_colr=9 ! 10Z or 11Z
elseif (fog_disip==12 .or. fog_disip==13) then 
  disip_colr=10! 12Z or 13Z
elseif (fog_disip==14 .or. fog_disip==15) then 
  disip_colr=11! 14Z or 15Z
elseif (fog_disip==16 .or. fog_disip==17) then 
  disip_colr=12! 16Z or 17Z
elseif (fog_disip==18 .or. fog_disip==19) then 
  disip_colr=1 ! 18Z day 1 (lt grey)
endif

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
else

if (fog_onset==1 .or. fog_onset==2) then
  onset_colr=1 ! 18Z or 19Z day 1 (lt grey)
elseif (fog_onset==3 .or. fog_onset==4) then
  onset_colr=2 ! 20Z or 21Z
elseif (fog_onset==5 .or. fog_onset==6) then 
  onset_colr=3 ! 22Z or 23Z
elseif (fog_onset==7 .or. fog_onset==8) then
  onset_colr=4 ! 00Z or 01Z
elseif (fog_onset==9 .or. fog_onset==10) then
  onset_colr=5 ! 02Z or 03Z
elseif (fog_onset==11 .or. fog_onset==12) then 
  onset_colr=6 ! 04Z or 05Z
elseif (fog_onset==13 .or. fog_onset==14) then 
  onset_colr=7 ! 06Z or 07Z
elseif (fog_onset==15 .or. fog_onset==16) then 
  onset_colr=8 ! 08Z or 09Z
elseif (fog_onset==17 .or. fog_onset==18) then 
  onset_colr=9 ! 10Z or 11Z
elseif (fog_onset==19 .or. fog_onset==20) then 
  onset_colr=10 ! 12Z or 13Z
elseif (fog_onset==21 .or. fog_onset==22) then 
  onset_colr=11 ! 14Z or 15Z
elseif (fog_onset==23 .or. fog_onset==24) then 
  onset_colr=12 ! 16Z or 17Z
elseif (fog_onset==25) then 
  onset_colr=13 ! 18Z day 2 (dk red)
endif

if (fog_disip==1 .or. fog_disip==2) then
  disip_colr=1 ! 18Z or 19Z day 1 (lt grey)
elseif (fog_disip==3 .or. fog_disip==4) then
  disip_colr=2 ! 20Z or 21Z
elseif (fog_disip==5 .or. fog_disip==6) then 
  disip_colr=3 ! 22Z or 23Z
elseif (fog_disip==7 .or. fog_disip==8) then
  disip_colr=4 ! 00Z or 21Z
elseif (fog_disip==9 .or. fog_disip==10) then
  disip_colr=5 ! 02Z or 21Z
elseif (fog_disip==11 .or. fog_disip==12) then 
  disip_colr=6 ! 04Z or 21Z
elseif (fog_disip==13 .or. fog_disip==14) then 
  disip_colr=7 ! 06Z or 21Z
elseif (fog_disip==15 .or. fog_disip==16) then 
  disip_colr=8 ! 08Z or 21Z
elseif (fog_disip==17 .or. fog_disip==18) then 
  disip_colr=9 ! 10Z or 21Z
elseif (fog_disip==19 .or. fog_disip==20) then 
  disip_colr=10 ! 12Z or 21Z
elseif (fog_disip==21 .or. fog_disip==22) then 
  disip_colr=11 ! 14Z or 21Z
elseif (fog_disip==23 .or. fog_disip==24) then 
  disip_colr=12 ! 16Z or 21Z
elseif (fog_disip==25) then 
  disip_colr=13 ! 18Z day 2 (dk red)
endif

endif

end subroutine
end program



