!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
! MODEL  BFM - Biogeochemical Flux Model version 2.50-g
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
!BOP
!
! !ROUTINE: CO2
!
! DESCRIPTION
!   !

!   This file is generated directly from OpenSesame model code, using a code 
!   generator which transposes from the sesame meta language into F90.
!   F90 code generator written by P. Ruardij.
!   structure of the code based on ideas of M. Vichi.
!
! !INTERFACE
  module mem_CO2
!
! !USES:

  use global_mem,only:RLEN,LOGUNIT,NMLUNIT,NML_OPEN,NML_READ,error_msg_prn

!  
!
! !AUTHORS
!   !
!
! !REVISION_HISTORY
!   !
!
! COPYING
!   
!   Copyright (C) 2006 P. Ruardij and M. Vichi
!   (rua@nioz.nl, vichi@bo.ingv.it)
!
!   This program is free software; you can redistribute it and/or modify
!   it under the terms of the GNU General Public License as published by
!   the Free Software Foundation;
!   This program is distributed in the hope that it will be useful,
!   but WITHOUT ANY WARRANTY; without even the implied warranty of
!   MERCHANTEABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!   GNU General Public License for more details.
!
!EOP
!-------------------------------------------------------------------------!
!BOC
!
!
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! Implicit typing is never allowed
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  IMPLICIT NONE
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! Default all is public
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  public
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! CO2 PARAMETERS (read from nml)
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  integer  :: MethodCalcCO2  
  !  All parameter were copied from the .p-file:
  ! 	pCO2_air = 365.0E-6   # unit :1.e-6 atm
  real(RLEN)  :: pCO2_air  !change ########3  365.0E-6 ;  # unit :1.e-6 atm
  ! =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-Ruth
  ! 	pCO2_air = 800.0E-6
  ! 	pCO2_air = 1200.0E-6
  ! 	pCO2_air = 1600.0E-6
  ! 	pCO2_air = 2000.0E-6
  ! =-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=Ruth
  ! 	non-seasonal assumption(!) (Feb. 1995)
  real(RLEN) :: p_qhK4K3n= 1.0! proportion between H+ and N transfer removal/NH4-->NO3 in nitrification
  real(RLEN) :: p_qhATo=0.5 ! proportion between H+ production and O2 consumption in anaerobic mineralization 
  real(RLEN) :: p_qhK3G4n=0.5 ! proportion between H+ production and denitrification in anaerobic mineralization 
  logical :: use_river_alkalinity_lookup=.false.
  character(len=256) :: river_alkalinity_lookup='river_alkalinity_lookup.dat'
  real(RLEN) :: p_river_O3h_fallback=0.0_RLEN
  integer :: n_river_alkalinity_lookup=0
  integer,parameter :: max_river_alkalinity_warnings=10000
  integer :: n_river_alkalinity_warnings=0
  character(len=64),allocatable :: river_alkalinity_name(:)
  real(RLEN),allocatable :: river_alkalinity_value(:)
  character(len=64) :: river_alkalinity_warning_name(max_river_alkalinity_warnings)
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! SHARED PUBLIC FUNCTIONS (must be explicited below "contains")

  public InitCO2
  public GetRiverAlkalinityFallback
  contains

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  subroutine InitCO2()

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  namelist /CO2_parameters/ MethodCalcCO2,pCO2_air, p_qhK4K3n,p_qhATo,P_qhK3G4n, &
       use_river_alkalinity_lookup,river_alkalinity_lookup,p_river_O3h_fallback
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=

  !BEGIN compute
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=

  !  Open the namelist file(s)
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=

write(LOGUNIT,*) "#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-"
   write(LOGUNIT,*) "#  Reading CO2 parameters.."
open(NMLUNIT,file='CO2.nml',status='old',action='read',err=100)
    read(NMLUNIT,nml=CO2_parameters,err=101)
    close(NMLUNIT)
    write(LOGUNIT,*) "#  Namelist is:"
    write(LOGUNIT,nml=CO2_parameters)
    call ReadRiverAlkalinityLookup()
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  !END compute
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  return
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! Local Error Messages
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
100 call error_msg_prn(NML_OPEN,"InitCO2.f90","CO2.nml")
101 call error_msg_prn(NML_READ,"InitCO2.f90","CO2_parameters")
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  end  subroutine InitCO2

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  subroutine ReadRiverAlkalinityLookup()

  integer,parameter :: unit=312
  integer :: ios
  integer :: n
  integer :: count
  character(len=512) :: line
  character(len=64) :: river_name
  real(RLEN) :: river_value

  if (.not.use_river_alkalinity_lookup) return

  open(unit,file=trim(river_alkalinity_lookup),status='old', &
       action='read',iostat=ios)
  if (ios.ne.0) then
    write(LOGUNIT,*) "WARNING: river alkalinity lookup not found: ", &
         trim(river_alkalinity_lookup)
    return
  endif

  count=0
  do
    read(unit,'(A)',iostat=ios) line
    if (ios.ne.0) exit
    line=adjustl(line)
    if (len_trim(line).eq.0) cycle
    if (line(1:1).eq.'#') cycle
    read(line,*,iostat=ios) river_name,river_value
    if (ios.eq.0) count=count+1
  enddo

  rewind(unit)
  if (allocated(river_alkalinity_name)) deallocate(river_alkalinity_name)
  if (allocated(river_alkalinity_value)) deallocate(river_alkalinity_value)
  allocate(river_alkalinity_name(count))
  allocate(river_alkalinity_value(count))

  n=0
  do
    read(unit,'(A)',iostat=ios) line
    if (ios.ne.0) exit
    line=adjustl(line)
    if (len_trim(line).eq.0) cycle
    if (line(1:1).eq.'#') cycle
    read(line,*,iostat=ios) river_name,river_value
    if (ios.eq.0) then
      n=n+1
      river_alkalinity_name(n)=trim(river_name)
      river_alkalinity_value(n)=river_value
    endif
  enddo
  close(unit)

  n_river_alkalinity_lookup=n
  write(LOGUNIT,*) "River alkalinity lookup entries read: ", &
       n_river_alkalinity_lookup

  end subroutine ReadRiverAlkalinityLookup

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  subroutine GetRiverAlkalinityFallback(river_name,value,found)

  character(len=*),intent(IN) :: river_name
  real(RLEN),intent(OUT) :: value
  logical,intent(OUT) :: found
  integer :: n

  found=.false.
  value=p_river_O3h_fallback

  if (use_river_alkalinity_lookup) then
    do n=1,n_river_alkalinity_lookup
      if (trim(river_alkalinity_name(n)).eq.trim(river_name)) then
        value=river_alkalinity_value(n)
        found=.true.
        return
      endif
    enddo
    call WarnMissingRiverAlkalinity(river_name)
  endif

  if (.not.use_river_alkalinity_lookup) found=.true.

  end subroutine GetRiverAlkalinityFallback

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  subroutine WarnMissingRiverAlkalinity(river_name)

  character(len=*),intent(IN) :: river_name
  integer :: n

  do n=1,n_river_alkalinity_warnings
    if (trim(river_alkalinity_warning_name(n)).eq.trim(river_name)) return
  enddo

  write(LOGUNIT,*) "no alkalinity data provided for ", trim(river_name), &
       ", continuing with 0.0"

  if (n_river_alkalinity_warnings.lt.max_river_alkalinity_warnings) then
    n_river_alkalinity_warnings=n_river_alkalinity_warnings+1
    river_alkalinity_warning_name(n_river_alkalinity_warnings)=trim(river_name)
  endif

  end subroutine WarnMissingRiverAlkalinity

  end module mem_CO2
!BOP
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
! MODEL  BFM - Biogeochemical Flux Model version 2.50
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
