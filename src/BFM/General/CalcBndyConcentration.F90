#include "DEBUG.h"

!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
! MODEL  BFM - Biogeochemical Flux Model version 2.50-g
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
!BOP
!
! !ROUTINE: CalcBndyConentration.f90
!
! DESCRIPTION
!   !
    ! Calculation of Column values....
    ! This routine is meant to use in 3D-model to calculate the river concentration.

!
! !INTERFACE
  SUBROUTINE CalcBndyConcentration(area,side,numc,kmax,mode,depend, &
                           multi,rho,salt,temp, cc_old,cc_inout,error)

!
! !USES:

  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! Modules (use of ONLY is strongly encouraged!)
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=

  use global_mem, ONLY:RLEN,LOGUNIT,NZERO,ZERO,DONE
  use mem, ONLY: ppO3h,ppO3c,ppP1c,ppP1s,ppR3c,ppP6c,iiP6,ppPcc,OCDepth,ppB1c,ppBac
  use mem_phaeo,only: LIMIT_BOUND
  use global_interface,ONLY:PhaeocystisCalc
  use mem_globalfun,   ONLY: insw_vector

!
!
! !AUTHORS
!   P. Ruardij
!
! !REVISION_HISTORY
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
  character(len=*),intent(IN)            :: area
  character(len=*),intent(IN)            :: side
  integer,intent(IN)                     :: numc,kmax,mode,depend
  real(RLEN),intent(IN)                  :: multi
  real(RLEN),intent(IN)                  :: temp(0:kmax)
  real(RLEN),intent(IN)                  :: salt(0:kmax)
  real(RLEN),intent(IN)                  :: rho(0:kmax)
  real(RLEN),intent(IN)                  :: cc_old(0:kmax,1:numc)
  real(RLEN),intent(INOUT)               :: cc_inout(0:kmax,1:numc)
  integer,intent(OUT)                    :: error
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  ! local variables
  !-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=
  real(RLEN)                             :: temp_corr(0:kmax)
  real(RLEN)                             :: old_DIC(0:kmax)
  real(RLEN)                             :: p(0:kmax)
  real(RLEN)                             :: mDepth
  integer                                :: m,n(1),j

  ! bdy_3d decides whether a limit_* function case is supported before calling
  ! this routine. Keeping this original argument list avoids stale Fortran
  ! module-interface problems in the legacy GETM-BFM build tree.
  error=0

  if ( mode.eq.0) return

  !---------------------------------------------------------------------
  ! Existing generic function modes.
  !---------------------------------------------------------------------
  if(mode.eq.depend.and.multi.gt.0.0) then
        cc_inout(0:kmax,mode)=cc_inout(0:kmax,mode) *multi
  elseif (mode.gt.0.and.depend>0.and.depend<=numc) then
        cc_inout(0:kmax,mode)=cc_inout(0:kmax,depend) &
            *cc_old(0:kmax,mode)/(NZERO+cc_old(0:kmax,depend))
        if (multi.gt.0.0) then
          cc_inout(0:kmax,mode)=max(cc_inout(0:kmax,mode),cc_inout(0:kmax,depend)*multi)
        endif
     return
  elseif (mode.eq.ppbac) then
        cc_inout(0:kmax,mode)=min(cc_inout(0:kmax,mode),cc_inout(0:kmax,ppB1c))

  !---------------------------------------------------------------------
  ! PROPOSED CHANGE: carbonate boundary function ownership stays here.
  !
  ! bdy_3d only dispatches. This routine decides that O3h/O3c are handled.
  ! O3h is set by the layer-wise salinity-to-alkalinity helper below. O3c is
  ! then adjusted by the existing INCLUDE_PELCO2 block after this branch,
  ! preserving the old DIC safety logic.
  !---------------------------------------------------------------------
  elseif (mode.eq.ppO3h.or.mode.eq.ppO3c) then
       call CalcBoundaryAlkalinityFromSalinity(kmax,salt,temp,rho, &
                                               cc_old(:,ppO3h), &
                                               cc_inout(:,ppO3h))

  !---------------------------------------------------------------------
  ! Existing Phaeocystis detritus boundary function.
  !---------------------------------------------------------------------
  elseif (mode.eq.ppR3c) then
    p=DONE
    where(cc_inout(:,ppP6c) >1.0D-10)p=cc_inout(:,ppP6c)/(NZERO+ cc_inout(:,ppPcc))
    p=insw_vector(1.99D+00-p)*cc_inout(:,ppP6c)
    call PhaeocystisCalc(LIMIT_BOUND,iiP6,cc_inout(:,ppR3c),p,ZERO)
  endif
  select case (mode)
#ifdef INCLUDE_PELCO2
    case (ppO3h)
       !See above
    case (ppO3c)
       old_DIC(1:kmax)=cc_inout(1:kmax,ppO3c)
       mDepth=OCDepth(1)
       p=OCDepth/mDepth
       call CalcCO2SatInField(kmax,numc,rho(1:kmax),temp(1:kmax), &
                                        salt(1:kmax),cc_inout(1:kmax,1:numc))
       cc_inout(1:kmax,ppO3c)=cc_inout(1:kmax,ppO3c)*(DONE-p)+p*old_DIC(1:kmax)
       temp_corr(1:kmax)=abs(old_DIC(1:kmax)/cc_inout(1:kmax,ppO3c)-1.0)
       n=maxloc(temp_corr);m=n(1)
       if (abs(temp_corr(m))> 0.10) error=1;
       if (error.eq.1) then
         write(LOGUNIT,*) &
          'Boundary for O3c reset to equilibrium value in at least in one layer'
         write(LOGUNIT,*) 'old:',old_DIC(m),'new:',cc_inout(m,ppO3c);
         forall (j=1:kmax,temp_corr(j)> 0.10) &
         cc_inout(j,ppO3c)= max(0.95* cc_inout(j,ppO3c), &
              min(1.05*cc_inout(j,ppO3c),0.5*(cc_inout(j,ppO3c)+old_DIC(j))))
       endif
#endif
  end select

  end

!=======================================================================
! PROPOSED CHANGE: single alkalinity-from-salinity boundary hook
!
! This helper isolates the equation that will be replaced after fitting a
! unified salinity-to-alkalinity relationship. It is intentionally called for
! the whole vertical column so each layer can use its own salinity and density.
!=======================================================================
  subroutine CalcBoundaryAlkalinityFromSalinity(kmax,salt,temp,rho,old_alk,alk)
  use global_mem, ONLY:RLEN
  IMPLICIT NONE
  integer,intent(IN)                     :: kmax
  real(RLEN),intent(IN)                  :: salt(0:kmax)
  real(RLEN),intent(IN)                  :: temp(0:kmax)
  real(RLEN),intent(IN)                  :: rho(0:kmax)
  real(RLEN),intent(IN)                  :: old_alk(0:kmax)
  real(RLEN),intent(OUT)                 :: alk(0:kmax)
  real(RLEN),parameter                   :: S_CRIT_ALK=32.0_RLEN
  real(RLEN),parameter                   :: O3H_FIXED_FALLBACK=2350.0_RLEN
  real(RLEN),parameter                   :: O3H_MIN_VALID=0.0_RLEN
  real(RLEN),parameter                   :: O3H_MAX_VALID=5000.0_RLEN
  real(RLEN)                             :: salinity
  real(RLEN)                             :: temp_eff
  real(RLEN)                             :: alk_umol_kg
  logical                                :: can_calculate
  logical                                :: old_alk_valid
  integer                                :: k

  ! Proposed single boundary-alkalinity hook. The equation is applied
  ! independently at each vertical level so salinity stratification and
  ! haloclines are preserved in the O3h boundary profile.
  !
  ! Regime selection is salinity-only. Below S_CRIT_ALK, use a brackish
  ! Baltic/Kattegat TA-S relation. At or above S_CRIT_ALK, use the North
  ! Atlantic salinity-temperature relation. No boundary side, boundary name,
  ! depth correction, or halocline detection is used.
  !
  ! S_CRIT_ALK separates brackish Baltic/Kattegat-influenced boundary water
  ! from North Atlantic marine boundary water for this NWES setup. Keep it
  ! explicit so sensitivity tests can compare 31, 32, and 33 before production.
  !
  ! The empirical equations return TA in umol kg-1. Convert to BFM O3h
  ! mmol eq m-3 with layer density.
  !
  ! Arrays are dimensioned 0:kmax because GETM stores boundary/restart state on
  ! that shape, but the pelagic water-column boxes are 1:kmax. Level 0 is not a
  ! physical scalar layer; GETM marks T/S there as missing, and rho is not
  ! updated there by the equation of state. Therefore calculate only physical
  ! layers and mirror layer 1 into slot 0 for storage consistency.
  if (kmax.lt.1) then
     alk=0.0_RLEN
     return
  endif

  do k=1,kmax
     can_calculate = salt(k).ge.0.0_RLEN .and. salt(k).le.45.0_RLEN .and. &
                     temp(k).gt.-5.0_RLEN .and. temp(k).lt.40.0_RLEN .and. &
                     rho(k).gt.900.0_RLEN .and. rho(k).lt.1200.0_RLEN

     if (can_calculate) then
        salinity=max(0.0_RLEN,min(37.0_RLEN,salt(k)))
        temp_eff=max(0.0_RLEN,min(20.0_RLEN,temp(k)))

        if (salinity.lt.S_CRIT_ALK) then
           alk_umol_kg=1470.0_RLEN + 25.3_RLEN*salinity
        else
           alk_umol_kg=2305.0_RLEN &
             +53.97_RLEN*(salinity-35.0_RLEN) &
             +2.74_RLEN*(salinity-35.0_RLEN)**2 &
             -1.16_RLEN*(temp_eff-20.0_RLEN) &
             -0.040_RLEN*(temp_eff-20.0_RLEN)**2
        endif

        alk(k)=alk_umol_kg*rho(k)/1000.0_RLEN
     else
        ! Calculation fallback: first keep the adjacent/hotstart/source-cell
        ! O3h value if it is physically usable. The fixed 2350 mmol eq m-3
        ! value is an O3h alkalinity fallback only; it is not a DIC/O3c
        ! fallback.
        old_alk_valid = old_alk(k).gt.O3H_MIN_VALID .and. &
                        old_alk(k).lt.O3H_MAX_VALID
        if (old_alk_valid) then
           alk(k)=max(O3H_MIN_VALID,min(O3H_MAX_VALID,old_alk(k)))
        else
           alk(k)=O3H_FIXED_FALLBACK
        endif
     endif
  end do
  alk(0)=alk(1)

  end subroutine CalcBoundaryAlkalinityFromSalinity
!=======================================================================
! END PROPOSED CHANGE: single alkalinity-from-salinity boundary hook
!=======================================================================
!BOP
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
! MODEL  BFM - Biogeochemical Flux Model version 2.50
!-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-
