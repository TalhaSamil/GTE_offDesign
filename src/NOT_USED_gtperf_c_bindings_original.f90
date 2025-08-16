module gtperf_c_bindings
  use iso_c_binding
  implicit none

  ! simple process-wide error latch (optional)
  integer(c_int), save :: last_error_c = 0
contains

  ! ------------ helpers ------------
  pure function cstr_len(cbuf, nmax) result(n)
    !! Find length up to first NUL (or nmax if none).
    character(kind=c_char), intent(in) :: cbuf(*)
    integer(c_size_t),     value       :: nmax
    integer(c_int) :: n
    integer(c_size_t) :: i
    n = 0
    do i = 1_c_size_t, nmax
      if (cbuf(i) == c_null_char) exit
      n = n + 1
    end do
  end function cstr_len

  subroutine copy_cstr_to_fstr(c_ptr_buf, nmax, fstr)
    type(c_ptr),              value :: c_ptr_buf
    integer(c_size_t),        value :: nmax
    character(len=*), intent(out)   :: fstr
    character(kind=c_char), pointer :: cbuf(:)
    integer(c_int) :: n, i
    call c_f_pointer(c_ptr_buf, cbuf, [nmax])
    n = min(len(fstr), cstr_len(cbuf, nmax))
    fstr = ' '
    do i = 1, n
      fstr(i:i) = transfer(cbuf(i), 'a')
    end do
  end subroutine copy_cstr_to_fstr

  ! ------------ external original routines ------------
  interface
    subroutine COMPRESSOR_DP(T1,P1,PR,ETA,XM2,W1,FAR,WAR, &
         W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,&
         FIS2,R2,FAR2,WAR2,PWR_DMD)
      use iso_fortran_env
      implicit none
      real*8 :: T1,P1,PR,ETA,XM2,W1,FAR,WAR, W2,T2,TS2,P2,&
      PS2,VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,&
      WAR2,PWR_DMD
    end subroutine

    subroutine COMPRESSOR_OD(T1,P1,A2,FAR,WAR,BETA,XNR, &
         W1RSTDTABLE,ETATABLE,PRTABLE,RNI1,F1,RNI2,F2, &
         XNR_ARRAY,BETA_ARRAY,NROW,NCOL,SURGELINE_PR, &
         SURGELINE_W1RSTD,N_SL,W1,W2,T2,TS2,P2,PS2,VEL2,&
         XM2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2, &
         PWR_DMD,SM,W1RSTD,ETA,PR,XN,ERROR)
      use iso_fortran_env
      implicit none
      integer :: NROW,NCOL,N_SL,ERROR
      real*8 :: T1,P1,A2,FAR,WAR,BETA,XNR,RNI1,F1,RNI2,F2
      real*8 :: W1RSTDTABLE(NROW,NCOL),ETATABLE(NROW,NCOL),&
                PRTABLE(NROW,NCOL)
      real*8 :: XNR_ARRAY(NROW),BETA_ARRAY(NCOL),&
                SURGELINE_PR(N_SL),SURGELINE_W1RSTD(N_SL)
      real*8 :: W1,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,&
                H2,HS2,FI2,FIS2,R2,FAR2,WAR2
      real*8 :: PWR_DMD,SM,W1RSTD,ETA,PR,XN
    end subroutine

    subroutine COMBUSTOR(OPTION,MODE,FUEL,TRACE,T1,T2, &
         P1,PR,ETA,XM2,W1,LHV,FAR1,WAR1,W2,WFUEL,TS2,P2,PS2, &
         VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,&
         WAR2,SPECIES)
      use iso_fortran_env
      implicit none
      integer :: OPTION,MODE,FUEL,TRACE
      real*8 :: T1,T2,P1,PR,ETA,XM2,W1,LHV,FAR1,WAR1,W2,&
          WFUEL,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,&
          FIS2,R2,FAR2,WAR2
      character*800 :: SPECIES
    end subroutine

    subroutine TURBINE_DP(T1, WAR1, FAR1, P1, PW_COMP, ETA_M,&
               ETA_I, XM2, W1, NSTG, WCNGV1, WCR1, WCNGV2, &
               WCR2, WCNGV3, WCR3, HCNGV1,HCR1, HCNGV2, HCR2, &
               HCNGV3, HCR3, FARCOOL, CPWX, PR, P2, T2, WAR2, &
               FAR2, A2, W2, T1VIRTUAL, T11, TS2, PS2,VEL2, &
               RHO2, CP2, CPS2, H2, HS2, FI2, FIS2, R2)
      use iso_fortran_env
      implicit none
      integer :: NSTG
      real*8 :: T1, WAR1, FAR1, P1, PW_COMP, ETA_M, ETA_I, & 
                XM2, W1
      real*8 :: WCNGV1,WCR1,WCNGV2,WCR2,WCNGV3,WCR3,HCNGV1,&
                HCR1,HCNGV2,HCR2,HCNGV3,HCR3,FARCOOL,CPWX
      real*8 :: PR,P2,T2,WAR2,FAR2,A2,W2,T1VIRTUAL,T11,TS2,&
                PS2,VEL2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2
    end subroutine

    subroutine TURBINE_OD(T1,P1,A2,FAR1,WAR1,NSTG,WCNGV1,WCR1,&
               WCNGV2,WCR2,WCNGV3,WCR3,HCNGV1,HCR1,HCNGV2,HCR2,&
               HCNGV3,HCR3,FARCOOL,BETA,XNR,W1RSTDTABLE,&
               ETATABLE,PRMINARRAY,PRMAXARRAY,RNI1,F1,RNI2,&
               F2,XNR_ARRAY,BETA_ARRAY,NROW,NCOL,T1VIRTUAL,T11,&
               W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,H2,HS2,&
               FI2,FIS2,R2,FAR2,WAR2,PWR_SUPPLIED,PR,ETA,&
               W1RSTD,XN,ERROR)
      use iso_fortran_env
      implicit none
      integer :: NROW,NCOL,NSTG,ERROR
      real*8 :: T1,P1,A2,FAR1,WAR1,BETA,XNR,RNI1,F1,RNI2,F2
      real*8 :: W1RSTDTABLE(NROW,NCOL),ETATABLE(NROW,NCOL),&
                PRMINARRAY(NROW),PRMAXARRAY(NROW),&
                XNR_ARRAY(NROW),BETA_ARRAY(NCOL)
      real*8 :: T1VIRTUAL,T11,W2,T2,TS2,P2,PS2,VEL2,XM2,&
                RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,&
                WAR2,PWR_SUPPLIED,PR,ETA,W1RSTD,XN
    end subroutine

    subroutine MIXER_DP(T16, P16, W16, FAR16, WAR16, T6, P6, &
               W6, FAR6, WAR6, PRC, PRH, PRM, A2, XM2, ACI, &
               AHI, XMCI, XMHI, PSCI, PSHI, T2, P2, PS2, &
               W2, FAR2, WAR2)
      use iso_fortran_env
      implicit none
      real*8 :: T16,P16,W16,FAR16,WAR16,T6,P6,W6,FAR6,&
                WAR6,PRC,PRH,PRM,A2,XM2,ACI,AHI,XMCI,&
                XMHI,PSCI,PSHI,T2,P2,PS2,W2,FAR2,WAR2
    end subroutine

    subroutine CONDI_NOZZLE_OD(T7, P7, A7, FAR7, WAR7, PSAMB,&
               A8, A9, CD8, W7, TS7, PS7, XM7, T8, P8, W8, &
               PS8, TS8, XM8, FAR8, WAR8, T9, P9, W9, PS9, &
               TS9, XM9, V9, FAR9, WAR9, NPR, ISCHOKED, &
               NOZZLE_STATE, ERROR)
      use iso_fortran_env
      implicit none
      integer :: NOZZLE_STATE, ERROR
      logical :: ISCHOKED
      real*8 :: T7,P7,A7,FAR7,WAR7,PSAMB,A8,A9,CD8,W7,TS7,&
                PS7,XM7,T8,P8,W8,PS8,TS8,XM8,FAR8,WAR8,T9,&
                P9,W9,PS9,TS9,XM9,V9,FAR9,WAR9,NPR
    end subroutine

    subroutine CD_NOZZLE(T7, P7, W7, FAR7, WAR7, PAMB, A9Q8, &
               CD8, T8, P8, W8, PS8, TS8, XM8, A8, FAR8, WAR8, &
               T9, P9, W9, PS9, TS9, XM9, A9, V9, FAR9, WAR9)
      use iso_fortran_env
      implicit none
      real*8 :: T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8,T8,P8,W8,&
                PS8,TS8,XM8,A8,FAR8,WAR8,T9,P9,W9,PS9,TS9,&
                XM9,A9,V9,FAR9,WAR9
    end subroutine

    subroutine READMAPFILE(MAPFILENAME, RNI1, F1, RNI2, F2, &
               W1RSTDTABLE, ETATABLE, PRTABLE, PRMINARRAY, &
               PRMAXARRAY, SURGELINE_PR, SURGELINE_W1RSTD, &
               XNR_ARRAY, BETA_ARRAY, NCOL, NROW, N_SL)
      implicit none
      character*200 :: MAPFILENAME
      integer :: NCOL,NROW,N_SL
      real*8 :: RNI1, F1, RNI2, F2
      real*8 :: W1RSTDTABLE(80,80), ETATABLE(80,80), &
                PRTABLE(80,80)
      real*8 :: PRMINARRAY(80), PRMAXARRAY(80), &
                SURGELINE_PR(80)
      real*8 :: XNR_ARRAY(80), BETA_ARRAY(80), &
                SURGELINE_W1RSTD(80)
    end subroutine

    subroutine BROYDN(X, N, CHECK)
      use iso_fortran_env
      implicit none
      integer :: N
      real*8  :: X(N)
      logical :: CHECK
    end subroutine
  end interface

  ! ------------ bind(C) wrappers ------------

  subroutine compressor_dp_c( T1,P1,PR,ETA,XM2,W1,FAR,WAR, &
             W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,HS2,&
             FI2,FIS2,R2,FAR2,WAR2,PWR_DMD, retcode) &
             bind(C, name="compressor_dp_c")
    use iso_c_binding
    implicit none
    real(c_double), intent(in)  :: T1,P1,PR,ETA,XM2,W1,FAR,WAR
    real(c_double), intent(out) :: W2,T2,TS2,P2,PS2,VEL2,A2,&
                                   RHO2,CP2,CPS2,H2,HS2,FI2,&
                                   FIS2,R2,FAR2,WAR2,PWR_DMD
    integer(c_int), intent(out) :: retcode
    retcode = 0_c_int
    call COMPRESSOR_DP(T1,P1,PR,ETA,XM2,W1,FAR,WAR, W2,T2,&
         TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,&
         R2,FAR2,WAR2,PWR_DMD)
  end subroutine

  subroutine compressor_od_c( T1,P1,A2,FAR,WAR,BETA,XNR, &
             W1RSTDTABLE,ETATABLE,PRTABLE, RNI1,F1,RNI2,F2, &
             XNR_ARRAY,BETA_ARRAY, NROW,NCOL,SURGELINE_PR, &
             SURGELINE_W1RSTD,N_SL, W1,W2,T2,TS2,P2,PS2, &
             VEL2,XM2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2, &
             PWR_DMD,SM,W1RSTD,ETA,PR,XN, error_code, retcode) &
             bind(C, name="compressor_od_c")
    use iso_c_binding
    implicit none
    integer(c_int), value :: NROW, NCOL, N_SL
    real(c_double), intent(in)  :: T1,P1,A2,FAR,WAR,BETA,XNR
    real(c_double), intent(in)  :: W1RSTDTABLE(NROW,NCOL), &
                                   ETATABLE(NROW,NCOL), &
                                   PRTABLE(NROW,NCOL)
    real(c_double), intent(in)  :: XNR_ARRAY(NROW), &
                                   BETA_ARRAY(NCOL), &
                                   SURGELINE_PR(N_SL), &
                                   SURGELINE_W1RSTD(N_SL)
    real(c_double), intent(in)  :: RNI1,F1,RNI2,F2
    real(c_double), intent(out) :: W1,W2,T2,TS2,P2,PS2,VEL2, &
                                   XM2,RHO2,CP2,CPS2,H2,HS2, &
                                   FI2,FIS2,R2,FAR2,WAR2
    real(c_double), intent(out) :: PWR_DMD,SM,W1RSTD,ETA,PR,XN
    integer(c_int),  intent(out) :: error_code
    integer(c_int),  intent(out) :: retcode
    integer :: ERROR
    retcode = 0_c_int
    ERROR = 0
    call COMPRESSOR_OD(T1,P1,A2,FAR,WAR,BETA,XNR, W1RSTDTABLE, &
         ETATABLE,PRTABLE, RNI1,F1,RNI2,F2, XNR_ARRAY, &
         BETA_ARRAY,NROW,NCOL,SURGELINE_PR,SURGELINE_W1RSTD, &
         N_SL,W1,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,H2, &
         HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD,SM,W1RSTD,ETA,&
         PR,XN, ERROR)
    error_code = ERROR
    if (ERROR .ne. 0) retcode = ERROR
  end subroutine

  subroutine combustor_c(option,mode,fuel,trace, T1,T2,P1,PR, &
             ETA,XM2,W1,LHV,FAR1,WAR1, W2,WFUEL,TS2,P2,PS2, &
             VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2, & 
             WAR2, species_buf, species_buf_len, retcode) & 
             bind(C, name="combustor_c")
    use iso_c_binding
    implicit none
    integer(c_int), value :: option,mode,fuel,trace
    real(c_double), intent(in)  :: T1,T2,P1,PR,ETA,XM2,W1,LHV, &
                                   FAR1,WAR1
    real(c_double), intent(out) :: W2,WFUEL,TS2,P2,PS2,VEL2, &
                                   A2,RHO2,CP2,CPS2,H2,HS2,FI2, &
                                   FIS2,R2,FAR2,WAR2
    type(c_ptr),    value       :: species_buf
    integer(c_size_t), value    :: species_buf_len
    integer(c_int), intent(out) :: retcode
    character(len=800) :: SPECIES
    retcode = 0_c_int
    call COMBUSTOR(option,mode,fuel,trace, T1,T2,P1,PR,ETA,XM2, &
         W1,LHV,FAR1,WAR1, W2,WFUEL,TS2,P2,PS2,VEL2,A2,RHO2, &
         CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2, SPECIES)
    ! Copy SPECIES to caller buffer (truncate if needed)
    if (c_associated(species_buf)) then
      character(kind=c_char), pointer :: cbuf(:)
      integer(c_int) :: ncopy, i
      call c_f_pointer(species_buf, cbuf, [species_buf_len])
      ncopy = min(800, int(species_buf_len, kind=c_int))
      do i = 1, ncopy
        cbuf(i) = transfer(SPECIES(i:i), cbuf(1))
      end do
      if (ncopy < int(species_buf_len, kind=c_int)) & 
                                     cbuf(ncopy+1) = c_null_char
    end if
  end subroutine

  subroutine turbine_dp_c( &
             T1,WAR1,FAR1,P1,PW_COMP,ETA_M,ETA_I,XM2,W1,NSTG, &
             WCNGV1,WCR1,WCNGV2,WCR2,WCNGV3,WCR3,HCNGV1,HCR1, &
             HCNGV2,HCR2,HCNGV3,HCR3,FARCOOL,CPWX,&PR,P2,T2, &
             WAR2,FAR2,A2,W2,T1VIRTUAL,T11,TS2,PS2,VEL2,RHO2, &
             CP2,CPS2,H2,HS2,FI2,FIS2,R2, retcode) & 
             bind(C, name="turbine_dp_c")
    use iso_c_binding
    implicit none
    integer(c_int), value :: NSTG
    real(c_double), intent(in)  :: T1,WAR1,FAR1,P1,PW_COMP, &
                                   ETA_M,ETA_I,XM2,W1
    real(c_double), intent(in)  :: WCNGV1,WCR1,WCNGV2,WCR2, &
                                   WCNGV3,WCR3,HCNGV1,HCR1, &
                                   HCNGV2,HCR2,HCNGV3,HCR3, &
                                   FARCOOL,CPWX
    real(c_double), intent(out) :: PR,P2,T2,WAR2,FAR2,A2,W2, &
                                   T1VIRTUAL,T11,TS2,PS2,VEL2, &
                                   RHO2,CP2,CPS2,H2,HS2,FI2, &
                                   FIS2,R2
    integer(c_int), intent(out) :: retcode
    retcode = 0_c_int
    call TURBINE_DP(T1,WAR1,FAR1,P1,PW_COMP,ETA_M,ETA_I,XM2, &
         W1,NSTG, WCNGV1,WCR1,WCNGV2,WCR2,WCNGV3,WCR3,HCNGV1, &
         HCR1,HCNGV2,HCR2,HCNGV3,HCR3,FARCOOL,CPWX, PR,P2,T2, &
         WAR2,FAR2,A2,W2,T1VIRTUAL,T11,TS2,PS2,VEL2,RHO2,CP2, &
         CPS2,H2,HS2,FI2,FIS2,R2)
  end subroutine

  subroutine turbine_od_c( T1,P1,A2,FAR1,WAR1,NSTG,WCNGV1,WCR1, &
             WCNGV2,WCR2,WCNGV3,WCR3,HCNGV1,HCR1,HCNGV2,HCR2, &
             HCNGV3,HCR3,FARCOOL, BETA,XNR,W1RSTDTABLE, &
             ETATABLE,PRMINARRAY,PRMAXARRAY,RNI1,F1,RNI2,F2, &
             XNR_ARRAY,BETA_ARRAY, NROW,NCOL, T1VIRTUAL,T11, &
             W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,H2,HS2, &
             FI2,FIS2,R2,FAR2,WAR2, PWR_SUPPLIED,PR,ETA,W1RSTD, &
             XN, error_code, retcode) bind(C, name="turbine_od_c")
    use iso_c_binding
    implicit none
    integer(c_int), value :: NROW, NCOL, NSTG
    real(c_double), intent(in)  :: T1,P1,A2,FAR1,WAR1,BETA, &
                                   XNR,RNI1,F1,RNI2,F2
    real(c_double), intent(in)  :: W1RSTDTABLE(NROW,NCOL), &
                                   ETATABLE(NROW,NCOL), &
                                   PRMINARRAY(NROW), &
                                   PRMAXARRAY(NROW)
    real(c_double), intent(in)  :: XNR_ARRAY(NROW), &
                                   BETA_ARRAY(NCOL)
    real(c_double), intent(out) :: T1VIRTUAL,T11,W2,T2,TS2,P2, &
                                   PS2,VEL2,XM2,RHO2,CP2,CPS2, &
                                   H2,HS2,FI2,FIS2,R2,FAR2,WAR2
    real(c_double), intent(out) :: PWR_SUPPLIED,PR,ETA,W1RSTD,XN
    integer(c_int),  intent(out):: error_code, retcode
    integer :: ERROR
    retcode = 0_c_int
    ERROR=0
    call TURBINE_OD(T1,P1,A2,FAR1,WAR1,NSTG,WCNGV1,WCR1,WCNGV2, &
         WCR2,WCNGV3,WCR3,HCNGV1,HCR1,HCNGV2,HCR2,HCNGV3,HCR3, &
         FARCOOL, BETA,XNR,W1RSTDTABLE,ETATABLE,PRMINARRAY, &
         PRMAXARRAY,RNI1,F1,RNI2,F2,XNR_ARRAY,BETA_ARRAY,NROW, &
         NCOL, T1VIRTUAL,T11,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2, &
         CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_SUPPLIED, &
         PR,ETA,W1RSTD,XN, ERROR)
    error_code = ERROR
    if (ERROR .ne. 0) retcode = ERROR
  end subroutine

  subroutine mixer_dp_c( T16,P16,W16,FAR16,WAR16, T6,P6,W6, &
             FAR6,WAR6, PRC,PRH,PRM, A2,XM2, ACI,AHI,XMCI, &
             XMHI,PSCI,PSHI, T2,P2,PS2,W2,FAR2,WAR2, &
             retcode) bind(C, name="mixer_dp_c")
    use iso_c_binding
    implicit none
    real(c_double), intent(in)  :: T16,P16,W16,FAR16,WAR16, & 
                                   T6,P6,W6,FAR6,WAR6, PRC, &
                                   PRH,PRM, A2,XM2
    real(c_double), intent(out) :: ACI,AHI,XMCI,XMHI,PSCI, &
                                   PSHI, T2,P2,PS2,W2,FAR2,WAR2
    integer(c_int), intent(out) :: retcode
    retcode = 0_c_int
    call MIXER_DP(T16,P16,W16,FAR16,WAR16, T6,P6,W6,FAR6,WAR6, &
         PRC,PRH,PRM, A2,XM2, ACI,AHI,XMCI,XMHI,PSCI,PSHI, &
         T2,P2,PS2,W2,FAR2,WAR2)
  end subroutine

  subroutine condi_nozzle_od_c(T7,P7,A7,FAR7,WAR7,PSAMB,A8,A9, &
             CD8, W7,TS7,PS7,XM7, T8,P8,W8,PS8,TS8,XM8, FAR8, &
             WAR8, T9,P9,W9,PS9,TS9,XM9,V9,FAR9,WAR9, NPR, &
             ischoked_out, nozzle_state, error_code, retcode) & 
             bind(C, name="condi_nozzle_od_c")
    use iso_c_binding
    implicit none
    real(c_double), intent(in)  :: T7,P7,A7,FAR7,WAR7,PSAMB, &
                                   A8,A9,CD8
    real(c_double), intent(out) :: W7,TS7,PS7,XM7, T8,P8,W8, &
                                   PS8,TS8,XM8, FAR8,WAR8, T9, &
                                   P9,W9,PS9,TS9,XM9,V9,FAR9, &
                                   WAR9, NPR
    integer(c_int), intent(out) :: ischoked_out, nozzle_state, &
                                   error_code, retcode
    logical :: ISCHOKED
    integer :: ERROR
    retcode = 0_c_int
    ERROR = 0
    call CONDI_NOZZLE_OD(T7,P7,A7,FAR7,WAR7,PSAMB,A8,A9,CD8, & 
         W7,TS7,PS7,XM7, T8,P8,W8,PS8,TS8,XM8, FAR8,WAR8, &
         T9,P9,W9,PS9,TS9,XM9, V9,FAR9,WAR9, NPR, ISCHOKED, &
         nozzle_state, ERROR)
    ischoked_out = merge(1_c_int, 0_c_int, ISCHOKED)
    error_code = ERROR
    if (ERROR .ne. 0) retcode = ERROR
  end subroutine

  subroutine cd_nozzle_dp_c(T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8, &
             T8,P8,W8,PS8,TS8,XM8,A8,FAR8,WAR8, T9,P9,W9,PS9, &
             TS9,XM9,A9,V9,FAR9,WAR9, retcode) &
             bind(C, name="cd_nozzle_dp_c")
    use iso_c_binding
    implicit none
    real(c_double), intent(in)  :: T7,P7,W7,FAR7,WAR7,PAMB, &
                                   A9Q8,CD8
    real(c_double), intent(out) :: T8,P8,W8,PS8,TS8,XM8,A8, &
                                   FAR8,WAR8, T9,P9,W9,PS9, &
                                   TS9,XM9,A9,V9,FAR9,WAR9
    integer(c_int), intent(out) :: retcode
    retcode = 0_c_int
    call CD_NOZZLE(T7,P7,W7,FAR7,WAR7,PAMB,A9Q8,CD8, T8,P8, &
         W8,PS8,TS8,XM8,A8,FAR8,WAR8, T9,P9,W9,PS9,TS9,XM9, &
         A9,V9,FAR9,WAR9)
  end subroutine

  subroutine read_map_file_c(c_fname, fname_len, RNI1,F1,RNI2, &
             F2, W1RSTDTABLE,ETATABLE,PRTABLE,PRMINARRAY, &
             PRMAXARRAY, SURGELINE_PR,SURGELINE_W1RSTD, &
             XNR_ARRAY,BETA_ARRAY, NCOL,NROW,N_SL, retcode) &
             bind(C, name="read_map_file_c")
    use iso_c_binding
    implicit none
    type(c_ptr),       value    :: c_fname
    integer(c_size_t), value    :: fname_len
    real(c_double), intent(out) :: RNI1, F1, RNI2, F2
    real(c_double), intent(out) :: W1RSTDTABLE(80,80), &
                                   ETATABLE(80,80), &
                                   PRTABLE(80,80)
    real(c_double), intent(out) :: PRMINARRAY(80), &
                                   PRMAXARRAY(80), &
                                   SURGELINE_PR(80)
    real(c_double), intent(out) :: XNR_ARRAY(80), &
                                   BETA_ARRAY(80), &
                                   SURGELINE_W1RSTD(80)
    integer(c_int), intent(out) :: NCOL, NROW, N_SL, retcode
    character(len=200) :: fname
    retcode = 0_c_int
    call copy_cstr_to_fstr(c_fname, fname_len, fname)
    call READMAPFILE(fname, RNI1, F1, RNI2, F2, W1RSTDTABLE, &
         ETATABLE, PRTABLE, PRMINARRAY, PRMAXARRAY, &
         SURGELINE_PR, SURGELINE_W1RSTD, XNR_ARRAY, &
         BETA_ARRAY, NCOL, NROW, N_SL)
  end subroutine

  subroutine broydn_c(X, N, check_flag, retcode) &
                                      bind(C, name="broydn_c")
    use iso_c_binding
    implicit none
    integer(c_int), value :: N
    real(c_double), intent(inout) :: X(N)
    integer(c_int), intent(out) :: check_flag, retcode
    logical :: CHECK
    retcode = 0_c_int
    CHECK = .false.
    call BROYDN(X, N, CHECK)
    check_flag = merge(1_c_int, 0_c_int, CHECK)
  end subroutine

  subroutine get_last_error_c(code) &
                               bind(C, name="get_last_error_c")
    use iso_c_binding
    implicit none
    integer(c_int), intent(out) :: code
    code = last_error_c
  end subroutine

end module gtperf_c_bindings

