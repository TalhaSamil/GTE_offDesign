module gtperf_orig_interfaces
  use iso_fortran_env
  implicit none
  private
  public :: COMPRESSOR_DP, COMPRESSOR_OD, COMBUSTOR, TURBINE_DP, TURBINE_OD
  public :: MIXER_DP, CONDI_NOZZLE_OD, CD_NOZZLE_DP, READMAPFILE, BROYDN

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
      real*8 :: WCNGV1,WCR1, WCNGV2, WCR2, WCNGV3,WCR3, &
                HCNGV1,HCR1, HCNGV2, HCR2, HCNGV3,HCR3, FARCOOL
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

    subroutine CD_NOZZLE_DP(T7, P7, W7, FAR7, WAR7, PAMB, A9Q8, &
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

end module gtperf_orig_interfaces

