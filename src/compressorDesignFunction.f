      SUBROUTINE COMPRESSOR_DP(T1,P1,PR,ETA,XM2,W1,FAR,WAR,
     & W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE COMPRESSOR
C     PERFORMANCE IN THE DESIGN CODE. IT (INSHA ALLAH) WILL 
C     BE USED FOR BOTH LPC AND HPC. INPUT ARGUMENTS ARE:
C     T1 = INLET TOTAL TEMPERATURE [K]
C     P1 = INLET TOTAL PRESSURE [PA]
C     PR = DESIGN PRESSURE RATIO (IT IS AN OUTPUT IN OFF-DESIGN)
C     ETA = COMPRESSOR ISENTROPIC EFFICIENCY
C     XM2 = DESIGN COMPRESSOR DISCHARGE MACH NUMBER
C     W1 = MASS FLOW RATE [KG/S]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUT ARGUMENTS ARE:
C     W2 = EXIT MASS FLOW RATE [KG/S]
C     T2 = EXIT TOTAL TEMPERATURE [K]
C     TS2 = EXIT STATIC TEMPERATURE [K]
C     P2 = EXIT TOTAL PRESSURE [PA]
C     PS2 = EXIT STATIC PRESSURE [PA]
C     VEL2 = VELOCITY AT EXIT PLANE [M/S]
C     A2 = EXIT PLANE AREA [M^2]
C     RHO2 = EXIT DENSITY [KG/M^3]
C     CP2 = EXIT SPECIFIC HEAT CONSTANT AT TOTAL TEMPERATURE [J/(KG*K)]
C     CPS2 = EXIT SPECIFIC HEAT CONSTANT AT STATIC TEMPERATURE [J/(KG*K)]
C     H2 = EXIT ENTHALPY AT TOTAL TEMPERATURE [J/KG]
C     HS2 = EXIT ENTHALPY AT STATIC TEMPERATURE [J/KG]
C     FI2 = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY GAS
C           CONSTANT AT EXIT PLANE, AT TOTAL TEMPERATURE [NO UNIT]
C     FI2S = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY GAS
C            CONSTANT AT EXIT PLANE, AT STATIC TEMPERATURE [NO UNIT]
C     R2 = EXIT GAS CONSTANT [J/(KG*K)]
C     FAR2 = EXIT FUEL TO AIR RATIO
C     WAR2 = EXIT WATER TO AIR RATIO
C     PWR_DMD = DEMANDED POWER FROM TURBINE [W]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE    
      REAL*8 :: T1,P1,PR,ETA,XM2,W1,FAR,WAR,
     & W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD
      REAL*8 :: T2IS,H1,H2IS,PQP
      INTEGER :: T2GUESS_INTEGER
      
C      CALL UTHUNT
      
C      PRINT*, "T1 INPUT: ", T1, " [K]"
C      PRINT*, "P1 INPUT: ", P1, " [PA]"
C      PRINT*, "PR INPUT: ", PR
C      PRINT*, "ETA INPUT: ", ETA
C      PRINT*, "XM2 INPUT: ", XM2
C      PRINT*, "W1 INPUT: ", W1, " [KG/S]"
C      PRINT*, "FAR INPUT: ", FAR
C      PRINT*, "WAR INPUT: ", WAR
      
      
      P2 = P1 * PR
C      PRINT*, "FAR1: ", FAR
C      PRINT*, "WAR1: ", WAR
      
      FAR2=FAR
      WAR2=WAR
      W2 = W1
      
C      PRINT*, "FAR2: ", FAR2
C      PRINT*, "WAR2: ", WAR2
      
      CALL ISENTROPICT2(T1,PR,FAR,WAR,T2IS)
      
C      PRINT*, "T2ISENTROPIC: ", T2IS, " [K]"
      
      T2GUESS_INTEGER = (T2IS - T1) / ETA + T1
C      PRINT *, "EXIT TEMPERATURE GUESS IS: ", T2GUESS_INTEGER
      
      CALL T2H(T1, FAR, WAR, H1)
C      PRINT*, "H1: ", H1, " [J/KG]"
C      CALL T2H(323.495D0, FAR, WAR, H1)
C      PRINT*, "H(323.495 K): ", H1, " [J/KG]"
      
C      PRINT*, "FAR2: ", FAR2
C      PRINT*, "WAR2: ", WAR2
      CALL T2H(T2IS, FAR2, WAR2, H2IS)
C      PRINT*, "H2IS: ", H2IS, " [J/KG]"
      
      H2 = ( H2IS - H1 ) / ETA + H1
C      PRINT*, "H2: ", H2, " [J/KG]"
      
      CALL H2T(H2, T2GUESS_INTEGER, FAR, WAR, T2)
C      PRINT*, "T2: ", T2, " [K]"
      
C     FOLLOWING IS THE RIGOROUS VERSION OF F5.1.2 OF WALSH & FLETCHER
      PWR_DMD = (H2 - H1) * W1
      
C     CALCULATE THE REST OF THE PARAMETERS, WHICH ARE NOT MUST
C     FOR COMPRESSOR PERFORMANCE CALCULATIONS.
      CALL T_XM2TS(T2,XM2,FAR2,WAR2,TS2)
      CALL ISENTROPICPQP(T2,TS2,FAR2,WAR2,PQP) ! TOTAL TO STATIC IS AN ISENTROPIC PROCESS.
      PS2 = P2 * PQP
      CALL XM2VEL(XM2, FAR2, WAR2, TS2, VEL2)
      CALL XM_PS_TS_W2A(XM2,PS2,TS2,W2,FAR2,WAR2,A2)
      CALL PS_TS2RHO(PS2,TS2,FAR2,WAR2,RHO2)
      CALL T2CP(T2, FAR2, WAR2, CP2)
      CALL T2CP(TS2, FAR2, WAR2, CPS2)
      CALL T2H(TS2, FAR2, WAR2, HS2)
      CALL T2FI(T2, FAR2, WAR2, FI2)
      CALL T2FI(TS2, FAR2, WAR2, FIS2)
      CALL GASCONSTANT(FAR2, WAR2, R2)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTCOMPRESSOR
C     THIS IS THE UNIT TEST FOR THE COMPRESSOR SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T1,P1,PR,ETA,XM2,W1,FAR,WAR,
     & W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD
      REAL*8 :: W2REF, T2REF, TS2REF, P2REF, PS2REF, VEL2REF,
     & A2REF, RHO2REF, CP2REF, CPS2REF, H2REF, HS2REF, FI2REF,
     & FIS2REF, R2REF, PWR_DMDREF
      REAL*8 :: FI0

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Compressor function:"
      PRINT *, " 1st Case: FAR=0.0, WAR=0.010691"      

      W2REF = 31.5787D0
      T2REF = 816.852D0
      TS2REF = 808.062D0
      P2REF = 3009350.0D0
      PS2REF = 2885620.0D0
      VEL2REF = 140.403D0
      A2REF = 0.018195D0
      RHO2REF = 12.3611D0
      CP2REF = 1113.62D0
      CPS2REF = 1111.62D0
      H2REF = 547695.0D0
      HS2REF = 537838.0D0
      FI2REF = 3.65363D0
      FIS2REF = 3.61164D0
      R2REF = 288.894D0
      PWR_DMDREF = (H2REF - (-10122.4D0) ) * W2REF
      
      T1 = 288.15D0
      P1 = 100312.0D0
      PR = 30.0D0
      ETA = 0.85D0
      XM2 = 0.25D0
      W1 = 31.5787D0
      FAR = 0.0D0
      WAR = 0.010691D0
      
      CALL T2FI(298.15D0, FAR, WAR, FI0)
      
      CALL COMPRESSOR_DP(T1,P1,PR,ETA,XM2,W1,FAR,WAR,
     & W2,T2,TS2,P2,PS2,VEL2,A2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD)
      
      WRITE(*,'(A19, F25.16)') '    Reference  W2:', W2REF
      WRITE(*,'(A19, F25.16)') '    Calculated W2:', W2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (W2 - W2REF) / W2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  T2:', T2REF
      WRITE(*,'(A19, F25.16)') '    Calculated T2:', T2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (T2 - T2REF) / T2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  TS2:', TS2REF
      WRITE(*,'(A19, F25.16)') '    Calculated TS2:', TS2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (TS2 - TS2REF) / TS2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  P2:', P2REF
      WRITE(*,'(A19, F25.16)') '    Calculated P2:', P2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (P2 - P2REF) / P2REF ) * 100.0D0, ' %'
      PRINT*, "    ---" 
      
      WRITE(*,'(A19, F25.16)') '    Reference  PS2:', PS2REF
      WRITE(*,'(A19, F25.16)') '    Calculated PS2:', PS2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (PS2 - PS2REF) / PS2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"      
      
      WRITE(*,'(A19, F25.16)') '    Reference  VEL2:', VEL2REF
      WRITE(*,'(A19, F25.16)') '    Calculated VEL2:', VEL2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (VEL2 - VEL2REF) / VEL2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  A2:', A2REF
      WRITE(*,'(A19, F25.16)') '    Calculated A2:', A2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (A2 - A2REF) / A2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  RHO2:', RHO2REF
      WRITE(*,'(A19, F25.16)') '    Calculated RHO2:', RHO2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (RHO2 - RHO2REF) / RHO2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  CP2:', CP2REF
      WRITE(*,'(A19, F25.16)') '    Calculated CP2:', CP2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (CP2 - CP2REF) / CP2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  CPS2:', CPS2REF
      WRITE(*,'(A19, F25.16)') '    Calculated CPS2:', CPS2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (CPS2 - CPS2REF) / CPS2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  H2:', H2REF
      WRITE(*,'(A19, F25.16)') '    Calculated H2:', H2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (H2 - H2REF) / H2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  HS2:', HS2REF
      WRITE(*,'(A19, F25.16)') '    Calculated HS2:', HS2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (HS2 - HS2REF) / HS2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  FI2 :', 
     & FI2REF
      WRITE(*,'(A19, F25.16)') '    Calculated FI2 :',
     & FI2 - FI0
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( ((FI2-FI0) - FI2REF) / FI2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  FIS2:', FIS2REF
      WRITE(*,'(A19, F25.16)') '    Calculated FIS2:', 
     & FIS2 - FI0
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( ((FIS2-FI0) - FIS2REF) / FIS2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A19, F25.16)') '    Reference  R2:', R2REF
      WRITE(*,'(A19, F25.16)') '    Calculated R2:', R2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (R2 - R2REF) / R2REF ) * 100.0D0, ' %'
      PRINT*, "    ---"
      
      WRITE(*,'(A23, F25.16)') '    Reference  PWR_DMD:',
     & PWR_DMDREF / 1.0D3
      WRITE(*,'(A23, F25.16)') '    Calculated PWR_DMD:',
     & PWR_DMD / 1.0D3
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (PWR_DMD - PWR_DMDREF) / PWR_DMDREF ) * 100.0D0, ' %'
      PRINT*, "    ---"      
      
      RETURN
      END
