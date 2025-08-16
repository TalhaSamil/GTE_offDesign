      SUBROUTINE COMPRESSOR_OD(T1,P1,A2,FAR,WAR,BETA,XNR,
     & W1RSTDTABLE,ETATABLE,PRTABLE,RNI1,F1,RNI2,F2,
     & XNR_ARRAY,BETA_ARRAY,NROW,NCOL,SURGELINE_PR,
     & SURGELINE_W1RSTD,N_SL,W1,W2,T2,TS2,P2,PS2,VEL2,
     & XM2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2,
     & PWR_DMD,SM,W1RSTD,ETA,PR,XN,ERROR)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE COMPRESSOR
C     PERFORMANCE IN THE OFF-DESIGN CODE. IT (INSHA ALLAH) WILL 
C     BE USED FOR BOTH LPC AND HPC. INPUT ARGUMENTS ARE:
C     T1 = INLET TOTAL TEMPERATURE [K]
C     P1 = INLET TOTAL PRESSURE [PA]
C     A2 = COMPRESSOR EXIT AREA [M^2]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     BETA = COMPRESSOR MAP BETA VALUE
C     XNR = COMPRESSOR MAP CORRECTED RPM VALUE
C     W1RSTDTABLE = CORRECTED MASS FLOW RATE [KG/S] TABLE. 2-D ARRAY 
C                   IN THE SHAPE W1RSTD(NROW,NCOL), WHERE 
C                   NROW = LENGTH(CORR. RPM VALUES IN THE TABLE) AND
C                   NCOL = LENGTH(BETA VALUES IN THE TABLE)
C     ETATABLE = ISENTROPIC EFFICIENCY TABLE. 2-D ARRAY 
C                IN THE SHAPE ETA(NROW,NCOL), WHERE 
C                NROW = LENGTH(CORR. RPM VALUES IN THE TABLE) AND
C                NCOL = LENGTH(BETA VALUES IN THE TABLE)
C     PRTABLE = COMPRESSOR PRESSURE RATIO TABLE. 2-D ARRAY 
C               IN THE SHAPE PR(NROW,NCOL), WHERE 
C               NROW = LENGTH(CORR. RPM VALUES IN THE TABLE) AND
C               NCOL = LENGTH(BETA VALUES IN THE TABLE)
C     RNI1 = X-VALUE OF FIRST POINT OF REYNOLDS CORRECTION 
C            LINE ON MOODY CHART
C     F1 = Y-VALUE OF FIRST POINT OF REYNOLDS CORRECTION 
C          LINE ON MOODY CHART
C     RNI2 = X-VALUE OF SECOND POINT OF REYNOLDS CORRECTION
C            LINE ON MOODY CHART
C     F2 = Y-VALUE OF SECOND POINT OF REYNOLDS CORRECTION 
C          LINE ON MOODY CHART
C     XNR_ARRAY = CORRECTED SPOOL SPEED ELEMENTS IN THE MAP
C                 (ROWS OF W1RSTD, ETA AND PR). 1-D ARRAY 
C                 IN THE SHAPE XNR_ARRAY(NROW)
C     BETA_ARRAY = BETA ELEMENTS IN THE MAP
C                  (COLUMNS OF W1RSTD, ETA AND PR). 1-D ARRAY 
C                  IN THE SHAPE BETA_ARRAY(NCOL)
C     NROW = NUMBER OF ROW ELEMENTS IN TABLES [INTEGER]
C     NCOL = NUMBER OF COLUMN ELEMENTS IN TABLES [INTEGER]
C     SURGELINE_PR = SURGE LINE PRESSURE RATIO ARRAY
C     SURGELINE_W1RSTD = SURGE LINE X-AXIS (W1RSTD ARRAY, [KG/S])
C     N_SL = NUMBER OF ELEMENTS IN SURGE LINE ARRAYS (ARRAY LENGTH)
C     OUTPUT ARGUMENTS ARE:
C     W1 = INLET MASS FLOW RATE [KG/S]
C     W2 = EXIT MASS FLOW RATE [KG/S]
C     T2 = EXIT TOTAL TEMPERATURE [K]
C     TS2 = EXIT STATIC TEMPERATURE [K]
C     P2 = EXIT TOTAL PRESSURE [PA]
C     PS2 = EXIT STATIC PRESSURE [PA]
C     VEL2 = VELOCITY AT EXIT PLANE [M/S]
C     XM2 = MACH NUMBER AT EXIT PLANE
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
C     SM = SURGE MARGIN [PERCENT]
C     W1RSTD = COMPRESSOR INLET CORRECTED MASS FLOW RATE [KG/S]
C     ETA = ISENTROPIC EFFICIENCY
C     PR = COMPRESSOR PRESSURE RATIO
C     XN = PHYSICAL SHAFT RPM OF COMPRESSOR
C     ERROR = ERROR CODE, 0 = NO ERRORS
C                         1 = LESS THAN 1% SURGE MARGIN LEFT
C                         2 = EXTRAPOLATION IN MAP
C                         3 = EFFICIENCY OUT OF RANGE (-500 : 1.00)
C                         4 = MASS FLOW RATE NEGATIVE
C                         5 = PR NEGATIVE
C                         6 = OPERATING POINT ABOVE SURGE LINE
C                         1 IS A WARNING, 2 AND ABOVE WILL RENDER THE
C                         RESULT INVALID.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE    
      REAL*8 :: T1,P1,A2,FAR,WAR,BETA,XNR,RNI1,F1,RNI2,F2,
     & W1,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD
      REAL*8 :: W1RSTDTABLE(NROW,NCOL), ETATABLE(NROW,NCOL),
     & PRTABLE(NROW,NCOL), XNR_ARRAY(NROW), BETA_ARRAY(NCOL), 
     & SURGELINE_PR(N_SL), SURGELINE_W1RSTD(N_SL)
      INTEGER :: NROW, NCOL, N_SL, ERROR, ERROR_MATH
      REAL*8 :: W1RSTD, ETA, PR, XN
      REAL*8 :: SURGE_PR, SM
      REAL*8 :: T2IS,H1,H2IS,PQP
      INTEGER :: T2GUESS_INTEGER, ISL
      REAL*8 :: SQRT1
      REAL*8 :: TREF, PREF, RREF
      PARAMETER (TREF = 288.15D0)
      PARAMETER (PREF = 101325.0D0)
      PARAMETER (RREF = 287.0D0)
      
      INTEGER :: I,J
      REAL*8 :: RNI, F_1_ETA
      REAL*8 :: MU, C_SUTHERLAND, S_SUTHERLAND, MU_REF
      PARAMETER (C_SUTHERLAND = 1.458D-6)
      PARAMETER (S_SUTHERLAND = 110.4D0)
      PARAMETER (MU_REF = C_SUTHERLAND * 288.15D0 
     &       ** ( 1.5D0 ) / (S_SUTHERLAND + 288.15D0) )
      
      ERROR = 0
      
C      PRINT*, "W1RSTD TABLE:"
C      DO I=1,NROW
C        write(*, '(15F10.4)') (W1RSTDTABLE(i,j), j=1,15)
C      ENDDO
      
C      PRINT*, "ETA TABLE:"
C      DO I=1,NROW
C        PRINT*, ETATABLE(I,:)
C      ENDDO
C      
C      PRINT*, "PR TABLE:"
C      DO I=1,NROW
C        PRINT*, ETATABLE(I,:)
C      ENDDO
C
C      PRINT*, "XNR ARRAY:"
C      PRINT*, XNR_ARRAY
C      
C      PRINT*, "BETA ARRAY:"
C      PRINT*, BETA_ARRAY
C      
C      PRINT*, "SURGELINE PR ARRAY:"
C      PRINT*, SURGELINE_PR
C      
C      PRINT*, "SURGELINE W1RSTD ARRAY:"
C      PRINT*, SURGELINE_W1RSTD
      

C     FIND W1RSTD, ETA AND PR FROM MAPS
      CALL BILINEAR_INTERP_2D(W1RSTDTABLE(1:NROW,1:NCOL), 
     & XNR_ARRAY(1:NROW),NROW, XNR, BETA_ARRAY(1:NCOL),
     & NCOL, BETA, W1RSTD, ERROR)
      
      CALL BILINEAR_INTERP_2D(ETATABLE(1:NROW,1:NCOL), 
     & XNR_ARRAY(1:NROW),NROW, XNR, BETA_ARRAY(1:NCOL),
     & NCOL, BETA, ETA, ERROR)
      
      CALL BILINEAR_INTERP_2D(PRTABLE(1:NROW,1:NCOL), 
     & XNR_ARRAY(1:NROW),NROW, XNR, BETA_ARRAY(1:NCOL),
     & NCOL, BETA, PR, ERROR)
      
C      PRINT*, "W1RSTD TABLE 1: ", W1RSTDTABLE(1:NROW,1:NCOL)
C      PRINT*, "W1RSTD TABLE: ", W1RSTDTABLE

      

C     APPLY REYNOLDS CORRECTIONS
C     VISCOSITY CALCULATION IS NEEDED. NASA CEA PROVIDES VISCOSITY VALUES.
C     IT CAN BE USED HERE. HOWEVER, I NEED TO FIND SOMETHING 
C     TEMPORARY TO PROGRESS. OTHERWISE I WILL BE STUCK HERE.
C     LATER ON I WILL BE DEALING WITH CEA TO OBTAIN VISCOSITY.
C     I ALSO NEED TO REVISIT CEA FOR SHOCK CALCULATIONS.
C     FOR NOW, I AM GOING TO USE SUTHERLAND'S FORMULA FOR AN INTERIM
C     SOLUTION.
C     BELOW FORMULA USES TOTAL TEMPERATURE INSTEAD OF STATIC ONE.
      MU = C_SUTHERLAND * T1 ** ( 1.5D0 ) /
     &    (S_SUTHERLAND + T1)
      
      CALL GASCONSTANT(FAR, WAR, R2)
      
      RNI = P1 / PREF * SQRT1( RREF * TREF / R2 / T1 ) * 
     & MU_REF / MU
      PRINT*, "RNI: ", RNI
      
      CALL LOGINT(RNI1,F1,RNI2,F2,RNI,F_1_ETA,ERROR_MATH)
      PRINT*, "COMP. RNI F1_ETA VAL: ", F_1_ETA
      W1RSTD = W1RSTD / (F_1_ETA + (1.0D0-F_1_ETA)/2.0D0)
      ETA = ETA * F_1_ETA


C     PERFORM CHECKS ON W1RSTD, ETA AND PR VALUES.

      IF ( W1RSTD .LT. 0.0D0 ) ERROR = 4
      IF ( (ETA .LT. -500.0D0) .AND. (ETA .GT. 1.0D0) ) ERROR=3
      IF ( PR .LT. 0.0D0 ) ERROR = 5
      
C     FIND THE SURGE PRESSURE RATIO FOR GIVEN W1RSTD
      CALL LOCATE(SURGELINE_W1RSTD,N_SL,W1RSTD,ISL)
      IF ( ISL .GE. N_SL ) THEN
          PRINT*, "Map W1Rstd turns out to be higher",
     &            " than Surge Line W1Rstd range.",
     &            " No extrapolations are done for Surge ",
     &            " Line. Thus, program needs to stop."
          PRINT*, "---Fatal Error. Stopping the program.---"
          STOP
      ENDIF
      SURGE_PR = ( SURGELINE_PR(ISL+1) - SURGELINE_PR(ISL) ) /
     &   ( SURGELINE_W1RSTD(ISL+1) - SURGELINE_W1RSTD(ISL) ) *
     &   ( W1RSTD - SURGELINE_W1RSTD(ISL) ) + SURGELINE_PR(ISL)
     
C     CHECK SURGE MARGIN, 1419 DEFINITION:
C     SM = (PR1 - PRO) / PRO * 100, WHERE
C     PR1 = PRESSURE  RATIO AT STABILITY LIMIT
C     PRO = PRESSURE RATIO AT THE OPERATING CONDITION
C     PRO AND PR1 ARE AT THE SAME CORRECTED MASS FLOW RATE.
      SM = (SURGE_PR - PR) / PR * 100.0D0
      
      IF ( SM .LT. 1.0D0 ) THEN
          IF ( SM .LT. 0.0D0 ) THEN
              ERROR = 6
          ELSE
              ERROR = 1
          ENDIF
      ENDIF
      
      
C     CONTINUE COMPRESSOR CALCULATIONS
      
      XN = XNR * SQRT1(T1/TREF)
      W1 = W1RSTD * ( P1/PREF ) / ( SQRT1(T1/TREF) )
      
      P2 = P1 * PR
      FAR2=FAR
      WAR2=WAR
      W2 = W1
      
      
      CALL ISENTROPICT2(T1,PR,FAR,WAR,T2IS)
      T2GUESS_INTEGER = (T2IS - T1) / ETA + T1
      CALL T2H(T1, FAR, WAR, H1)
      CALL T2H(T2IS, FAR2, WAR2, H2IS)
      H2 = ( H2IS - H1 ) / ETA + H1
      CALL H2T(H2, T2GUESS_INTEGER, FAR, WAR, T2)
      
C     FOLLOWING IS THE RIGOROUS VERSION OF F5.1.2 OF WALSH & FLETCHER
      PWR_DMD = (H2 - H1) * W1
      
C     CALCULATE THE REST OF THE PARAMETERS, WHICH ARE NOT MUST
C     FOR COMPRESSOR PERFORMANCE CALCULATIONS.
      CALL W_T_P_A2XM(W2,T2,P2,A2,FAR2,WAR2,.TRUE.,XM2) 
      CALL T_XM2TS(T2,XM2,FAR2,WAR2,TS2)
      CALL ISENTROPICPQP(T2,TS2,FAR2,WAR2,PQP) ! TOTAL TO STATIC IS AN ISENTROPIC PROCESS.
      PS2 = P2 * PQP
      CALL XM2VEL(XM2, FAR2, WAR2, TS2, VEL2)
      CALL PS_TS2RHO(PS2,TS2,FAR2,WAR2,RHO2)
      CALL T2CP(T2, FAR2, WAR2, CP2)
      CALL T2CP(TS2, FAR2, WAR2, CPS2)
      CALL T2H(TS2, FAR2, WAR2, HS2)
      CALL T2FI(T2, FAR2, WAR2, FI2)
      CALL T2FI(TS2, FAR2, WAR2, FIS2)
      CALL GASCONSTANT(FAR2, WAR2, R2)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTCOMPRESSOR_OD
C     THIS IS THE UNIT TEST FOR THE COMPRESSOR OFF-DESIGN SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T1,P1,A2,FAR,WAR,BETA,XNR,RNI1,F1,RNI2,F2,
     & W1,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,H2,
     & HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD
      INTEGER :: NROW, NCOL, N_SL, ERROR
      REAL*8 :: W2REF, T2REF, TS2REF, P2REF, PS2REF, VEL2REF,
     & XM2REF, RHO2REF, CP2REF, CPS2REF, H2REF, HS2REF, FI2REF,
     & FIS2REF, R2REF, PWR_DMDREF, W1RSTDREF, ETAREF, PRREF
      REAL*8 :: FI0

      REAL*8 :: W1RSTDTABLE(80,80), ETATABLE(80,80), 
     & PRTABLE(80,80)
      REAL*8 :: PRMINARRAY(80), PRMAXARRAY(80), 
     & SURGELINE_PR(80), SURGELINE_W1RSTD(80),
     & XNR_ARRAY(80), BETA_ARRAY(80)
      CHARACTER*200 :: MAPFILENAME
      REAL*8 :: SM,W1RSTD,ETA,PR,XN
      
      INTEGER :: I,J
      REAL*8 :: XN_INPUT


      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Compressor OffDesign function:"
      PRINT *, " 1st Case: HighPqPCompr.MAP"      
      
      MAPFILENAME = "maps/trial_006_comp.map"
      
      W2REF = 103.135D0
      T2REF = 782.692D0
      TS2REF = 774.145D0
      P2REF = 1980.2D3 ! BE CAREFUL, [PA]
      PS2REF = 1899.58D3 ! BE CAREFUL, [PA]
      VEL2REF = 136.305D0
      XM2REF = 0.248276D0
      RHO2REF = 8.54827D0
      CP2REF = 1094.58D0
      CPS2REF = 1092.55D0
      H2REF = 504963.0D0
      HS2REF = 495673.0D0
      FI2REF = 3.47897D0
      FIS2REF = 3.43741D0
      R2REF = 287.05D0
      PWR_DMDREF = (H2REF - (-16424.9D0) ) * W2REF
      W1RSTDREF = 125.015D0
      ETAREF = 0.7981D0
      PRREF = 23.956D0
      
      T1 = 281.778D0
      P1 = 82.6612D3 ! BE CAREFUL, [PA]
      XNR = 1.0D0
      BETA = 0.621059D0
      A2 = 0.088514D0
      FAR = 0.0D0
      WAR = 0.0D0
      
      CALL T2FI(298.15D0, FAR, WAR, FI0)
      
      CALL READMAPFILE(MAPFILENAME, RNI1, F1, RNI2, F2,  
     & W1RSTDTABLE, ETATABLE, PRTABLE, PRMINARRAY, PRMAXARRAY, 
     & SURGELINE_PR, SURGELINE_W1RSTD, XNR_ARRAY, BETA_ARRAY,
     & NCOL, NROW, N_SL)
     
C      DO I = 1, NROW
C          WRITE(*,*) (W1RSTDTABLE(I,J), J=1, NCOL)
C      ENDDO     
      
      XN = 1.0D0
      XNR = XN / SQRT(T1/288.15D0)
     
      CALL COMPRESSOR_OD(T1,P1,A2,FAR,WAR,BETA,XNR,
     & W1RSTDTABLE(1:NROW,1:NCOL),ETATABLE(1:NROW,1:NCOL),
     & PRTABLE(1:NROW,1:NCOL),RNI1,F1,RNI2,F2,
     & XNR_ARRAY(1:NROW),BETA_ARRAY(1:NCOL),NROW,NCOL,
     & SURGELINE_PR(1:N_SL),SURGELINE_W1RSTD(1:N_SL),
     & N_SL,W1,W2,T2,TS2,P2,PS2,VEL2,XM2,RHO2,CP2,CPS2,
     & H2,HS2,FI2,FIS2,R2,FAR2,WAR2,PWR_DMD,SM,W1RSTD,
     & ETA,PR,XN,ERROR)
      
      PRINT*, "ERROR = ", ERROR
      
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
      
      WRITE(*,'(A19, F25.16)') '    Reference  XM2:', XM2REF
      WRITE(*,'(A19, F25.16)') '    Calculated XM2:', XM2
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM2 - XM2REF) / XM2REF ) * 100.0D0, ' %'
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
     & ABS( (PWR_DMD - PWR_DMDREF) / PWR_DMDREF ) * 100.0D0, ' %'
      PRINT*, "    ---"     
      
      WRITE(*,'(A23, F25.16)') '    Reference  W1RSTD:',
     & W1RSTDREF
      WRITE(*,'(A23, F25.16)') '    Calculated W1RSTD:',
     & W1RSTD
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     & ABS( (W1RSTD - W1RSTDREF) / W1RSTDREF ) * 100.0D0, ' %'
      PRINT*, "    ---"     
      
      WRITE(*,'(A23, F25.16)') '    Reference  ETA:', ETAREF
      WRITE(*,'(A23, F25.16)') '    Calculated ETA:', ETA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (ETA - ETAREF) / ETAREF ) * 100.0D0, ' %'
      PRINT*, "    ---"     
      
      
      WRITE(*,'(A23, F25.16)') '    Reference  PR:', PRREF
      WRITE(*,'(A23, F25.16)') '    Calculated PR:', PR
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (PR - PRREF) / PRREF ) * 100.0D0, ' %'
      PRINT*, "    ---"     
      
      RETURN
      END
