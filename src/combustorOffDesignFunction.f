      SUBROUTINE COMBUSTOR_OD(OPTION,MODE,FUEL,TRACE,T1,T2,
     & P1,PR,ETA,XM2,W1,LHV,FAR1,WAR1,W2,WFUEL,TS2,P2,PS2,
     & VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2,
     & SPECIES)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE PERFORMANCE
C     OF A COMBUSTOR. IT HAS TWO OPTIONS:
C     1 - ITERATE USING CEA
C     2 - USE CLASSICAL CALCULATION METHOD (EQ. 2.1-31 OF PROPULSION AND POWER)
C     INPUTS ARE:
C     OPTION = INTEGER INPUT:
C              1 = ITERATE USING CEA
C              2 = CLASSICAL KURZKE'S SPREADSHEET CALCULATIONS METHOD
C     MODE = INTEGER INPUT, USED ONLY IN CEA MODE. INPUT
C            A DUMMY INTEGER FOR CLASSICAL METHOD.
C            1 = HP MODE
C            2 = TP MODE
C            OTHER CEA MODES ARE NOT YET REQUIRED. 
C     FUEL = INTEGER INPUT, USED ONLY IN CEA MODE. INPUT
C            A DUMMY INTEGER FOR CLASSICAL METHOD.
C            1 = JP-4
C            2 = JP-5
C            3 = JP-10(L)
C            4 = JP-10(g)
C            5 = Jet-A(L)
C            6 = Jet-A(g)
C            I don't know what is the difference between a gaseous and
C            liquid fuel. Also, CEA thermo.inp file doesn't have JP-8.
C            AS FAR AS I SEE, LIQUID FUEL DATA MATCHES BETTER WITH GASTURB.
C     TRACE = INTEGER INPUT, USED ONLY IN CEA MODE. INPUT
C             A DUMMY INTEGER FOR CLASSICAL METHOD.
C             CEA SPECIES TRACE EXPONENT. DEFAULT IS 8 (10^-8)
C     T1 = COMBUSTOR INLET TOTAL TEMPERATURE [K]
C     T2 = COMBUSTOR EXIT TOTAL TEMPERATURE [K]
C     P1 = COMBUSTOR INLET TOTAL PRESSURE [PA]
C     PR = COMBUSTOR PRESSURE RATIO
C     ETA = COMBUSTOR BURNING EFFICIENCY (NOT USED IN CEA MODE FOR NOW)
C     XM2 = COMBUSTOR EXIT DESIGN MACH NUMBER
C     W1 = COMBUSTOR INLET MASS FLOW RATE [KG/S]
C     WPRIQ31 = (CANCELLED) COMBUSTOR PRIMARY ZONE MASS FLOW RATE RATIO TO 
C               COMBUSTOR INLET MASS FLOW RATE (W_PRI / W31)
C               TYPICAL VALUES LIE BETWEEN 0.25 - 0.45 (SOURCE:
C               FIGURE 5.24 OF WALSH & FLETCHER)
C               CANCELLED FOR NOW. IF NEEDED, WE CAN ADD IT LATER.
C     LHV = FUEL LOWER HEATING VALUE MEASURED AT 25C [J/KG] 
C           (WELL KNOWN LHV)
C     FAR1 = COMBUSTOR INLET FUEL TO AIR RATIO
C            SPECIES CONCENTRATION IN COMBUSTOR INLET ARE NOT USED
C            IN CEA CALCULATIONS FOR NOW.
C     WAR1 = COMBUSTOR INLET WATER TO AIR RATIO
C     OUTPUTS ARE:
C     W2 = COMBUSTOR EXIT MASS FLOW [KG/S]
C     WFUEL = FUEL FLOW RATE [KG/S]
C     TS2 = STATIC TEMPERATURE AT COMBUSTOR EXIT [K]
C     P2 = TOTAL PRESSURE AT COMBUSTOR EXIT [PA]
C     PS2 = STATIC PRESSURE AT COMBUSTOR EXIT [PA]
C     VEL2 = VELOCITY AT COMBUSTOR EXIT [M/S]
C     A2 = COMBUSTOR EXIT DESIGN AREA [M^2]
C     RHO2 = DENSITY AT COMBUSTOR EXIT [KG/M^3]
C     CP2 = SPECIFIC HEAT AT TOTAL TEMPERATURE AT 
C           COMBUSTOR EXIT [J/(KG*K)]
C     CPS2 = SPECIFIC HEAT AT STATIC TEMPERATURE AT 
C            COMBUSTOR EXIT [J/(KG*K)]
C     H2 = ENTHALPY AT TOTAL TEMPERATURE AT COMBUSTOR EXIT [J/KG]
C     HS2 = ENTHALPY AT STATIC TEMPERATURE AT COMBUSTOR EXIT [J/KG]
C     FI2 = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY GAS
C           CONSTANT AT COMBUSTOR EXIT, AT TOTAL TEMPERATURE [NO UNIT]
C     FIS2 = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY GAS
C            CONSTANT AT COMBUSTOR EXIT, AT STATIC TEMPERATURE [NO UNIT]
C     R2 = GAS CONSTANT AT COMBUSTOR EXIT [J/(KG*K)]
C     FAR2 = FUEL TO AIR RATIO AT COMBUSTOR EXIT
C     WAR2 = WATER TO AIR RATIO AT COMBUSTOR EXIT
C     SPECIES = A CHARACTER ARRAY OF 800 CHARACTER LENGTH, WHICH
C               IS FILLED WITH SPECIES CONCENTRATION RESULT OF
C               CEA ANALYSIS, IF CEA MODE IS USED.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T1,T2,WFUEL,
     & P1,PR,ETA,XM2,W1,WPRIQ31,LHV,FAR1,WAR1,W2,TS2,P2,PS2,
     & VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2
      INTEGER :: OPTION,MODE,FUEL,TRACE
      INTEGER :: MAXITERLIMIT, ITERCOUNT
      CHARACTER*800 :: SPECIES
      REAL*8 :: T_OX, T_FUEL, T_PROD, ERROR, P, LHVREF
      REAL*8 :: X1, X2, X3, F1, F2, THRESHOLD
      REAL*8 :: FAR_LHVREF, FAR_LHV_USER
      
      IF (OPTION .EQ. 2) THEN
C         START ITERATIVE FAR SOLUTION, BY GIVING INPUTS (GUESSES) OF FAR.
C         FOR THE USER INPUT LHV VALUE. SECANT METHOD IS USED.
          ERROR = 1.0D0
          THRESHOLD = 1D-6
          MAXITERLIMIT = 25
          ITERCOUNT = 0
          X1 = 0.020D0
          X2 = 0.025D0
          
          DO WHILE (ERROR .GE. THRESHOLD)
              CALL F_SECANT_KURZKE_FAR(X1,WAR2,T2,T1,LHV,F1)
              CALL F_SECANT_KURZKE_FAR(X2,WAR2,T2,T1,LHV,F2)
              X3 = X2 - F2 * (X2 - X1) / (F2 - F1)
              X1 = X2
              X2 = X3
              PRINT*, "X3 is: ", X3
              ERROR = ABS(X3 - X1) / X3 * 100.0D0
              ITERCOUNT = ITERCOUNT + 1
              IF (ITERCOUNT .GE. MAXITERLIMIT) THEN
                  PRINT*, "Max iteration limit, ", MAXITERLIMIT,
     &                    ", reached in Kurzke combustor iteration.",
     &                    " Stopping the program."
                  STOP
              ENDIF
          ENDDO
          
          PRINT*, "Iteration count: ", ITERCOUNT
          
          FAR2 = X3
          FAR2 = FAR2 / ETA
      
      ELSEIF (OPTION .EQ. 1) THEN
      
          T_FUEL = 298.15D0 ! REFERENCE TEMPERATURE FOR MANY LHV VALUES.
          T_OX = T1
          P = P1
          WAR2 = WAR1          
      
C         START ITERATIVE T4 SOLUTION, BY GIVING INPUTS (GUESSES) OF FAR.
C         SECANT METHOD IS USED.
          ERROR = 1.0D0
          THRESHOLD = 1D-6
          MAXITERLIMIT = 25
          ITERCOUNT = 0
          X1 = 0.020D0
          X2 = 0.025D0
          
          DO WHILE (ERROR .GE. THRESHOLD)
              CALL F_SECANT_CEA_T4(X1,WAR2,T2,T_FUEL,T_OX,
     &                    P, MODE, FUEL, TRACE, F1)
              CALL F_SECANT_CEA_T4(X2,WAR2,T2,T_FUEL,T_OX,
     &                    P, MODE, FUEL, TRACE, F2)
              X3 = X2 - F2 * (X2 - X1) / (F2 - F1)
              X1 = X2
              X2 = X3
C              PRINT*, "X3 is: ", X3
              ERROR = ABS(X3 - X1) / X3 * 100.0D0
              ITERCOUNT = ITERCOUNT + 1
              IF (ITERCOUNT .GE. MAXITERLIMIT) THEN
                  PRINT*, "Max iteration limit, ", MAXITERLIMIT,
     &                    ", reached in combustor CEA iteration.",
     &                    " Stopping the program."
                  STOP
              ENDIF
          ENDDO
          
C          PRINT*, "Iteration count: ", ITERCOUNT
          
          FAR2 = X3
          
C         DO LHV CORRECTION
          IF ( FUEL .EQ. 1 ) THEN
              LHVREF = 43356640.0D0
C              FUEL_TEXT = "JP-4      "
          ELSEIF ( FUEL .EQ. 2 ) THEN
              LHVREF = 43263600.0D0
C              FUEL_TEXT = "JP-5      "
          ELSEIF ( FUEL .EQ. 3 ) THEN
              LHVREF = 42180996.0D0
C              FUEL_TEXT = "JP-10(L)  "
          ELSEIF ( FUEL .EQ. 4 ) THEN
              LHVREF = 42180996.0D0
C              FUEL_TEXT = "JP-10(g)  "
          ELSEIF ( FUEL .EQ. 5 ) THEN
              LHVREF = 42798400.0D0
C              FUEL_TEXT = "Jet-A(L)  "
          ELSEIF ( FUEL .EQ. 6 ) THEN
              LHVREF = 42798400.0D0
C              FUEL_TEXT = "Jet-A(g)  "
          ELSE
              PRINT*, "Fatal Error: wrong Fuel input is made."
              PRINT*, "Fuel can be one of 1,2,3,4,5,6."
              PRINT*, "Stopping the program."
              STOP
          ENDIF                   

C         TO DO CORRECTION FOR LHV, WE WILL BE SOLVING THE 
C         COMBUSTION PROBLEM TWICE WITH EQN. (KURZKE EQN. 2.1-31)
C         FIRST: SOLVE WITH REFERENCE LHV VALUE
C         SECOND: SOLVE WITH USER INPUT LHV VALUE
C         COMPARE FAR VALUES, AND APPLY THE SAME RATIO
C         TO THE CEA RESULT FAR VALUE.

C         START ITERATIVE FAR SOLUTION, BY GIVING INPUTS (GUESSES) OF FAR,
C         FOR THE REFERENCE LHV VALUE. SECANT METHOD IS USED.
          ERROR = 1.0D0
          THRESHOLD = 1D-6
          MAXITERLIMIT = 25
          ITERCOUNT = 0
          X1 = 0.020D0
          X2 = 0.025D0
          
          DO WHILE (ERROR .GE. THRESHOLD)
              CALL F_SECANT_KURZKE_FAR(X1,WAR2,T2,T1,LHVREF,F1)
              CALL F_SECANT_KURZKE_FAR(X2,WAR2,T2,T1,LHVREF,F2)
              X3 = X2 - F2 * (X2 - X1) / (F2 - F1)
              X1 = X2
              X2 = X3
C              PRINT*, "X3 is: ", X3
              ERROR = ABS(X3 - X1) / X3 * 100.0D0
              ITERCOUNT = ITERCOUNT + 1
              IF (ITERCOUNT .GE. MAXITERLIMIT) THEN
                  PRINT*, "Max iteration limit, ", MAXITERLIMIT,
     &                    ", reached in Kurzke combustor iteration.",
     &                    " Stopping the program."
                  STOP
              ENDIF
          ENDDO
          
C          PRINT*, "Iteration count: ", ITERCOUNT
          
          FAR_LHVREF = X3

C         START ITERATIVE FAR SOLUTION, BY GIVING INPUTS (GUESSES) OF FAR.
C         FOR THE USER INPUT LHV VALUE. SECANT METHOD IS USED.
          ERROR = 1.0D0
          THRESHOLD = 1D-6
          MAXITERLIMIT = 25
          ITERCOUNT = 0
          X1 = 0.020D0
          X2 = 0.025D0
          
          DO WHILE (ERROR .GE. THRESHOLD)
              CALL F_SECANT_KURZKE_FAR(X1,WAR2,T2,T1,LHV,F1)
              CALL F_SECANT_KURZKE_FAR(X2,WAR2,T2,T1,LHV,F2)
              X3 = X2 - F2 * (X2 - X1) / (F2 - F1)
              X1 = X2
              X2 = X3
C              PRINT*, "X3 is: ", X3
              ERROR = ABS(X3 - X1) / X3 * 100.0D0
              ITERCOUNT = ITERCOUNT + 1
              IF (ITERCOUNT .GE. MAXITERLIMIT) THEN
                  PRINT*, "Max iteration limit, ", MAXITERLIMIT,
     &                    ", reached in Kurzke combustor iteration.",
     &                    " Stopping the program."
                  STOP
              ENDIF
          ENDDO
          
C          PRINT*, "Iteration count: ", ITERCOUNT
          
          FAR_LHV_USER = X3

C         CALL CEA WITH THE FOUND FAR2 VALUE.
          CALL PREPARE_CEA_INPUT(FAR2,WAR2,T_FUEL,T_OX,T_PROD,
     &               P, MODE, FUEL, TRACE, SPECIES)
C          PRINT*, "Product Temperature is: ", T_PROD
C          PRINT*, "Product Gamma is: ", GAMA
C          PRINT*, "Product Cp is: ", CP
C          PRINT*, "Species in the product are: ", SPECIES

C         NOW, APPLY THE RATIO TO CEA RESULT FAR:
          FAR2 = FAR2 * FAR_LHV_USER / FAR_LHVREF
          
          FAR2 = FAR2 / ETA

       
      ELSE ! IF OPTION IS NOT 1 OR 2:
          PRINT*, "A wrong option input is given to Combustor",
     &            " Design subroutine. Stopping the program."
          STOP
      ENDIF
      
C     AFTER FINDING FAR, THE REST OF THE CALCULATIONS ARE THE SAME
C     FOR BOTH CLASSICAL METHOD AND CEA METHOD.
       
      WFUEL = FAR2 * W1 / (1+WAR2)
      W2 = W1 + WFUEL
      P2 = P1 * PR
      CALL T_XM2TS(T2,XM2,FAR2,WAR2,TS2)
      CALL T_TS_P2PS(T2,TS2,P2,FAR2,WAR2,PS2)
      CALL XM2VEL(XM2, FAR2, WAR2, TS2, VEL2)
      CALL XM_PS_TS_W2A(XM2,PS2,TS2,W2,FAR2,WAR2,A2)
      CALL PS_TS2RHO(PS2,TS2,FAR2,WAR2,RHO2)
      CALL T2CP(T2, FAR2, WAR2, CP2)
      CALL T2CP(TS2, FAR2, WAR2, CPS2)
      CALL T2H(T2, FAR2, WAR2, H2)
      CALL T2H(TS2, FAR2, WAR2, HS2)
      CALL T2FI(T2, FAR2, WAR2, FI2)
      CALL T2FI(TS2, FAR2, WAR2, FIS2)
      CALL GASCONSTANT(FAR2, WAR2, R2) 
      
      RETURN
      END
      
      
      
C      SUBROUTINE F_SECANT_CEA_T4(FAR,WAR,T4,T_FUEL,T_OX,
C     & P, MODE, FUEL, TRACE, DIFFERENCE)
CC     THIS IS THE SECANT METHOD ITERATION FUNCTION FOR
CC     FINDING FAR WITH CEA FOR GIVEN T4 INPUT.
CC     FAR SHALL BE GIVEN AS GUESS (ITERATION VARIABLE). T4 SHALL BE GIVEN
CC     AS THE USER INPUT VALUE (TARGET). FUNCTION VALUE IS 
CC     RETURNED IN THE VARIABLE "DIFFERENCE".
C      IMPLICIT NONE
C      REAL*8 :: FAR,WAR,T4,T_FUEL,T_OX,T_PROD,
C     & P, DIFFERENCE
C      INTEGER :: MODE, FUEL, TRACE
C      CHARACTER*800 :: SPECIES ! I DON'T KNOW HOW TO GET RID OF THIS LINE HERE. IT IS OF NO USE.
C      
C      CALL PREPARE_CEA_INPUT(FAR,WAR,T_FUEL,T_OX,T_PROD,
C     & P, MODE, FUEL, TRACE, SPECIES)
C      DIFFERENCE = T_PROD - T4
C      
C      RETURN
C      END
C      
C      
C      SUBROUTINE F_SECANT_KURZKE_FAR(FAR,WAR,T4,T3,FHV,DIFF)
CC     THIS SUBROUTINE IS THE SECANT METHOD ITERATION FUNCTION FOR
CC     FINDING FAR WITH KURZKE'S EQUATION GIVEN IN 2.1-31 OF
CC     PROPULSION AND POWER BOOK. FUEL INLET TEMPERATURE IS
CC     ASSUMED TO BE EQUAL TO THE REFERENCE TEMPERATURE.
CC     FAR SHALL BE GIVEN AS THE ITERATION VARIABLE.
CC     FHV SHALL BE IN J/KG. FUNCTION VALUE IS RETURNED IN
CC     THE VARIABLE "DIFF".
C      IMPLICIT NONE
C      REAL*8 :: FAR,WAR,T4,T3,FHV,DIFF
C      REAL*8 :: TREF, HA_T3, HA_TREF, HG_T4, HG_TREF, FAR3
C      
C      TREF = 298.15D0
CC     ASSUME FAR=0 IN COMPRESSOR INLET:
C      FAR3 = 0.0D0
C      CALL T2H(T3, FAR3, WAR, HA_T3)
C      CALL T2H(TREF, FAR3, WAR, HA_TREF)
C      CALL T2H(T4, FAR, WAR, HG_T4)
C      CALL T2H(TREF, FAR3, WAR, HG_TREF)
C      
C      DIFF = HA_T3 - HA_TREF + FAR * FHV - 
C     & (1.0D0 + FAR) * (HG_T4 - HG_TREF)
C      
C      RETURN
C      END
C      
C      
C      
C      SUBROUTINE UTCOMBUSTOR_OD
CC     THIS IS THE UNIT TEST FOR COMBUSTOR SUBROUTINE.
C      USE ISO_FORTRAN_ENV
C      IMPLICIT NONE
C      REAL*8 :: T1,T2,WFUEL,
C     & P1,PR,ETA,XM2,W1,WPRIQ31,LHV,FAR1,WAR1,W2,TS2,P2,PS2,
C     & VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2
C      INTEGER :: OPTION,MODE,FUEL,TRACE
C      CHARACTER*800 :: SPECIES
C      REAL*8 :: FAR2REF, WFUELREF
C      REAL*8 :: FI0
C      REAL*8 :: W2REF, T2REF, TS2REF, P2REF, PS2REF, VEL2REF,
C     & A2REF, RHO2REF, CP2REF, CPS2REF, H2REF, HS2REF, FI2REF,
C     & FIS2REF, R2REF
C     
C      PRINT *, "----------------------------------------------------"
C      PRINT *, "Unit tests for Combustor Design:"
C      PRINT *, " 1st Case: ISA+34 100pctRelHum, JP-10 Fuel, ",
C     & "LHV set to 43.124 (different than default), burner ",
C     & "design efficiency=0.9, T4=2200K:"
C
C      FAR2REF = 0.064355D0
C      W2REF = 31.0349D0
C      T2REF = 2200.0D0
C      TS2REF = 2189.31D0
C      P2REF = 1167.63D3 ! BE CAREFUL, [PA]
C      PS2REF = 1139.04D3 ! BE CAREFUL, [PA]
C      VEL2REF = 179.842D0
C      A2REF = 0.098515D0
C      RHO2REF = 1.75168D0
C      CP2REF = 1517.41D0
C      CPS2REF = 1516.42D0
C      H2REF = 2.57313D6
C      HS2REF = 2.556956D6
C      FI2REF = 8.61316D0
C      FIS2REF = 8.58837D0
C      R2REF = 297.013D0
C      WFUELREF = 1.7420D0
C            
C      
C      T1 = 690.521D0
C      T2 = 2200.0D0
C      P1 = 1203.74D3 ! BE CAREFUL, [PA] HERE.
C      PR = 0.97D0
C      ETA = 0.9D0
C      XM2 = 0.2D0
C      W1 = 29.2929D0
C      LHV = 43.124D6 ! 42.180996D6
C      FAR1 = 0.D0
C      WAR1 = 0.082173D0
C      
C      OPTION = 1
C      MODE = 1
C      FUEL = 3
C      TRACE = 8
C      
C      CALL T2FI(298.15D0, FAR1, WAR1, FI0)
C      
C      CALL COMBUSTOR_OD(OPTION,MODE,FUEL,TRACE,T1,T2,
C     & P1,PR,ETA,XM2,W1,LHV,FAR1,WAR1,W2,WFUEL,TS2,P2,PS2,
C     & VEL2,A2,RHO2,CP2,CPS2,H2,HS2,FI2,FIS2,R2,FAR2,WAR2,
C     & SPECIES)
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  W2:', W2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated W2:', W2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (W2 - W2REF) / W2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  T2:', T2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated T2:', T2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (T2 - T2REF) / T2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  TS2:', TS2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated TS2:', TS2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (TS2 - TS2REF) / TS2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  P2:', P2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated P2:', P2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (P2 - P2REF) / P2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---" 
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  PS2:', PS2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated PS2:', PS2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (PS2 - PS2REF) / PS2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"      
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  VEL2:', VEL2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated VEL2:', VEL2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (VEL2 - VEL2REF) / VEL2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  A2:', A2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated A2:', A2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (A2 - A2REF) / A2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  RHO2:', RHO2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated RHO2:', RHO2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (RHO2 - RHO2REF) / RHO2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  CP2:', CP2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated CP2:', CP2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (CP2 - CP2REF) / CP2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  CPS2:', CPS2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated CPS2:', CPS2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (CPS2 - CPS2REF) / CPS2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  H2:', H2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated H2:', H2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (H2 - H2REF) / H2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  HS2:', HS2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated HS2:', HS2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (HS2 - HS2REF) / HS2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  FI2 :', 
C     & FI2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated FI2 :',
C     & FI2 - FI0
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( ((FI2-FI0) - FI2REF) / FI2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  FIS2:', FIS2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated FIS2:', 
C     & FIS2 - FI0
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( ((FIS2-FI0) - FIS2REF) / FIS2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  R2:', R2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated R2:', R2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (R2 - R2REF) / R2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"
C      
C      WRITE(*,'(A25, F25.16)') '    Reference  FAR2:',
C     & FAR2REF
C      WRITE(*,'(A25, F25.16)') '    Calculated FAR2:',
C     & FAR2
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (FAR2 - FAR2REF) / FAR2REF ) * 100.0D0, ' %'
C      PRINT*, "    ---"     
C
C      WRITE(*,'(A25, F25.16)') '    Reference  Wfuel:',
C     & WFUELREF
C      WRITE(*,'(A25, F25.16)') '    Calculated Wfuel:',
C     & WFUEL
C      WRITE(*,'(A25, F25.16, A2)') '    Percent  Error:', 
C     &        ABS( (WFUEL - WFUELREF) / WFUELREF ) * 100.0D0, ' %'
C      PRINT*, "    ---"     
C
C      WRITE(*,'(A19)') '   Found Species:'
C      WRITE(*,*) SPECIES
C      PRINT*, "    ---"     
C      
C      RETURN
C      END
C      
C      
C      
C      SUBROUTINE PREPARE_CEA_INPUT(FAR,WAR,T_FUEL,T_OX,T_PROD,
C     & P, MODE, FUEL, TRACE, SPECIES)
CC     THIS IS THE SUBROUTINE TO CALL CEA2. INPUTS ARE:
CC     FAR = FUEL TO AIR RATIO
CC     WAR = WATER TO AIR RATIO
CC     T_FUEL = FUEL INLET STATIC TEMPERATURE [K]
CC              ENTER DUMMY VALUE FOR TP MODE, IT IS NOT USED FOR TP.
CC     T_OX = OXIDANT INLET STATIC TEMPERATURE [K]
CC            ENTER DUMMY VALUE FOR TP MODE, IT IS NOT USED FOR TP.
CC     T_PROD = THIS IS AN INPUT FOR TP MODE, OUTPUT FOR HP MODE.
CC              PRODUCT STATIC TEMPERATURE [K]              .
CC     P = INLET STATIC PRESSURE [PA]
CC     MODE = INTEGER:
CC            1 = HP MODE
CC            2 = TP MODE
CC            OTHER MODES ARE NOT YET REQUIRED. 
CC     FUEL = INTEGER:
CC            1 = JP-4
CC            2 = JP-5
CC            3 = JP-10(L)
CC            4 = JP-10(g)
CC            5 = Jet-A(L)
CC            6 = Jet-A(g)
CC            I don't know what is the difference between a gaseous and
CC            liquid fuel. Also, CEA thermo.inp file doesn't have JP-8.
CC     TRACE = TRACE EXPONENT. DEFAULT IS 8 (10^-8)
CC     OUTPUTS ARE:
CC     T_PROD FOR HP MODE [K]
C      USE ISO_FORTRAN_ENV
C      IMPLICIT NONE
C      CHARACTER*550 :: INPUT_TEXT
C      CHARACTER*2000 :: RESULT_TEXT
C      CHARACTER*800 :: SPECIES
C      INTEGER :: IOS, TRACE, MODE, FUEL, DUMMY_UNIT
C      CHARACTER*2 :: MODE_TEXT
C      CHARACTER*10 :: FUEL_TEXT
C      REAL*8 :: FAR,WAR,T_FUEL,T_OX,T_PROD,P,P_BAR, O_F
C      LOGICAL :: ISZERO
C      
C      P_BAR = P * 1E-5
C      
C      IF (ISZERO(FAR)) THEN
C          O_F = 99999999.9
C      ELSE
CC         FAR DEFINITIONS OF GASTURB AND CEA ARE NOT THE SAME:
C          O_F = 1 / FAR + WAR / FAR
C      ENDIF
C      
C      IF ( FUEL .EQ. 1 ) THEN
C          FUEL_TEXT = "JP-4      "
C      ELSEIF ( FUEL .EQ. 2 ) THEN
C          FUEL_TEXT = "JP-5      "
C      ELSEIF ( FUEL .EQ. 3 ) THEN
C          FUEL_TEXT = "JP-10(L)  "
C      ELSEIF ( FUEL .EQ. 4 ) THEN
C          FUEL_TEXT = "JP-10(g)  "
C      ELSEIF ( FUEL .EQ. 5 ) THEN
C          FUEL_TEXT = "Jet-A(L)  "
C      ELSEIF ( FUEL .EQ. 6 ) THEN
C          FUEL_TEXT = "Jet-A(g)  "
C      ELSE
C          PRINT*, "Fatal Error: wrong Fuel input is made."
C          PRINT*, "Fuel can be one of 1,2,3,4,5,6."
C          PRINT*, "Stopping the program."
C          STOP
C      ENDIF
C      
C      IF ( MODE .EQ. 1 ) THEN
C          MODE_TEXT = "hp"
C      ELSEIF ( MODE .EQ. 2 ) THEN
C          MODE_TEXT = "tp"
C      ELSE
C          PRINT*, "Fatal Error: wrong Mode input is made."
C          PRINT*, "Mode can either be 1 or 2."
C          PRINT*, "Stopping the program."
C          STOP
C      ENDIF    
C      
C      DUMMY_UNIT = 56
C      OPEN(UNIT=DUMMY_UNIT, STATUS='SCRATCH', FORM='FORMATTED')
C      
C      IF (MODE .EQ. 1) THEN
C          WRITE(DUMMY_UNIT,99924) MODE_TEXT, P_BAR,
C     &    O_F, FUEL_TEXT, T_FUEL, T_OX, WAR*1E2, T_OX, TRACE
C      ELSEIF (MODE .EQ. 2) THEN
C          WRITE(DUMMY_UNIT,99923) MODE_TEXT, P_BAR, T_PROD,
C     &    O_F, FUEL_TEXT, WAR*1E2, TRACE
C      ENDIF
C      
C      CALL READ_FILE_TO_STRING(INPUT_TEXT, DUMMY_UNIT)
CC      PRINT*, INPUT_TEXT
C      CLOSE(DUMMY_UNIT)
C       
C      CALL CEA2(INPUT_TEXT,RESULT_TEXT)
C      
C      OPEN (UNIT=23,FILE='result_text.txt',STATUS='REPLACE',
C     & FORM='formatted', ACTION='WRITE', IOSTAT=IOS)
C      IF (IOS .NE. 0) THEN 
C          PRINT*, "Error opening file result_text.txt"
C      END IF
C      WRITE (23, '(A)') RESULT_TEXT
C      
C      CALL EXTRACT_VALUES(RESULT_TEXT,T_PROD,SPECIES)
C      
C      CLOSE (23, STATUS='KEEP')
C
C
C99923 FORMAT(/' prob case=cea_embedded ',A2,'  ions',/,
C     &       ' p_bar = ',F9.5,/,' t_k = ',F9.2,
C     &       /,' o/f = ',F18.9,/,' reac',/,
C     &       ' fuel ',A10,10X,'wt%=100.00',/,
C     &       ' oxid Air',15X,'wt%=100.00',/,
C     &       ' oxid H2O',15X,'wt%=',F10.7,
C     &       /,' output short',/,
C     &       ' output massf',/,' output siunits',
C     &       /,' output trace=1e-',I1,/,' end')
C
C99924 FORMAT(/' prob case=cea_embedded ',A2,'  ions',/,
C     &       ' p_bar = ',F9.5,/,/,' o/f = ',F18.9,/,
C     &       ' reac',/,' fuel ',A10,10X,'wt%=100.00',
C     &       ' t_k = ',F9.2,/,' oxid Air',15X,'wt%=100.00',4X,
C     &       ' t_k = ',F9.2,/,' oxid H2O',15X,
C     &       'wt%=',F10.7,' t_k = ',F9.2,
C     &       /,' output short',/,' output massf'
C     &       ,/,' output siunits',/,' output trace=1e-',
C     &       I1,/,' end')
C
C      RETURN
C      END
C
C
CC     BELOW FUNCTION IS ADDED TO BE ABLE TO TEST INDEPENDENTLY.
CC     WHEN INTEGRATED TO MAIN PROGRAM, BELOW FUNCTION 
CC     SHALL BE DELETED.
CC      LOGICAL FUNCTION ISZERO(X)
CC     THIS FUNCTION IS WRITTEN TO CHECK WHETHER A GIVEN
CC     VALUE EQUALS TO ZERO. THIS IS HARD TO DO IN REAL
CC     VARIABLES. ONE HAS TO CHECK WHETHER IT IS ABOVE 
CC     MINUS EPSILON AND BELOW EPSILON.
CC     GNU FORTRAN COMPILER HAS ITS OWN EPSILON FUNCTION,
CC     I DON'T WANT TO USE IT. LET'S DEFINE ANOTHER
CC     EPSILON WITH NUMBER 0 INSTEAD OF LETTER O.
CC      USE ISO_FORTRAN_ENV
CC      IMPLICIT NONE
CC      REAL*8 :: X, EPSIL0N
CC      
CC      EPSIL0N = 0.00000001D0
CC      
CC      IF ( (X .GT. -EPSIL0N) .AND. (X .LT. EPSIL0N) ) THEN
CC      ISZERO = .TRUE.
CC      ELSE
CC      ISZERO = .FALSE.
CC      END IF
CC      
CC      RETURN
CC      END
C
C
C      SUBROUTINE EXTRACT_VALUES(RESULT_TEXT,T,SPECIES)
CC     THIS IS WRITTEN BY GEMINI AI. RETURNS T 
CC     FROM THE TEXT. MODIFIED LATER.
C      IMPLICIT NONE
C
C      CHARACTER RESULT_TEXT*(*)
C      CHARACTER*400 :: line
C      REAL*8 :: T
C      CHARACTER*800 :: SPECIES
C      INTEGER :: i, start_pos, end_pos, eq_pos, temp_pos
C
C      start_pos = 1
C      DO WHILE (start_pos <= LEN_TRIM(RESULT_TEXT))
C        ! Find the end of the current line (or the end of the string)
C        end_pos = INDEX(RESULT_TEXT(start_pos:), CHAR(10))
C        IF (end_pos == 0) THEN
C          end_pos = LEN_TRIM(RESULT_TEXT) - start_pos + 1
C        END IF
C
C        ! Extract the current line
C        line = RESULT_TEXT(start_pos:start_pos + end_pos - 1)
C
C        ! Check if this line contains "T, K "
C        temp_pos = INDEX(line, 'T, K ')
C        IF (temp_pos > 0) THEN
C          READ(line(temp_pos + LEN('T, K ') :), *) T
C        END IF
C
CC        ! Check if this line contains "GAMMAs"
CC        temp_pos = INDEX(line, 'GAMMAs')
CC        IF (temp_pos > 0) THEN
CC          READ(line(temp_pos + LEN('GAMMAs') :), *) GAMA
CC        END IF
C
CC        ! Check if this line contains "Cp, KJ/(KG)(K)"
CC        temp_pos = INDEX(line, 'Cp, KJ/(KG)(K)')
CC        IF (temp_pos > 0) THEN
CC          READ(line(temp_pos + LEN('Cp, KJ/(KG)(K)') :), *) CP
CC        END IF
C
C        ! Check if this line contains "MASS FRACTIONS"
C        temp_pos = INDEX(line, 'MASS FRACTIONS')
C        IF (temp_pos > 0) THEN
C          READ(RESULT_TEXT(start_pos + temp_pos 
C     &            + LEN('MASS FRACTIONS') :), '(A)') SPECIES
C        END IF
C
C        ! Move to the beginning of the next line
C        start_pos = start_pos + end_pos + 1
C      END DO
C
C      ! Print the extracted value
CC      PRINT *, 'Extracted value T:', T
CC      PRINT *, 'Extracted value GAMA:', GAMA
CC      PRINT *, 'Extracted species:', SPECIES
C      
C      RETURN
C      END
C
C
C
C
C      SUBROUTINE CEA2(INPUT_TEXT,RESULT_TEXT)
CC     THIS IS THE CEA2 MAIN PROGRAM, CONVERTED TO A
CC     SUBROUTINE BY ME.
CC***********************************************************************
CC                     P R O G R A M      C E A 2
CC
CC             CHEMICAL EQULIBRIUM WITH APPLICATIONS         5/21/04
CC***********************************************************************
CC 11/01/94 - CORRECTION IN EQLBRM  TEST FOR CONVERGENCE ON CONDENSED
CC            CHANGED FROM: DABS(DELN(J))<.5D-05
CC                      TO: DABS(DELN(J)/TOTN(NPT))<.5D-05
CC 06/03/96 - INFREE CHANGED TO BE MORE COMPATIABLE WITH VARIOUS FORTRAN
CC            COMPILERS AND TO ACCEPT NUMERICS WITH UP TO 24 CHARACTERS.
CC 07/05/96 - CORRECTIONS MADE FOR COMPATIBILITY WITH OTHER COMPILERS.
CC 08/29/96 - CORRECTION IN EQLBRM TO CORRECT FOR CONDENSED SPECIES
CC            TEST AT TEMPERATURE INTERVAL OVERLAP POINTS.
CC 09/17/96 - ADD 2 MORE VARIABLES FOR PLOTING, THE VOLUME PARTIAL
CC            DERIVATIVES: (DLNV/DLNT)P AND (DLNV/DLNP)T AS DEFINED
CC            IN EQUATIONS (2.50) AND (2.51) IN RP-1311,PT1. THE PLOT
CC            LIST VARIABLES IN DATASET 'OUTPUT' HAVE EMBEDDED STRINGS
CC            'DLNT' AND 'DLNP' RESPECTIVELY (E.G. 'DLNV/DLNT' OR
CC            '(DLNV/DLNP)T'
CC 10/18/96 - CORRECT INFREE SO THAT NUMERICAL INPUT ARRAYS MAY BE SPLIT
CC            FROM RECORD TO RECORD.
CC 12/11/96 - INPUT: ELIMINATE 'PSI' POSSIBILITY IN PCP CHECK.
CC 12/12/96 - INPUT: WRITE MESSAGE WHEN VALUES OF P OR T ARE MISSING.
CC 01/31/97 - MAIN: REVERSE ORDER FOR INSERTING CONDENSED SO THAT HIGHEST
CC            T INTERVAL IS INSERTED.
CC 01/31/97 - EQLBRM: CHECK ON INITIAL T INTERVALS FOR NON-TP PROBLEMS
CC            WHEN A T ESTIMATE IS GIVEN. IF NO T EST., USE 3800K.
CC 01/31/97 - THERMP: REMOVE INITIAL ESTIMATE OF 3800K WHEN NO T IS GIVEN
CC 03/18/97 - INPUT: INSURE THAT INPUT VARIABLES P,T,MACH,U1,V,RHO,SUBAR,
CC            SUPAR,O/F,AND PCP DO NOT EXCEED STORAGE.  WRITE MESSAGE IF
CC            TOO MANY VALUES ARE LISTED IN THE INPUT FILE.
CC 03/18/97 - SEARCH: IFZ(NC+1) SET TO 0. CAUSED PROBLEMS WITH CONDENSED.
CC 03/20/97 - MAIN: CHECK FOR 100%FUEL WHEN OXIDANT IS GIVEN AND OMITTING
CC            THE OXIDANT CHANGES THE CHEMICAL SYSTEM. FATAL ERROR MESSAGE.
CC 03/21/97 - MAIN: FOR NON-TP CASES AND FIRST POINT AND NO T ESTIMATE IS
CC            GIVEN, AND CONDENSED SPECIES ARE INSERTED, ESTIMATE T TO BE
CC            THE LOWEST T MAXIMUM OF THE INSERTED SPECIES MINUS 10K..
CC 04/22/97 - HCALC AND DETON: CEA WAS ALLOWING ALLOWING EXECUTION OF
CC            DETON PROBLEMS WITH CONDENSED REACTANTS.
CC 04/28/97 - EQLBRM: CORRECT PHASES OF CONDENSED PRODUCTS WERE NOT BEING
CC            CHECKED AT THE BEGINING OF THE ROUTINE FOR TP PROBLEMS.
CC 08/11/97 - SEARCH: PRINT MESSAGE FOR EXCEEDING MAXNGC,MAXNG, OR MAXNC.
CC 09/04/97 - MAIN,SEARCH: CHECK TO SEE IF PRODUCTS CONTAIN ALL ELEMENTS.
CC 10/09/97 - REACT,HCALC: CHANGE ERROR MESSAGE FOR REACTANT DATA NOT
CC            FOUND IN THERMO.LIB.
CC 12/22/97 - INTRODUCE VARIABLE ARRAY SIZES FOR INPUT VARIABLES P,T,V,
CC            (CORRECTED AND REACTANT MIXTURES. THESE MAXIMUM VALUES ARE
CC             IN 1/29/98)  PARAMETER STATEMENTS
CC             MAXPV - MAX NUMBER OF PRESSURES OR DENSITIES (DEFAULT 26)
CC             MAXT - MAX NUMBER OF TEMPERATURES (DEFAULT 51)
CC             MAXMIX - MAX NUMBER OF MIXTURE VALUES (DEFAULT 52)
CC 02/12/98 - UTHERM: CHECK FOR NUMBER OF T INTERVALS (NT) BEING > 3 FOR
CC            GASES (IFAZ=0).  IF SO, EXIT WITH MESSAGE.
CC 03/02/98 - INCREASE DIMENSIONS OF VARIABLES FOR PLOT DUMP - PLTVAR,
CC            PLTOUT,MAX NPLT, AND FORMAT STATEMENT IN MAIN.
CC 03/10/98 - CORRECTED 3/2/98 CHANGE.
CC 05/20/98 - UTHERM & HCALC. CORRECTED 'AIR' CALCULATIONS ABOVE 6000K
CC            IN HCALC BY USING COEFS FOR 1000-6000. CORRECT MOLAR AMTS
CC            IN UTHERM.
CC 12/01/98 - INFREE & INPUT. CHANGED ICH ARRAY.
CC 02/12/99 - UTHERM & SEARCH. ADDED DATE TO THERMO DATA.
CC            VARFMT. ELIMINATE "," BEFORE ")" IN FORMAT FMT.
CC 02/16/99 - INFREE. USE "CTRL I" FOR TAB.
CC 04/16/99 - NOTE: THIS VERSION CONTAINS SOME CLEANUP CHANGES NOT
CC            INCLUDED IN PREVIOUS VERSIONS.
CC 04/16/99 - UTHERM: WHEN SETTING 'AIR' COMPOSITION, REMOVE CHECK ON C
CC            ALSO INSERT WEIGHT WITH MORE FIGURES FOR E-.
CC 04/16/99 - THERMO.INP CHANGED SO THAT ALL COEFFICIENTS LISTED IN ORDER:
CC             -2  -1 0 1 2 3 4 WHETHER ALL COEFFICIENTS EXIST OR NOT.
CC 05/26/99 - NEW ATOMIC WEIGHTS IN BLOCKDATA. CARBON NOW 12.0107.
CC 06/11/99 - EQLBRM: MANY SMALL CHANGES THAT DO NOT AFFECT CALCULATIONS.
CC            (CORRECTED 7/16/99)
CC 07/01/99 - COMMON INPT AND NEWOF: BRATIO IS REPLACED BY BCHECK WHERE
CC            BCHECK = (BIGGEST B0I)*.000001 AND USED IN EQN.(3.6A),RP-1311.
CC            BRATIO AS DESCRIBED IN SEC.3.2 IS USED IN NEWOF ONLY.
CC 08/30/99 - CHANGE I/O UNITS FOR INPUT AND OUTPUT FROM 5 & 6 TO 7 & 8.
CC 11/05/99 - REWORD '99000 FORM...' IN SEARCH & '99003 FORM...' IN REACT.
CC 06/13/00 - INPUT. BYPASS TCEST VARIABLE IN T(I) LOOP. CEA WAS CONVERTING
CC            VALUE FROM CENTIGRADE TO KELVIN AND ASSIGNING TEMPERATURE.
CC 09/15/00 - MAIN. PRINT MESSAGE IF INSERT SPECIES IS NOT FOUND.
CC 10/17/00 - CHANGE MAX NUMBER OF ELEMENTS IN A REACTANT FROM 6 TO 12.
CC 01/16/01 - EQLBRM: PRINT MESSAGE IF TT DRIVEN DOWN TO < .2*TG(1).
CC 01/16/01 - INPUT: HP IN PRINTOUT CORRECTED TO F WHEN UV = T.
CC 04/23/01 - TEST FOR THERMO PROPERTY EXTRAPOLATION FOR PURE SPECIES:
CC            ( TT.GE.TG(1)*.8D0.AND.TT.LE.TG(4)*1.1D0) WHERE TG(1)= 200K.
CC 08/06/01 - UTHERM: CORRECT LABELLING FOR CONDENSED REACTANTS.
CC 05/30/02 - ROCKET: In "IF ( ipp.LT.Npp ) ipp = ipp-1", change LT to LE
CC 06/21/02 - UPDATED FORTRAN
CC 08/19/02 - INPUT: DISCONTINUE RUN FOR ILLEGAL EQUIVALENCE RATIO.
CC 09/20/02 - REACT: FOR REACTANT TEMPS OUT OF RANGE, PRINT T RANGE.
CC 10/18/02 - BLOCKDATA: New atomic weights inc. N=14.0067, S=32.065,...
CC  1/17/03 - cea.inc: Change MAXTR from 30 to 40 for large systems.
CC  3/31/03 - Declare I/O units 7 & 8 to be IOINP & IOOUT in cea.inc  
CC  4/03/03 - ROCKET: Added check for assigned ae/at < 1.
CC 10/22/03 - OUT2: Plot check on p,s,and g needs check on first 2 letters.
CC 11/14/03 - OUT: Add cond...fz and pran...fz to .plt for all problems.
CC 11/18/03 - INPUT: If exploded formula, Energy = ' ',not 'lib'.
CC 11/25/03 - DETON: Extra line for .plt data with multiple DETON calls.
CC 01/30/04 - ROCKET: To correct points printed after fac, change 
CC            IF(ipp.LE.Npp)ipp=ipp-1 to IF(ipp.LT.Npp.OR.Npp.EQ.4) ...
CC 02/05/04 - Chg. numbered ENDDO's to CONTINUE's for Watson compiler.
CC 05/21/04 - Added labels to columns in .plt file
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*15 ensert(20)
C      CHARACTER*200 infile,ofile
C      CHARACTER*196 prefix
C      
C      CHARACTER*550 :: INPUT_TEXT
C      CHARACTER*2000 :: RESULT_TEXT
C
C     
C      LOGICAL caseok,ex,readok
C      INTEGER i,inc,iof,j,ln,n
C      INTEGER INDEX
C      REAL*8 xi,xln
C      REAL*8 DLOG
C      SAVE caseok,ensert,ex,i,inc,infile,iof,j,ln,n,ofile,prefix,readok,
C     &  xi,xln
C     
CC
CC      WRITE (*,99001)
CC      WRITE (*,*) 'You do not need to enter a filename.'
CC      WRITE (*,*) 'input_trial.inp is automatically read.'
CC      READ (*,99002) prefix
C      prefix = 'input_trial'
C      ln = INDEX(prefix,' ') - 1
C      infile = prefix(1:ln)//'.inp'
C      ofile = prefix(1:ln)//'.out'
C      Pfile = prefix(1:ln)//'.plt'
CC      INQUIRE (FILE=infile,EXIST=ex)
CC      IF ( .NOT.ex ) THEN
CC        PRINT *,infile,' DOES NOT EXIST'
CC        GOTO 400
CC      ENDIF
CC      OPEN (IOINP,FILE=infile,STATUS='old',FORM='formatted')
CC     BELOW THREE LINES ARE WRITTEN BY CHATGPT:
C      OPEN(UNIT=IOINP, STATUS='SCRATCH', FORM='FORMATTED')
C      WRITE(IOINP, '(A)') INPUT_TEXT
C      REWIND IOINP
C     
CC      OPEN (IOOUT,FILE=ofile,STATUS='unknown',FORM='formatted')
CC     BELOW LINE IS WRITTEN BY ME
C      OPEN(UNIT=IOOUT, STATUS='SCRATCH', FORM='FORMATTED')
C      
C      OPEN (IOSCH,STATUS='scratch',FORM='unformatted')
C      OPEN (IOTHM,FILE='thermo.lib',FORM='unformatted')
C      OPEN (IOTRN,FILE='trans.lib',FORM='unformatted')
C      
CC     BELOW THREE LINES ARE COMMENTED OUT BY ME.
CC      WRITE (IOOUT,99006)
CC      WRITE (IOOUT,99007)
CC      WRITE (IOOUT,99006)
C
C      readok = .TRUE.
C      Newr = .FALSE.
C 100  Iplt = 0
C      Nplt = 0
C      CALL INPUT(readok,caseok,ensert)
C      IF ( caseok.AND.readok ) THEN
C        DO iof = 1,Nof
C          IF ( Oxf(iof).EQ.0..AND.B0p(1,1).NE.0. ) THEN
C            DO i = 1,Nlm
C              IF ( B0p(i,1).EQ.0..OR.B0p(i,2).EQ.0. ) THEN
C                WRITE (IOOUT,99008)
C                GOTO 200
C              ENDIF
C            ENDDO
C          ENDIF
C        ENDDO
C        IF ( Ions ) THEN
C          IF ( Elmt(Nlm).NE.'E' ) THEN
C            Nlm = Nlm + 1
C            Elmt(Nlm) = 'E'
C            B0p(Nlm,1) = 0.
C            B0p(Nlm,2) = 0.
C          ENDIF
C        ELSEIF ( Elmt(Nlm).EQ.'E' ) THEN
C          Nlm = Nlm - 1
C        ENDIF
C        DO n = 1,Nreac
C          Jray(n) = 0
C        ENDDO
C        CALL SEARCH
C        IF ( Ngc.EQ.0 ) GOTO 300
C        Newr = .FALSE.
C        IF ( Trnspt ) CALL READTR
CC INITIAL ESTIMATES
C        Npr = 0
C        Gonly = .TRUE.
C        Enn = .1D0
C        Ennl = -2.3025851
C        Sumn = Enn
C        xi = Ng
C        IF ( xi.EQ.0. ) xi = 1.
C        xi = Enn/xi
C        xln = DLOG(xi)
C        DO inc = 1,Nc
C          j = Ng + inc
C          En(j,1) = 0.D0
C          Enln(j) = 0.D0
C        ENDDO
C        DO j = 1,Ng
C          En(j,1) = xi
C          Enln(j) = xln
C        ENDDO
C        IF ( Nc.NE.0.AND.Nsert.NE.0 ) THEN
C          DO 120 i = 1,Nsert
C            DO j = Ngc,Ngp1, - 1
C              IF ( Prod(j).EQ.ensert(i) ) THEN
C                Npr = Npr + 1
C                Jcond(Npr) = j
C                IF ( .NOT.Short ) WRITE (IOOUT,99003) Prod(j)
C                GOTO 120
C              ENDIF
C            ENDDO
C            WRITE (IOOUT,99004) ensert(i)
C 120      CONTINUE
C        ENDIF
C        IF ( Rkt ) THEN
C          CALL ROCKET
C        ELSEIF ( Tp.OR.Hp.OR.Sp ) THEN
C          CALL THERMP
C        ELSEIF ( Detn ) THEN
C          CALL DETON
C        ELSEIF ( Shock ) THEN
C          CALL SHCK
C        ENDIF
C        IF ( Nplt.GT.0 ) THEN
C          OPEN (IOPLT,FILE=Pfile,FORM='formatted')
C          WRITE (IOPLT,99009) (Pltvar(j),j=1,Nplt)
C          DO i = 1,Iplt
C            WRITE (IOPLT,99005) (Pltout(i,j),j=1,Nplt)
C          ENDDO
C          WRITE (IOPLT,99009) (Pltvar(j),j=1,Nplt)
C        ENDIF
C      ENDIF
C 200  IF ( readok ) GOTO 100
C 300  CLOSE (IOINP)
C      
CC     BELOW LINE IS ADDED BY ME
C      CALL READ_FILE_TO_STRING(RESULT_TEXT, IOOUT)
C      
C      CLOSE (IOOUT)
C      CLOSE (IOSCH)
C      CLOSE (IOTHM)
C      CLOSE (IOTRN)
C      CLOSE (IOPLT)
CC 400  STOP
C99001 FORMAT (//' ENTER INPUT FILE NAME WITHOUT .inp EXTENSION.'/ 
C     &        '   THE OUTPUT FILES FOR LISTING AND PLOTTING WILL HAVE',/
C     &       ' THE SAME NAME WITH EXTENSIONS .out AND .plt RESPECTIVELY'
C     &       //)
C99002 FORMAT (a)
C99003 FORMAT (1X,A16,'INSERTED')
C99004 FORMAT (/' WARNING!!!',A16,'NOT FOUND FOR INSERTION')
C99005 FORMAT (1x,1p,20E12.4)
C99006 FORMAT (/' ***************************************************',
C     &        '****************************')
C99007 FORMAT (/,9x,'NASA-GLENN CHEMICAL EQUILIBRIUM PROGRAM CEA2,',
C     &        ' MAY 21, 2004',/19x,'BY  BONNIE MCBRIDE', 
C     &        ' AND SANFORD GORDON',/5x,
C     &        ' REFS: NASA RP-1311, PART I, 1994',
C     &        ' AND NASA RP-1311, PART II, 1996')
C99008 FORMAT (/,'OXIDANT NOT PERMITTED WHEN SPECIFYING 100% FUEL(main)')
C99009 FORMAT ('#',2x,20A12)
C      RETURN
C      END
C      
C      SUBROUTINE READ_FILE_TO_STRING(RESULT_TEXT, UNITNO)
C      IMPLICIT NONE
C      CHARACTER RESULT_TEXT*(*)
C      CHARACTER*256 :: LINE
C      CHARACTER*80 :: FILENAME
C      INTEGER :: UNITNO, IOSTAT
C
C      RESULT_TEXT = ''
C
C      REWIND(UNITNO)
C      DO
C         READ(UNITNO, '(A)', IOSTAT=IOSTAT) LINE
C         IF (IOSTAT /= 0) EXIT
C         RESULT_TEXT = RESULT_TEXT(1:LEN_TRIM(RESULT_TEXT)) 
C     &               // TRIM(LINE) // CHAR(10)
C      END DO
C
C      ! Example: print the result
CC      PRINT *, '----- FILE CONTENT START -----'
CC      PRINT *, RESULT_TEXT
CC      PRINT *, '----- FILE CONTENT END -----'
C      END
C      
C      
C      BLOCKDATA 
CC***********************************************************************
CC FUNDAMENTAL CONSTANTS FROM:  COHEN,E.RICHARD & TAYLOR,BARRY N.,
CC THE 1986 CODATA RECOMMENDED VALUES OF THE FUNDAMENTAL PHYSICAL
CC CONSTANTS, J.PHYS.CHEM.REF.DATA, VOL.17, NO.4, 1988, PP 1795-1803.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC
C      DATA Rr/8314.51D0/,Pi/3.14159265D0/,Avgdr/6.0221367D0/,
C     &     Boltz/1.380658D0/
CC ATOMIC SYMBOLS
C      DATA Symbol/'H ','D ','HE','LI','BE','B ','C ','N ','O ','F ',
C     &     'NE','NA','MG','AL','SI','P ','S ','CL','AR','K ','CA','SC',
C     &     'TI','V ','CR','MN','FE','CO','NI','CU','ZN','GA','GE','AS',
C     &     'SE','BR','KR','RB','SR','Y ','ZR','NB','MO','TC','RU','RH',
C     &     'PD','AG','CD','IN','SN','SB','TE','I ','XE','CS','BA','LA',
C     &     'CE','PR','ND','PM','SM','EU','GD','TB','DY','HO','ER','TM',
C     &     'YB','LU','HF','TA','W ','RE','OS','IR','PT','AU','HG','TL',
C     &     'PB','BI','PO','AT','RN','FR','RA','AC','TH','PA','U ','NP',
C     &     'PU','AM','CM','BK','CF','ES'/
CC
CC  ATOMIC WEIGHTS - Coplen,T.B., Atomic Weights of the Elements 1999. 
CC     J.Phys.Chem.Ref.Data, vol.30, no.3, 2001, pp.701-712.
CC
C      DATA atmwt/               1.00794D0,2.014102D0,4.002602D0,6.941D0,
C     1 9.012182D0,10.811D0,12.0107D0,14.0067D0,15.9994D0,18.9984032D0,
C     2 20.1797D0,22.989770D0,24.305D0,26.981538D0,28.0855D0,30.973761D0,
C     3 32.065D0,35.453D0,39.948D0,39.0983D0,40.078D0,44.95591D0,
C     4 47.867D0, 50.9415D0,51.9961D0,54.938049D0,
C     5 55.845D0,58.933200D0,58.6934D0,63.546D0,65.39D0,69.723D0,72.64D0,
C     6 74.92160D0,78.96D0,79.904D0,83.80D0,85.4678D0,87.62D0,88.90585D0,
C     7 91.224D0,92.90638D0,95.94D0,97.9072D0,101.07D0,102.9055D0,
C     $ 106.42D0,
C     8 107.8682D0,112.411D0,114.818D0,118.710D0, 121.760D0,127.6D0,
C     9 126.90447D0,131.293D0,132.90545D0,137.327D0,138.9055D0,140.116D0,
C     $ 140.90765D0,144.9127D0,145.D0,150.36D0,151.964D0,157.25D0,
C     $ 158.92534D0,
C     $ 162.50D0,164.93032D0,167.259D0,168.93421D0,173.04D0,174.967D0,
C     $ 178.49D0,180.9479D0,183.84D0,186.207D0,190.23D0,192.217D0,
C     $ 195.078D0,196.96655D0,200.59D0,204.3833D0,207.2D0,208.98038D0,
C     $ 208.9824D0, 209.9871D0,
C     $ 222.0176D0,223.0197D0,226.0254D0,227.0278D0,232.0381D0,
C     $ 231.03588D0,238.02891D0,237.0482D0,244.0642D0,243.0614D0,
C     $ 247.0703D0,247.0703D0,251.0587D0,252.083D0/
CC ATOMIC VALENCES
C      DATA Valnce/1.,1.,0.,1.,2.,3.,4.,0., - 2., - 1.,0.,1.,2.,3.,4.,5.,
C     &     4., - 1.,0.,1.,2.,3.,4.,5.,3.,2.,3.,2.,2.,2.,2.,3.,4.,3.,4.,
C     &     - 1.,0.,1.,2.,3.,4.,5.,6.,7.,3.,3.,2.,1.,2.,3.,4.,3.,4.,
C     &     - 1.,0.,1.,2.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,3.,
C     &     4.,5.,6.,7.,4.,4.,4.,3.,2.,1.,2.,3.,2., - 1.,0.,1.,2.,3.,4.,
C     &     5.,6.,5.,4.,3.,3.,3.,3.,3./
CC INFORMATION USED IN VARIABLE OUTPUT FORMAT
C      DATA Fmt/'(1X',',A15',',','F12.','0,','F12.','0,',
C     &     'F12.','0,','F12.','0,','F12.','0,','F12.',
C     &     '0,','F12.','0,','F12.','0,','F12.','0,',
C     &     'F12.','0,','F12.','0,','F12.','0,','F12.','0',')'/
C      END
C      SUBROUTINE CPHS
CC***********************************************************************
CC CALCULATES THERMODYNAMIC PROPERTIES FOR INDIVIDUAL SPECIES
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      REAL*8 cx(7),hcx(7),scx(7)
C      INTEGER i,ij,j,jj,k
C      SAVE i,ij,j,jj,k,scx
CC
C      DATA cx/2*0.,1.D0,.5D0,.6666666666666667D0,.75D0,.8D0/
C      DATA hcx(3)/1.D0/
C      k = 1
C      IF ( Tt.GT.Tg(2) ) k = 2
C      IF ( Tt.GT.Tg(3) ) k = 3
C      cx(2) = 1.D0/Tt
C      cx(1) = cx(2)**2
C      scx(3) = Tln
C      scx(2) = -cx(2)
C      hcx(2) = Tln*cx(2)
C      hcx(1) = -cx(1)
C      scx(1) = hcx(1)*.5D0
C      DO i = 4,7
C        hcx(i) = cx(i)*Tt
C        scx(i) = cx(i-1)*Tt
C      ENDDO
C      DO j = 1,Ng
C        H0(j) = 0.D0
C        S(j) = 0.D0
C      ENDDO
C      DO i = 7,4, - 1
C        DO j = 1,Ng
C          S(j) = (S(j)+Coef(j,i,k))*scx(i)
C          H0(j) = (H0(j)+Coef(j,i,k))*hcx(i)
C        ENDDO
C      ENDDO
C      DO i = 1,3
C        DO j = 1,Ng
C          S(j) = S(j) + Coef(j,i,k)*scx(i)
C          H0(j) = H0(j) + Coef(j,i,k)*hcx(i)
C        ENDDO
C      ENDDO
C      DO j = 1,Ng
C        S(j) = S(j) + Coef(j,9,k)
C        H0(j) = H0(j) + Coef(j,8,k)*cx(2)
C      ENDDO
C      IF ( .NOT.Tp.OR.Convg ) THEN
C        DO j = 1,Ng
C          Cp(j) = 0.D0
C        ENDDO
C        DO i = 7,4, - 1
C          DO j = 1,Ng
C            Cp(j) = (Cp(j)+Coef(j,i,k))*Tt
C          ENDDO
C        ENDDO
C        DO i = 1,3
C          DO j = 1,Ng
C            Cp(j) = Cp(j) + Coef(j,i,k)*cx(i)
C          ENDDO
C        ENDDO
C      ENDIF
C      IF ( Npr.NE.0.AND.k.NE.3.AND.Ng.NE.Ngc ) THEN
C        DO ij = 1,Npr
C          j = Jcond(ij)
C          jj = Jcond(ij) - Ng
C          Cp(j) = 0.D0
C          H0(j) = 0.D0
C          S(j) = 0.D0
C          DO i = 7,4, - 1
C            S(j) = (S(j)+Cft(jj,i))*scx(i)
C            H0(j) = (H0(j)+Cft(jj,i))*hcx(i)
C            Cp(j) = (Cp(j)+Cft(jj,i))*Tt
C          ENDDO
C          DO i = 1,3
C            S(j) = S(j) + Cft(jj,i)*scx(i)
C            H0(j) = H0(j) + Cft(jj,i)*hcx(i)
C            Cp(j) = Cp(j) + Cft(jj,i)*cx(i)
C          ENDDO
C          S(j) = S(j) + Cft(jj,9)
C          H0(j) = H0(j) + Cft(jj,8)*cx(2)
C        ENDDO
C      ENDIF
C      GOTO 99999
C      ENTRY ALLCON
C      DO jj = 1,Nc
C        j = jj + Ng
C        Cp(j) = 0.D0
C        H0(j) = 0.D0
C        S(j) = 0.D0
C        DO i = 7,4, - 1
C          S(j) = (S(j)+Cft(jj,i))*scx(i)
C          H0(j) = (H0(j)+Cft(jj,i))*hcx(i)
C          Cp(j) = (Cp(j)+Cft(jj,i))*Tt
C        ENDDO
C        DO i = 1,3
C          S(j) = S(j) + Cft(jj,i)*scx(i)
C          H0(j) = H0(j) + Cft(jj,i)*hcx(i)
C          Cp(j) = Cp(j) + Cft(jj,i)*cx(i)
C        ENDDO
C        S(j) = S(j) + Cft(jj,9)
C        H0(j) = H0(j) + Cft(jj,8)*cx(2)
C      ENDDO
C99999 END
C      SUBROUTINE DETON
CC***********************************************************************
CC CHAPMAN-JOUGUET DETONATIONS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*15 fdv,fg1,fh1,fhs1,fm1,fmm1,fpp1,frr1,ft1,ftt1
C      CHARACTER*3 unit
C      INTEGER i,ii,iof,itr,j,mdv,mgam,mh,mmach,mp,mson,mt,mxx(8)
C      INTEGER INDEX
C      REAL*8 a11,a12,a21,a22,alam,alfa,amm,b1,b2,cpl(NCOL),d,gam,
C     &       gm1(NCOL),h1(NCOL),p1,pp1,pub(NCOL),rk,rr1,rrho(NCOL),t1,
C     &       tem,tt1,tub(NCOL),ud,x1,x2
C      SAVE a11,a12,a21,a22,alam,alfa,amm,b1,b2,cpl,d,gam,gm1,h1,i,ii,
C     &  iof,itr,j,mdv,mgam,mh,mmach,mp,mson,mt,mxx,p1,pp1,pub,rk,rr1,
C     &  rrho,t1,tem,tt1,tub,ud,unit,x1,x2
CC
C      EQUIVALENCE (mxx(1),mp)
C      EQUIVALENCE (mxx(2),mt)
C      EQUIVALENCE (mxx(3),mgam)
C      EQUIVALENCE (mxx(4),mh)
C      EQUIVALENCE (mxx(5),mdv)
C      EQUIVALENCE (mxx(6),mson)
C      EQUIVALENCE (mxx(7),mmach)
C      DATA ft1/'T1, K'/,fh1/'H1, CAL/G'/,fhs1/'H1, KJ/KG'/,
C     &     fm1/'M1, (1/n) '/,fg1/'GAMMA1'/,fpp1/'P/P1'/,ftt1/'T/T1'/,
C     &     fmm1/'M/M1'/,frr1/'RHO/RHO1'/,fdv/'DET VEL,M/SEC'/
C      iof = 0
C      Eql = .TRUE.
C      IF ( T(1).EQ.0. ) THEN
C        T(1) = Rtemp(1)
C        Nt = 1
C      ENDIF
C 100  Tt = T(1)
C      iof = iof + 1
C      Oxfl = Oxf(iof)
C      CALL NEWOF
CC BEGIN T LOOP.
C      DO It = 1,Nt
C        t1 = T(It)
CC BEGIN P LOOP.
C        DO Ip = 1,Np
C          p1 = P(Ip)
C          Tt = t1
C          Pp = p1
C          CALL HCALC
C          IF ( Tt.EQ.0. ) RETURN
C          IF ( Detdbg ) CALL OUT1
C          h1(Npt) = Hsub0*R
C          tub(Npt) = t1
C          pub(Npt) = p1
C          cpl(Npt) = Cpmix*R
C          itr = 0
C          Tt = 3800.
C          pp1 = 15.
C          Pp = pp1*p1
CC CALCULATE ENTHALPY FOR INITIAL ESTIMATE OF T2(TT AFTER EQLBRM)
C          Hsub0 = h1(Npt)/R + .75*t1*pp1/Wmix
C          Tp = .FALSE.
C          Hp = .TRUE.
C          CALL EQLBRM
C          Hsub0 = h1(Npt)/R
C          Hp = .FALSE.
C          IF ( Tt.NE.0. ) THEN
C            gam = Gammas(Npt)
C            tt1 = Tt/t1
C            ii = 0
C            tem = tt1 - .75*pp1/(Cpr(Npt)*Wmix)
C            amm = Wm(Npt)/Wmix
C            IF ( Detdbg ) WRITE (IOOUT,99001) Tt
CC LOOP FOR IMPROVING T2/T1 AND P2/P1 INITIAL ESTIMATE.
C            DO ii = 1,3
C              alfa = amm/tt1
C              pp1 = (1.+gam)*(1.+(1.-4.*gam*alfa/(1.+gam)**2)**.5)
C     &              /(2.*gam*alfa)
C              rk = pp1*alfa
C              tt1 = tem + .5*pp1*gam*(rk*rk-1.)/(Wmix*Cpr(Npt)*rk)
C              IF ( Detdbg ) WRITE (IOOUT,99002) ii,pp1,tt1
C            ENDDO
C            Tp = .TRUE.
C            Tt = t1*tt1
C            rr1 = pp1*amm/tt1
CC BEGIN MAIN ITERATION LOOP.
C 110        itr = itr + 1
C            Pp = p1*pp1
C            CALL EQLBRM
C            IF ( Npt.EQ.0 ) GOTO 200
C            IF ( Tt.NE.0. ) THEN
C              gam = Gammas(Npt)
C              amm = Wm(Npt)/Wmix
C              rr1 = pp1*amm/tt1
C              a11 = 1./pp1 + gam*rr1*Dlvpt(Npt)
C              a12 = gam*rr1*Dlvtp(Npt)
C              a21 = .5*gam*(rr1**2-1.-Dlvpt(Npt)*(1.+rr1**2))
C     &              + Dlvtp(Npt) - 1.
C              a22 = -.5*gam*Dlvtp(Npt)*(rr1**2+1.) - Wm(Npt)*Cpr(Npt)
C              b1 = 1./pp1 - 1. + gam*(rr1-1.)
C              b2 = Wm(Npt)*(Hsum(Npt)-h1(Npt)/R)
C     &             /Tt - .5*gam*(rr1*rr1-1.)
C              d = a11*a22 - a12*a21
C              x1 = (a22*b1-a12*b2)/d
C              x2 = (a11*b2-a21*b1)/d
C              alam = 1.
C              tem = x1
C              IF ( tem.LT.0. ) tem = -tem
C              IF ( x2.GT.tem ) tem = x2
C              IF ( -x2.GT.tem ) tem = -x2
C              IF ( tem.GT.0.4054652 ) alam = .4054652/tem
C              pp1 = pp1*EXP(x1*alam)
C              tt1 = tt1*EXP(x2*alam)
C              Tt = t1*tt1
C              ud = rr1*(Rr*gam*Tt/Wm(Npt))**.5
C              IF ( Detdbg ) WRITE (IOOUT,99003) itr,pp1,tt1,rr1,x1,x2
CC CONVERGENCE TEST
C              IF ( itr.LT.8.AND.tem.GT.0.5E-04 ) GOTO 110
C              IF ( itr.LT.8 ) THEN
C                rrho(Npt) = rr1
C                IF ( cpl(Npt).EQ.0. ) THEN
C                  gm1(Npt) = 0.
C                  Vmoc(Npt) = 0.
C                ELSE
C                  gm1(Npt) = cpl(Npt)/(cpl(Npt)-R/Wmix)
C                  Vmoc(Npt) = ud/(Rr*gm1(Npt)*t1/Wmix)**.5
C                ENDIF
C              ELSE
C                WRITE (IOOUT,99004)
C                Npt = Npt - 1
C                Tt = 0.
C              ENDIF
C              IF ( Trnspt ) CALL TRANP
C              Isv = 0
C              IF ( Ip.NE.Np.OR.It.NE.Nt.AND.Tt.NE.0. ) THEN
C                Isv = Npt
C                IF ( Npt.NE.NCOL ) GOTO 120
C              ENDIF
C            ENDIF
CC OUTPUT
C            WRITE (IOOUT,99005)
C            CALL OUT1
CC SET MXX ARRAY FOR PLOTTING PARAMETERS
C            DO i = 1,8
C              mxx(i) = 0
C            ENDDO
C            DO i = 1,Nplt
C              IF ( INDEX(Pltvar(i)(2:),'1').NE.0 ) THEN
C                IF ( Pltvar(i)(:3).EQ.'son' ) THEN
C                  mson = i
C                ELSEIF ( Pltvar(i)(:3).EQ.'gam' ) THEN
C                  mgam = i
C                ELSEIF ( Pltvar(i)(:1).EQ.'h' ) THEN
C                  mh = i
C                ELSEIF ( Pltvar(i)(:1).EQ.'t' ) THEN
C                  mt = i
C                ELSEIF ( Pltvar(i)(:1).EQ.'p' ) THEN
C                  mp = i
C                ENDIF
C              ELSEIF ( INDEX(Pltvar(i),'vel').NE.0 ) THEN
C                mdv = i
C              ELSEIF ( INDEX(Pltvar(i),'mach').NE.0 ) THEN
C                mmach = i
C              ENDIF
C            ENDDO
C            WRITE (IOOUT,99006)
C            Fmt(4) = '13'
C            Fmt(5) = ' '
C            Fmt(7) = '4,'
C            DO i = 1,Npt
C              IF ( Siunit ) THEN
C                V(i) = pub(i)
C                unit = 'BAR'
C              ELSE
C                V(i) = pub(i)/1.01325D0
C                unit = 'ATM'
C              ENDIF
C              IF ( mp.GT.0 ) Pltout(i+Iplt,mp) = V(i)
C            ENDDO
C            WRITE (IOOUT,Fmt) 'P1, '//unit//'        ',(V(j),j=1,Npt)
C            Fmt(7) = '2,'
C            WRITE (IOOUT,Fmt) ft1,(tub(j),j=1,Npt)
C            IF ( .NOT.Siunit ) WRITE (IOOUT,Fmt) fh1,(h1(j),j=1,Npt)
C            IF ( Siunit ) WRITE (IOOUT,Fmt) fhs1,(h1(j),j=1,Npt)
C            DO i = 1,Npt
C              V(i) = Wmix
C              Sonvel(i) = (Rr*gm1(i)*tub(i)/Wmix)**.5
C            ENDDO
C            Fmt(7) = '3,'
C            WRITE (IOOUT,Fmt) fm1,(V(j),j=1,Npt)
C            Fmt(7) = '4,'
C            WRITE (IOOUT,Fmt) fg1,(gm1(j),j=1,Npt)
C            Fmt(7) = '1,'
C            WRITE (IOOUT,Fmt) 'SON VEL1,M/SEC ',(Sonvel(j),j=1,Npt)
C            IF ( Nplt.GT.0 ) THEN
C              DO i = 1,Npt
C                IF ( mt.GT.0 ) Pltout(i+Iplt,mt) = tub(i)
C                IF ( mgam.GT.0 ) Pltout(i+Iplt,mgam) = gm1(i)
C                IF ( mh.GT.0 ) Pltout(i+Iplt,mh) = h1(i)
C                IF ( mson.GT.0 ) Pltout(i+Iplt,mson) = Sonvel(i)
C              ENDDO
C            ENDIF
C            WRITE (IOOUT,99007)
C            Fmt(4) = Fmt(6)
C            CALL OUT2
C            IF ( Trnspt ) CALL OUT4
C            WRITE (IOOUT,99008)
C            Fmt(7) = '3,'
C            DO i = 1,Npt
C              V(i) = Ppp(i)/pub(i)
C              Pcp(i) = Ttt(i)/tub(i)
C              Sonvel(i) = Sonvel(i)*rrho(i)
C              IF ( mmach.GT.0 ) Pltout(i+Iplt,mmach) = Vmoc(i)
C              IF ( mdv.GT.0 ) Pltout(i+Iplt,mdv) = Sonvel(i)
C            ENDDO
C            WRITE (IOOUT,Fmt) fpp1,(V(j),j=1,Npt)
C            WRITE (IOOUT,Fmt) ftt1,(Pcp(j),j=1,Npt)
C            DO i = 1,Npt
C              V(i) = Wm(i)/Wmix
C            ENDDO
C            Fmt(7) = '4,'
C            WRITE (IOOUT,Fmt) fmm1,(V(j),j=1,Npt)
C            WRITE (IOOUT,Fmt) frr1,(rrho(j),j=1,Npt)
C            WRITE (IOOUT,Fmt) 'DET MACH NUMBER',(Vmoc(j),j=1,Npt)
C            Fmt(7) = '1,'
C            WRITE (IOOUT,Fmt) fdv,(Sonvel(j),j=1,Npt)
C            Eql = .TRUE.
C            CALL OUT3
C            Iplt = MIN(Iplt+Npt,500)
C            IF ( Isv.EQ.0.AND.iof.EQ.Nof ) GOTO 200
C            IF ( Np.EQ.1.AND.Nt.EQ.1 ) GOTO 100
C            WRITE (IOOUT,99009)
C            Npt = 0
C 120        Npt = Npt + 1
C            IF ( Isv.EQ.1 ) Isv = -1
C            CALL SETEN
C          ENDIF
C        ENDDO
C      ENDDO
Cc     Iplt = MIN(Iplt+Npt,500)
C      Iplt = MIN(Iplt+Npt-1,500)
C      IF ( iof.LT.Nof ) GOTO 100
C 200  Tp = .FALSE.
C      RETURN
C99001 FORMAT (/' T EST.=',F8.2/11X,'P/P1',17X,'T/T1')
C99002 FORMAT (I5,2E20.8)
C99003 FORMAT (/' ITER =',I2,5X,'P/P1 =',E15.8,/7X,'T/T1 =',E15.8,5X,
C     &        'RHO/RHO1 =',E15.8,/7X,'DEL LN P/P1 =',E15.8,5X,
C     &        'DEL LN T/T1 =',E15.8)
C99004 FORMAT (/
C     &        ' CONSERVATION EQNS NOT SATISFIED IN 8 ITERATIONS (DETON)'
C     &        )
C99005 FORMAT (//,21X,'DETONATION PROPERTIES OF AN IDEAL REACTING GAS')
C99006 FORMAT (/' UNBURNED GAS'/)
C99007 FORMAT (/' BURNED GAS'/)
C99008 FORMAT (/' DETONATION PARAMETERS'/)
C99009 FORMAT (///)
C      END
C      SUBROUTINE EFMT(Fone,Aa,Vx)
CC***********************************************************************
CC WRITE OUTPUT RECORD WITH NUMERICAL VALUES IN SPECIAL EXPONENT FORM.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      CHARACTER*15 Aa
C      CHARACTER*4 Fone
C      REAL*8 Vx(MAXMAT)
CC LOCAL VARIABLES
C      CHARACTER*4 fmix(5),frmt(10)
C      INTEGER i,j,j1,ne(NCOL)
C      INTEGER IABS
C      REAL*8 ee,fe,w(NCOL)
C      REAL*8 DABS,DLOG10
C      SAVE ee,fe,i,j,j1,ne,w
CC
C      DATA frmt/'(1H ',',A15',',','9X,','13(F','6.4,',"'E'",',',
C     &'I2,','1X))'/
C      DATA fmix/'I3,','6.4,','I2,','9X,','5.3,'/
C      frmt(6) = fmix(2)
C      frmt(9) = fmix(3)
C      j1 = 1
C      frmt(4) = '1x,'
C      IF ( Fone.EQ.'9X,' ) THEN
C        j1 = 2
C        frmt(4) = fmix(4)
C      ENDIF
C      DO i = j1,Npt
C        IF ( Vx(i).NE.0. ) THEN
C          ee = DLOG10(DABS(Vx(i)))
C          ne(i) = ee
C          fe = ne(i)
C          IF ( ee.LT.-.2181E-05.AND.fe.NE.ee ) ne(i) = ne(i) - 1
C          IF ( IABS(ne(i)).GE.10 ) THEN
C            frmt(6) = fmix(5)
C            frmt(9) = fmix(1)
C          ENDIF
C          w(i) = Vx(i)/10.**ne(i)
C        ELSE
C          w(i) = 0.
C          ne(i) = 0.
C        ENDIF
C      ENDDO
C      WRITE (IOOUT,frmt) Aa,(w(j),ne(j),j=j1,Npt)
C      END
C      SUBROUTINE EQLBRM
CC***********************************************************************
CC CALCULATE EQUILIBRIUM COMPOSITION AND PROPERTIES.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*12 ae,cmp(MAXEL)
C      CHARACTER*16 amb
C      LOGICAL cpcalc,i2many,newcom,reduce
C      INTEGER i,il,ilamb,ilamb1,inc,ipr,iq2,iter,ix,ixsing,iz,j,ja,jb,
C     &        jbx,jc,jcondi,jcons,jdelg,jex,jj,jkg,jneg,jsw,k,kc,kg,kk,
C     &        kmat,kneg,l,lc,lcs(MAXEL),le,lelim,lk,ll,lncvg,ls,lsing,
C     &        lz,maxitn,ncvg,njc,nn,numb
C      INTEGER IABS
C      REAL*8 aa,ambda,ambda1,bigen,bigneg,delg,dlnt,dpie,ensol,esize,
C     &       gap,gasfrc,pie,pisave(MAXMAT-2),siz9,sizeg,smalno,smnol,
C     &       sum,sum1,szgj,tem,tmelt,tsize,ween,xi,xln,xsize,xx(MAXMAT)
C      REAL*8 DABS,DEXP,DLOG,DMAX1
C      SAVE aa,ae,amb,ambda,ambda1,bigen,bigneg,cmp,cpcalc,delg,dlnt,
C     &  dpie,ensol,esize,gap,gasfrc,i,i2many,il,ilamb,ilamb1,inc,ipr,
C     &  iq2,iter,ix,ixsing,iz,j,ja,jb,jbx,jc,jcondi,jcons,jdelg,jex,jj,
C     &  jkg,jneg,jsw,k,kc,kg,kk,kmat,kneg,l,lc,lcs,le,lelim,lk,ll,lncvg,
C     &  ls,lsing,lz,maxitn,ncvg,newcom,njc,nn,numb,pie,pisave,reduce,
C     &  siz9,sizeg,sum,sum1,szgj,tem,tmelt,tsize,ween,xi,xln,xsize,xx
CC
C      DATA smalno/1.E-6/,smnol/ - 13.815511/
C      ixsing = 0
C      lsing = 0
C      jsw = 0
C      jdelg = 0
C      maxitn = 50
C      ncvg = 0
C      lncvg = 3*Nlm
C      reduce = .FALSE.
C      siz9 = Size - 9.2103404D0
C      tsize = Size
C      xsize = Size + 6.90775528D0
C      IF ( Trace.NE.0. ) THEN
C        maxitn = maxitn + Ngc/2
C        xsize = -DLOG(Trace)
C        IF ( xsize.LT.Size ) xsize = Size + .1
C      ENDIF
C      IF ( xsize.GT.80. ) xsize = 80.D0
C      esize = MIN(80.D0,xsize+6.90775528D0)
C      jcons = 0
C      pie = 0.
C      i2many = .FALSE.
C      Pderiv = .FALSE.
C      Convg = .FALSE.
C      numb = 0
C      cpcalc = .TRUE.
C      IF ( Tp ) cpcalc = .FALSE.
C      IF ( Tt.NE.0.D0 ) THEN
C        IF ( Npr.EQ.0.OR.(Tt.NE.T(1).AND..NOT.Tp) ) GOTO 400
C        k = 1
C      ELSE
C        Tt = 3800.D0
C        IF ( Npr.EQ.0 ) GOTO 400
C        k = 1
C      ENDIF
C 100  j = Jcond(k)
C      jc = j - Ng
C      kg = -Ifz(jc)
C      DO i = 1,9
C        kg = kg + 1
C        kc = jc + kg
C        IF ( Tt.LE.Temp(2,kc) ) THEN
C          IF ( kg.NE.0 ) THEN
C            Jcond(k) = j + kg
C            En(j+kg,Npt) = En(j,Npt)
C            En(j,Npt) = 0.
C            IF ( Prod(j).NE.Prod(j+kg).AND..NOT.Short ) 
C     &           WRITE (IOOUT,99023) Prod(j),Prod(j+kg)
C          ENDIF
C          GOTO 300
C        ELSEIF ( kc.GE.Nc.OR.Ifz(kc+1).LE.Ifz(kc) ) THEN
C          GOTO 200
C        ENDIF
C      ENDDO
C 200  IF ( .NOT.Tp ) THEN
C        Tt = Temp(2,kc) - 10.D0
C        k = 1
C        GOTO 100
C      ENDIF
C      WRITE (IOOUT,99028) Prod(j)
C      En(j,Npt) = 0.D0
C      Enln(j) = 0.D0
C      Deln(j) = 0.D0
C      DO i = k,Npr
C        Jcond(i) = Jcond(i+1)
C      ENDDO
C      Npr = Npr - 1
C 300  k = k + 1
C      IF ( k.LE.Npr ) GOTO 100
C 400  Tln = DLOG(Tt)
C      IF ( Vol ) Pp = Rr*Enn*Tt/Vv
C      CALL CPHS
C      Tm = DLOG(Pp/Enn)
C      le = Nlm
C      IF ( Lsave.NE.0.AND.Nlm.NE.Lsave ) THEN
C        tem = EXP(-tsize)
C        DO i = Lsave + 1,Nlm
C          DO j = 1,Ng
C            IF ( A(i,j).NE.0. ) THEN
C              En(j,Npt) = tem
C              Enln(j) = -tsize
C            ENDIF
C          ENDDO
C        ENDDO
C      ENDIF
C      ls = Nlm
C      lelim = 0
C      lz = ls
C      IF ( Ions ) lz = ls - 1
C      IF ( Npt.EQ.1.AND..NOT.Shock.AND..NOT.Short ) WRITE (IOOUT,99001)
C     &     (Elmt(i),i=1,Nlm)
C      IF ( Debug(Npt) ) THEN
C        DO i = 1,Nlm
C          cmp(i) = Elmt(i)
C        ENDDO
C      ENDIF
CC BEGIN ITERATION
C 500  IF ( cpcalc ) THEN
C        Cpsum = 0.D0
C        DO j = 1,Ng
C          Cpsum = Cpsum + En(j,Npt)*Cp(j)
C        ENDDO
C        IF ( Npr.NE.0 ) THEN
C          DO k = 1,Npr
C            j = Jcond(k)
C            Cpsum = Cpsum + En(j,Npt)*Cp(j)
C          ENDDO
C          cpcalc = .FALSE.
C        ENDIF
C      ENDIF
C      numb = numb + 1
C      CALL MATRIX
C      iq2 = Iq1 + 1
C      IF ( Convg ) Imat = Imat - 1
C      IF ( Debug(Npt) ) THEN
C        IF ( .NOT.Convg ) THEN
C          WRITE (IOOUT,99004) numb
C        ELSE
C          IF ( .NOT.Pderiv ) WRITE (IOOUT,99002)
C          IF ( Pderiv ) WRITE (IOOUT,99003)
C        ENDIF
C        kmat = Imat + 1
C        DO i = 1,Imat
C          WRITE (IOOUT,99006) (G(i,k),k=1,kmat)
C        ENDDO
C      ENDIF
C      Msing = 0
C      CALL GAUSS
C      IF ( Msing.EQ.0 ) THEN
C        IF ( Debug(Npt) ) THEN
C          WRITE (IOOUT,99005) (cmp(k),k=1,le)
C          WRITE (IOOUT,99006) (X(i),i=1,Imat)
C        ENDIF
C        IF ( .NOT.Convg ) THEN
CC OBTAIN CORRECTIONS TO THE ESTIMATES
C          IF ( Vol ) X(iq2) = X(Iq1)
C          IF ( Tp ) X(iq2) = 0.
C          dlnt = X(iq2)
C          sum = X(Iq1)
C          IF ( Vol ) THEN
C            X(Iq1) = 0.
C            sum = -dlnt
C          ENDIF
C          DO 520 j = 1,Ng
C            IF ( lelim.NE.0 ) THEN
C              Deln(j) = 0.
C              DO i = lelim,ls
C                IF ( A(i,j).NE.0. ) GOTO 520
C              ENDDO
C            ENDIF
C            Deln(j) = -Mu(j) + H0(j)*dlnt + sum
C            DO k = 1,Nlm
C              Deln(j) = Deln(j) + A(k,j)*X(k)
C            ENDDO
C            IF ( pie.NE.0. ) Deln(j) = Deln(j) + A(ls,j)*pie
C 520      CONTINUE
C          IF ( Npr.NE.0 ) THEN
C            DO k = 1,Npr
C              j = Jcond(k)
C              kk = Nlm + k
C              Deln(j) = X(kk)
C            ENDDO
C          ENDIF
CC CALCULATE CONTROL FACTOR,AMBDA
C          ambda = 1.D0
C          ambda1 = 1.D0
C          ilamb = 0
C          ilamb1 = 0
C          sum = DMAX1(DABS(X(Iq1)),DABS(dlnt))
C          sum = sum*5.
C          DO j = 1,Ng
C            IF ( Deln(j).GT.0. ) THEN
C              IF ( (Enln(j)-Ennl+Size).LE.0. ) THEN
C                sum1 = DABS(Deln(j)-X(Iq1))
C                IF ( sum1.GE.siz9 ) THEN
C                  sum1 = DABS(-9.2103404D0-Enln(j)+Ennl)/sum1
C                  IF ( sum1.LT.ambda1 ) THEN
C                    ambda1 = sum1
C                    ilamb1 = j
C                  ENDIF
C                ENDIF
C              ELSEIF ( Deln(j).GT.sum ) THEN
C                sum = Deln(j)
C                ilamb = j
C              ENDIF
C            ENDIF
C          ENDDO
C          IF ( sum.GT.2.D0 ) ambda = 2.D0/sum
C          IF ( ambda1.LE.ambda ) THEN
C            ambda = ambda1
C            ilamb = ilamb1
C          ENDIF
C          IF ( Debug(Npt) ) THEN
CC INTERMEDIATE OUTPUT
C            WRITE (IOOUT,99011) Tt,Enn,Ennl,Pp,Tm,ambda
C            IF ( ambda.NE.1.D0 ) THEN
C              amb = 'ENN'
C              IF ( DABS(X(iq2)).GT.DABS(X(Iq1)) ) amb = 'TEMP'
C              IF ( ilamb.NE.0 ) amb = Prod(ilamb)
C              WRITE (IOOUT,99012) amb
C            ENDIF
C            IF ( Vol ) WRITE (IOOUT,99013) Vv*.001D0
C            WRITE (IOOUT,99014)
C            DO j = 1,Ngc
C              WRITE (IOOUT,99015) Prod(j),En(j,Npt),Enln(j),Deln(j),
C     &                       H0(j),S(j),H0(j) - S(j),Mu(j)
C            ENDDO
C          ENDIF
CC APPLY CORRECTIONS TO ESTIMATES
C          Totn(Npt) = 0.D0
C          DO j = 1,Ng
C            Enln(j) = Enln(j) + ambda*Deln(j)
C          ENDDO
C          DO 540 j = 1,Ng
C            En(j,Npt) = 0.
C            IF ( lelim.NE.0 ) THEN
C              DO i = lelim,ls
C                IF ( A(i,j).NE.0. ) GOTO 540
C              ENDDO
C            ENDIF
C            IF ( (Enln(j)-Ennl+tsize).GT.0. ) THEN
C              En(j,Npt) = DEXP(Enln(j))
C              Totn(Npt) = Totn(Npt) + En(j,Npt)
C            ENDIF
C 540      CONTINUE
C          IF ( Ions.AND.Elmt(Nlm).EQ.'E' ) THEN
C            DO j = 1,Ng
C              IF ( A(ls,j).NE.0..AND.En(j,Npt).EQ.0. ) THEN
C                IF ( (Enln(j)-Ennl+esize).GT.0. ) THEN
C                  En(j,Npt) = DEXP(Enln(j))
C                  Totn(Npt) = Totn(Npt) + En(j,Npt)
C                ENDIF
C              ENDIF
C            ENDDO
C          ENDIF
C          Sumn = Totn(Npt)
C          IF ( Npr.NE.0 ) THEN
C            DO k = 1,Npr
C              j = Jcond(k)
C              En(j,Npt) = En(j,Npt) + ambda*Deln(j)
C              Totn(Npt) = Totn(Npt) + En(j,Npt)
C            ENDDO
C          ENDIF
C          IF ( .NOT.Tp ) THEN
C            Tln = Tln + ambda*dlnt
C            Tt = DEXP(Tln)
C            cpcalc = .TRUE.
C            CALL CPHS
C          ENDIF
C          IF ( Vol ) THEN
C            Enn = Sumn
C            Ennl = DLOG(Enn)
C            IF ( Vol ) Pp = Rr*Tt*Enn/Vv
C          ELSE
C            Ennl = Ennl + ambda*X(Iq1)
C            Enn = DEXP(Ennl)
C          ENDIF
C          Tm = DLOG(Pp/Enn)
C          IF ( Elmt(Nlm).EQ.'E' ) THEN
CC CHECK ON REMOVING IONS
C            DO j = 1,Ngc
C              IF ( A(Nlm,j).NE.0. ) THEN
C                IF ( En(j,Npt).GT.0. ) GOTO 560
C              ENDIF
C            ENDDO
C            pie = X(Nlm)
C            lelim = Nlm
C            Nlm = Nlm - 1
C            GOTO 500
C          ENDIF
CC TEST FOR CONVERGENCE
C 560      IF ( numb.GT.maxitn ) THEN
C            WRITE (IOOUT,99019) maxitn,Npt
C            IF ( Nc.EQ.0.OR.i2many ) GOTO 1500
C            i2many = .TRUE.
C            IF ( .NOT.Hp.OR.Npt.NE.1.OR.Tt.GT.100. ) THEN
C              IF ( Npr.NE.1.OR.Enn.GT.1.E-4 ) GOTO 1500
CC HIGH TEMPERATURE, INCLUDED CONDENSED CONDITION
C              WRITE (IOOUT,99020)
C              Enn = .1
C              Ennl = -2.3025851
C              Sumn = Enn
C              xi = Ng
C              xi = Enn/xi
C              xln = DLOG(xi)
C              DO j = 1,Ng
C                En(j,Npt) = xi
C                Enln(j) = xln
C              ENDDO
C              j = Jcond(1)
C              k = 1
C              GOTO 1000
C            ELSE
C              WRITE (IOOUT,99008)
C              GOTO 1500
C            ENDIF
C          ELSE
C            sum = (X(Iq1)*Enn/Totn(Npt))
C            IF ( DABS(sum).GT.0.5E-5 ) GOTO 500
C            DO j = 1,Ng
C              IF ( DABS(Deln(j))*En(j,Npt)/Totn(Npt).GT.0.5D-5 )
C     &             GOTO 500
C            ENDDO
C            IF ( DABS(dlnt).GT.1.D-04 ) GOTO 500
C            IF ( Npr.NE.0 ) THEN
C              DO k = 1,Npr
C                j = Jcond(k)
C                IF ( DABS(Deln(j)/Totn(Npt)).GT.0.5D-5 ) GOTO 500
C                IF ( En(j,Npt).LT.0. ) GOTO 700
C              ENDDO
C            ENDIF
C            le = Nlm
C            DO i = 1,Nlm
C              IF ( DABS(B0(i)).GE.1.D-06 ) THEN
C                sum = 0.
C                DO j = 1,Ngc
C                  sum = sum + En(j,Npt)*A(i,j)
C                ENDDO
C                IF ( DABS(B0(i)-sum).GT.Bcheck ) GOTO 500
C              ENDIF
C            ENDDO
C            IF ( Trace.NE.0. ) THEN
C              tsize = xsize
C              tem = 1.
C              IF ( numb.NE.1 ) THEN
C                lk = lz
C                IF ( Nlm.LT.lz ) lk = Nlm
C                DO i = 1,lk
C                  IF ( i.NE.lsing ) THEN
C                    tem = 0.
C                    IF ( X(i).NE.0. ) THEN
C                      tem = DABS((pisave(i)-X(i))/X(i))
C                      IF ( tem.GT..001 ) GOTO 565
C                    ENDIF
C                  ENDIF
C                ENDDO
C              ENDIF
C 565          DO i = 1,Nlm
C                pisave(i) = X(i)
C              ENDDO
C              IF ( tem.GT..001 ) GOTO 500
C              IF ( Ions ) THEN
CC CHECK ON ELECTRON BALANCE
C                iter = 1
C                IF ( pie.NE.0. ) THEN
C                  le = Nlm + 1
C                  X(le) = pie
C                ENDIF
C 566            sum1 = 0.
C                sum = 0.
C                pie = X(le)
C                DO j = 1,Ng
C                  IF ( A(ls,j).NE.0. ) THEN
C                    En(j,Npt) = 0.
C                    tem = 0.
C                    IF ( Enln(j).GT.-87. ) tem = DEXP(Enln(j))
C                    IF ( (Enln(j)-Ennl+tsize).GT.0..AND.Elmt(Nlm)
C     &                   .EQ.'E' ) THEN
C                      pie = 0.
C                      En(j,Npt) = tem
C                    ENDIF
C                    aa = A(ls,j)*tem
C                    sum = sum + aa
C                    sum1 = sum1 + aa*A(ls,j)
C                  ENDIF
C                ENDDO
C                IF ( sum1.NE.0. ) THEN
C                  dpie = -sum/sum1
C                  DO j = 1,Ng
C                    IF ( A(ls,j).NE.0. ) Enln(j) = Enln(j) + A(ls,j)
C     &                   *dpie
C                  ENDDO
C                  IF ( Debug(Npt) ) WRITE (IOOUT,99016) iter,dpie
C                  IF ( DABS(dpie).GT..0001 ) THEN
C                    X(le) = X(le) + dpie
C                    iter = iter + 1
C                    IF ( iter.LE.80 ) GOTO 566
C                    WRITE (IOOUT,99017)
C                    GOTO 1500
C                  ELSEIF ( Elmt(Nlm).EQ.'E'.AND.pie.NE.0. ) THEN
C                    Nlm = Nlm - 1
C                    newcom = .TRUE.
C                  ENDIF
C                ENDIF
C              ENDIF
C            ENDIF
C          ENDIF
C        ELSEIF ( .NOT.Pderiv ) THEN
CC TEMPERATURE DERIVATIVES--CONVG=T, PDERIV=F
C          Dlvtp(Npt) = 1. - X(Iq1)
C          Cpr(Npt) = G(iq2,iq2)
C          DO j = 1,Iq1
C            Cpr(Npt) = Cpr(Npt) - G(iq2,j)*X(j)
C          ENDDO
CC PRESSURE DERIVATIVE--CONVG=T, PDERIV=T
C          Pderiv = .TRUE.
C          GOTO 500
C        ELSE
C          Dlvpt(Npt) = -1. + X(Iq1)
C          IF ( Jliq.EQ.0 ) THEN
C            Gammas(Npt) = -1./(Dlvpt(Npt)+(Dlvtp(Npt)**2)*Enn/Cpr(Npt))
C          ELSE
C            En(Jsol,Npt) = ensol
C            Hsum(Npt) = Hsum(Npt) + En(Jliq,Npt)*(H0(Jliq)-H0(Jsol))
C            Gammas(Npt) = -1./Dlvpt(Npt)
C            Npr = Npr + 1
C            Jcond(Npr) = Jliq
C          ENDIF
C          GOTO 1400
C        ENDIF
CC SINGULAR MATRIX
C      ELSE
C        IF ( Convg ) THEN
C          WRITE (IOOUT,99007)
C          Dlvpt(Npt) = -1.
C          Dlvtp(Npt) = 1.
C          Cpr(Npt) = Cpsum
C          Gammas(Npt) = -1./(Dlvpt(Npt)+(Dlvtp(Npt)**2)*Enn/Cpr(Npt))
C          GOTO 1400
C        ELSE
C          WRITE (IOOUT,99009) numb,Msing
C          lsing = Msing
C          ixsing = ixsing + 1
C          IF ( ixsing.LE.8 ) THEN
C            xsize = 80.
C            tsize = xsize
C            IF ( Msing.GT.Nlm.AND.numb.LT.1.AND.Npr.GT.1.AND.
C     &           jdelg.GT.0 ) THEN
C              ween = 1000.
C              j = 0
C              DO 570 i = 1,Npr
C                jcondi = Jcond(i)
C                IF ( jcondi.NE.jdelg ) THEN
C                  DO ll = 1,Nlm
C                    IF ( A(ll,jdelg).NE.0.AND.A(ll,jcondi).NE.0. ) THEN
C                      IF ( En(jcondi,Npt).LE.ween ) THEN
C                        ween = En(jcondi,Npt)
C                        j = jcondi
C                        k = i
C                      ENDIF
C                      GOTO 570
C                    ENDIF
C                  ENDDO
C                ENDIF
C 570          CONTINUE
C              IF ( j.GT.0 ) THEN
C                WRITE (IOOUT,99020)
C                GOTO 1000
C              ENDIF
C            ELSEIF ( .NOT.Hp.OR.Npt.NE.1.OR.Nc.EQ.0.OR.Tt.GT.100. ) THEN
C              IF ( ixsing.GE.3 ) THEN
C                IF ( Msing.LT.Iq1 ) THEN
C                  IF ( reduce.AND.Msing.LE.Nlm ) THEN
C                    IF ( Nlm.LT.lelim ) GOTO 1500
C                    WRITE (IOOUT,99010) Npt,Elmt(Nlm)
C                    Nlm = Nlm - 1
C                    GOTO 500
C                  ELSEIF ( Msing.LE.Nlm ) THEN
CC FIND NEW COMPONENTS
C                    IF ( .NOT.Ions ) GOTO 1100
C                    IF ( Elmt(Nlm).NE.'E' ) GOTO 1100
C                    DO j = 1,Ng
C                      IF ( A(Nlm,j).NE.0. ) En(j,Npt) = 0.D0
C                    ENDDO
C                    pie = X(Nlm)
C                    Nlm = Nlm - 1
C                    IF ( Msing.GT.Nlm ) GOTO 500
C                    GOTO 1100
C                  ELSE
CC REMOVE CONDENSED SPECIES TO CORRECT SINGULARITY
C                    k = Msing - Nlm
C                    j = Jcond(k)
C                    IF ( j.NE.jcons ) THEN
C                      jcons = j
C                      GOTO 1000
C                    ENDIF
C                  ENDIF
C                ENDIF
C              ENDIF
C              DO 575 jj = 1,Ng
C                IF ( Ions ) THEN
C                  IF ( Elmt(Nlm).NE.'E' ) THEN
C                    IF ( A(ls,jj).NE.0. ) GOTO 575
C                  ENDIF
C                ENDIF
C                IF ( En(jj,Npt).EQ.0. ) THEN
C                  En(jj,Npt) = smalno
C                  Enln(jj) = smnol
C                ENDIF
C 575          CONTINUE
C              GOTO 500
C            ELSE
C              WRITE (IOOUT,99008)
C            ENDIF
C          ENDIF
C        ENDIF
C        GOTO 1500
C      ENDIF
CC CALCULATE ENTROPY, CHECK ON DELTA S FOR SP PROBLEMS
C 600  Ssum(Npt) = 0.
C      DO j = 1,Ng
C        Ssum(Npt) = Ssum(Npt) + En(j,Npt)*(S(j)-Enln(j)-Tm)
C      ENDDO
C      IF ( Npr.GT.0 ) THEN
C        DO k = 1,Npr
C          j = Jcond(k)
C          Ssum(Npt) = Ssum(Npt) + En(j,Npt)*S(j)
C        ENDDO
C      ENDIF
C      IF ( .NOT.Sp ) THEN
C        Convg = .TRUE.
C      ELSE
C        tem = Ssum(Npt) - S0
C        IF ( DABS(tem).GT..0005 ) GOTO 500
C        IF ( Debug(Npt) ) WRITE (IOOUT,99018) tem
C        Convg = .TRUE.
C      ENDIF
CC CONVERGENCE TESTS ARE SATISFIED, TEST CONDENSED SPECIES.
C 700  ncvg = ncvg + 1
C      IF ( ncvg.GT.lncvg ) THEN
CC ERROR, SET TT=0
C        WRITE (IOOUT,99034) lncvg
C        GOTO 1500
C      ELSE
C        IF ( .NOT.Shock ) THEN
C          DO il = 1,le
C            xx(il) = X(il)
C          ENDDO
C          IF ( .NOT.Short ) THEN
C            IF ( newcom ) WRITE (IOOUT,99021) (cmp(k),k=1,le)
C            WRITE (IOOUT,99022) Npt,numb,Tt,(xx(il),il=1,le)
C          ENDIF
C          IF ( .NOT.Tp.AND.Npr.EQ.0.AND.Tt.LE.Tg(1)*.2D0 ) THEN
C            WRITE (IOOUT,99008)
C            GOTO 1500
C          ENDIF
C          newcom = .FALSE.
C        ENDIF
C        IF ( Npr.NE.0 ) THEN
C          bigneg = 0.
C          jneg = 0
C          DO k = 1,Npr
C            j = Jcond(k)
C            IF ( En(j,Npt)*Cp(j).LE.bigneg ) THEN
C              bigneg = En(j,Npt)*Cp(j)
C              jneg = j
C              kneg = k
C            ENDIF
C          ENDDO
C          IF ( jneg.NE.0 ) THEN
C            j = jneg
C            k = kneg
C            IF ( j.EQ.Jsol.OR.j.EQ.Jliq ) THEN
C              Jsol = 0
C              Jliq = 0
C            ENDIF
C            GOTO 1000
C          ENDIF
C        ENDIF
C        IF ( Ngc.NE.Ng.OR.Tp ) THEN
C          Ng = Ngc
C          CALL CPHS
C          Ng = Ngp1 - 1
C          cpcalc = .TRUE.
C          IF ( Ngc.EQ.Ng ) GOTO 750
C          CALL ALLCON
C          IF ( Npr.NE.0.AND..NOT.Tp ) THEN
C            gap = 50.
C            DO 710 ipr = 1,Npr
C              j = Jcond(ipr)
C              IF ( j.NE.Jsol.AND.j.NE.Jliq ) THEN
C                inc = j - Ng
C                kg = -Ifz(inc)
C                DO iz = 1,20
C                  kg = kg + 1
C                  kc = inc + kg
C                  IF ( Tt.LE.Temp(2,kc) ) THEN
C                    IF ( kg.NE.0 ) THEN
C                      jkg = j + kg
C                      IF ( IABS(kg).GT.1.OR.Prod(j).EQ.Prod(jkg) )
C     &                     GOTO 740
C                      IF ( jkg.EQ.jsw ) GOTO 720
C                      IF ( Tt.LT.Temp(1,inc)-gap.OR.Tt.GT.Temp(2,inc)
C     &                     +gap ) GOTO 740
C                      GOTO 720
C                    ENDIF
C                    GOTO 710
C                  ELSEIF ( Ifz(kc+1).LE.Ifz(kc) ) THEN
C                    GOTO 710
C                  ENDIF
C                ENDDO
C                IF ( Tt.GT.Temp(2,kc)*1.2D0 ) GOTO 1000
C              ENDIF
C 710        CONTINUE
C          ENDIF
C          sizeg = 0.
C          szgj = 0.
C          DO inc = 1,Nc
C            j = inc + Ng
C            IF ( Debug(Npt) ) WRITE (IOOUT,99024) Prod(j),Temp(1,inc),
C     &                               Temp(2,inc),En(j,Npt)
C            IF ( En(j,Npt).LE.0. ) THEN
C              IF ( Tt.GT.Temp(1,inc).OR.Temp(1,inc).EQ.Tg(1) ) THEN
C                IF ( Tt.LE.Temp(2,inc) ) THEN
C                  sum = 0.
C                  DO i = 1,Nlm
C                    sum = sum + A(i,j)*X(i)
C                  ENDDO
C                  delg = (H0(j)-S(j)-sum)/Mw(j)
C                  IF ( delg.LT.sizeg.AND.delg.LT.0. ) THEN
C                    IF ( j.NE.jcons ) THEN
C                      sizeg = delg
C                      jdelg = j
C                    ELSE
C                      szgj = delg
C                    ENDIF
C                    ipr = ipr - 1
C                  ENDIF
C                  IF ( Debug(Npt) ) WRITE (IOOUT,99025) delg,sizeg
C                ENDIF
C              ENDIF
C            ENDIF
C          ENDDO
C          IF ( sizeg.EQ.0..AND.szgj.EQ.0. ) GOTO 750
C          IF ( sizeg.NE.0. ) THEN
C            j = jdelg
C            GOTO 800
C          ELSE
C            WRITE (IOOUT,99026) Prod(jcons)
C            GOTO 1500
C          ENDIF
C 720      kk = MAX(0,kg)
C          tmelt = Temp(kk+1,inc)
C          Tt = tmelt
C          Tln = DLOG(Tt)
C          Jsol = MIN(j,jkg)
C          Jliq = Jsol + 1
C          En(jkg,Npt) = .5D0*En(j,Npt)
C          En(j,Npt) = En(jkg,Npt)
C          j = jkg
C          GOTO 800
CC WRONG PHASE INCLUDED FOR T INTERVAL, SWITCH EN
C 740      En(jkg,Npt) = En(j,Npt)
C          Jcond(ipr) = jkg
C          En(j,Npt) = 0.
C          jsw = j
C          IF ( Prod(j).NE.Prod(jkg).AND..NOT.Short ) WRITE (IOOUT,99023)
C     &         Prod(j),Prod(jkg)
C          j = jkg
C          GOTO 900
C        ENDIF
CC CONVERGED WITH NO CONDENSED CHANGES.  IF BOTH SOLID & LIQ PRESENT,
CC TEMPORARILY REMOVE LIQ TO PREVENT SINGULAR DERIVATIVE MATRIX.
C 750    Sumn = Enn
C        IF ( Jsol.NE.0 ) THEN
C          ensol = En(Jsol,Npt)
C          En(Jsol,Npt) = En(Jsol,Npt) + En(Jliq,Npt)
C          Dlvtp(Npt) = 0.
C          Cpr(Npt) = 0.
C          Gammas(Npt) = 0.
C          Pderiv = .TRUE.
C          DO k = 1,Npr
C            IF ( Jcond(k).EQ.Jliq ) GOTO 760
C          ENDDO
C 760      DO i = k,Npr
C            Jcond(i) = Jcond(i+1)
C          ENDDO
C          Npr = Npr - 1
C        ENDIF
C        GOTO 500
C      ENDIF
CC ADD CONDENSED SPECIES
C 800  Npr = Npr + 1
C      i = Npr
C      DO ix = 2,Npr
C        Jcond(i) = Jcond(i-1)
C        i = i - 1
C      ENDDO
C      Jcond(1) = j
C      IF ( .NOT.Short ) WRITE (IOOUT,99027) Prod(j)
C 900  inc = j - Ng
C      Convg = .FALSE.
C      IF ( Tp ) cpcalc = .FALSE.
C      numb = -1
C      GOTO 500
CC REMOVE CONDENSED SPECIES
C 1000 En(j,Npt) = 0.D0
C      Deln(j) = 0.D0
C      Enln(j) = 0.D0
C      DO i = k,Npr
C        Jcond(i) = Jcond(i+1)
C      ENDDO
C      IF ( .NOT.Short ) WRITE (IOOUT,99028) Prod(j)
C      Npr = Npr - 1
C      DO i = 1,Nlm
C        IF ( cmp(i).EQ.Prod(j) ) THEN
C          numb = -1
C          Convg = .FALSE.
C          IF ( Tp ) cpcalc = .FALSE.
C          GOTO 1100
C        ENDIF
C      ENDDO
C      GOTO 900
C 1100 newcom = .FALSE.
C      nn = Nlm
C      IF ( Elmt(Nlm).EQ.'E' ) nn = Nlm - 1
CC FIND ORDER OF SPECIES FOR COMPONENTS - BIGGEST TO SMALLEST
C      njc = 0
C      DO lc = 1,nn
C        lcs(lc) = 0
C      ENDDO
C 1200 bigen = -1.D-35
C      DO j = 1,Ng
C        IF ( En(j,Npt).GT.bigen ) THEN
C          IF ( .NOT.Ions.OR.A(ls,j).EQ.0. ) THEN
C            bigen = En(j,Npt)
C            jbx = j
C          ENDIF
C        ENDIF
C      ENDDO
C      IF ( bigen.GT.0. ) THEN
C        DO 1250 lc = 1,nn
C          IF ( jbx.EQ.0 ) jbx = Jx(lc)
C          IF ( A(lc,jbx).GT.smalno ) THEN
C            IF ( njc.NE.0 ) THEN
C              DO 1205 i = 1,njc
C                l = lcs(i)
C                IF ( l.EQ.lc ) GOTO 1250
C                IF ( l.EQ.0 ) GOTO 1210
C                j = Jcm(l)
C                DO l = 1,nn
C                  IF ( A(l,jbx).NE.A(l,j) ) GOTO 1205
C                ENDDO
C                GOTO 1250
C 1205         CONTINUE
C            ENDIF
C 1210       DO i = 1,nn
C              IF ( i.NE.lc ) THEN
C                jex = Jx(i)
C                IF ( DABS(A(lc,jbx)*A(i,jex)-A(lc,jex)*A(i,jbx))
C     &               .LE.smalno ) GOTO 1250
C              ENDIF
C            ENDDO
C            njc = njc + 1
C            IF ( jbx.NE.Jcm(lc) ) newcom = .TRUE.
C            Jcm(lc) = jbx
C            lcs(njc) = lc
C            GOTO 1300
C          ENDIF
C 1250   CONTINUE
C 1300   En(jbx,Npt) = -En(jbx,Npt)
C        IF ( njc.LT.nn ) GOTO 1200
C      ENDIF
C      DO j = 1,Ng
C        En(j,Npt) = DABS(En(j,Npt))
C      ENDDO
C      IF ( newcom ) THEN
CC SWITCH COMPONENTS
C        DO lc = 1,nn
C          jb = Jcm(lc)
C          IF ( A(lc,jb).EQ.0. ) THEN
C            jb = Jx(lc)
C            Jcm(lc) = jb
C          ENDIF
C          tem = A(lc,jb)
C          IF ( tem.NE.0. ) THEN
C            pisave(lc) = H0(jb) - S(jb)
C            IF ( jb.LE.Ng ) pisave(lc) = pisave(lc) + Enln(jb) + Tm
C            cmp(lc) = Prod(jb)
CC CALCULATE NEW COEFFICIENTS
C            IF ( tem.NE.1. ) THEN
C              B0(lc) = B0(lc)/tem
C              B0p(lc,1) = B0p(lc,1)/tem
C              B0p(lc,2) = B0p(lc,2)/tem
C              DO j = 1,Nspx
C                A(lc,j) = A(lc,j)/tem
C              ENDDO
C            ENDIF
C            DO i = 1,nn
C              IF ( A(i,jb).NE.0..AND.i.NE.lc ) THEN
C                tem = A(i,jb)
C                DO j = 1,Nspx
C                  A(i,j) = A(i,j) - A(lc,j)*tem
C                  IF ( DABS(A(i,j)).LT.1.E-5 ) A(i,j) = 0.
C                ENDDO
C                B0(i) = B0(i) - B0(lc)*tem
C                B0p(i,1) = B0p(i,1) - B0p(lc,1)*tem
C                B0p(i,2) = B0p(i,2) - B0p(lc,2)*tem
C              ENDIF
C            ENDDO
C          ENDIF
C        ENDDO
C        IF ( Debug(Npt) ) THEN
C          WRITE (IOOUT,99029)
C          WRITE (IOOUT,99030) (cmp(k),k=1,nn)
C        ENDIF
C      ENDIF
C      IF ( Msing.NE.0 ) THEN
CC SWITCH ORDER OF MSING AND NLM COMPONENTS
C        reduce = .TRUE.
C        lelim = Nlm
C        lsing = Nlm
C        IF ( Msing.NE.Nlm ) THEN
C          DO j = 1,Nspx
C            aa = A(Msing,j)
C            A(Msing,j) = A(Nlm,j)
C            A(Nlm,j) = aa
C          ENDDO
C          ja = Jcm(Msing)
C          Jcm(Msing) = Jcm(Nlm)
C          Jcm(Nlm) = ja
C          ae = cmp(Msing)
C          cmp(Msing) = cmp(Nlm)
C          cmp(Nlm) = ae
C          ae = Elmt(Msing)
C          Elmt(Msing) = Elmt(Nlm)
C          Elmt(Nlm) = ae
C          ja = Jx(Msing)
C          Jx(Msing) = Jx(Nlm)
C          Jx(Nlm) = ja
C          aa = Atwt(Msing)
C          Atwt(Msing) = Atwt(Nlm)
C          Atwt(Nlm) = aa
C          aa = B0(Msing)
C          B0(Msing) = B0(Nlm)
C          B0(Nlm) = aa
C          aa = pisave(Msing)
C          pisave(Msing) = pisave(Nlm)
C          pisave(Nlm) = aa
C          DO i = 1,2
C            aa = B0p(Msing,i)
C            B0p(Msing,i) = B0p(Nlm,i)
C            B0p(Nlm,i) = aa
C          ENDDO
C        ENDIF
C      ELSEIF ( .NOT.newcom.AND.Trace.EQ.0. ) THEN
C        GOTO 600
C      ENDIF
C      Msing = 0
C      tsize = xsize
C      GOTO 500
C 1400 Ttt(Npt) = Tt
C      Ppp(Npt) = Pp
C      Vlm(Npt) = Rr*Enn*Tt/Pp
C      Hsum(Npt) = Hsum(Npt)*Tt
C      Wm(Npt) = 1./Enn
C      gasfrc = Enn/Totn(Npt)
C      IF ( gasfrc.LT..0001 ) WRITE (IOOUT,99031) Npt,gasfrc
C      IF ( Trace.NE.0. ) THEN
C        DO 1450 j = 1,Ng
C          IF ( lelim.NE.0 ) THEN
C            DO i = lelim,ls
C              IF ( A(i,j).NE.0. ) GOTO 1450
C            ENDDO
C          ENDIF
C          IF ( Enln(j).GT.-87. ) En(j,Npt) = DEXP(Enln(j))
C 1450   CONTINUE
C      ENDIF
C      IF ( Debug(Npt) ) WRITE (IOOUT,99032) Npt,Pp,Tt,Hsum(Npt),
C     &                      Ssum(Npt),Wm(Npt),Cpr(Npt),Dlvpt(Npt),
C     &                            Dlvtp(Npt),Gammas(Npt),Vlm(Npt)
C      IF ( Tt.GE.Tg(1).AND.Tt.LE.Tg(4) ) GOTO 1600
C      IF ( Shock ) GOTO 1600
C      WRITE (IOOUT,99033) Tt,Npt
C      IF ( Tt.GE.Tg(1)*.8D0.AND.Tt.LE.Tg(4)*1.1D0 ) GOTO 1600
C      Npt = Npt + 1
C 1500 Tt = 0.
C      Npt = Npt - 1
C      WRITE (IOOUT,99035) Npt
C 1600 Lsave = Nlm
C      Nlm = ls
C      IF ( Npr.GT.0 ) Gonly = .FALSE.
C      RETURN
C99001 FORMAT (/' POINT ITN',6X,'T',10X,4(A4,8X)/(18X,5(A4,8X)))
C99002 FORMAT (/' T DERIV MATRIX')
C99003 FORMAT (/' P DERIV MATRIX')
C99004 FORMAT (/' ITERATION',I3,6X,'MATRIX ')
C99005 FORMAT (/' SOLUTION VECTOR',/,6x,5A15/8X,5A15)
C99006 FORMAT (3X,5E15.6)
C99007 FORMAT (/' DERIVATIVE MATRIX SINGULAR (EQLBRM)')
C99008 FORMAT (/' LOW TEMPERATURE IMPLIES A CONDENSED SPECIES SHOULD HA',
C     &        'VE BEEN INSERTED,',
C     &        /' RESTART WITH insert DATASET (EQLBRM)')
C99009 FORMAT (/' SINGULAR MATRIX, ITERATION',I3,'  VARIABLE',I3,
C     &        '(EQLBRM)')
C99010 FORMAT (/' WARNING!! POINT',I3,
C     &        ' USES A REDUCED SET OF COMPONENTS',/
C     &       ' SPECIES CONTAINING THE ELIMINATED COMPONENT ARE OMITTED.'
C     &       ,/
C     &   ' IT MAY BE NECESSARY TO RERUN WITH INSERTED CONDENSED SPECIES'
C     &   ,/' CONTAINING COMPONENT ',A8,'(EQLBRM)')
C99011 FORMAT (/' T=',E15.8,' ENN=',E15.8,' ENNL=',E15.8,' PP=',E15.8,
C     &        /' LN P/N=',E15.8,' AMBDA=',E15.8)
C99012 FORMAT (/' AMBDA SET BY ',A16)
C99013 FORMAT (' VOLUME=',E15.8,'CC/G')
C99014 FORMAT (/24X,'Nj',12X,'LN Nj',8X,'DEL LN Nj',6X,'H0j/RT',/,41X,
C     &        'S0j/R',10X,' G0j/RT',8X,' Gj/RT')
C99015 FORMAT (1X,A16,4E15.6,/35x,3E15.6)
C99016 FORMAT (/' ELECTRON BALANCE ITER NO. =',I4,'  DELTA PI =',E14.7)
C99017 FORMAT (/' DID NOT CONVERGE ON ELECTRON BALANCE (EQLBRM)')
C99018 FORMAT (/' DELTA S/R =',E15.8)
C99019 FORMAT (/,I4,' ITERATIONS DID NOT SATISFY CONVERGENCE',/,15x,
C     &        ' REQUIREMENTS FOR THE POINT',I5,' (EQLBRM)')
C99020 FORMAT (/' TRY REMOVING CONDENSED SPECIES (EQLBRM)')
C99021 FORMAT (/' POINT ITN',6X,'T',10X,4A12/(18X,5A12))
C99022 FORMAT (I4,I5,5F12.3,/(12X,5F12.3))
C99023 FORMAT (' PHASE CHANGE, REPLACE ',A16,'WITH ',A16)
C99024 FORMAT (/1X,A15,2F10.3,3X,E15.7)
C99025 FORMAT (' [G0j-SUM(Aij*PIi)]/Mj =',E15.7,9X,'MAX NEG DELTA G =',
C     &        E15.7)
C99026 FORMAT (/' REINSERTION OF ',A16,' LIKELY TO CAUSE SINGULARITY,',
C     &        '(EQLBRM)')
C99027 FORMAT (' ADD ',A16)
C99028 FORMAT (' REMOVE ',A16)
C99029 FORMAT (/' NEW COMPONENTS')
C99030 FORMAT (/2x,6A12)
C99031 FORMAT (/' WARNING!  RESULTS MAY BE WRONG FOR POINT',I3,' DUE TO',
C     &        /' LOW MOLE FRACTION OF GASES (',E15.8,') (EQLBRM)')
C99032 FORMAT (/' POINT=',I3,3X,'P=',E13.6,3X,'T=',E13.6,/3X,'H/R=',
C     &        E13.6,3X,'S/R=',E13.6,/3X,'M=',E13.6,3X,'CP/R=',E13.6,3X,
C     &        'DLVPT=',E13.6,/3X,'DLVTP=',E13.6,3X,'GAMMA(S)=',E13.6,3X,
C     &        'V=',E13.6)
C99033 FORMAT (' THE TEMPERATURE=',E12.4,' IS OUT OF RANGE FOR POINT',I5,
C     &        '(EQLBRM)')
C99034 FORMAT (/,I3,' CONVERGENCES FAILED TO ESTABLISH SET OF CONDENSED',
C     &        ' SPECIES (EQLBRM)')
C99035 FORMAT (/' CALCULATIONS STOPPED AFTER POINT',I3,'(EQLBRM)')
C      END
C      SUBROUTINE FROZEN
CC***********************************************************************
CC CALCULATE PROPERTIES WITH FROZEN COMPOSITION AT ASSIGNED ENTROPY
CC AND PRESSURE.  CALLED FROM ROCKET.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,inc,iter,j,k,nnn
C      REAL*8 DABS,DEXP,DLOG
C      REAL*8 dlnt,dlpm
C      SAVE dlnt,dlpm,i,inc,iter,j,k,nnn
CC
C      Convg = .FALSE.
C      Tln = DLOG(Tt)
C      dlpm = DLOG(Pp*Wm(Nfz))
C      nnn = Npt
C      Npt = Nfz
C      DO j = 1,Ng
C        IF ( En(j,Nfz).NE.0.D0 ) Deln(j) = -(DLOG(En(j,Nfz))+dlpm)
C      ENDDO
C      DO iter = 1,8
C        Ssum(nnn) = 0.D0
C        Cpsum = 0.D0
C        CALL CPHS
C        DO j = 1,Ng
C          Cpsum = Cpsum + En(j,Nfz)*Cp(j)
C          Ssum(nnn) = Ssum(nnn) + En(j,Nfz)*(S(j)+Deln(j))
C        ENDDO
C        IF ( Npr.NE.0 ) THEN
C          DO k = 1,Npr
C            j = Jcond(k)
C            Cpsum = Cpsum + En(j,Nfz)*Cp(j)
C            Ssum(nnn) = Ssum(nnn) + En(j,Nfz)*S(j)
C          ENDDO
C        ENDIF
C        IF ( Convg ) THEN
C          Npt = nnn
C          Hsum(Npt) = 0.D0
C          DO j = 1,Ngc
C            Hsum(Npt) = Hsum(Npt) + En(j,Nfz)*H0(j)
C          ENDDO
C          Hsum(Npt) = Hsum(Npt)*Tt
C          Ttt(Npt) = Tt
C          Gammas(Npt) = Cpsum/(Cpsum-1./Wm(Nfz))
C          Vlm(Npt) = Rr*Tt/(Wm(Nfz)*Pp)
C          Wm(Npt) = Wm(Nfz)
C          Dlvpt(Npt) = -1.
C          Dlvtp(Npt) = 1.
C          Totn(Npt) = Totn(Nfz)
C          Ppp(Npt) = Pp
C          Cpr(Npt) = Cpsum
C          IF ( Tt.GE.(Tg(1)*.8D0) ) THEN
C            DO i = Ngp1,Ngc
C              IF ( En(i,Nfz).NE.0. ) THEN
C                inc = i - Ng
C                IF ( Tt.LT.(Temp(1,inc)-50.).OR.Tt.GT.(Temp(2,inc)+50.)
C     &               ) GOTO 100
C              ENDIF
C            ENDDO
C            GOTO 200
C          ENDIF
C          GOTO 100
C        ELSE
C          dlnt = (Ssum(Nfz)-Ssum(nnn))/Cpsum
C          Tln = Tln + dlnt
C          IF ( DABS(dlnt).LT.0.5D-4 ) Convg = .TRUE.
C          Tt = DEXP(Tln)
C        ENDIF
C      ENDDO
C      WRITE (IOOUT,99001)
C 100  Tt = 0.
C      Npt = Npt - 1
C 200  RETURN
C99001 FORMAT (/' FROZEN DID NOT CONVERGE IN 8 ITERATIONS (FROZEN)')
C      END
C      SUBROUTINE GAUSS
CC***********************************************************************
CC SOLVE ANY LINEAR SET OF UP TO MAXMAT EQUATIONS
CC NUMBER OF EQUATIONS = IMAT
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,imatp1,j,k,nn,nnp1
C      REAL*8 bigno,coefx(50),tmp
C      REAL*8 DABS,DMAX1
C      SAVE coefx,i,imatp1,j,k,nn,nnp1,tmp
CC
C      DATA bigno/1.E+25/
CC BEGIN ELIMINATION OF NNTH VARIABLE
C      imatp1 = Imat + 1
C      DO nn = 1,Imat
C        IF ( nn.NE.Imat ) THEN
CC SEARCH FOR MAXIMUM COEFFICIENT IN EACH ROW
C          nnp1 = nn + 1
C          DO i = nn,Imat
C            coefx(i) = bigno
C            IF ( G(i,nn).NE.0. ) THEN
C              coefx(i) = 0.
C              DO j = nnp1,imatp1
C                coefx(i) = DMAX1(coefx(i),DABS(G(i,j)))
C              ENDDO
C              tmp = DABS(G(i,nn))
C              IF ( bigno*tmp.GT.coefx(i) ) THEN
C                coefx(i) = coefx(i)/tmp
C              ELSE
C                coefx(i) = bigno
C              ENDIF
C            ENDIF
C          ENDDO
CC LOCATE ROW WITH SMALLEST MAXIMUM COEFFICIENT
C          tmp = bigno
C          i = 0
C          DO j = nn,Imat
C            IF ( coefx(j).LT.tmp ) THEN
C              tmp = coefx(j)
C              i = j
C            ENDIF
C          ENDDO
C          IF ( i.EQ.0 ) THEN
C            Msing = nn
C            GOTO 99999
CC INDEX I LOCATES EQUATION TO BE USED FOR ELIMINATING THE NTH
CC VARIABLE FROM THE REMAINING EQUATIONS
CC INTERCHANGE EQUATIONS I AND NN
C          ELSEIF ( nn.NE.i ) THEN
C            DO j = nn,imatp1
C              tmp = G(i,j)
C              G(i,j) = G(nn,j)
C              G(nn,j) = tmp
C            ENDDO
C          ENDIF
C        ELSEIF ( G(nn,nn).EQ.0 ) THEN
C          Msing = nn
C          GOTO 99999
C        ENDIF
CC DIVIDE NTH ROW BY NTH DIAGONAL ELEMENT AND ELIMINATE THE NTH
CC VARIABLE FROM THE REMAINING EQUATIONS
C        k = nn + 1
C        tmp = G(nn,nn)
C        IF ( tmp.EQ.0. ) THEN
C          Msing = nn
C          GOTO 99999
C        ELSE
C          DO j = k,imatp1
C            G(nn,j) = G(nn,j)/tmp
C          ENDDO
C          IF ( k.NE.imatp1 ) THEN
C            DO i = k,Imat
CCDIR$ IVDEP
C              DO j = k,imatp1
C                G(i,j) = G(i,j) - G(i,nn)*G(nn,j)
C              ENDDO
C            ENDDO
C          ENDIF
C        ENDIF
C      ENDDO
CC BACKSOLVE FOR THE VARIABLES
C      k = Imat
C 100  j = k + 1
C      X(k) = 0.0D0
C      tmp = 0.0
C      IF ( Imat.GE.j ) THEN
C        DO i = j,Imat
C          tmp = tmp + G(k,i)*X(i)
C        ENDDO
C      ENDIF
C      X(k) = G(k,imatp1) - tmp
C      k = k - 1
C      IF ( k.NE.0 ) GOTO 100
C99999 END
C      SUBROUTINE HCALC
CC***********************************************************************
CC CALCULATE PROPERTIES FOR TOTAL REACTANT USING THERMO DATA FOR
CC ONE OR MORE REACTANTS. USED ONLY FOR SHOCK AND DETON PROBLEMS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*6 date(MAXNGC)
C      CHARACTER*2 el(5)
C      CHARACTER*15 sub
C      INTEGER i,icf,ifaz,itot,j,k,l,m,n,nall,nint,ntgas,ntot
C      REAL*8 bb(5),enj,er,sj,t1,t2,tem,thermo(9,3),tsave
C      REAL*8 DLOG
C      SAVE bb,date,el,enj,er,i,icf,ifaz,itot,j,k,l,m,n,nall,nint,ntgas,
C     &  ntot,sj,sub,t1,t2,tem,thermo,tsave
CC
C      tsave = Tt
C      Tm = 0.
C      IF ( Pp.GT.0. ) Tm = DLOG(Pp*Wmix)
C      Ssum(Npt) = 0.
C      Hpp(1) = 0.
C      Hpp(2) = 0.
C      Hsub0 = 0.
C      Cpmix = 0.
C      tem = (1.+Oxfl)
CC LOOP ON REACTANTS.
CC IF OXIDANT, K=1
CC IF FUEL, K=2
C      Nspr = Nspx
C      DO n = 1,Nreac
C        k = 2
C        IF ( Fox(n)(:1).EQ.'O'.OR.Fox(n)(:1).EQ.'o' ) k = 1
C        IF ( Tt.EQ.0. ) Tt = Rtemp(n)
C        j = Jray(n)
C        IF ( j.EQ.0 ) THEN
CC SEARCH FOR REACTANT IN STORED THERMO SPECIES. STORE INDEX IN JRAY(N).
C          ifaz = 0
C          DO j = 1,Ngc
C            IF ( Rname(n).EQ.Prod(j).OR.'*'//Rname(n).EQ.Prod(j) ) THEN
C              Jray(n) = j
C              IF ( j.GT.Ng ) THEN
C                WRITE (IOOUT,99001)
C                GOTO 20
C              ENDIF
C              GOTO 50
C            ENDIF
C          ENDDO
CC SEARCH THERMO.LIB FOR SPECIES.
C          REWIND IOTHM
C          READ (IOTHM) Tg,ntgas,ntot,nall
C          Nspr = Nspr + 1
C          DO itot = 1,nall
C            IF ( itot.LE.ntot ) THEN
C              icf = 3
C              IF ( itot.GT.ntgas ) icf = 1
C              READ (IOTHM) sub,nint,date(Nspr),(el(j),bb(j),j=1,5),ifaz,
C     &                     t1,t2,Mw(Nspr),((thermo(l,m),l=1,9),m=1,icf)
C            ELSE
C              READ (IOTHM) sub,nint,date(Nspr),(el(j),bb(j),j=1,5),ifaz,
C     &                     t1,t2,Mw(Nspr),er
C              IF ( nint.NE.0 ) THEN
C                READ (IOTHM) ((thermo(i,j),i=1,9),j=1,nint)
C                icf = nint
C              ENDIF
C            ENDIF
C            IF ( sub.EQ.Rname(n).OR.sub.EQ.'*'//Rname(n) ) THEN
C              IF ( ifaz.LE.0.AND.nint.GT.0 ) THEN
C                DO j = 1,5
C                  IF ( bb(j).EQ.0. ) GOTO 2
C                  Nfla(n) = j
C                  Ratom(n,j) = el(j)
C                  Rnum(n,j) = bb(j)
C                ENDDO
C 2              Jray(n) = Nspr
C                j = Nspr
C                DO l = 1,icf
C                  DO m = 1,9
C                    Coef(j,m,l) = thermo(m,l)
C                  ENDDO
C                ENDDO
C                GOTO 50
C              ELSE
C                IF ( ifaz.GT.0 ) WRITE (IOOUT,99001)
C                IF ( nint.EQ.0 ) WRITE (IOOUT,99002) Rname(n)
C                GOTO 20
C              ENDIF
C            ENDIF
C          ENDDO
C          Nspr = Nspr - 1
C          WRITE (IOOUT,99003) Rname(n)
C          Energy(n) = ' '
C 20       Tt = 0.
C          Cpmix = 0.
C          GOTO 100
C        ENDIF
CC CALCULATE EN FOR REACTANT AND CALCULATE PROPERTIES.
C 50     IF ( Moles ) enj = Pecwt(n)/Wp(k)
C        IF ( .NOT.Moles ) enj = Pecwt(n)/Rmw(n)
C        enj = enj/tem
C        IF ( k.EQ.1 ) enj = enj*Oxfl
C        Tln = DLOG(Tt)
C        En(j,Npt) = enj
C        l = 1
C        IF ( ifaz.LE.0 ) THEN
C          IF ( Tt.GT.Tg(2) ) l = 2
C          IF ( Tt.GT.Tg(3).AND.ifaz.LT.0 ) l = 3
C        ENDIF
C        S(j) = ((((Coef(j,7,l)/4.)*Tt+Coef(j,6,l)/3.)*Tt+Coef(j,5,l)/2.)
C     &         *Tt+Coef(j,4,l))*Tt - (Coef(j,1,l)*.5D0/Tt+Coef(j,2,l))
C     &         /Tt + Coef(j,3,l)*Tln + Coef(j,9,l)
C        H0(j) = ((((Coef(j,7,l)/5.)*Tt+Coef(j,6,l)/4.)*Tt+Coef(j,5,l)/3.
C     &          )*Tt+Coef(j,4,l)/2.)
C     &          *Tt - (Coef(j,1,l)/Tt-Coef(j,2,l)*Tln-Coef(j,8,l))
C     &          /Tt + Coef(j,3,l)
C        Cp(j) = (((Coef(j,7,l)*Tt+Coef(j,6,l))*Tt+Coef(j,5,l))
C     &          *Tt+Coef(j,4,l))*Tt + (Coef(j,1,l)/Tt+Coef(j,2,l))
C     &          /Tt + Coef(j,3,l)
C        IF ( H0(j).GT.-.01.AND.H0(j).LT..01 ) H0(j) = 0.
CC ADD CONTRIBUTION TO CP, H, AND S OF TOTAL REACTANT.
C        Cpmix = Cpmix + Cp(j)*enj
CC FOR CONDENSED SPECIES:  SJ = S(J)
C        sj = S(j) - DLOG(enj) - Tm
C        Ssum(Npt) = Ssum(Npt) + enj*sj
C        er = H0(j)*enj*Tt
C        Hsub0 = Hsub0 + er
C        Hpp(k) = Hpp(k) + er
C      ENDDO
C      IF ( tsave.NE.0. ) Tt = tsave
C 100  RETURN
C99001 FORMAT (/' REACTANTS MUST BE GASEOUS FOR THIS PROBLEM (HCALC)')
C99002 FORMAT (/' COEFFICIENTS FOR ',A15,' ARE NOT AVAILABLE (HCALC)')
C99003 FORMAT (/' ERROR IN DATA FOR ',A15,' CHECK NAME AND TEMPERATURE',
C     &        ' RANGE IN',/,' thermo.inp (HCALC)')
C      END
C      SUBROUTINE INFREE(Readok,Cin,Ncin,Lcin,Dpin)
CC***********************************************************************
CC FREE-FORM READ FOR CEA.  READS AND DECIPHERS DATA FOR ONE DATASET.
CC
CC DEFINITIONS:
CC   CH1  - INDIVIDUAL CHARACTERS IN RECORD, MAXIMUM 132.
CC   NCH1 - COLUMN NUMBER FOR THE LAST NON-BLANK CHARACTER IN RECORD.
CC   NCIN - NUMBER OF VARIABLES IN DATASET.
CC   CIN  - CHARACTER STRINGS IN DATASET. MAXIMUM 15 CHARACTERS.
CC   LCIN - NEG. LENGTH OF LITERALS.  FOR NUMERICS, INDEX OF PREVIOUS
CC          LITERAL.  ZERO FOR UNACCEPTIBLE VARIABLES.  VARIABLE
CC          FOLLOWING "CASE" IS ALWAYS ASSUMED TO BE LITERAL.
CC   NB   - NUMBER OF DELIMITERS IN STRING.
CC   NX   - NUMBER OF CHARACTERS IN STRING.
CC   DPIN - NUMERICS AS DOUBLE PRECISION VARIABLE.
CC   CNUM - CHARACTER STRING REPRESENTING DATASET NUMBERS. MAXIMUM 24
CC          CHARACTERS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      CHARACTER*15 Cin(MAXNGC)
C      INTEGER Ncin
C      INTEGER Lcin(MAXNGC)
C      LOGICAL Readok
C      REAL*8 Dpin(MAXNGC)
CC LOCAL VARIABLES
C      CHARACTER*1 ch1(132),cx,nums(13)
C      CHARACTER*24 cnum
C      CHARACTER*3 fmtl(3)
C      CHARACTER*2 numg(24)
C      CHARACTER*4 w1
C      INTEGER i,ich1,j,kcin,nb,nch1,nx
CC
C      DATA fmtl/'(g','16','.0)'/
C      DATA nums/'+','-','0','1','2','3','4','5','6','7','8','9','.'/
C      DATA numg/'1','2','3','4','5','6','7','8','9','10','11','12','13',
C     &     '14','15','16','17','18','19','20','21','22','23','24'/
C      Ncin = 1
C      Lcin(1) = 0
C      kcin = 0
C      Dpin(1) = 0.D0
C 100  nb = 1
C      nx = 0
C      cnum = ' '
C      Cin(Ncin) = ' '
C      ch1(1) = ' '
C      nch1 = 1
CC READ CHARACTERS, ONE AT A TIME
C      READ (IOINP,99001,END=500,ERR=500) ch1
CC      print*, ch1 ! This line has been added by me !!!
CC FIND FIRST AND LAST NON-BLANK CHARACTER
C      DO i = 132,1, - 1
C        nch1 = i
C        IF ( ch1(i).NE.' '.AND.ch1(i).NE.'	' ) GOTO 200
C      ENDDO
C 200  DO i = 1,nch1
C        ich1 = i
C        IF ( ch1(i).NE.' '.AND.ch1(i).NE.'	' ) GOTO 300
C      ENDDO
C 300  IF ( nch1.EQ.1.OR.ch1(ich1).EQ.'#'.OR.ch1(ich1).EQ.'!' ) THEN
CC       WRITE (IOOUT,...) içeren üç satırı ben comment out yaptım.
CC        WRITE (IOOUT,99002) (ch1(i),i=1,nch1)
C        GOTO 100
C      ENDIF
C      w1 = ch1(ich1)//ch1(ich1+1)//ch1(ich1+2)//ch1(ich1+3)
CC IS STRING A KEYWORD SIGNALLING START OR END OF DATASET?
C      IF ( w1.EQ.'ther'.OR.w1.EQ.'tran'.OR.w1.EQ.'prob'.OR.
C     &     w1.EQ.'reac'.OR.w1.EQ.'outp'.OR.w1.EQ.'omit'.OR.
C     &     w1.EQ.'only'.OR.w1.EQ.'inse'.OR.w1(1:3).EQ.'end' ) THEN
C        IF ( Ncin.EQ.1 ) THEN
C          Cin(Ncin) = w1
C          IF ( w1(1:3).EQ.'end'.OR.w1.EQ.'ther'.OR.w1.EQ.'tran' ) THEN
CC            WRITE (IOOUT,99002) (ch1(i),i=1,nch1)
C            RETURN
C          ENDIF
C          ich1 = ich1 + 4
C          nx = 4
C          Lcin(1) = -4
C        ELSE
CC KEYWORD READ FOR NEXT DATASET. END PROCESSING
C          BACKSPACE IOINP
C          IF ( nx.EQ.0 ) Ncin = Ncin - 1
C          RETURN
C        ENDIF
C      ELSEIF ( Ncin.EQ.1 ) THEN
C        WRITE (IOOUT,99003)
C        GOTO 500
C      ENDIF
CC      WRITE (IOOUT,99002) (ch1(i),i=1,nch1)
C      DO 400 i = ich1,nch1
C        cx = ch1(i)
CC LOOK FOR DELIMITER STRINGS
C        IF ( cx.EQ.','.AND.(Lcin(Ncin).GT.0.OR.nx.EQ.0) ) cx = ' '
C        IF ( cx.EQ.'='.AND.(Lcin(Ncin).LT.0.OR.nx.EQ.0) ) cx = ' '
C        IF ( cx.NE.' '.AND.cx.NE.'	' ) THEN
CC LOOK FOR CHARACTER STRINGS
C          nx = nx + 1
C          IF ( Ncin.GT.1 ) THEN
C            cnum(nx:nx) = cx
C            IF ( nx.LE.15 ) Cin(Ncin) = cnum
C            IF ( nx.EQ.1 ) THEN
CC IS THIS A NUMERIC?
C              DO j = 1,13
C                IF ( ch1(i).EQ.nums(j) ) THEN
C                  Lcin(Ncin) = kcin
C                  GOTO 310
C                ENDIF
C              ENDDO
C              Lcin(Ncin) = -1
C              kcin = Ncin
C            ELSEIF ( Lcin(Ncin).LT.0 ) THEN
C              Lcin(Ncin) = -nx
C            ENDIF
C 310        nb = 1
C          ENDIF
C          IF ( i.LT.nch1.OR.Lcin(Ncin).LT.0 ) GOTO 400
C        ENDIF
C        IF ( nb.EQ.1..AND.nx.GT.0 ) THEN
C          IF ( Ncin.GT.0.AND.Lcin(Ncin).GT.0 ) THEN
CC CONVERT NUMERIC CHARACTER STRINGS TO REAL*8 VARIABLES (DPIN)
C            fmtl(2) = numg(MIN(24,nx))
CC INTERNAL READ TO CONVERT TO NUMERIC
C            READ (cnum,fmtl,ERR=320) Dpin(Ncin)
C          ENDIF
C          GOTO 340
C 320      IF ( Cin(Ncin-1)(:4).NE.'case' ) WRITE (IOOUT,99004) Cin(i)
C          Lcin(Ncin) = 0
C 340      Ncin = Ncin + 1
C          Cin(Ncin) = ' '
C          Lcin(Ncin) = 0
C          Dpin(Ncin) = 0.D0
C          nx = 0
C          cnum = ' '
C        ENDIF
C        nb = nb + 1
C 400  CONTINUE
C      IF ( nx.GT.0 ) THEN
C        Ncin = Ncin + 1
C        Lcin(Ncin) = 0
C        Dpin(Ncin) = 0.D0
C      ENDIF
C      GOTO 100
C 500  Readok = .FALSE.
C      RETURN
C99001 FORMAT (132A1)
C99002 FORMAT (1x,80A1)
C99003 FORMAT (/' FATAL ERROR IN INPUT FORMAT (INFREE)')
C99004 FORMAT (/' WARNING!!  UNACCEPTABLE NUMBER ',A15,' (INFREE)')
C      END
C      SUBROUTINE INPUT(Readok,Caseok,Ensert)
CC***********************************************************************
CC DECIPHER KEYWORDS, LITERAL VARIABLES, & NUMERICAL VARIABLES IN INPUT.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      LOGICAL Caseok,Readok
C      CHARACTER*15 Ensert(20)
CC LOCAL VARIABLES
C      CHARACTER*15 cin(MAXNGC),cx15
C      CHARACTER*4 code,cx4
C      CHARACTER*1 cx1
C      CHARACTER*2 cx2
C      CHARACTER*3 cx3
C      CHARACTER*26 lc,uc
C      LOGICAL eqrats,incd,phi,pltdat,reacts,refl
C      INTEGER i,ifrmla,ii,in,iv,ix,j,jj,k,lcin(MAXNGC),ncin,nmix
C      INTEGER INDEX
C      REAL*8 denmtr,dpin(MAXNGC),eratio,hr,mix(MAXNGC),ur,xyz
C      REAL*8 DABS,DMIN1,DSQRT
C      SAVE cin,code,cx1,cx15,cx2,cx3,cx4,denmtr,dpin,eqrats,eratio,hr,i,
C     &  ifrmla,ii,in,incd,iv,ix,j,jj,k,lcin,mix,ncin,nmix,phi,pltdat,
C     &  reacts,refl,ur,xyz
CC
C      DATA uc/'ABCDEFGHIJKLMNOPQRSTUVWXYZ'/
C      DATA lc/'abcdefghijklmnopqrstuvwxyz'/
C      WRITE (IOOUT,99001)
C      Caseok = .TRUE.
C      Nonly = 0
C      Nomit = 0
C      Nsert = 0
C      reacts = .FALSE.
C      Trace = 0
C      Short = .FALSE.
C      Massf = .FALSE.
C      DO i = 1,NCOL
C        Debug(i) = .FALSE.
C      ENDDO
C      Nplt = 0
C      Siunit = .TRUE.
C      pltdat = .FALSE.
CC CALL INFREE TO READ DATASET
C 100  CALL INFREE(Readok,cin,ncin,lcin,dpin)
C      IF ( .NOT.Readok ) GOTO 400
C      code = cin(1)
C      IF ( code.NE.'    ' ) THEN
CC STORE PRODUCT NAMES FROM 'ONLY' DATASET
C        IF ( code.EQ.'only' ) THEN
C          Nonly = MIN(MAXNGC,ncin-1)
C          DO i = 1,Nonly
C            Prod(i) = cin(i+1)
C          ENDDO
CC STORE CONDENSED PRODUCT NAMES FROM 'INSERT' DATASET
C        ELSEIF ( code.EQ.'inse' ) THEN
C          Nsert = MIN(20,ncin-1)
C          DO i = 1,Nsert
C            Ensert(i) = cin(i+1)
C          ENDDO
CC STORE PRODUCT NAMES FROM 'OMIT' DATASET
C        ELSEIF ( code.EQ.'omit' ) THEN
CC CHECK OMIT DATASET
C          Nomit = MIN(MAXNGC,ncin-1)
C          DO i = 1,Nomit
C            Omit(i) = cin(i+1)
C          ENDDO
CC KEYWORD 'THER' READ
CC CALL UTHERM TO CONVERT FORMATTED THERMODYNAMIC DATA
C        ELSEIF ( code.EQ.'ther' ) THEN
C          Newr = .TRUE.
C          REWIND IOTHM
C          CALL UTHERM(Readok)
C          IF ( .NOT.Readok ) THEN
C            WRITE (IOOUT,99025)
C            GOTO 400
C          ENDIF
CC KEYWORD 'TRAN' READ
CC CALL UTRAN TO CONVERT FORMATTED TRANSPORT PROPERTIES
C        ELSEIF ( code.EQ.'tran' ) THEN
C          CALL UTRAN(Readok)
C          IF ( .NOT.Readok ) THEN
C            WRITE (IOOUT,99025)
C            GOTO 400
C          ENDIF
CC PROCESS 'OUTP' DATASET.
C        ELSEIF ( code.EQ.'outp' ) THEN
C          DO 120 i = 2,ncin
C            IF ( lcin(i).LT.0 ) THEN
C              cx2 = cin(i)(1:2)
C              cx3 = cin(i)(1:3)
C              cx4 = cin(i)(1:4)
C              IF ( cx3.EQ.'cal' ) THEN
C                Siunit = .FALSE.
C              ELSEIF ( cx4.EQ.'tran'.OR.cx3.EQ.'trn' ) THEN
C                Trnspt = .TRUE.
C              ELSEIF ( cx4.EQ.'trac' ) THEN
C                Trace = dpin(i+1)
C              ELSEIF ( cin(i)(:5).EQ.'short' ) THEN
C                Short = .TRUE.
C              ELSEIF ( cin(i)(:5).EQ.'massf' ) THEN
C                Massf = .TRUE.
C              ELSEIF ( cx3.EQ.'deb'.OR.cx3.EQ.'dbg' ) THEN
C                DO j = i + 1,ncin
C                  IF ( lcin(j).NE.i ) GOTO 120
C                  k = dpin(j)
C                  IF ( k.LE.NCOL ) Debug(k) = .TRUE.
C                  lcin(j) = 0
C                ENDDO
C              ELSEIF ( cx2.EQ.'si' ) THEN
C                Siunit = .TRUE.
C              ELSEIF ( pltdat.AND.Nplt.LT.20 ) THEN
C                Nplt = Nplt + 1
C                Pltvar(Nplt) = cin(i)
C              ELSEIF ( cx2.EQ.'pl' ) THEN
C                pltdat = .TRUE.
C              ELSE
C                WRITE (IOOUT,99002) cin(i)
C              ENDIF
C            ENDIF
C 120      CONTINUE
CC SORT AND STORE DATA FROM 'REAC' DATASET.
C        ELSEIF ( code.EQ.'reac' ) THEN
C          reacts = .TRUE.
C          Moles = .FALSE.
C          Nreac = 0
C          DO i = 1,MAXR
C            Pecwt(i) = -1.
C          ENDDO
C          i = 1
C 140      i = i + 1
C          IF ( i.LE.ncin ) THEN
C            IF ( lcin(i).NE.0 ) THEN
C              IF ( lcin(i).GT.0 ) THEN
C                WRITE (IOOUT,99003) cin(i)
C                GOTO 140
C              ENDIF
C              cx15 = cin(i)
C              cx1 = cx15(:1)
C              cx2 = cx15(:2)
C              cx3 = cx15(:3)
C              cx4 = cx15(:4)
CC NEW REACTANT
C              IF ( cx2.NE.'na'.AND.cx2.NE.'ox'.AND.cx2.NE.'fu' ) THEN
CC LOOK FOR PERCENTS
C                IF ( cx1.EQ.'m'.OR.cx1.EQ.'w' ) THEN
C                  IF ( lcin(i+1).GT.0 ) THEN
C                    i = i + 1
C                    Pecwt(Nreac) = dpin(i)
C                  ELSE
C                    Caseok = .FALSE.
C                    WRITE (IOOUT,99004)
C                  ENDIF
C                  IF ( cx1.EQ.'m'.AND.Nreac.EQ.1 ) Moles = .TRUE.
C                  IF ( cx1.EQ.'m'.AND..NOT.Moles.OR.cx1.EQ.'w'.AND.
C     &                 Moles ) THEN
C                    Caseok = .FALSE.
C                    WRITE (IOOUT,99005)
C                  ENDIF
C                  GOTO 140
C                ENDIF
CC LOOK FOR TEMPERATURES
C                IF ( cx1.EQ.'t' ) THEN
C                  IF ( lcin(i+1).GT.0 ) THEN
C                    i = i + 1
C                    Rtemp(Nreac) = dpin(i)
C                    IF ( lcin(i-1).LT.1 ) THEN
C                      IF ( INDEX(cx15,'r').GT.0 ) Rtemp(Nreac)
C     &                     = Rtemp(Nreac)/1.8D0
C                      IF ( INDEX(cx15,'c').GT.0 ) Rtemp(Nreac)
C     &                     = Rtemp(Nreac) + 273.15D0
C                      IF ( INDEX(cx15,'f').GT.0 ) Rtemp(Nreac)
C     &                     = (Rtemp(Nreac)-32.D0)/1.8D0 + 273.15D0
C                    ENDIF
C                  ELSE
C                    WRITE (IOOUT,99006)
C                    Caseok = .FALSE.
C                  ENDIF
C                  GOTO 140
C                ENDIF
CC LOOK FOR ENTHALPY
C                IF ( cx1.EQ.'h'.OR.cx1.EQ.'u' ) THEN
C                  Energy(Nreac) = cx15
C                  IF ( lcin(i+1).GT.0 ) THEN
C                    i = i + 1
C                    Enth(Nreac) = dpin(i)*1000.D0/Rr
C                    IF ( INDEX(cin(i-1),'c').GT.0 ) Enth(Nreac)
C     &                   = Enth(Nreac)*4.184D0
C                    IF ( INDEX(cin(i-1),'k').GT.0 ) Enth(Nreac)
C     &                   = Enth(Nreac)*1000.D0
C                  ENDIF
C                  GOTO 140
C                ENDIF
CC LOOK FOR DENSITY
C                IF ( cx3.EQ.'rho'.OR.cx3.EQ.'den' ) THEN
C                  IF ( lcin(i+1).GT.0 ) THEN
C                    i = i + 1
C                    Dens(Nreac) = dpin(i)
C                    IF ( INDEX(cx15,'kg').GT.0 ) Dens(Nreac)
C     &                   = Dens(Nreac)/1000.D0
C                  ENDIF
C                  GOTO 140
C                ENDIF
CC CHECK FOR CHEMICAL SYMBOLS IN EXPLODED FORMULA
C                IF ( (lcin(i).EQ.-1.OR.lcin(i).EQ.-2).AND.INDEX(uc,cx1)
C     &               .GT.0 ) THEN
C                  Energy(Nreac) = ' '
C                  ifrmla = ifrmla + 1
C                  Nfla(Nreac) = ifrmla
C                  IF ( lcin(i).EQ.-2 ) THEN
C                    ix = INDEX(lc,cx2(2:2))
C                    IF ( ix.GT.0 ) cx2(2:2) = uc(ix:ix)
C                  ENDIF
C                  Ratom(Nreac,ifrmla) = cx2
C                  IF ( lcin(i+1).EQ.i ) THEN
C                    Rnum(Nreac,ifrmla) = dpin(i+1)
C                  ELSE
C                    Rnum(Nreac,ifrmla) = 1.
C                  ENDIF
C                  i = i + 1
C                  GOTO 140
C                ENDIF
C                WRITE (IOOUT,99007) cin(i)
C              ELSE
C                Nreac = MIN(Nreac+1,MAXR)
C                Fox(Nreac) = cx15
C                i = i + 1
C                IF ( lcin(i).LT.0 ) Rname(Nreac) = cin(i)
C                ifrmla = 0
C                Nfla(Nreac) = 0
C                Energy(Nreac) = 'lib'
C                Enth(Nreac) = 0.
C                Jray(Nreac) = 0
C                Pecwt(Nreac) = -1.
C                Rnum(Nreac,1) = 0.
C                Rmw(Nreac) = 0.
C                Rtemp(Nreac) = 0.
C              ENDIF
C            ENDIF
C            GOTO 140
C          ENDIF
CC SORT AND STORE INPUT FROM 'PROB' DATASET
C        ELSEIF ( code.EQ.'prob' ) THEN
C          Case = ' '
C          DO i = 1,MAXPV
C            P(i) = 0.
C            V(i) = 0.
C          ENDDO
C          DO i = 1,MAXT
C            T(i) = 0.
C          ENDDO
C          P(1) = 1.
C          Trace = 0.
C          Lsave = 0
C          R = Rr/4184.D0
C          S0 = 0.
C          hr = 1.D30
C          ur = 1.D30
C          Tp = .FALSE.
C          Hp = .FALSE.
C          Sp = .FALSE.
C          Rkt = .FALSE.
C          Shock = .FALSE.
C          Detn = .FALSE.
C          Vol = .FALSE.
C          Ions = .FALSE.
C          Eql = .FALSE.
C          Froz = .FALSE.
C          Fac = .FALSE.
C          Debugf = .FALSE.
C          Acat = 0.
C          Ma = 0.
C          Nfz = 1
C          Nsub = 0
C          Nsup = 0
C          Npp = 0
C          Tcest = 3800.
C          DO i = 1,NCOL
C            Pcp(i) = 0.
C            Pcp(i+NCOL) = 0.
C            Supar(i) = 0.
C            Subar(i) = 0.
C            Mach1(i) = 0.
C            U1(i) = 0.
C          ENDDO
C          Gamma1 = 0.
C          phi = .FALSE.
C          eqrats = .FALSE.
C          incd = .FALSE.
C          refl = .FALSE.
C          Shkdbg = .FALSE.
C          Incdeq = .FALSE.
C          Incdfz = .FALSE.
C          Refleq = .FALSE.
C          Reflfz = .FALSE.
C          Np = 0
C          Nt = 1
C          Trnspt = .FALSE.
CC PROCESS LITERAL VARIABLES IN 'PROB' DATASET THAT DO NOT HAVE
CC ASSOCIATED NUMERICAL DATA.
C          DO 160 i = 2,ncin
C            IF ( lcin(i).LT.0 ) THEN
C              DO j = i + 1,ncin
C                IF ( lcin(j).EQ.i ) GOTO 160
C              ENDDO
C              cx15 = cin(i)
C              cx2 = cx15(:2)
C              cx3 = cx15(:3)
C              cx4 = cx15(:4)
C              IF ( cx4.EQ.'case' ) THEN
C                Case = cin(i+1)
C                lcin(i+1) = 0
C              ELSEIF ( cx2.EQ.'tp'.OR.cx2.EQ.'pt' ) THEN
C                Tp = .TRUE.
C              ELSEIF ( cx2.EQ.'hp'.OR.cx2.EQ.'ph' ) THEN
C                Hp = .TRUE.
C              ELSEIF ( cx2.EQ.'sp'.OR.cx2.EQ.'ps' ) THEN
C                Sp = .TRUE.
C              ELSEIF ( cx2.EQ.'sv'.OR.cx2.EQ.'vs' ) THEN
C                Sp = .TRUE.
C                Vol = .TRUE.
C              ELSEIF ( cx2.EQ.'uv'.OR.cx2.EQ.'vu' ) THEN
C                Hp = .TRUE.
C                Vol = .TRUE.
C              ELSEIF ( cx2.EQ.'tv'.OR.cx2.EQ.'vt' ) THEN
C                Tp = .TRUE.
C                Vol = .TRUE.
C              ELSEIF ( cx2.EQ.'ro'.OR.cx3.EQ.'rkt' ) THEN
C                Rkt = .TRUE.
C              ELSEIF ( cx3.EQ.'dbg'.OR.cx3.EQ.'deb' ) THEN
C                Debugf = .TRUE.
C                Shkdbg = .TRUE.
C                Detdbg = .TRUE.
C              ELSEIF ( cx3.EQ.'fac' ) THEN
C                Rkt = .TRUE.
C                Eql = .TRUE.
C                Fac = .TRUE.
C                Froz = .FALSE.
C              ELSEIF ( cx2.EQ.'eq' ) THEN
C                Eql = .TRUE.
C              ELSEIF ( cx2.EQ.'fr'.OR.cx2.EQ.'fz' ) THEN
C                Froz = .TRUE.
C              ELSEIF ( cx2.EQ.'sh' ) THEN
C                Shock = .TRUE.
C              ELSEIF ( cx3.EQ.'inc' ) THEN
C                Shock = .TRUE.
C                incd = .TRUE.
C                IF ( INDEX(cx15,'eq').GT.0 ) Eql = .TRUE.
C                IF ( INDEX(cx15,'fr').GT.0 ) Froz = .TRUE.
C                IF ( INDEX(cx15,'fz').GT.0 ) Froz = .TRUE.
C              ELSEIF ( cx3.EQ.'ref' ) THEN
C                Shock = .TRUE.
C                refl = .TRUE.
C                IF ( INDEX(cx15,'eq').GT.0 ) Eql = .TRUE.
C                IF ( INDEX(cx15,'fr').GT.0 ) Froz = .TRUE.
C                IF ( INDEX(cx15,'fz').GT.0 ) Froz = .TRUE.
C              ELSEIF ( cx3.EQ.'det' ) THEN
C                Detn = .TRUE.
C              ELSEIF ( cx4.EQ.'ions' ) THEN
C                Ions = .TRUE.
C              ELSE
C                WRITE (IOOUT,99002) cx15
C              ENDIF
C              lcin(i) = 0
C            ENDIF
C 160      CONTINUE
C          iv = 2
C          Nof = 0
C          GOTO 200
C        ELSEIF ( code(1:3).EQ.'end' ) THEN
C          IF ( Shock ) THEN
C            IF ( incd.AND.Froz ) Incdfz = .TRUE.
C            IF ( incd.AND.Eql ) Incdeq = .TRUE.
C            IF ( refl.AND.Froz ) Reflfz = .TRUE.
C            IF ( refl.AND.Eql ) Refleq = .TRUE.
C          ENDIF
C          Hsub0 = DMIN1(hr,ur)
C          Size = 0.
C          IF ( hr.GT..9D30 ) hr = 0.D0
C          IF ( ur.GT..9D30 ) ur = 0.D0
C          IF ( Trnspt ) Viscns = .3125*DSQRT(1.E5*Boltz/(Pi*Avgdr))
C          IF ( Siunit ) R = Rr/1000.
C          IF ( Detn.OR.Shock ) Newr = .TRUE.
C          IF ( .NOT.Short ) THEN
C            WRITE (IOOUT,99008) Tp,(Hp.AND..NOT.Vol),Sp,(Tp.AND.Vol),
C     &                      (Hp.AND.Vol),(Sp.AND.Vol),Detn,Shock,refl,
C     &                      incd,Rkt,Froz,Eql,Ions,Siunit,Debugf,Shkdbg,
C     &                      Detdbg,Trnspt
C            IF ( T(1).GT.0. ) WRITE (IOOUT,99009) (T(jj),jj=1,Nt)
C            WRITE (IOOUT,99010) Trace,S0,hr,ur
C            IF ( Np.GT.0.AND.Vol ) WRITE (IOOUT,99011)
C     &           (V(jj)*1.D-05,jj=1,Np)
C          ENDIF
C          IF ( Rkt ) THEN
C            IF ( Nt.EQ.0 ) Hp = .TRUE.
C            IF ( .NOT.Short ) THEN
C              WRITE (IOOUT,99012) (P(jj),jj=1,Np)
C              WRITE (IOOUT,99013) (Pcp(jj),jj=1,Npp)
C              WRITE (IOOUT,99014) (Subar(i),i=1,Nsub)
C              WRITE (IOOUT,99015) (Supar(i),i=1,Nsup)
C              WRITE (IOOUT,99016) Nfz,Ma,Acat
C            ENDIF
C          ELSE
C            IF ( .NOT.Vol.AND..NOT.Short ) WRITE (IOOUT,99017)
C     &           (P(jj),jj=1,Np)
C          ENDIF
C          IF ( reacts ) CALL REACT
C          IF ( Nreac.EQ.0.OR.Nlm.LE.0 ) THEN
C            WRITE (IOOUT,99018)
C            Caseok = .FALSE.
C            WRITE (IOOUT,99025)
C            GOTO 400
C          ENDIF
C          IF ( Nof.EQ.0 ) THEN
C            Nof = 1
C            Oxf(1) = 0.
C            IF ( Wp(2).GT.0. ) THEN
C              Oxf(1) = Wp(1)/Wp(2)
C            ELSE
C              Caseok = .FALSE.
C              WRITE (IOOUT,99004)
C              WRITE (IOOUT,99025)
C              GOTO 400
C            ENDIF
C          ELSEIF ( phi.OR.eqrats ) THEN
C            DO i = 1,Nof
C              eratio = Oxf(i)
C              IF ( eqrats ) THEN
C                xyz = -eratio*Vmin(2) - Vpls(2)
C                denmtr = eratio*Vmin(1) + Vpls(1)
C              ELSE
C                xyz = -Vmin(2) - Vpls(2)
C                denmtr = eratio*(Vmin(1)+Vpls(1))
C              ENDIF
C              IF ( DABS(denmtr).LT.1.D-30 ) THEN
C                Caseok = .FALSE.
C                WRITE (IOOUT,99019) eratio
C                WRITE (IOOUT,99025)
C                GOTO 400
C              ENDIF
C              Oxf(i) = xyz/denmtr
C            ENDDO
C          ENDIF
C          IF ( .NOT.Sp.AND..NOT.Tp.AND..NOT.Hp.AND..NOT.Rkt.AND.
C     &         .NOT.Detn.AND..NOT.Shock ) THEN
C            Caseok = .FALSE.
C            WRITE (IOOUT,99020)
C          ELSEIF ( Tp.AND.T(1).LE.0. ) THEN
C            Caseok = .FALSE.
C            WRITE (IOOUT,99021)
C          ELSEIF ( Np.LE.0 ) THEN
C            Caseok = .FALSE.
C            WRITE (IOOUT,99022)
C          ENDIF
C          IF ( .NOT.(Caseok.AND.Nlm.GT.0) ) WRITE (IOOUT,99025)
C          GOTO 400
C        ELSE
C          WRITE (IOOUT,99023)
C        ENDIF
C      ENDIF
C      GOTO 100
CC PROCESS NUMERICAL DATA FOLLOWING 'PROB' LITERALS
C 200  in = 0
C      nmix = 0
C      ii = iv
C      DO i = ii,ncin
C        iv = i
C        IF ( lcin(i).NE.0 ) THEN
C          IF ( lcin(i).LT.0 ) THEN
C            IF ( in.GT.0 ) GOTO 300
C            in = i
C          ELSE
C            IF ( lcin(i).NE.in ) GOTO 300
C            nmix = nmix + 1
C            mix(nmix) = dpin(i)
C            lcin(i) = 0
C          ENDIF
C        ENDIF
C      ENDDO
C 300  IF ( nmix.LE.0 ) THEN
C        IF ( iv.LT.ncin ) GOTO 200
C        GOTO 100
C      ENDIF
C      cx15 = cin(in)
C      cx1 = cx15(:1)
C      cx2 = cx15(:2)
C      cx3 = cx15(:3)
C      cx4 = cx15(:4)
C      IF ( cx1.EQ.'t' ) THEN
C        Nt = nmix
C        IF ( nmix.GT.MAXMIX ) THEN
C          Nt = MAXMIX
C          WRITE (IOOUT,99024) 't',Nt
C        ENDIF
C        DO i = 1,Nt
C          IF ( cx4.NE.'tces' ) THEN
C            T(i) = mix(i)
C            IF ( lcin(in).LT.-1 ) THEN
C              IF ( INDEX(cx15,'r').GT.0 ) T(i) = T(i)/1.8D0
C              IF ( INDEX(cx15,'c').GT.0 ) T(i) = T(i) + 273.15D0
C              IF ( INDEX(cx15,'f').GT.0 ) T(i) = (T(i)-32.D0)
C     &             /1.8D0 + 273.15D0
C            ENDIF
C          ENDIF
C        ENDDO
C      ELSEIF ( (cx2.EQ.'pc'.OR.cx2.EQ.'pi').AND.INDEX(cx15(3:15),'p')
C     &         .GT.0.AND.INDEX(cx15,'psi').EQ.0 ) THEN
C        Npp = nmix
C        IF ( nmix.GT.2*NCOL ) THEN
C          Npp = 2*NCOL
C          WRITE (IOOUT,99024) 'pcp',Npp
C        ENDIF
C        DO i = 1,Npp
C          Pcp(i) = mix(i)
C        ENDDO
C      ELSEIF ( cx1.EQ.'p'.AND.cx3.NE.'phi' ) THEN
C        Np = nmix
C        IF ( nmix.GT.MAXPV ) THEN
C          Np = MAXPV
C          WRITE (IOOUT,99024) 'p',Np
C        ENDIF
C        DO 350 i = 1,Np
C          P(i) = mix(i)
C          IF ( INDEX(cx15,'psi').NE.0 ) THEN
C            P(i) = P(i)/14.696006D0
C          ELSEIF ( INDEX(cx15,'mmh').NE.0 ) THEN
C            P(i) = P(i)/760.D0
C          ELSEIF ( INDEX(cx15,'atm').EQ.0 ) THEN
C            GOTO 350
C          ENDIF
C          P(i) = P(i)*1.01325D0
C 350    CONTINUE
C      ELSEIF ( cx3.EQ.'rho' ) THEN
C        xyz = 1.D02
C        IF ( INDEX(cx15,'kg').NE.0 ) xyz = 1.D05
C        Np = nmix
C        IF ( nmix.GT.MAXPV ) THEN
C          Np = MAXPV
C          WRITE (IOOUT,99024) 'rho',Np
C        ENDIF
C        DO i = 1,Np
C          V(i) = xyz/mix(i)
C        ENDDO
C      ELSEIF ( cx1.EQ.'v' ) THEN
C        xyz = 1.D02
C        IF ( INDEX(cx15,'kg').NE.0 ) xyz = 1.D05
C        Np = nmix
C        IF ( nmix.GT.MAXPV ) THEN
C          Np = MAXPV
C          WRITE (IOOUT,99024) 'v',Np
C        ENDIF
C        DO i = 1,Np
C          V(i) = mix(i)*xyz
C        ENDDO
C      ELSEIF ( cx3.EQ.'nfz'.OR.cx3.EQ.'nfr' ) THEN
C        Nfz = mix(1)
C        Froz = .TRUE.
C      ELSEIF ( cx4.EQ.'tces' ) THEN
C        Tcest = mix(1)
C      ELSEIF ( cx4.EQ.'trac' ) THEN
C        Trace = mix(1)
C      ELSEIF ( cx3.EQ.'s/r' ) THEN
C        S0 = mix(1)
C      ELSEIF ( cx3.EQ.'u/r'.OR.cx2.EQ.'ur' ) THEN
C        ur = mix(1)
C      ELSEIF ( cx3.EQ.'h/r'.OR.cx2.EQ.'hr' ) THEN
C        hr = mix(1)
C      ELSEIF ( cx2.EQ.'u1' ) THEN
C        Nsk = nmix
C        IF ( nmix.GT.NCOL ) THEN
C          Nsk = NCOL
C          WRITE (IOOUT,99024) 'u1',Nsk
C        ENDIF
C        DO i = 1,Nsk
C          U1(i) = mix(i)
C        ENDDO
C      ELSEIF ( cx4.EQ.'mach' ) THEN
C        Nsk = nmix
C        IF ( nmix.GT.NCOL ) THEN
C          Nsk = NCOL
C          WRITE (IOOUT,99024) 'mach1',Nsk
C        ENDIF
C        DO i = 1,Nsk
C          Mach1(i) = mix(i)
C        ENDDO
C      ELSEIF ( cx3.EQ.'sub' ) THEN
C        Nsub = nmix
C        IF ( nmix.GT.13 ) THEN
C          Nsub = 13
C          WRITE (IOOUT,99024) 'subar',Nsub
C        ENDIF
C        DO i = 1,Nsub
C          Subar(i) = mix(i)
C        ENDDO
C      ELSEIF ( cx3.EQ.'sup' ) THEN
C        Nsup = nmix
C        IF ( nmix.GT.13 ) THEN
C          Nsup = 13
C          WRITE (IOOUT,99024) 'supar',Nsup
C        ENDIF
C        DO i = 1,Nsup
C          Supar(i) = mix(i)
C        ENDDO
C      ELSEIF ( cx2.EQ.'ac' ) THEN
C        Acat = mix(1)
C      ELSEIF ( cx4.EQ.'mdot'.OR.cx2.EQ.'ma' ) THEN
C        Ma = mix(1)
C      ELSEIF ( cx4.EQ.'case' ) THEN
C        Case = cin(in+1)
C        lcin(in+1) = 0
C      ELSEIF ( Nof.EQ.0.AND.
C     &         (cx3.EQ.'phi'.OR.cx3.EQ.'o/f'.OR.cx3.EQ.'f/a'.OR.
C     &         cx2.EQ.'%f'.OR.cx1.EQ.'r') ) THEN
C        Nof = nmix
C        IF ( nmix.GT.MAXMIX ) THEN
C          Nof = MAXMIX
C          WRITE (IOOUT,99024) 'o/f',Nof
C        ENDIF
C        DO k = 1,Nof
C          Oxf(k) = mix(k)
C        ENDDO
C        IF ( cx3.EQ.'phi' ) THEN
C          phi = .TRUE.
C        ELSEIF ( cx1.EQ.'r' ) THEN
C          eqrats = .TRUE.
C        ELSEIF ( cx3.EQ.'f/a' ) THEN
C          DO k = 1,Nof
C            IF ( Oxf(k).GT.0. ) Oxf(k) = 1./Oxf(k)
C          ENDDO
C        ELSEIF ( cx4.EQ.'%fue' ) THEN
C          DO k = 1,Nof
C            IF ( Oxf(k).GT.0. ) Oxf(k) = (100.-Oxf(k))/Oxf(k)
C          ENDDO
C        ENDIF
C      ELSE
C        WRITE (IOOUT,99002) cx15
C      ENDIF
C      IF ( iv.GE.ncin ) GOTO 100
C      GOTO 200
C 400  RETURN
C99001 FORMAT (/,/)
C99002 FORMAT ('  WARNING!!  DID NOT RECOGNIZE ',A15,' (INPUT)'/)
C99003 FORMAT (/' WARNING!!  LITERAL EXPECTED FOR ',A15,'(INPUT)')
C99004 FORMAT (/' REACTANT AMOUNT MISSING (INPUT)')
C99005 FORMAT (/' MOLES AND WEIGHT PERCENTS SHOULD NOT BE MIXED (INPUT)')
C99006 FORMAT (/' REACTANT TEMPERATURE MISSING (INPUT) ')
C99007 FORMAT (/' WARNING!! ',A15,' NOT RECOGNIZED (INPUT)')
C99008 FORMAT (/' OPTIONS: TP=',L1,'  HP=',L1,'  SP=',L1,'  TV=',L1,
C     &        '  UV=',L1,'  SV=',L1,'  DETN=',L1,'  SHOCK=',L1,
C     &        '  REFL=',L1,'  INCD=',L1,/' RKT=',L1,'  FROZ=',L1,
C     &        '  EQL=',L1,'  IONS=',L1,'  SIUNIT=',L1,'  DEBUGF=',L1,
C     &        '  SHKDBG=',L1,'  DETDBG=',L1,'  TRNSPT=',L1)
C99009 FORMAT (/' T,K =',7F11.4)
C99010 FORMAT (/1p,' TRACE=',E9.2,'  S/R=',E13.6,'  H/R=',E13.6,'  U/R=',
C     &        E13.6)
C99011 FORMAT (/' SPECIFIC VOLUME,M**3/KG =',1p,(4E14.7))
C99012 FORMAT (/' Pc,BAR =',7F13.6)
C99013 FORMAT (/' Pc/P =',9F11.4)
C99014 FORMAT (/' SUBSONIC AREA RATIOS =',(5F11.4))
C99015 FORMAT (/' SUPERSONIC AREA RATIOS =',(5F11.4))
C99016 FORMAT (/' NFZ=',i3,1p,'  Mdot/Ac=',e13.6,'  Ac/At=',e13.6)
C99017 FORMAT (/' P,BAR =',7F13.6)
C99018 FORMAT (/' ERROR IN REACTANTS DATASET (INPUT)')
C99019 FORMAT (/' UNABLE TO PROCESS EQUIVALENCE RATIO =',E11.4,'(INPUT)')
C99020 FORMAT (/' TYPE OF PROBLEM NOT SPECIFIED (INPUT)')
C99021 FORMAT (/' ASSIGNED VALUES OF TEMPERATURE ARE MISSING IN prob',
C     &        ' DATASET (INPUT)')
C99022 FORMAT (/' ASSIGNED PRESSURE (OR DENSITY) MISSING IN prob',
C     &        ' DATASET (INPUT)')
C99023 FORMAT (/' WARNING!!  A KEYWORD IS MISSING (INPUT)')
C99024 FORMAT (/' NOTE!! MAXIMUM NUMBER OF ASSIGNED ',A5,' VALUES IS',I3,
C     &        ' (INPUT)',/)
C99025 FORMAT (/' FATAL ERROR IN DATASET (INPUT)')
C      END
C      SUBROUTINE MATRIX
CC***********************************************************************
CC SET UP ITERATION OR DERIVATIVE MATRIX.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,iq,iq2,iq3,isym,j,k,kk,kmat
C      REAL*8 energyl,f,h,ss,sss,term,term1
C      SAVE energyl,f,h,i,iq,iq2,iq3,isym,j,k,kk,kmat,ss,sss,term,term1
CC
C      iq = Nlm + Npr
C      Iq1 = iq + 1
C      iq2 = Iq1 + 1
C      iq3 = iq2 + 1
C      kmat = iq3
C      IF ( .NOT.Convg.AND.Tp ) kmat = iq2
C      Imat = kmat - 1
CC CLEAR MATRIX STORAGES TO ZERO
C      DO i = 1,Imat
C        DO k = 1,kmat
C          G(i,k) = 0.0D0
C        ENDDO
C      ENDDO
C      G(iq2,Iq1) = 0.D0
C      sss = 0.D0
C      Hsum(Npt) = 0.D0
CC BEGIN SET-UP OF ITERATION OR DERIVATIVE MATRIX
C      DO j = 1,Ng
C        Mu(j) = H0(j) - S(j) + Enln(j) + Tm
C        IF ( En(j,Npt).NE.0.D0 ) THEN
C          h = H0(j)*En(j,Npt)
C          f = Mu(j)*En(j,Npt)
C          ss = h - f
C          term1 = h
C          IF ( kmat.EQ.iq2 ) term1 = f
C          DO i = 1,Nlm
C            IF ( A(i,j).NE.0. ) THEN
C              term = A(i,j)*En(j,Npt)
C              DO k = i,Nlm
C                G(i,k) = G(i,k) + A(k,j)*term
C              ENDDO
C              G(i,Iq1) = G(i,Iq1) + term
C              G(i,iq2) = G(i,iq2) + A(i,j)*term1
C              IF ( .NOT.(Convg.OR.Tp) ) THEN
C                G(i,iq3) = G(i,iq3) + A(i,j)*f
C                IF ( Sp ) G(iq2,i) = G(iq2,i) + A(i,j)*ss
C              ENDIF
C            ENDIF
C          ENDDO
C          IF ( kmat.NE.iq2 ) THEN
C            IF ( Convg.OR.Hp ) THEN
C              G(iq2,iq2) = G(iq2,iq2) + H0(j)*h
C              IF ( .NOT.Convg ) THEN
C                G(iq2,iq3) = G(iq2,iq3) + H0(j)*f
C                G(Iq1,iq3) = G(Iq1,iq3) + f
C              ENDIF
C            ELSE
C              G(iq2,Iq1) = G(iq2,Iq1) + ss
C              G(iq2,iq2) = G(iq2,iq2) + H0(j)*ss
C              G(iq2,iq3) = G(iq2,iq3) + Mu(j)*ss
C              G(Iq1,iq3) = G(Iq1,iq3) + f
C            ENDIF
C          ENDIF
C          G(Iq1,iq2) = G(Iq1,iq2) + term1
C        ENDIF
C      ENDDO
CC CONDENSED SPECIES
C      IF ( Npr.NE.0 ) THEN
C        DO k = 1,Npr
C          j = Jcond(k)
C          kk = Nlm + k
C          Mu(j) = H0(j) - S(j)
C          DO i = 1,Nlm
C            G(i,kk) = A(i,j)
C            G(i,kmat) = G(i,kmat) - A(i,j)*En(j,Npt)
C          ENDDO
C          G(kk,iq2) = H0(j)
C          G(kk,kmat) = Mu(j)
C          Hsum(Npt) = Hsum(Npt) + H0(j)*En(j,Npt)
C          IF ( Sp ) THEN
C            sss = sss + S(j)*En(j,Npt)
C            G(iq2,kk) = S(j)
C          ENDIF
C        ENDDO
C      ENDIF
C      sss = sss + G(iq2,Iq1)
C      Hsum(Npt) = Hsum(Npt) + G(Iq1,iq2)
C      G(Iq1,Iq1) = Sumn - Enn
CC REFLECT SYMMETRIC PORTIONS OF THE MATRIX
C      isym = Iq1
C      IF ( Hp.OR.Convg ) isym = iq2
C      DO i = 1,isym
CCDIR$ IVDEP
C        DO j = i,isym
C          G(j,i) = G(i,j)
C        ENDDO
C      ENDDO
CC COMPLETE THE RIGHT HAND SIDE
C      IF ( .NOT.Convg ) THEN
C        DO i = 1,Nlm
C          G(i,kmat) = G(i,kmat) + B0(i) - G(i,Iq1)
C        ENDDO
C        G(Iq1,kmat) = G(Iq1,kmat) + Enn - Sumn
CC COMPLETE ENERGY ROW AND TEMPERATURE COLUMN
C        IF ( kmat.NE.iq2 ) THEN
C          IF ( Sp ) energyl = S0 + Enn - Sumn - sss
C          IF ( Hp ) energyl = Hsub0/Tt - Hsum(Npt)
C          G(iq2,iq3) = G(iq2,iq3) + energyl
C          G(iq2,iq2) = G(iq2,iq2) + Cpsum
C        ENDIF
C      ELSE
C        IF ( Pderiv ) THEN
CC PDERIV = .TRUE.-- SET UP MATRIX TO SOLVE FOR DLVPT
C          G(Iq1,iq2) = Enn
C          DO i = 1,iq
C            G(i,iq2) = G(i,Iq1)
C          ENDDO
C        ENDIF
C        G(iq2,iq2) = G(iq2,iq2) + Cpsum
C      ENDIF
C      IF ( Vol.AND..NOT.Convg ) THEN
CC CONSTANT VOLUME MATRIX
C        IF ( kmat.EQ.iq2 ) THEN
C          DO i = 1,iq
C            G(i,Iq1) = G(i,iq2)
C          ENDDO
C        ELSE
CCDIR$ IVDEP
C          DO i = 1,iq
C            G(Iq1,i) = G(iq2,i) - G(Iq1,i)
C            G(i,Iq1) = G(i,iq2) - G(i,Iq1)
C            G(i,iq2) = G(i,iq3)
C          ENDDO
C          G(Iq1,Iq1) = G(iq2,iq2) - G(Iq1,iq2) - G(iq2,Iq1)
C          G(Iq1,iq2) = G(iq2,iq3) - G(Iq1,iq3)
C          IF ( Hp ) G(Iq1,iq2) = G(Iq1,iq2) + Enn
C        ENDIF
C        kmat = Imat
C        Imat = Imat - 1
C      ENDIF
C      END
C      SUBROUTINE NEWOF
CC***********************************************************************
CC CALCULATE NEW VALUES OF B0 AND HSUB0 FOR NEW OF RATIO
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,j
C      REAL*8 assval,bigb,bratio,dbi,smalb,tem,v1,v2
C      REAL*8 DABS,DLOG
C      SAVE assval,bigb,bratio,dbi,i,j,smalb,tem,v1,v2
CC
C      IF ( .NOT.Short ) WRITE (IOOUT,99001) Oxfl
C      Eqrat = 0.
C      tem = Oxfl + 1.
C      v2 = (Oxfl*Vmin(1)+Vmin(2))/tem
C      v1 = (Oxfl*Vpls(1)+Vpls(2))/tem
C      IF ( v2.NE.0. ) Eqrat = DABS(v1/v2)
C      DO i = 1,Nlm
C        B0(i) = (Oxfl*B0p(i,1)+B0p(i,2))/tem
C        dbi = DABS(B0(i))
C        IF ( i.EQ.1 ) THEN
C          bigb = dbi
C          smalb = dbi
C        ELSEIF ( dbi.NE.0. ) THEN
C          IF ( dbi.LT.smalb ) smalb = dbi
C          IF ( dbi.GT.bigb ) bigb = dbi
C        ENDIF
C      ENDDO
C      Bcheck = bigb*.000001D0
CC CALCUALTE MOLECULAR WEIGHT OF TOTAL REACTANT, WMIX.
C      IF ( Am(1).NE.0.0.AND.Am(2).NE.0.0 ) THEN
C        Wmix = (Oxfl+1.)*Am(1)*Am(2)/(Am(1)+Oxfl*Am(2))
C      ELSE
C        Wmix = Am(2)
C        IF ( Am(2).EQ.0.0 ) Wmix = Am(1)
C      ENDIF
C      Npt = 1
CC IF ASSIGNED U OR H NOT GIVEN IN PROB DATA, INITIAL HSUB0 = 1.D30
C      IF ( Size.EQ.0. ) assval = Hsub0
C      IF ( assval.GE.1.D30 ) Hsub0 = (Oxfl*Hpp(1)+Hpp(2))/tem
CC NOTE THAT "BRATIO" IS "BRATIO" IN SEC 3.2 IN RP-1311.
C      bratio = smalb/bigb
C      Size = 18.420681D0
C      IF ( bratio.LT.1.D-5 ) Size = DLOG(1000.D0/bratio)
C      Jsol = 0
C      Jliq = 0
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99002)
C        IF ( Vol ) WRITE (IOOUT,99003)
C        IF ( .NOT.Vol ) WRITE (IOOUT,99004)
C        WRITE (IOOUT,99005) Hpp(2),Hpp(1),Hsub0
C        WRITE (IOOUT,99006)
C      ENDIF
C      DO i = 1,Nlm
C        j = Jcm(i)
C        IF ( .NOT.Short ) WRITE (IOOUT,99007) Prod(j),B0p(i,2),B0p(i,1),
C     &                           B0(i)
C      ENDDO
C      RETURN
C99001 FORMAT (/' O/F = ',F10.6)
C99002 FORMAT (/,23X,'EFFECTIVE FUEL',5X,'EFFECTIVE OXIDANT',8X,
C     &        'MIXTURE')
C99003 FORMAT (' INTERNAL ENERGY',11X,'u(2)/R',14X,'u(1)/R',14X,'u0/R')
C99004 FORMAT (' ENTHALPY',18X,'h(2)/R',14X,'h(1)/R',15X,'h0/R')
C99005 FORMAT (' (KG-MOL)(K)/KG',4X,E18.8,2E20.8)
C99006 FORMAT (/' KG-FORM.WT./KG',13X,'bi(2)',15X,'bi(1)',15X,'b0i')
C99007 FORMAT (1X,A16,3E20.8)
C      END
C      SUBROUTINE OUT1
CC***********************************************************************
CC OUT1 WRITES REACTANT AND FUEL-OXIDANT RATIO INFORMATION.
CC ENTRY OUT2 WRITES THERMODYNAMIC PROPERTIES.
CC ENTRY OUT3 WRITES MOLE FRACTIONS.
CC ENTRY OUT4 WRITES TRANSPORT PROPERTIES.
CC
CC NOTE - ROCKET, SHOCK, AND DETON PROBLEMS HAVE ADDITIONAL OUTPUT.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*15 fc,fgi,fh,fp,frh,fs,fu
C      CHARACTER*4 mamo
C      INTEGER i,im,ione,j,k,kin,m,mcond,mcondf,mcp,mdvp,mdvt,meq,mfa,
C     &        mg,mgam,mh,mie,mm,mmw,mof,mp,mpf,mph,mpn,mpnf,mrho,ms,
C     &        mson,mt,mvis,mxx(24),n,notuse
C      INTEGER INDEX
C      LOGICAL kok
C      REAL*8 pfactor,pfuel,phi,rho,tem,tra,vnum
C      SAVE fc,fgi,fh,fp,frh,fs,fu,i,im,ione,j,k,kin,kok,m,
C     &  mamo,mcond,mcondf,mcp,mdvp,mdvt,meq,mfa,mg,mgam,mh,mie,mm,mmw,
C     &  mof,mp,mpf,mph,mpn,mpnf,mrho,ms,mson,mt,mvis,mxx,n,notuse,
C     &  pfactor,pfuel,phi,rho,tem,tra,vnum
CC
C      EQUIVALENCE (mxx(1),mp)
C      EQUIVALENCE (mxx(2),mt)
C      EQUIVALENCE (mxx(3),mrho)
C      EQUIVALENCE (mxx(4),mh)
C      EQUIVALENCE (mxx(5),mie)
C      EQUIVALENCE (mxx(6),mg)
C      EQUIVALENCE (mxx(7),ms)
C      EQUIVALENCE (mxx(8),mm)
C      EQUIVALENCE (mxx(9),mcp)
C      EQUIVALENCE (mxx(10),mgam)
C      EQUIVALENCE (mxx(11),mson)
C      EQUIVALENCE (mxx(12),mcond)
C      EQUIVALENCE (mxx(13),mvis)
C      EQUIVALENCE (mxx(14),mpn)
C      EQUIVALENCE (mxx(15),mpf)
C      EQUIVALENCE (mxx(16),mof)
C      EQUIVALENCE (mxx(17),mph)
C      EQUIVALENCE (mxx(18),meq)
C      EQUIVALENCE (mxx(19),mfa)
C      EQUIVALENCE (mxx(20),mmw)
C      EQUIVALENCE (mxx(21),mdvt)
C      EQUIVALENCE (mxx(22),mdvp)
C      EQUIVALENCE (mxx(23),mcondf)
C      EQUIVALENCE (mxx(24),mpnf)
C      WRITE (IOOUT,99001) Case
C      IF ( Moles ) THEN
C        WRITE (IOOUT,99002) '   MOLES   '
C        IF ( .NOT.Siunit ) WRITE (IOOUT,99003)
C        IF ( Siunit ) WRITE (IOOUT,99004)
C      ELSE
C        WRITE (IOOUT,99002) 'WT FRACTION'
C        IF ( .NOT.Siunit ) WRITE (IOOUT,99005)
C        IF ( Siunit ) WRITE (IOOUT,99006)
C      ENDIF
C      DO n = 1,Nreac
C        WRITE (IOOUT,99007) Fox(n),Rname(n),Pecwt(n),Enth(n)*R,Rtemp(n)
C      ENDDO
C      phi = 0.
C      tem = (Vpls(1)+Vmin(1))*Oxfl
C      IF ( ABS(tem).GE.1.D-3 ) phi = -(Vmin(2)+Vpls(2))/tem
C      IF ( Fox(1).EQ.'NAME' ) THEN
C        pfuel = 0.
C      ELSE
C        pfuel = 100.D0/(1.D0+Oxfl)
C      ENDIF
C      IF ( Rh(1).NE.0..OR.Rh(2).NE.0. ) THEN
C        IF ( Rh(1).EQ.0..OR.Rh(2).EQ.0. ) THEN
C          rho = MAX(Rh(1),Rh(2))
C        ELSE
C          rho = (Oxfl+1.)*Rh(1)*Rh(2)/(Rh(1)+Oxfl*Rh(2))
C        ENDIF
C        IF ( Siunit ) THEN
C          rho = rho*1000.D0
C          WRITE (IOOUT,99021) rho
C        ELSE
C          WRITE (IOOUT,99022) rho
C        ENDIF
C      ENDIF
C      WRITE (IOOUT,99008) Oxfl,pfuel,Eqrat,phi
C      RETURN
CC***********************************************************************
C      ENTRY OUT2
C      ione = 0
C      IF ( Rkt.AND..NOT.Page1 ) THEN
C        ione = 2
C        IF ( Iopt.NE.0 ) ione = 3
C      ENDIF
CC SET MXX ARRAY FOR PLOTTING PARAMETERS
C      DO i = 1,24
C        mxx(i) = 0
C      ENDDO
C      DO 100 i = 1,Nplt
C        IF ( INDEX(Pltvar(i)(2:),'1').EQ.0 ) THEN
C          IF ( INDEX(Pltvar(i)(1:),'dlnt').NE.0 ) THEN
C            mdvt = i
C          ELSEIF ( INDEX(Pltvar(i)(1:),'dlnp').NE.0 ) THEN
C            mdvp = i
C          ELSEIF ( Pltvar(i)(:4).EQ.'pran' ) THEN
C            IF ( INDEX(Pltvar(i)(3:),'fz').NE.0 .OR.
C     &           INDEX(Pltvar(i)(3:),'fr').NE.0 ) THEN
C              mpnf = i
C            ELSE
C              mpn = i
C            ENDIF
C          ELSEIF ( Pltvar(i)(:4).EQ.'cond' ) THEN
C            IF ( INDEX(Pltvar(i)(3:),'fz').NE.0 .OR.
C     &           INDEX(Pltvar(i)(3:),'fr').NE.0 ) THEN
C              mcondf = i
C            ELSE
C              mcond = i
C            ENDIF
C          ELSEIF ( Pltvar(i)(:3).EQ.'phi' ) THEN
C            mph = i
C          ELSEIF ( Pltvar(i)(:2).EQ.'p ' ) THEN
C            mp = i
C          ELSEIF ( Pltvar(i)(:1).EQ.'t' ) THEN
C            mt = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'rho' ) THEN
C            mrho = i
C          ELSEIF ( Pltvar(i)(:1).EQ.'h' ) THEN
C            mh = i
C          ELSEIF ( Pltvar(i)(:1).EQ.'u' ) THEN
C            mie = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'gam' ) THEN
C            mgam = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'son' ) THEN
C            mson = i
C          ELSEIF ( Pltvar(i)(:2).EQ.'g ' ) THEN
C            mg = i
C          ELSEIF ( Pltvar(i)(:2).EQ.'s ' ) THEN
C            ms = i
C          ELSEIF ( Pltvar(i)(:1).EQ.'m'.AND.Pltvar(i)(:2).NE.'ma' ) THEN
C            IF ( .NOT.Gonly.AND.Pltvar(i)(:2).EQ.'mw' ) THEN
C              mmw = i
C            ELSE
C              mm = i
C            ENDIF
C          ELSEIF ( Pltvar(i)(:2).EQ.'cp' ) THEN
C            mcp = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'vis' ) THEN
C            mvis = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'o/f' ) THEN
C            mof = i
C          ELSEIF ( Pltvar(i)(:2).EQ.'%f' ) THEN
C            mpf = i
C          ELSEIF ( Pltvar(i)(:3).EQ.'f/a' ) THEN
C            mfa = i
C          ELSEIF ( Pltvar(i)(:1).EQ.'r' ) THEN
C            meq = i
C          ENDIF
C        ENDIF
C 100  CONTINUE
C      DO i = Iplt + 1,Iplt + Npt
C        IF ( mof.GT.0 ) Pltout(i,mof) = Oxfl
C        IF ( mpf.GT.0 ) Pltout(i,mpf) = pfuel
C        IF ( mph.GT.0 ) Pltout(i,mph) = phi
C        IF ( mfa.GT.0 ) Pltout(i,mfa) = 1.D0/Oxfl
C        IF ( meq.GT.0 ) Pltout(i,meq) = Eqrat
C      ENDDO
C      IF ( Siunit ) THEN
C        pfactor = 1.D0
C        fp = 'P, BAR'
C        vnum = 1.D05
C        frh = 'RHO, KG/CU M'
C        fh = 'H, KJ/KG'
C        fu = 'U, KJ/KG'
C        fgi = 'G, KJ/KG'
C        fs = 'S, KJ/(KG)(K)'
C        fc = 'Cp, KJ/(KG)(K)'
C      ELSE
C        pfactor = 1.D0/1.01325D0
C        fp = 'P, ATM'
C        vnum = 100.D0
C        frh = 'RHO, G/CC'
C        fh = 'H, CAL/G'
C        fu = 'U, CAL/G'
C        fgi = 'G, CAL/G'
C        fs = 'S, CAL/(G)(K)'
C        fc = 'Cp, CAL/(G)(K)'
C      ENDIF
C      Fmt(4) = Fmt(6)
CC PRESSURE
C      CALL VARFMT(Ppp)
C      DO i = 1,Npt
C        X(i) = Ppp(i)*pfactor
C        IF ( Nplt.NE.0.AND.i.GT.ione ) THEN
C          IF ( mp.GT.0 ) Pltout(i+Iplt-ione,mp) = X(i)
C          IF ( mt.GT.0 ) Pltout(i+Iplt-ione,mt) = Ttt(i)
C        ENDIF
C      ENDDO
C      Fmt(7) = '4,' ! Bu satırı ben yazdım.
C      WRITE (IOOUT,Fmt) fp,(X(j),j=1,Npt)
CC TEMPERATURE
C      Fmt(4) = '13'
C      Fmt(5) = ' '
C      Fmt(7) = '3,' ! Bu satırı ben değiştirdim.
C      WRITE (IOOUT,Fmt) 'T, K            ',(Ttt(j),j=1,Npt)
CC DENSITY
C      DO i = 1,Npt
C        IF ( Vlm(i).NE.0. ) X(i) = vnum/Vlm(i)
C        IF ( Nplt.NE.0.AND.i.GT.ione.AND.mrho.GT.0 )
C     &       Pltout(i+Iplt-ione,mrho) = X(i)
C      ENDDO
C      CALL EFMT(Fmt(4),frh,X)
CC ENTHALPY
C      DO i = 1,Npt
C        X(i) = Hsum(i)*R
C        IF ( Nplt.NE.0.AND.i.GT.ione.AND.mh.GT.0 )
C     &       Pltout(i+Iplt-ione,mh) = X(i)
C      ENDDO
C      Fmt(4) = Fmt(6)
C      CALL VARFMT(X)
C      WRITE (IOOUT,Fmt) fh,(X(j),j=1,Npt)
CC INTERNAL ENERGY
C      DO i = 1,Npt
C        X(i) = (Hsum(i)-Ppp(i)*Vlm(i)/Rr)*R
C        IF ( Nplt.NE.0.AND.i.GT.ione.AND.mie.GT.0 )
C     &       Pltout(i+Iplt-ione,mie) = X(i)
C      ENDDO
C      CALL VARFMT(X)
C      WRITE (IOOUT,Fmt) fu,(X(j),j=1,Npt)
CC GIBBS ENERGY
C      DO i = 1,Npt
C        X(i) = (Hsum(i)-Ttt(i)*Ssum(i))*R
C        IF ( Nplt.NE.0.AND.i.GT.ione ) THEN
C          IF ( mg.GT.0 ) Pltout(i+Iplt-ione,mg) = X(i)
C          IF ( mm.GT.0 ) Pltout(i+Iplt-ione,mm) = Wm(i)
C          IF ( mmw.GT.0 ) Pltout(i+Iplt-ione,mmw) = 1.D0/Totn(i)
C          IF ( ms.GT.0 ) Pltout(i+Iplt-ione,ms) = Ssum(i)*R
C          IF ( mcp.GT.0 ) Pltout(i+Iplt-ione,mcp) = Cpr(i)*R
C          IF ( mgam.GT.0 ) Pltout(i+Iplt-ione,mgam) = Gammas(i)
C          IF ( mdvt.GT.0 ) Pltout(i+Iplt-ione,mdvt) = Dlvtp(i)
C          IF ( mdvp.GT.0 ) Pltout(i+Iplt-ione,mdvp) = Dlvpt(i)
C        ENDIF
C      ENDDO
C      CALL VARFMT(X)
CC      Fmt(7) = '2,' ! Bu satırı ben yazdım.
C      WRITE (IOOUT,Fmt) fgi,(X(j),j=1,Npt)
CC ENTROPY
C      Fmt(4) = '13'
C      Fmt(5) = ' '
C      Fmt(7) = '5,' ! Bu satırı ben değiştirdim.
C      WRITE (IOOUT,Fmt) fs,(Ssum(j)*R,j=1,Npt)
C      WRITE (IOOUT,99009)
CC MOLECULAR WEIGHT
C      Fmt(7) = '4,' ! Bu satırı ben değiştirdim.
C      WRITE (IOOUT,Fmt) 'M, (1/n)        ',(Wm(j),j=1,Npt)
C      IF ( .NOT.Gonly ) WRITE (IOOUT,Fmt) 'MW, MOL WT      ',
C     &                                (1.D0/Totn(j),j=1,Npt)
CC (DLV/DLP)T
C      Fmt(7) = '5,'
C      IF ( Eql ) WRITE (IOOUT,Fmt) '(dLV/dLP)t      ',(Dlvpt(j),j=1,Npt)
CC (DLV/DLT)P
C      Fmt(7) = '4,'
C      IF ( Eql ) WRITE (IOOUT,Fmt) '(dLV/dLT)p      ',(Dlvtp(j),j=1,Npt)
CC HEAT CAPACITY
C      WRITE (IOOUT,Fmt) fc,(Cpr(j)*R,j=1,Npt)
CC GAMMA(S)
C      Fmt(7) = '4,'
C      WRITE (IOOUT,Fmt) 'GAMMAs          ',(Gammas(j),j=1,Npt)
CC SONIC VELOCITY
C      Fmt(7) = '4,' ! Bu satırı ben değiştirdim.
C      DO i = 1,Npt
C        Sonvel(i) = (Rr*Gammas(i)*Ttt(i)/Wm(i))**.5
C        IF ( Nplt.NE.0.AND.i.GT.ione.AND.mson.GT.0 )
C     &       Pltout(i+Iplt-ione,mson) = Sonvel(i)
C      ENDDO
C      WRITE (IOOUT,Fmt) 'SON VEL,M/SEC   ',(Sonvel(j),j=1,Npt)
C      RETURN
CC***********************************************************************
C      ENTRY OUT3
C      tra = 5.D-6
C      IF ( Trace.NE.0. ) tra = Trace
CC MASS OR MOLE FRACTIONS 
C      IF ( Massf ) THEN
C        mamo = 'MASS'
C      ELSE
C        mamo = 'MOLE'
C      ENDIF
C      IF ( Eql ) THEN
C        WRITE (IOOUT,99010) mamo
C        notuse = 0
C        DO k = 1,Ngc
C          kok = .TRUE.
C          IF ( k.GT.Ng.AND.k.LT.Ngc.AND.Prod(k).EQ.Prod(k+1) ) THEN
C            kok = .FALSE.
C            im = 0
C            GOTO 120
C          ENDIF
C          DO m = 1,Nplt
C            im = 0
C            IF ( Pltvar(m).EQ.Prod(k).OR.'*'//Pltvar(m).EQ.Prod(k) )
C     &           THEN
C              im = m
C              GOTO 120
C            ENDIF
C          ENDDO
C 120      kin = 0
C          DO i = 1,Npt
C            IF ( Massf ) THEN
C              tem = Mw(k)
C            ELSE
C              tem = 1.D0/Totn(i)
C            ENDIF
C            IF ( k.LE.Ng ) THEN
C              X(i) = En(k,i)*tem
C            ELSE
C              IF ( Prod(k).NE.Prod(k-1) ) X(i) = 0.D0
C              IF ( En(k,i).GT.0.D0 ) X(i) = En(k,i)*tem
C            ENDIF
C            IF ( Nplt.NE.0.AND.i.GT.ione.AND.im.GT.0 )
C     &           Pltout(i+Iplt-ione,im) = X(i)
C            IF ( kok.AND.X(i).GE.tra ) kin = 1
C          ENDDO
C          IF ( kin.EQ.1 ) THEN
C            IF ( Trace.EQ.0. ) THEN
C              WRITE (IOOUT,99011) Prod(k),(X(i),i=1,Npt)
C            ELSE
C              CALL EFMT(Fmt(4),Prod(k),X)
C            ENDIF
C            IF ( Prod(k).EQ.Omit(notuse) ) notuse = notuse - 1
C          ELSEIF ( Prod(k).NE.Prod(k-1) ) THEN
C            notuse = notuse + 1
C            Omit(notuse) = Prod(k)
C          ENDIF
C        ENDDO
C      ENDIF
C      WRITE (IOOUT,99012) Tg(4)
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99013) mamo,tra
C        WRITE (IOOUT,99014) (Omit(i),i=1,notuse)
C      ENDIF
C      IF ( .NOT.Moles ) WRITE (IOOUT,99015)
C      GOTO 200
CC***********************************************************************
C      ENTRY OUT4
C      WRITE (IOOUT,99009)
C      WRITE (IOOUT,99016)
C      IF ( Siunit ) THEN
C        WRITE (IOOUT,99018)
C      ELSE
C        WRITE (IOOUT,99017)
C      ENDIF
CC TRANSPORT PROPERTIES
C      Fmt(4) = Fmt(6)
C      IF ( Nplt.GT.0 ) THEN
C        DO i = 1,Npt
C          IF ( i.GT.ione ) THEN
C            IF ( mvis.GT.0 ) Pltout(i+Iplt-ione,mvis) = Vis(i)
C            IF ( mcond.GT.0 ) Pltout(i+Iplt-ione,mcond) = Coneql(i)
C            IF ( mpn.GT.0 ) Pltout(i+Iplt-ione,mpn) = Preql(i)
C            IF ( mcondf.GT.0 ) Pltout(i+Iplt-ione,mcondf) = Confro(i)
C            IF ( mpnf.GT.0 ) Pltout(i+Iplt-ione,mpnf) = Prfro(i)
C          ENDIF
C        ENDDO
C      ENDIF
C      CALL VARFMT(Vis)
C      WRITE (IOOUT,Fmt) 'VISC,MILLIPOISE',(Vis(j),j=1,Npt)
C      Fmt(4) = '13'
C      Fmt(5) = ' '
C      Fmt(7) = '4,'
C      IF ( Eql ) THEN
C        WRITE (IOOUT,99019)
CC SPECIFIC HEAT
C        WRITE (IOOUT,Fmt) fc,(Cpeql(j),j=1,Npt)
CC CONDUCTIVITY
C        WRITE (IOOUT,Fmt) 'CONDUCTIVITY    ',(Coneql(j),j=1,Npt)
CC PRANDTL NUMBER
C        WRITE (IOOUT,Fmt) 'PRANDTL NUMBER  ',(Preql(j),j=1,Npt)
C      ENDIF
C      WRITE (IOOUT,99020)
CC SPECIFIC HEAT
C      WRITE (IOOUT,Fmt) fc,(Cpfro(j),j=1,Npt)
CC CONDUCTIVITY
C      WRITE (IOOUT,Fmt) 'CONDUCTIVITY    ',(Confro(j),j=1,Npt)
CC PRANDTL NUMBER
C      WRITE (IOOUT,Fmt) 'PRANDTL NUMBER  ',(Prfro(j),j=1,Npt)
C 200  RETURN
C99001 FORMAT (' CASE = ',a15)
C99002 FORMAT (/13X,'REACTANT',20x,a11,'      ENERGY',6x,'TEMP')
C99003 FORMAT (57X,' CAL/MOL ',6x,'K')
C99004 FORMAT (57X,'KJ/KG-MOL',6x,'K')
C99005 FORMAT (42X,'(SEE NOTE)      CAL/MOL       K  ')
C99006 FORMAT (42X,'(SEE NOTE)     KJ/KG-MOL      K  ')
C99007 FORMAT (1x,a8,4x,a15,11x,f12.7,f14.3,f11.3)
C99008 FORMAT (/' O/F=',F15.5,2X,'%FUEL=',F10.6,2X,'R,EQ.RATIO=',F9.6,2X,
C     &        'PHI,EQ.RATIO=',F9.6)
C99009 FORMAT ()
C99010 FORMAT (/1x,A4,' FRACTIONS'/)
CC 99011 FORMAT (1x,A15,F9.5,12F9.5)
C99011 FORMAT (' ',A16,E10.5E3,12E11.5E3)
C99012 FORMAT (/'  * THERMODYNAMIC PROPERTIES FITTED TO',F7.0,'K')
C99013 FORMAT (/'    PRODUCTS WHICH WERE CONSIDERED BUT WHOSE ',A4,
C     &        ' FRACTIONS',/'    WERE LESS THAN',1PE13.6,
C     &        ' FOR ALL ASSIGNED CONDITIONS'/)
C99014 FORMAT (5(1x,A15))
C99015 FORMAT (/' NOTE. WEIGHT FRACTION OF FUEL IN TOTAL FUELS AND OF',
C     &        ' OXIDANT IN TOTAL OXIDANTS')
C99016 FORMAT (' TRANSPORT PROPERTIES (GASES ONLY)')
C99017 FORMAT ('   CONDUCTIVITY IN UNITS OF MILLICALORIES/(CM)(K)(SEC)'/)
C99018 FORMAT ('   CONDUCTIVITY IN UNITS OF MILLIWATTS/(CM)(K)'/)
C99019 FORMAT (/'  WITH EQUILIBRIUM REACTIONS'/)
C99020 FORMAT (/'  WITH FROZEN REACTIONS'/)
C99021 FORMAT (/' REACTANT DENSITY=',F8.2,' KG/CU M')
C99022 FORMAT (/' REACTANT DENSITY=',F8.4,' G/CC')
C      END
C      SUBROUTINE REACT
CC***********************************************************************
CC READ AND PROCESS REACTANT RECORDS.  CALLED FROM SUBROUTINE INPUT.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*6 date
C      CHARACTER*2 el(5)
C      CHARACTER*15 sub
C      INTEGER i,icf,ifaz,ifrmla,itot,j,jj,k,kk,kr,l,n,nall,nint,nj,
C     &        ntgas,ntot
C      LOGICAL fuel,rcoefs,wdone(2),hok
C      REAL*8 bb(5),dat(35),dift,eform,pcwt,rcf(9,3),rm,t1,t2
C      REAL*8 DABS,DLOG,t1save,t2save
C      SAVE bb,dat,date,dift,eform,el,fuel,i,icf,ifaz,ifrmla,itot,j,jj,k,
C     &  kk,kr,l,n,nall,nint,nj,ntgas,ntot,pcwt,rcf,rcoefs,rm,sub,t1,t2,
C     &  wdone
CC
C      DO k = 1,2
C        wdone(k) = .FALSE.
C        Wp(k) = 0.
C        Hpp(k) = 0.
C        Vpls(k) = 0.
C        Vmin(k) = 0.
C        Am(k) = 0.
C        Rh(k) = 0.
C        DO j = 1,MAXEL
C          Elmt(j) = ' '
C          B0p(j,k) = 0.
C        ENDDO
C      ENDDO
C      DO i = 1,MAXEL
C        dat(i) = 0.
C      ENDDO
CC IF OXIDANT, KR = 1
CC IF FUEL, KR = 2
C      DO n = 1,Nreac
C        hok = .false.
C        t1save = 20000.d0
C        t2save = 0.d0
C        rcoefs = .TRUE.
C        IF ( Energy(n).EQ.'lib'.OR.Rnum(n,1).EQ.0. ) THEN
C          Tt = Rtemp(n)
C          REWIND IOTHM
C          READ (IOTHM) Tg,ntgas,ntot,nall
C          DO 20 itot = 1,nall
C            IF ( itot.LE.ntot ) THEN
C              icf = 3
C              IF ( itot.GT.ntgas ) icf = 1
C              READ (IOTHM) sub,nint,date,(el(j),bb(j),j=1,5),ifaz,t1,t2,
C     &                     rm,((rcf(i,j),i=1,9),j=1,icf)
C            ELSE
C              READ (IOTHM) sub,nint,date,(el(j),bb(j),j=1,5),ifaz,t1,t2,
C     &                     rm,eform
C              IF ( nint.GT.0 ) READ (IOTHM) ((rcf(i,j),i=1,9),j=1,nint)
C            ENDIF
C            IF ( sub.EQ.Rname(n).OR.sub.EQ.'*'//Rname(n) ) THEN
C              IF ( nint.EQ.0 ) THEN
C                rcoefs = .FALSE.
C                hok = .true.
C                Enth(n) = eform*1000.D0/Rr
C                IF ( Tt.EQ.0 ) THEN
C                  Tt = t1
C                  Rtemp(n) = t1
C                ELSE
C                  dift = DABS(Tt-t1)
C                  IF ( dift.GT.01d0 ) THEN
C                    IF ( dift.GT.10.d0 ) THEN
C                      WRITE (IOOUT,99001) Rname(n),t1,Tt
C                      Nlm = 0
C                      hok = .false.
C                      GOTO 200
C                    ELSE
C                      WRITE (IOOUT,99002) Rname(n),t1,Tt
C                      Tt = t1
C                      Rtemp(n) = t1
C                    ENDIF
C                  ENDIF
C                ENDIF
C              ELSE
C                if (ifaz.LE.0 ) then
C                  t1save = min(t1save,.8d0*tg(1))
C                  t2save = max(t2save,1.2d0*t2)
C                else  
C                  t1save = min(t1save,t1-.001d0)
C                  t2save = max(t2save,t2+.001d0)
C                endif
C                if ( t1save .lt.Tt .and. t2save.gt.Tt ) hok = .true.
C              ENDIF
C              DO j = 1,5
C                IF ( bb(j).EQ.0. ) GOTO 5
C                Nfla(n) = j
C                Ratom(n,j) = el(j)
C                Rnum(n,j) = bb(j)
C              ENDDO
C 5            IF ( Tt.EQ.0. ) THEN
C                IF ( .NOT.Hp ) GOTO 50
C                WRITE (IOOUT,99004) n
C                Nlm = 0
C                GOTO 200
C              ENDIF
C              IF ( rcoefs.and.hok ) THEN
C                Tln = DLOG(Tt)
C                l = 1
C                IF ( ifaz.LE.0 ) THEN
C                  IF ( Tt.GT.Tg(2) ) l = 2
C                  IF ( Tt.GT.Tg(3) ) l = 3
C                ENDIF
C                Enth(n) = (((((rcf(7,l)/5.D0)*Tt+rcf(6,l)/4.D0)*Tt+rcf(5
C     &                    ,l)/3.D0)*Tt+rcf(4,l)/2.D0)*Tt+rcf(3,l))
C     &                    *Tt - rcf(1,l)/Tt + rcf(2,l)*Tln + rcf(8,l)
C                IF ( Vol.AND.ifaz.LE.0 ) Enth(n) = Enth(n) - Tt
C              ENDIF
C              if (hok) GOTO 50
C            ENDIF
C 20       CONTINUE
C          if (.not.hok) then
C            WRITE (IOOUT,99010) Tt,Rname(n),t1save,t2save
C            Energy(n) = ' '
C            Nlm = 0
C            goto 200
C          endif
C        ENDIF
C 50     ifrmla = Nfla(n)
C        IF ( Fox(n)(:1).EQ.'f' ) THEN
C          fuel = .TRUE.
C          kr = 2
C          Fox(n) = 'FUEL'
C        ELSEIF ( Fox(n)(:4).EQ.'name' ) THEN
C          fuel = .TRUE.
C          kr = 2
C          Fox(n) = 'NAME'
C        ELSE
C          kr = 1
C          Fox(n) = 'OXIDANT'
C        ENDIF
C        DO j = 1,MAXEL
C          dat(j) = 0.
C        ENDDO
CC STORE ATOMIC SYMBOLS IN ELMT ARRAY.
CC CALCULATE MOLECULAR WEIGHT.
CC TEMPORARILY STORE ATOMIC VALENCE IN X.
C        rm = 0.D0
C        DO 100 jj = 1,ifrmla
C          DO j = 1,MAXEL
C            nj = j
C            IF ( Elmt(j).EQ.' ' ) GOTO 60
C            IF ( Ratom(n,jj).EQ.Elmt(j) ) GOTO 80
C          ENDDO
C 60       Nlm = nj
C          Elmt(j) = Ratom(n,jj)
C 80       DO kk = 1,100
C            IF ( Symbol(kk).EQ.Ratom(n,jj) ) THEN
C              rm = rm + Rnum(n,jj)*Atmwt(kk)
C              Atwt(j) = Atmwt(kk)
C              X(j) = Valnce(kk)
C              dat(j) = dat(j) + Rnum(n,jj)
C              GOTO 100
C            ENDIF
C          ENDDO
C          WRITE (IOOUT,99005) Ratom(n,jj)
C          Nlm = 0
C          GOTO 200
C 100    CONTINUE
C        IF ( Pecwt(n).LT.0. ) THEN
C          Pecwt(n) = 0.
C          IF ( .NOT.Moles.AND..NOT.wdone(kr) ) THEN
C            wdone(kr) = .TRUE.
C            Pecwt(n) = 100.
C            WRITE (IOOUT,99006) n
C          ELSE
C            WRITE (IOOUT,99007) n
C            Nlm = 0
C            GOTO 200
C          ENDIF
C        ENDIF
CC ADD CONTRIBUTIONS TO WP(K), HPP(K), AM(K), AND B0P(I,K)
C        IF ( Pecwt(n).GT.0. ) wdone(kr) = .TRUE.
C        pcwt = Pecwt(n)
C        IF ( Moles ) pcwt = pcwt*rm
C        Wp(kr) = Wp(kr) + pcwt
C        IF ( rm.LE.0.D0 ) THEN
C          Nlm = 0
C          GOTO 200
C        ELSE
C          Hpp(kr) = Hpp(kr) + Enth(n)*pcwt/rm
C          Am(kr) = Am(kr) + pcwt/rm
C          IF ( Dens(n).NE.0. ) THEN
C            Rh(kr) = Rh(kr) + pcwt/Dens(n)
C          ELSE
C            Rh(1) = 0.
C            Rh(2) = 0.
C          ENDIF
C          DO j = 1,Nlm
C            B0p(j,kr) = dat(j)*pcwt/rm + B0p(j,kr)
C          ENDDO
C          Rmw(n) = rm
C        ENDIF
C      ENDDO
C      IF ( .NOT.fuel ) THEN
CC 100 PERCENT OXIDANT, SWITCH INDICES
C        DO n = 1,Nreac
C          Fox(n) = ' '
C        ENDDO
C        Wp(2) = Wp(1)
C        Wp(1) = 0.
C        Hpp(2) = Hpp(1)
C        Am(2) = Am(1)
C        Am(1) = 0.
C        DO j = 1,Nlm
C          B0p(j,2) = B0p(j,1)
C        ENDDO
C      ENDIF
C      IF ( Nlm.NE.0 ) THEN
CC NORMALIZE HPP(KKR),AM(KR),B0P(I,KR), AND PECWT(N).
CC CALCULATE V+(KR), AND V-(KR)
C        DO kr = 1,2
C          IF ( Wp(kr).NE.0. ) THEN
C            Hpp(kr) = Hpp(kr)/Wp(kr)
C            Am(kr) = Wp(kr)/Am(kr)
C            IF ( Rh(kr).NE.0. ) Rh(kr) = Wp(kr)/Rh(kr)
C            DO j = 1,Nlm
C              B0p(j,kr) = B0p(j,kr)/Wp(kr)
C              IF ( X(j).LT.0. ) Vmin(kr) = Vmin(kr) + B0p(j,kr)*X(j)
C              IF ( X(j).GT.0. ) Vpls(kr) = Vpls(kr) + B0p(j,kr)*X(j)
C            ENDDO
C            IF ( .NOT.Moles ) THEN
C              DO n = 1,Nreac
C                IF ( Fox(n)(:1).NE.'O'.OR.kr.NE.2 ) THEN
C                  IF ( Fox(n)(:1).EQ.'O'.OR.kr.NE.1 ) Pecwt(n)
C     &                 = Pecwt(n)/Wp(kr)
C                ENDIF
C              ENDDO
C            ENDIF
C          ENDIF
C        ENDDO
C        IF ( .NOT.Short ) THEN
C          IF ( Moles ) THEN
C            WRITE (IOOUT,99008) ' MOLES '
C          ELSE
C            WRITE (IOOUT,99008) 'WT.FRAC'
C          ENDIF
C          DO n = 1,Nreac
C            WRITE (IOOUT,99009) Fox(n),Rname(n),Pecwt(n),Enth(n),
C     &           Rtemp(n),Dens(n),(Ratom(n,i),Rnum(n,i),i=1,Nfla(n)) 
C          ENDDO
C        ENDIF
C      ENDIF
C 200  RETURN
C99001 FORMAT (/' REACTANT ',A15,'HAS BEEN DEFINED FOR THE TEMPERATURE', 
C     &  F8.2,'K ONLY.'/' YOUR TEMPERATURE ASSIGNMENT',F8.2,
C     &  ' IS MORE THAN 10 K FROM THIS VALUE. (REACT)')
C99002 FORMAT (/' NOTE! REACTANT ',A15,'HAS BEEN DEFINED FOR ',
C     &  'TEMPERATURE',F8.2,'K ONLY.'/' YOUR TEMPERATURE ASSIGNMENT',
C     &  F8.2,' IS NOT = BUT <10 K FROM THIS VALUE. (REACT)')
C99003 FORMAT (/' NOTE: ',A15,' IS EITHER NOT IN thermo.lib OR THE',
C     &        ' TEMPERATURE ',/,
C     &        ' IS OUT OF RANGE FOR THIS SPECIES (REACT)')
C99004 FORMAT (/' TEMPERATURE MISSING FOR REACTANT NO.',I2,'(REACT)')
C99005 FORMAT (/1x,a2,' NOT FOUND IN BLOCKDATA (REACT)')
C99006 FORMAT (/' WARNING!!  AMOUNT MISSING FOR REACTANT',I3,'.',
C     &        /' PROGRAM SETS WEIGHT PERCENT = 100. (REACT)')
C99007 FORMAT (/' AMOUNT MISSING FOR REACTANT NO.',I2,'(REACT)')
C99008 FORMAT (/4x,'REACTANT',10x,A7,3X,'(ENERGY/R),K',3X,
C     &        'TEMP,K  DENSITY'/,8x,'EXPLODED FORMULA')
C99009 FORMAT (1x,a1,': ',a15,f10.6,e15.6,f9.2,f8.4,/8x,5(2x,a2,f8.5))
C99010 FORMAT (/' YOUR ASSIGNED TEMPERATURE',F8.2,'K FOR ',A15,/,
C     & 'IS OUTSIDE ITS TEMPERATURE RANGE',F8.2,' TO',F9.2,'K (REACT)')
C      END
C      SUBROUTINE RKTOUT
CC***********************************************************************
CC SPECIAL OUTPUT FOR ROCKET PROBLEMS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*4 exit(11)
C      CHARACTER*15 fi,fiv,fr,z(4)
C      INTEGER i,i23,i46,i57,i68,i79,ione,ixfr,ixfz,j,k,line,ln,mae,mcf,
C     &        misp,mivac,mmach,mppf,mppj,mxx(8),nex
C      INTEGER INDEX
C      REAL*8 agv,aw,gc,tem,tra,vaci(NCOL),ww
C      SAVE agv,aw,fi,fiv,fr,gc,i,i23,i46,i57,i68,i79,ione,ixfr,ixfz,j,k,
C     &  line,ln,mae,mcf,misp,mivac,mmach,mppf,mppj,mxx,nex,tem,tra,vaci,
C     &  ww,z
CC
C      EQUIVALENCE (mxx(1),mppf)
C      EQUIVALENCE (mxx(2),mppj)
C      EQUIVALENCE (mxx(3),mmach)
C      EQUIVALENCE (mxx(4),mae)
C      EQUIVALENCE (mxx(5),mcf)
C      EQUIVALENCE (mxx(6),mivac)
C      EQUIVALENCE (mxx(7),misp)
C      DATA exit/11*'EXIT'/
C      IF ( .NOT.Eql ) THEN
C        WRITE (IOOUT,99004)
C        IF ( Nfz.GT.1 ) WRITE (IOOUT,99005) Nfz
C      ELSE
C        WRITE (IOOUT,99001)
C        IF ( Iopt.NE.0 ) WRITE (IOOUT,99002)
C        IF ( Iopt.EQ.0 ) WRITE (IOOUT,99003)
C      ENDIF
C      IF ( Ttt(1).EQ.T(It) ) WRITE (IOOUT,99006)
C      tem = Ppp(1)*14.696006D0/1.01325D0
C      WRITE (IOOUT,99009) 'Pin',tem
C      i23 = 2
C      IF ( Iopt.GT.0 ) THEN
C        IF ( Iopt.EQ.1 ) WRITE (IOOUT,99007) Subar(1),App(2)
C        IF ( Iopt.EQ.2 ) WRITE (IOOUT,99008) Ma,App(2)
C        i23 = 3
C      ENDIF
C      CALL OUT1
C      Fmt(4) = Fmt(6)
C      nex = Npt - 2
C      IF ( Page1 ) THEN
C        ione = 0
C        i46 = 4
C        i57 = 5
C        i68 = 6
C        i79 = 7
C      ELSE
C        ione = i23
C      ENDIF
CC PRESSURE RATIOS
C      IF ( Iopt.EQ.0 ) THEN
C        WRITE (IOOUT,99011) (exit(i),i=1,nex)
C        CALL VARFMT(App)
C        WRITE (IOOUT,Fmt) 'Pinf/P         ',(App(j),j=1,Npt)
C      ELSE
C        nex = nex - 1
C        WRITE (IOOUT,99010) (exit(i),i=1,nex)
C        X(1) = 1.D0
C        DO i = 2,Npt
C          X(i) = Ppp(1)/Ppp(i)
C        ENDDO
C        CALL VARFMT(X)
C        WRITE (IOOUT,Fmt) 'Pinj/P         ',(X(i),i=1,Npt)
C      ENDIF
C      CALL OUT2
C      DO i = 1,8
C        mxx(i) = 0
C      ENDDO
C      DO 100 i = 1,Nplt
C        ixfz = INDEX(Pltvar(i)(2:),'fz')
C        ixfr = INDEX(Pltvar(i)(2:),'fr')
C        IF ( ixfz.NE.0.OR.ixfr.NE.0 ) THEN
C          IF ( Eql ) GOTO 100
C        ELSEIF ( .NOT.Eql ) THEN
C          GOTO 100
C        ENDIF
C        IF ( Pltvar(i)(:4).EQ.'pi/p'.OR.Pltvar(i)(:3).EQ.'pip' ) THEN
C          IF ( Iopt.EQ.0 ) mppf = i
C          IF ( Iopt.NE.0 ) mppj = i
C        ELSEIF ( Pltvar(i)(:4).EQ.'mach' ) THEN
C          mmach = i
C        ELSEIF ( Pltvar(i)(:2).EQ.'ae' ) THEN
C          mae = i
C        ELSEIF ( Pltvar(i)(:2).EQ.'cf' ) THEN
C          mcf = i
C        ELSEIF ( Pltvar(i)(:4).EQ.'ivac' ) THEN
C          mivac = i
C        ELSEIF ( Pltvar(i)(:3).EQ.'isp' ) THEN
C          misp = i
C        ENDIF
C 100  CONTINUE
C      IF ( Siunit ) THEN
C        agv = 1.
C        gc = 1.
C        fr = 'CSTAR, M/SEC'
C        fiv = 'Ivac, M/SEC'
C        fi = 'Isp, M/SEC'
C      ELSE
C        gc = 32.174
C        agv = 9.80665
C        fr = 'CSTAR, FT/SEC'
C        fiv = 'Ivac,LB-SEC/LB'
C        fi = 'Isp, LB-SEC/LB'
C      ENDIF
C      DO k = 2,Npt
C        Spim(k) = (2.*Rr*(Hsum(1)-Hsum(k)))**.5/agv
CC AW IS THE LEFT SIDE OF EQ.(6.12) IN RP-1311,PT I.
C        aw = Rr*Ttt(k)/(Ppp(k)*Wm(k)*Spim(k)*agv**2)
C        IF ( k.EQ.i23 ) THEN
C          IF ( Iopt.EQ.0 ) Cstr = gc*Ppp(1)*aw
C          IF ( Iopt.NE.0 ) Cstr = gc*Ppp(1)/App(2)*aw
C        ENDIF
C        vaci(k) = Spim(k) + Ppp(k)*aw
C        Vmoc(k) = 0.
C        IF ( Sonvel(k).NE.0. ) Vmoc(k) = Spim(k)*agv/Sonvel(k)
C      ENDDO
CC MACH NUMBER
C      Vmoc(1) = 0.
C      IF ( Gammas(i23).EQ.0. ) Vmoc(i23) = 0.
C      Fmt(7) = '3,'
C      WRITE (IOOUT,Fmt) 'MACH NUMBER    ',(Vmoc(j),j=1,Npt)
C      IF ( Trnspt ) CALL OUT4
C      WRITE (IOOUT,99013)
CC AREA RATIO
C      Fmt(4) = '9x,'
C      Fmt(i46) = '9x,'
C      CALL VARFMT(Aeat)
C      Fmt(5) = ' '
C      Fmt(i57) = ' '
C      WRITE (IOOUT,Fmt) 'Ae/At          ',(Aeat(j),j=2,Npt)
CC C*
C      Fmt(i57) = '13'
C      Fmt(i68) = Fmt(i68+2)
C      Fmt(i79) = '1,'
C      WRITE (IOOUT,Fmt) fr,(Cstr,j=2,Npt)
CC CF - THRUST COEFICIENT
C      Fmt(i79) = '4,'
C      DO i = 2,Npt
C        X(i) = gc*Spim(i)/Cstr
C      ENDDO
C      WRITE (IOOUT,Fmt) 'CF             ',(X(j),j=2,Npt)
CC VACUUM IMPULSE
C      Fmt(i57) = '13'
C      Fmt(i79) = '1,'
C      WRITE (IOOUT,Fmt) fiv,(vaci(j),j=2,Npt)
CC SPECIFIC IMPULSE
C      WRITE (IOOUT,Fmt) fi,(Spim(j),j=2,Npt)
C      IF ( Nplt.GT.0 ) THEN
C        Spim(1) = 0
C        Aeat(1) = 0
C        Vmoc(1) = 0
C        vaci(1) = 0
C        X(1) = 0
C        Spim(1) = 0
C        DO i = ione + 1,Npt
C          IF ( mppj.GT.0 ) Pltout(i+Iplt-ione,mppj) = Ppp(1)/Ppp(i)
C          IF ( mppf.GT.0 ) Pltout(i+Iplt-ione,mppf) = App(i)
C          IF ( mmach.GT.0 ) Pltout(i+Iplt-ione,mmach) = Vmoc(i)
C          IF ( mae.GT.0 ) Pltout(i+Iplt-ione,mae) = Aeat(i)
C          IF ( mcf.GT.0 ) Pltout(i+Iplt-ione,mcf) = X(i)
C          IF ( mivac.GT.0 ) Pltout(i+Iplt-ione,mivac) = vaci(i)
C          IF ( misp.GT.0 ) Pltout(i+Iplt-ione,misp) = Spim(i)
C        ENDDO
C      ENDIF
C      WRITE (IOOUT,99012)
C      Fmt(4) = ' '
C      Fmt(5) = '13'
C      Fmt(7) = '5,'
C      IF ( Iopt.NE.0 ) THEN
C        Fmt(i46) = Fmt(8)
C        Fmt(i57) = Fmt(9)
C      ENDIF
C      IF ( .NOT.Eql ) THEN
C        IF ( Massf ) THEN
C          WRITE (IOOUT,99014) 'MASS'
C        ELSE
C          WRITE (IOOUT,99014) 'MOLE'
C          ww = 1.D0/Totn(Nfz)
C        ENDIF
CC MOLE (OR MASS) FRACTIONS - FROZEN
C        tra = 5.E-6
C        IF ( Trace.NE.0. ) tra = Trace
C        line = 0
C        DO k = 1,Ngc
C          IF ( Massf ) ww = Mw(k)
C          X(line+1) = En(k,Nfz)*ww
C          IF ( X(line+1).GE.tra ) THEN
C            line = line + 1
C            z(line) = Prod(k)
C          ENDIF
C          IF ( line.EQ.3.OR.k.EQ.Ngc ) THEN
C            IF ( line.EQ.0 ) GOTO 200
C            WRITE (IOOUT,99015) (z(ln),X(ln),ln=1,line)
C            line = 0
C          ENDIF
C        ENDDO
C      ENDIF
C 200  CALL OUT3
C      RETURN
C99001 FORMAT (/////13x,' THEORETICAL ROCKET PERFORMANCE ASSUMING',
C     &        ' EQUILIBRIUM')
C99002 FORMAT (/11x,' COMPOSITION DURING EXPANSION FROM FINITE AREA',
C     &        ' COMBUSTOR')
C99003 FORMAT (/10x,' COMPOSITION DURING EXPANSION FROM INFINITE AREA',
C     &        ' COMBUSTOR')
C99004 FORMAT (/////10x,' THEORETICAL ROCKET PERFORMANCE ASSUMING FROZEN'
C     &        ,' COMPOSITION')
C99005 FORMAT (33X,'AFTER POINT',I2)
C99006 FORMAT (25X,'AT AN ASSIGNED TEMPERATURE  ')
C99007 FORMAT (' Ac/At =',F8.4,6x,'Pinj/Pinf =',F10.6)
C99008 FORMAT (' MDOT/Ac =',F10.3,' (KG/S)/M**2',6x,'Pinj/Pinf =',F10.6)
C99009 FORMAT (/1x,A3,' =',F8.1,' PSIA')
C99010 FORMAT (/,17X,'INJECTOR  COMB END  THROAT',10(5X,A4))
C99011 FORMAT (/17X,'CHAMBER   THROAT',11(5X,A4))
C99012 FORMAT ()
C99013 FORMAT (/' PERFORMANCE PARAMETERS'/)
C99014 FORMAT (1x,A4,' FRACTIONS'/)
C99015 FORMAT (1X,3(A15,F8.5,3X))
C      END
C      SUBROUTINE ROCKET
CC***********************************************************************
CC EXECUTIVE ROUTINE FOR ROCKET PROBLEMS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,i01,i12,iof,iplt1,iplte,ipp,isub,isup1,isupsv,itnum,
C     &        itrot,nar,nipp,niter,nn,npr1,nptth
C      LOGICAL done,seql,thi
C      REAL*8 a1l,acatsv,aeatl,appl,aratio,asq,b1,c1,check,cprf,dd,dh,
C     &       dlnp,dlnpe,dlt,dp,eln,mat,msq,p1,pa,pcpa,pcplt,pinf,pinj,
C     &       pinjas,pjrat,ppa,pr,pracat,prat,pratsv,pvg,test,tmelt,usq
C      REAL*8 DABS,DLOG,DMAX1,DSQRT
C      SAVE acatsv,aeatl,appl,aratio,asq,check,cprf,dd,dh,dlnp,dlnpe,dlt,
C     &  done,dp,eln,i,i01,i12,iof,iplt1,iplte,ipp,isub,isup1,isupsv,
C     &  itnum,itrot,mat,msq,nar,nipp,niter,nn,npr1,nptth,p1,pcpa,pcplt,
C     &  pinf,pinj,pinjas,pjrat,ppa,pr,pracat,prat,pratsv,pvg,seql,test,
C     &  thi,tmelt,usq
CC
C      DATA a1l/ - 1.26505/,b1/1.0257/,c1/ - 1.2318/,pa/1.E05/
C      iplte = Iplt
C      isup1 = 1
C      App(1) = 1.
C      Iopt = 0
C      Npp = Npp + 2
C      nn = Npp
C      i01 = 0
C      i12 = 1
C      nipp = 1
C      nptth = 2
C      IF ( Fac ) THEN
C        Eql = .TRUE.
C        Npp = Npp + 1
C        IF ( Acat.NE.0. ) THEN
C          Iopt = 1
C        ELSEIF ( Ma.NE.0. ) THEN
C          Iopt = 2
C        ELSE
C          WRITE (IOOUT,99001)
C          Tt = 0.
C          GOTO 1400
C        ENDIF
C        i01 = 1
C        i12 = 2
C        nipp = 2
C        nptth = 3
C        DO i = Nsub,1, - 1
C          Subar(i+1) = Subar(i)
C        ENDDO
C        Nsub = Nsub + 1
C        IF ( Iopt.NE.1 ) THEN
C          IF ( Acat.EQ.0. ) Acat = 2.
C        ENDIF
C        Subar(1) = Acat
C      ELSEIF ( .NOT.Eql.AND.Nfz.GT.1.AND.Nsub.GT.0 ) THEN
C        Nsub = 0
C        WRITE (IOOUT,99023)
C      ENDIF
C      nn = nn + Nsub + Nsup
C      IF ( Nfz.GT.2.AND.nn.GT.NCOL-2 ) THEN
C        WRITE (IOOUT,99002) NCOL - 2
C        Nfz = 1
C        Froz = .FALSE.
C      ENDIF
C      seql = Eql
C      iof = 0
C      Tt = Tcest
C      Pp = P(1)
C      App(i12) = 1.
CC LOOP FOR EACH O/F
C 100  It = 1
C      iof = iof + 1
C      Oxfl = Oxf(iof)
C      IF ( T(1).NE.0. ) THEN
C        Tp = .TRUE.
C      ELSE
C        Hp = .TRUE.
C      ENDIF
C      Sp = .FALSE.
C      CALL NEWOF
C      IF ( T(1).NE.0. ) Tt = T(1)
CC LOOP FOR CHAMBER PRESSURES
C 200  DO Ip = 1,Np
C        itnum = 0
C        Area = .FALSE.
C        IF ( T(1).EQ.0. ) Hp = .TRUE.
C        IF ( T(1).NE.0. ) Tp = .TRUE.
C        Sp = .FALSE.
C        Eql = .TRUE.
C        isub = 1
C        Isup = 1
C        Pp = P(Ip)
C        pinf = Pp
C        ipp = 1
C        itrot = 3
C        isupsv = 1
C        niter = 1
C        Page1 = .TRUE.
C        iplt1 = iplte
C        Iplt = iplte
C        done = .FALSE.
CC LOOP FOR OUTPUT COLUMNS
C 250    nar = Npt
C        IF ( Eql ) THEN
C          CALL EQLBRM
C          IF ( Npt.EQ.Nfz ) cprf = Cpsum
C        ELSE
C          CALL FROZEN
C        ENDIF
CC TT = 0 IF NO CONVERGENCE
C        IF ( Tt.NE.0. ) THEN
CC TEST FOR FINITE AREA COMBUSTOR
C          IF ( .NOT.Fac ) GOTO 400
C          pinjas = P(Ip)*pa
C          pinj = pinjas
C          IF ( Npt.LE.2 ) THEN
C            IF ( Npt.EQ.1.AND.Trnspt ) CALL TRANP
C            IF ( Npt.EQ.2 ) pinf = Ppp(2)
C          ENDIF
C          IF ( Npt.NE.1 ) GOTO 400
CC INITIAL ESTIMATE FOR PC (AND ACAT IF NOT ASSIGNED)
C          DO i = 1,4
C            prat = (b1+c1*Acat)/(1.+a1l*Acat)
C            ppa = pinj*prat
C            IF ( Iopt.EQ.1 ) GOTO 260
C            Acat = ppa/(Ma*2350.)
C            IF ( Acat.GE.1. ) THEN
C              pratsv = prat
C              IF ( Debugf ) THEN
C                IF ( i.LE.1 ) WRITE (IOOUT,99004)
C                WRITE (IOOUT,99005) i,ppa,Acat
C              ENDIF
C            ELSE
C              WRITE (IOOUT,99003) Ma
C              Tt = 0.
C              GOTO 1400
C            ENDIF
C          ENDDO
C          Subar(1) = Acat
C 260      Pp = ppa/pa
C          App(1) = Pp/Ppp(1)
C          GOTO 1100
C        ELSE
C          IF ( Npt.LT.1 ) GOTO 1400
C          IF ( .NOT.Area ) GOTO 600
C          Npt = nar - 1
C          Isup = Nsup + 2
C          Isv = 0
C          itnum = 0
C          GOTO 950
C        ENDIF
C 300    Hp = .TRUE.
C        Sp = .FALSE.
C        niter = niter + 1
C        Isv = 0
C        Npt = 2
C        ipp = 2
C        CALL SETEN
C        GOTO 250
C 350    done = .TRUE.
C        App(1) = Ppp(2)/Ppp(1)
C        Area = .FALSE.
C        IF ( Nsub.GT.1 ) isub = 2
C        Isv = 4
C        Npt = 2
C        ipp = MIN(4,Npp)
C        CALL SETEN
C        Cpr(2) = Cpr(4)
C        Dlvpt(2) = Dlvpt(4)
C        Dlvtp(2) = Dlvtp(4)
C        Gammas(2) = Gammas(4)
C        Hsum(2) = Hsum(4)
C        Ppp(2) = Ppp(4)
C        App(2) = Ppp(1)/pinf
C        Ssum(2) = Ssum(4)
C        Totn(2) = Totn(4)
C        Ttt(2) = Ttt(4)
C        Vlm(2) = Vlm(4)
C        Wm(2) = Wm(4)
C        IF ( .NOT.Short ) WRITE (IOOUT,99009)
C        GOTO 600
CC INITIALIZE FOR THROAT
C 400    IF ( ipp.GT.nipp ) THEN
C          usq = 2.*(Hsum(1)-Hsum(Npt))*Rr
C          IF ( ipp.GT.nptth ) GOTO 600
CC THROAT
C          IF ( .NOT.thi ) THEN
C            Vv = Vlm(nptth)
C            pvg = Pp*Vv*Gammas(nptth)
C            IF ( pvg.EQ.0. ) THEN
C              WRITE (IOOUT,99010)
C              GOTO 550
C            ELSE
C              msq = usq/pvg
C              IF ( Debug(1).OR.Debug(2) ) WRITE (IOOUT,99011) usq,pvg
C              dh = DABS(msq-1.D0)
C              IF ( dh.LE.0.4D-4 ) GOTO 550
C              IF ( itrot.GT.0 ) THEN
C                p1 = Pp
C                IF ( Jsol.NE.0 ) THEN
C                  tmelt = Tt
C                  Pp = Pp*(1.D0+msq*Gammas(nptth))/(Gammas(nptth)+1.D0)
C                ELSEIF ( tmelt.EQ.0. ) THEN
C                  Pp = Pp*(1.D0+msq*Gammas(nptth))/(Gammas(nptth)+1.D0)
C                ELSE
C                  WRITE (IOOUT,99012)
C                  dlt = DLOG(tmelt/Tt)
C                  dd = dlt*Cpr(nptth)/(Enn*Dlvtp(nptth))
C                  Pp = Pp*EXP(dd)
C                  App(nptth) = P(Ip)/Pp
C                  IF ( Fac ) App(nptth) = pinf/Pp
C                  IF ( Eql.AND..NOT.Short ) WRITE (IOOUT,99013) 
C     &                            App(nptth)
C                  thi = .TRUE.
C                  GOTO 250
C                ENDIF
C                GOTO 500
C              ELSEIF ( itrot.LT.0 ) THEN
C                IF ( itrot.LT.-19 ) THEN
C                  WRITE (IOOUT,99010)
C                  GOTO 550
C                ELSE
C                  IF ( Npr.NE.npr1 ) GOTO 550
C                  Pp = Pp - dp
C                  GOTO 500
C                ENDIF
C              ELSEIF ( Npr.EQ.npr1 ) THEN
C                WRITE (IOOUT,99010)
C                GOTO 550
C              ELSE
C                dp = DABS(Pp-p1)/20.
C                Pp = DMAX1(Pp,p1)
C                WRITE (IOOUT,99012)
C                Pp = Pp - dp
C                GOTO 500
C              ENDIF
C            ENDIF
C          ELSE
C            Gammas(nptth) = 0.
C            GOTO 550
C          ENDIF
C        ELSE
C          IF ( .NOT.Fac.AND.Trnspt ) CALL TRANP
C          IF ( Npt.EQ.Nfz ) Eql = seql
C          Tp = .FALSE.
C          Hp = .FALSE.
C          Sp = .TRUE.
C          S0 = Ssum(i12)
C        ENDIF
C 450    tmelt = 0.
C        itrot = 3
C        thi = .FALSE.
C        App(nptth) = ((Gammas(i12)+1.)/2.)
C     &               **(Gammas(i12)/(Gammas(i12)-1.))
C        IF ( Eql.AND..NOT.Short ) WRITE (IOOUT,99013) App(nptth)
C        Pp = pinf/App(nptth)
C        Isv = -i12
C        GOTO 1200
C 500    npr1 = Npr
C        App(nptth) = P(Ip)/Pp
C        IF ( Fac ) App(nptth) = pinf/Pp
C        IF ( Eql.AND..NOT.Short ) WRITE (IOOUT,99013) App(nptth)
C        itrot = itrot - 1
C        GOTO 250
C 550    Awt = Enn*Tt/(Pp*usq**.5)
C        pcplt = DLOG(App(nptth))
C 600    Isv = 0
C        Aeat(Npt) = Enn*Ttt(Npt)/(Pp*usq**.5*Awt)
C        IF ( Tt.EQ.0. ) GOTO 1150
C        IF ( Area ) GOTO 750
C        IF ( Trnspt.AND.(.NOT.Fac.OR.done.OR.Npt.GT.2) ) CALL TRANP
C        IF ( Npt.EQ.Nfz ) Eql = seql
C        IF ( Fac ) THEN
C          IF ( Npt.EQ.nptth ) THEN
C            Area = .TRUE.
C            GOTO 750
C          ELSEIF ( Npt.EQ.2.AND.done ) THEN
C            Npt = 3
CC  The following statement was corrected 1/30/2004.  Only fac parameters 
CC    after combustion were affected--generally extra or missing points.
CC  (remove) IF ( ipp.LE.Npp ) ipp = ipp - 1
C            IF ( ipp.LT.Npp.OR.npp.EQ.4 ) ipp = ipp - 1
C          ENDIF
C        ENDIF
C 650    IF ( ipp.LT.Npp ) GOTO 1100
C 700    IF ( Nsub.EQ.i01.AND.Nsup.EQ.0 ) GOTO 1150
C        Area = .TRUE.
CC PCP ESTIMATES FOR AREA RATIOS
C 750    IF ( itnum.EQ.0 ) THEN
C          dlnp = 1.
C          itnum = 1
C          aratio = Subar(isub)
C          IF ( (.NOT.Fac.OR.done).AND.Nsub.LE.i01 ) aratio = Supar(Isup)
C          IF ( .NOT.Eql.AND.Nfz.GE.3 ) THEN
C            IF ( aratio.LE.Aeat(Nfz) ) THEN
C              WRITE (IOOUT,99014) Nfz
C              GOTO 1050
C            ENDIF
C          ENDIF
C          IF (aratio .LT. 1.d0 ) THEN
C            WRITE (IOOUT,99025) 
C            GOTO 1050
C          ENDIF
C          eln = DLOG(aratio)
C          IF ( Fac ) THEN
C            IF ( .NOT.done ) GOTO 800
C          ENDIF
C          IF ( Nsub.LE.i01 ) THEN
C            IF ( Nfz.EQ.ipp ) isupsv = Isup
C            IF ( Supar(Isup).LT.2. ) THEN
C              appl = DSQRT(eln*(1.535d0+3.294d0*eln)) + pcplt
C              GOTO 1100
C            ELSE
C              IF ( Isup.GT.isup1.AND.Supar(Isup-1).GE.2. ) GOTO 850
C              appl = Gammas(nptth) + eln*1.4
C              GOTO 1100
C            ENDIF
C          ENDIF
CC TEST FOR CONVERGENCE ON AREA RATIO.
C        ELSEIF ( Gammas(Npt).GT.0. ) THEN
C          check = .00004
C          IF ( Debug(Npt) ) WRITE (IOOUT,99016) itnum,aratio,Aeat(Npt),
C     &                             App(Npt),dlnp
C          IF ( DABS(Aeat(Npt)-aratio)/aratio.LE.check ) GOTO 900
C          IF ( ABS(dlnp).LT..00004 ) GOTO 900
C          aeatl = DLOG(Aeat(Npt))
C          itnum = itnum + 1
C          IF ( itnum.GT.10 ) THEN
C            WRITE (IOOUT,99017) aratio
C            GOTO 900
C          ELSE
CC IMPROVED PCP ESTIMATES.
C            asq = Gammas(Npt)*Enn*Rr*Tt
C            dlnpe = Gammas(Npt)*usq/(usq-asq)
C            GOTO 850
C          ENDIF
C        ELSE
C          WRITE (IOOUT,99015)
C          Npt = Npt - 1
C          IF ( Nsub.LE.0 ) isup1 = 100
C          IF ( Nsub.LT.0. ) Nsup = Isup - 1
C          IF ( Nsub.GT.0 ) Nsub = isub - 1
C          GOTO 1000
C        ENDIF
C 800    appl = pcplt/(Subar(isub)+(10.587*eln**2+9.454)*eln)
C        IF ( aratio.LT.1.09 ) appl = .9*appl
C        IF ( aratio.GT.10. ) appl = appl/aratio
C        IF ( isub.GT.1.OR.Npt.EQ.NCOL ) GOTO 1100
C        GOTO 1200
C 850    dlnp = dlnpe*eln - dlnpe*aeatl
C        appl = appl + dlnp
C        IF ( itnum.EQ.1 ) GOTO 1100
C        IF ( appl.LT.0. ) appl = .000001
C        App(Npt) = EXP(appl)
C        Pp = pinf/App(Npt)
C        GOTO 250
CC CONVERGENCE HAS BEEN REACHED FOR ASSIGNED AREA RATIO
C 900    Aeat(Npt) = aratio
C        IF ( Fac ) THEN
C          IF ( .NOT.done ) THEN
C            IF ( Iopt.EQ.1 ) THEN
CC OPTION 1 FOR FINITE AREA COMBUSTOR. INPUT IS ASSIGNED INJECTOR
CC PRESSURE AND CONTRACTION RATIO. IMPROVED ESTIMATE FOR PC
C              Area = .FALSE.
C              itnum = 0
C              ppa = Ppp(Npt)*pa
C              pinj = ppa + 1.D05*usq/Vlm(Npt)
C              test = (pinj-pinjas)/pinjas
C              pcpa = pinf*pa
C              IF ( Debugf ) THEN
C                WRITE (IOOUT,99006)
C                WRITE (IOOUT,99007) niter,test,pinjas,pinj,pcpa,ppa,
C     &                          acatsv,Acat
C              ENDIF
C              IF ( ABS(test).LT.0.00002 ) GOTO 350
C              prat = pinjas/pinj
C              Pp = pinf*prat
C              GOTO 300
C            ELSEIF ( Iopt.EQ.2 ) THEN
CC OPTION 2 FOR FINITE AREA COMBUSTOR. INPUT IS ASSIGNED INJECTOR
CC PRESSURE AND MASS FLOW PER UNIT AREA. IMPROVED ESTIMATE FOR PC
CC AND ACAT
C              acatsv = Acat
C              pratsv = prat
C              Area = .FALSE.
C              itnum = 0
C              ppa = Ppp(4)*pa
C              pinj = ppa + 1.D05*usq/Vlm(4)
C              mat = pa/(Awt*Rr)
C              Acat = mat/Ma
C              prat = (b1+c1*Acat)/(1.+a1l*Acat)
C              test = (pinj-pinjas)/pinjas
C              pcpa = pinf*pa
C              IF ( Debugf ) THEN
C                WRITE (IOOUT,99006)
C                WRITE (IOOUT,99007) niter,test,pinjas,pinj,pcpa,ppa,
C     &                          acatsv,Acat
C              ENDIF
C              IF ( ABS(test).LT.0.00002 ) GOTO 350
C              pjrat = pinj/pinjas
C              Pp = pinf
C              DO i = 1,2
C                pracat = pratsv/prat
C                pr = pjrat*pracat
C                Pp = Pp/pr
C                pcpa = Pp*pa
C                Acat = Acat/pr
C                Subar(1) = Acat
C                pratsv = prat
C                pjrat = 1.
C                prat = (b1+c1*Acat)/(1.+a1l*Acat)
C                IF ( Debugf ) WRITE (IOOUT,99008) pcpa,Acat,pjrat,pracat
C              ENDDO
C              GOTO 300
C            ENDIF
C          ENDIF
C        ENDIF
C 950    IF ( Trnspt ) CALL TRANP
C        IF ( Npt.EQ.Nfz ) Eql = seql
C 1000   itnum = 0
C        IF ( Nsub.GT.i01 ) THEN
C          isub = isub + 1
C          IF ( isub.LE.Nsub ) GOTO 750
C          isub = 1
C          Nsub = -Nsub
C          IF ( Isup.LE.Nsup ) GOTO 750
C          Area = .FALSE.
C          GOTO 1150
C        ENDIF
C 1050   Isup = Isup + 1
C        itnum = 0
C        IF ( Isup.LE.Nsup ) GOTO 750
C        Isup = isupsv
C        Area = .FALSE.
C        GOTO 1150
CC TEST FOR OUTPUT -- SCHEDULES COMPLETE OR NPT=NCOL
C 1100   Isv = Npt
C        IF ( Npt.NE.NCOL ) GOTO 1200
C 1150   IF ( .NOT.Eql ) THEN
C          IF ( Nfz.LE.1 ) THEN
C            Cpr(Nfz) = cprf
C            Gammas(Nfz) = cprf/(cprf-1./Wm(Nfz))
C          ENDIF
C        ENDIF
C        CALL RKTOUT
C        Iplt = Iplt + Npt
C        IF ( .NOT.Page1 ) THEN
C          Iplt = Iplt - 2
C          IF ( Iopt.NE.0 ) Iplt = Iplt - 1
C          Iplt = MIN(Iplt,500)
C        ELSE
C          Page1 = .FALSE.
C        ENDIF
C        iplte = MAX(iplte,Iplt)
C        dlnp = 1.
C        IF ( Tt.EQ.0. ) Area = .FALSE.
C        IF ( .NOT.Eql.AND.Tt.EQ.0. ) WRITE (IOOUT,99018)
C        IF ( Isv.EQ.0 ) THEN
CC PCP, SUBAR, AND SUPAR SCHEDULES COMPLETED
C          IF ( Nsub.LT.0 ) Nsub = -Nsub
C          IF ( .NOT.Froz.OR..NOT.Eql ) GOTO 1300
CC SET UP FOR FROZEN.
C          IF ( Eql ) Iplt = iplt1
C          Eql = .FALSE.
C          Page1 = .TRUE.
C          CALL SETEN
C          Tt = Ttt(Nfz)
C          ipp = Nfz
C          IF ( Nfz.EQ.Npt ) GOTO 1150
C          Npt = Nfz
C          Enn = 1./Wm(Nfz)
C          IF ( Nfz.EQ.1 ) GOTO 450
C          IF ( Nsub.GT.0 ) THEN
C            Nsub = -Nsub
C            WRITE (IOOUT,99023)
C          ENDIF
C          IF ( App(Nfz).LT.App(nptth) ) THEN
C            WRITE (IOOUT,99024)
C          ELSE
C            IF ( Nfz.LT.Npp ) GOTO 1200
C            GOTO 700
C          ENDIF
C          GOTO 1300
C        ELSE
C          IF ( Eql ) WRITE (IOOUT,99019)
C          Npt = nptth
C        ENDIF
CC SET INDICES AND ESTIMATES FOR NEXT POINT.
C 1200   Npt = Npt + 1
C        IF ( Eql.OR.(Isv.EQ.-i12.AND..NOT.seql) ) THEN
CC THE FOLLOWING STATEMENT WAS ADDED TO TAKE CARE OF A SITUATION
CC WHERE EQLBRM WENT SINGULAR WHEN STARTING FROM ESTIMATES WHERE
CC BOTH SOLID AND LIQUID WERE INCLUDED.  JULY 27, 1990.
C          IF ( Jliq.NE.0.AND.Isv.GT.0 ) Isv = 0
C          CALL SETEN
C        ENDIF
C 1250   ipp = ipp + 1
C        IF ( Npt.GT.nptth ) THEN
C          IF ( Area ) THEN
C            App(Npt) = EXP(appl)
C          ELSE
C            App(Npt) = Pcp(ipp-nptth)
C            IF ( Fac ) App(Npt) = App(Npt)*pinf/Ppp(1)
C            IF ( .NOT.Eql.AND.App(Npt).LT.App(Nfz) ) THEN
C              WRITE (IOOUT,99020) Nfz
C              GOTO 1250
C            ENDIF
C          ENDIF
C          Pp = pinf/App(Npt)
C          IF ( Fac ) THEN
C            IF ( Area ) THEN
C              IF ( isub.LE.Nsub.AND.isub.GT.i01.AND.aratio.GE.Aeat(2) )
C     &             THEN
C                WRITE (IOOUT,99021) aratio,Aeat(2)
C                Npt = Npt - 1
C                GOTO 1000
C              ENDIF
C            ELSEIF ( Npt.GT.nptth.AND.Pcp(ipp-3).LT.Ppp(1)/Ppp(2) ) THEN
C              WRITE (IOOUT,99022) Pcp(ipp-3),Ppp(1)/Ppp(2)
C              Npt = Npt - 1
C              GOTO 650
C            ENDIF
C          ENDIF
C        ENDIF
C        GOTO 250
C 1300   Npt = 1
CC CHECK FOR COMPLETED SCHEDULES -
CC 1) CHAMBER PRESSURES(IP = NP)
CC 2) CHAMBER TEMPERATURES(IT = NT)
CC 3) O/F VALUES(IOF = NOF)
C        IF ( Ip.EQ.Np.AND.It.EQ.Nt.AND.iof.EQ.Nof ) GOTO 1400
C        WRITE (IOOUT,99019)
C        CALL SETEN
C        Tt = Ttt(i12)
C      ENDDO
C      IF ( It.LT.Nt ) THEN
C        It = It + 1
C        Tt = T(It)
C        GOTO 200
C      ELSEIF ( iof.LT.Nof ) THEN
C        GOTO 100
C      ENDIF
C 1400 Iplt = MAX(Iplt,iplte)
C      RETURN
C99001 FORMAT (/' FATAL ERROR!! EITHER mdot OR ac/at MISSING ',
C     &        'FOR fac PROBLEM (ROCKET)')
C99002 FORMAT (/' WARNING!!  nfz NOT ALLOWED TO BE > 2 IF THE TOTAL',/,
C     &        ' NUMBER OF POINTS IS >',i3,' (ROCKET)')
C99003 FORMAT (/' INPUT VALUE OF mdot/a =',F12.3,' IS TOO LARGE.'/
C     &        ' GIVES CONTRACTION RATIO ESTIMATE LESS THAN 1 (ROCKET)')
C99004 FORMAT (/'  ITERATION',9X,'PC',7X,'CONTRACTION RATIO')
C99005 FORMAT (5X,I2,7X,F12.2,3X,F12.6)
C99006 FORMAT (' ITER',3X,'TEST',3X,'ASSIGNED PINJ',1x,'CALC PINJ',5X,
C     &        'PC',7X,'P AT ACAT',3X,'PREV ACAT',2X,'ACAT')
C99007 FORMAT (I3,F10.6,1x,4F12.2,2F9.5)
C99008 FORMAT (' NEW PC = ',F10.2,2X,'NEW ACAT = ',F9.6,2X,'PJRAT =',
C     &        F10.7,' PRACAT =',F10.7)
C99009 FORMAT (' END OF CHAMBER ITERATIONS')
C99010 FORMAT (/' WARNING!!  DIFFICULTY IN LOCATING THROAT (ROCKET)')
C99011 FORMAT (/' USQ=',E15.8,5X,'PVG=',E15.8)
C99012 FORMAT (/' WARNING!!  DISCONTINUITY AT THE THROAT (ROCKET)')
C99013 FORMAT (' Pinf/Pt =',F9.6)
C99014 FORMAT (/,' WARNING!! FOR FROZEN PERFORMANCE, POINTS WERE OMITTED'
C     &        ,' WHERE THE ASSIGNED',/,' SUPERSONIC AREA RATIOS WERE ',
C     &        'LESS THAN THE VALUE AT POINT nfz =',I3,' (ROCKET)')
C99015 FORMAT (/' WARNING!!  AREA RATIO CALCULATION CANNOT BE DONE ',
C     &        'BECAUSE GAMMAs',/,' CALCULATION IMPOSSIBLE. (ROCKET)')
C99016 FORMAT (/' ITER=',I2,2X,'ASSIGNED AE/AT=',F14.7,3X,'AE/AT=',F14.7,
C     &        /,2X,'PC/P=',F14.7,2X,'DELTA LN PCP=',F14.7)
C99017 FORMAT (/' WARNING!!  DID NOT CONVERGE FOR AREA RATIO =',F10.5,
C     &        ' (ROCKET)')
C99018 FORMAT (/' WARNING!!  CALCULATIONS WERE STOPPED BECAUSE NEXT ',
C     &        'POINT IS MORE',/,' THAN 50 K BELOW THE TEMPERATURE',
C     &        ' RANGE OF A CONDENSED SPECIES (ROCKET)')
C99019 FORMAT (////)
C99020 FORMAT (/,' WARNING!! FOR FROZEN PERFORMANCE, POINTS WERE OMITTED'
C     &        ,' WHERE THE ASSIGNED',/,
C     &        ' PRESSURE RATIOS WERE LESS THAN ',
C     &        'THE VALUE AT POINT nfz =',I3,' (ROCKET)')
C99021 FORMAT (/' WARNING!!  ASSIGNED subae/at =',f10.5,' IS NOT ',
C     &        'PERMITTED TO BE GREATER'/' THAN ac/at =',f9.5,
C     &        '.  POINT OMITTED (ROCKET)')
C99022 FORMAT (/' WARNING!!  ASSIGNED pip =',F10.5,
C     &        ' IS NOT PERMITTED'/' TO BE LESS THAN  Pinj/Pc =',f9.5,
C     &        '. POINT OMITTED',' (ROCKET)')
C99023 FORMAT (/' WARNING!!  FOR FROZEN PERFORMANCE, SUBSONIC AREA ',/,
C     &       ' RATIOS WERE OMITTED SINCE nfz IS GREATER THAN 1 (ROCKET)'
C     &       )
C99024 FORMAT (/' WARNING!!  FREEZING IS NOT ALLOWED AT A SUBSONIC ',
C     &        'PRESSURE RATIO FOR nfz GREATER'/' THAN 1. FROZEN ',
C     &        'PERFORMANCE CALCULATIONS WERE OMITTED (ROCKET)')
C99025 FORMAT (/' AN ASSIGNED AREA RATIO IS < 1 (ROCKET)' )
C      END
C      SUBROUTINE SEARCH
CC***********************************************************************
CC SEARCH THERMO.LIB FOR THERMO DATA FOR SPECIES TO BE CONSIDERED.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*16 bin(2,40),pure(6),spece(2)
C      CHARACTER*6 date(MAXNGC)
C      CHARACTER*2 el(5)
C      CHARACTER*15 sub
C      INTEGER i,i5,ifaz,ii,ir,itot,j,jj(2),jk,k,lineb,nall,ne,nint,
C     &        npure,nrec,ntgas,ntot
C      REAL*8 b(5),t1,t2,thermo(9,3),trdata(36)
C      SAVE b,bin,date,el,i,i5,ifaz,ii,ir,itot,j,jj,jk,k,lineb,nall,ne,
C     &  nint,npure,nrec,ntgas,ntot,pure,spece,sub,t1,t2,thermo,trdata
CC
C      Nc = 0
C      ne = 0
C      DO i = 1,Nlm
C        Jx(i) = 0
C      ENDDO
C      DO j = 1,MAXNGC
C        S(j) = 0.
C        H0(j) = 0.
C        Deln(j) = 0.
C        DO i = 1,Nlm
C          A(i,j) = 0.
C        ENDDO
C      ENDDO
CC READ TEMPERATURE RANGES FOR COEFFICIENTS OF GASEOUS SPECIES.
CC SOME DEFINITIONS:
CC   NTGAS = NUMBER OF GASEOUS SPECIES IN THERMO.LIB.
CC   NTOT =  NTGAS PLUS NUMBER OF TEMPERATURE INTERVALS FOR CONDENSED.
CC   NALL =  NTOT PLUS THE NUMBER OF REACTANT SPECIES IN THERMO.LIB.
CC   NG =    NUMBER OF GASES WITH STORED COEFFICIENTS.
CC   NC =    NUMBER OF CONDENSED INTERVALS WITH STORED COEFFICIENTS.
CC   NGC =    NG + NC
CC   THDATE = DATE READ FROM THERMO.INP FILE
C      REWIND IOTHM
C      READ (IOTHM) Tg,ntgas,ntot,nall,Thdate
C      Ngc = 1
C      Nc = 1
CC BEGIN LOOP FOR READING SPECIES DATA FROM THERMO.LIB.
C      DO 200 itot = 1,ntot
C        IF ( itot.GT.ntgas ) THEN
C          READ (IOTHM) sub,nint,date(Ngc),(el(j),b(j),j=1,5),Ifz(Nc),
C     &                 Temp(1,Nc),Temp(2,Nc),Mw(Ngc),(Cft(Nc,k),k=1,9)
C        ELSE
C          READ (IOTHM) sub,nint,date(Ngc),(el(j),b(j),j=1,5),ifaz,t1,t2,
C     &                 Mw(Ngc),thermo
C        ENDIF
C        IF ( Nonly.NE.0 ) THEN
C          i = 1
C 20       IF ( Prod(i).NE.sub.AND.'*'//Prod(i).NE.sub ) THEN
C            i = i + 1
C            IF ( i.LE.Nonly ) GOTO 20
C            GOTO 200
C          ELSE
C            IF ( sub.EQ.Prod(Ngc-1) ) THEN
C              Nonly = Nonly + 1
C              DO k = Nonly,i + 1, - 1
C                Prod(k) = Prod(k-1)
C              ENDDO
C            ELSE
C              Prod(i) = Prod(Ngc)
C            ENDIF
C            Prod(Ngc) = sub
C          ENDIF
C        ELSEIF ( Nomit.NE.0 ) THEN
C          DO i = 1,Nomit
C            IF ( Omit(i).EQ.sub.OR.'*'//Omit(i).EQ.sub ) GOTO 200
C          ENDDO
C        ENDIF
C        DO 50 k = 1,5
C          IF ( b(k).EQ.0. ) GOTO 100
C          DO i = 1,Nlm
C            IF ( Elmt(i).EQ.el(k) ) THEN
C              A(i,Ngc) = b(k)
C              GOTO 50
C            ENDIF
C          ENDDO
C          DO j = 1,Nlm
C            A(j,Ngc) = 0.
C          ENDDO
C          GOTO 200
C 50     CONTINUE
C 100    Prod(Ngc) = sub
C        IF ( itot.GT.ntgas ) THEN
C          Nc = Nc + 1
C          IF ( Nc.GT.MAXNC ) GOTO 400
C        ELSE
C          Ng = Ngc
C          IF ( Ng.GT.MAXNG ) GOTO 400
C          DO i = 1,3
C            DO j = 1,9
C              Coef(Ng,j,i) = thermo(j,i)
C            ENDDO
C          ENDDO
CC IF SPECIES IS AN ATOMIC GAS, STORE INDEX IN JX
C          IF ( b(2).EQ.0..AND.b(1).EQ.1. ) THEN
C            DO i = 1,Nlm
C              IF ( Elmt(i).EQ.el(1) ) THEN
C                ne = ne + 1
C                Jx(i) = Ngc
C                Jcm(i) = Ngc
C                GOTO 150
C              ENDIF
C            ENDDO
C          ENDIF
C        ENDIF
C 150    Ngc = Ngc + 1
C        IF ( Ngc.GT.MAXNGC ) GOTO 400
C 200  CONTINUE
CC FINISHED READING THERMO DATA FROM I/O UNIT IOTHM.
C      Ifz(Nc) = 0
C      Nc = Nc - 1
C      Ngc = Ngc - 1
C      Ngp1 = Ng + 1
C      IF ( Ngc.LT.Nonly ) THEN
C        DO k = Ngc + 1,Nonly
C          WRITE (IOOUT,99001) Prod(k)
C        ENDDO
C      ENDIF
CC FIND MISSING ELEMENTS (IF ANY) FOR COMPONENTS
C      Nspx = Ngc
C      IF ( ne.LT.Nlm ) THEN
C        DO i = 1,Nlm
C          IF ( Nspx.GT.MAXNGC ) GOTO 400
C          IF ( Jx(i).EQ.0 ) THEN
C            Nspx = Nspx + 1
C            DO k = 1,Nlm
C              A(k,Nspx) = 0.
C            ENDDO
C            A(i,Nspx) = 1.
C            Prod(Nspx) = Elmt(i)
C            DO k = 1,100
C              IF ( Elmt(i).EQ.Symbol(k) ) THEN
C                Mw(Nspx) = Atmwt(k)
C                Atwt(i) = Atmwt(k)
C                Cp(Nspx) = 2.5D0
C                GOTO 210
C              ENDIF
C            ENDDO
C 210        Jx(i) = Nspx
C            Jcm(i) = Nspx
C          ENDIF
C        ENDDO
C      ENDIF
CC ARE ALL ELEMENTS IN PRODUCT SPECIES?
C      DO 300 i = 1,Nlm
C        DO j = 1,Ngc
C          IF ( A(i,j).NE.0. ) GOTO 300
C          ii = i
C        ENDDO
C        WRITE (IOOUT,99002) Elmt(ii)
C        Ngc = 0
C        GOTO 600
C 300  CONTINUE
CC WRITE POSSIBLE PRODUCT LIST
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99003) Thdate
C        DO i = 1,Ngc,3
C          i5 = i + 2
C          IF ( Ngc.LT.i5 ) i5 = Ngc
C          WRITE (IOOUT,99004) (date(j),Prod(j),j=i,i5)
C        ENDDO
C      ENDIF
C      GOTO 600
C 400  WRITE (IOOUT,99005)
C      Ngc = 0
C      GOTO 600
CC SEARCH FOR TRANSPORT PROPERTIES FOR THIS CHEMICAL SYSTEM
C      ENTRY READTR
C      REWIND IOTRN
C      REWIND IOSCH
C      Ntape = 0
C      npure = 0
C      lineb = 1
C      IF ( .NOT.Short ) WRITE (IOOUT,99006)
C      READ (IOTRN) nrec
C      DO ir = 1,nrec
C        READ (IOTRN) spece,trdata
C        k = 1
C 450    DO j = 1,Ng
C          IF ( spece(k).EQ.Prod(j).OR.'*'//spece(k).EQ.Prod(j) ) THEN
C            jj(k) = j
C            IF ( k.EQ.2 ) THEN
CC STORE NAMES FOR BINARIES IN BIN ARRAY.
C              DO k = 1,2
C                bin(k,lineb) = spece(k)
C              ENDDO
C              lineb = lineb + 1
C              GOTO 500
C            ELSE
C              jj(2) = j
C              IF ( spece(2).EQ.' ' ) THEN
CC WRITE NAMES FOR PURE SPECIES.
C                npure = npure + 1
C                pure(npure) = spece(1)
C                GOTO 500
C              ELSE
C                k = 2
C                GOTO 450
C              ENDIF
C            ENDIF
C          ENDIF
C        ENDDO
C        GOTO 550
C 500    WRITE (IOSCH) jj,trdata
C        Ntape = Ntape + 1
C 550    IF ( npure.NE.0.AND.(npure.GE.6.OR.ir.GE.nrec) ) THEN
C          IF ( .NOT.Short ) WRITE (IOOUT,99007) (pure(jk),jk=1,npure)
C          npure = 0
C        ENDIF
C      ENDDO
C      lineb = lineb - 1
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99008)
C        DO j = 1,lineb
C          WRITE (IOOUT,99009) (bin(i,j),i=1,2)
C        ENDDO
C      ENDIF
C      WRITE (IOOUT,99010)
C 600  RETURN
C99001 FORMAT (/' WARNING!!  ',A15,' NOT A PRODUCT IN thermo.lib FILE ',
C     &        '(SEARCH)')
C99002 FORMAT (/' PRODUCT SPECIES CONTAINING THE ELEMENT',A3,' MISSING',
C     &        //,13x,'FATAL ERROR (SEARCH)')
C99003 FORMAT (/2x,'SPECIES BEING CONSIDERED IN THIS SYSTEM',
C     &        /' (CONDENSED PHASE MAY HAVE NAME LISTED SEVERAL TIMES)',
C     &        /'  LAST thermo.inp UPDATE: ',A10,/)
C99004 FORMAT (3(2X,A6,2X,A15))
C99005 FORMAT (/' INSUFFICIENT STORAGE FOR PRODUCTS-SEE RP-1311,',
C     &        /'   PART 2, PAGE 39. (SEARCH)')
C99006 FORMAT (/' SPECIES WITH TRANSPORT PROPERTIES'//8X,'PURE SPECIES'/)
C99007 FORMAT (4(2x,A16))
C99008 FORMAT (/'     BINARY INTERACTIONS'/)
C99009 FORMAT (5X,2A16)
C99010 FORMAT ()
C      END
C      SUBROUTINE SETEN
CC***********************************************************************
CC USE COMPOSITIONS FROM PREVIOUS POINT AS INITIAL ESTIMATES FOR
CC CURRENT POINT NPT.  IF -
CC  ISV>0  USE COMPOSITIONS FROM POINT ISV.
CC  ISV<0  SAVE COMPOSITIONS FROM POINT -ISV FOR POSSIBLE LATER USE.
CC         ALSO USE COMPOSITIONS FROM POINT -ISV FOR NPT.
CC  ISV=0  USE COMPOSITIONS SAVED WHEN ISV<0.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER j,lsav
C      REAL*8 tsave
C      REAL*8 DEXP
C      SAVE j,lsav,tsave
CC
C      IF ( Isv.LT.0 ) THEN
CC FIRST T--SAVE COMPOSITIONS FOR FUTURE POINTS WITH THIS T
C        Isv = -Isv
C        tsave = Ttt(Isv)
C        Ensave = Enn
C        Enlsav = Ennl
C        lsav = Lsave
C        DO j = 1,Ng
C          Sln(j) = Enln(j)
C        ENDDO
C        DO j = 1,Ng
C          En(j,Npt) = En(j,Isv)
C        ENDDO
C        Npr = 0
C        DO j = Ngp1,Ngc
C          Sln(j) = En(j,Isv)
C          En(j,Npt) = Sln(j)
C          IF ( Jliq.EQ.j ) THEN
C            En(Jsol,Npt) = En(Jsol,Isv) + En(Jliq,Isv)
C            En(Jliq,Npt) = 0.
C            Jsol = 0
C            Jliq = 0
C            tsave = tsave - 5.
C            Tt = tsave
C            Sln(j) = 0.
C          ELSEIF ( En(j,Npt).GT.0. ) THEN
C            Npr = Npr + 1
C            Jcond(Npr) = j
C          ENDIF
C        ENDDO
C      ELSEIF ( Isv.EQ.0 ) THEN
CC NEXT POINT FIRST T IN SCHEDULE, USE PREVIOUS COMPOSITIONS FOR THIS T
C        Jsol = 0
C        Jliq = 0
C        Enn = Ensave
C        Ennl = Enlsav
C        Lsave = lsav
C        Npr = 0
C        DO j = Ngp1,Ngc
C          En(j,Npt) = Sln(j)
C          IF ( En(j,Npt).GT.0.D0 ) THEN
C            Npr = Npr + 1
C            Jcond(Npr) = j
C          ENDIF
C        ENDDO
C        DO j = 1,Ng
C          En(j,Npt) = 0.
C          Enln(j) = Sln(j)
C          IF ( Sln(j).NE.0. ) THEN
C            IF ( (Enln(j)-Ennl+18.5).GT.0. ) En(j,Npt) = DEXP(Enln(j))
C          ENDIF
C        ENDDO
C        IF ( .NOT.Tp ) Tt = tsave
C        Sumn = Enn
C      ELSEIF ( Isv.GT.0 ) THEN
CC USE COMPOSITIONS FROM PREVIOUS POINT
C        DO j = 1,Ngc
C          En(j,Npt) = En(j,Isv)
C        ENDDO
C      ENDIF
C      END
C      SUBROUTINE SHCK
CC***********************************************************************
CC PRIMARY ROUTINE FOR SHOCK PROBLEMS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      CHARACTER*1 cr12,cr52
C      INTEGER i,iof,it1,it2,itr,j,n
C      LOGICAL refl,seql,srefl
C      REAL*8 ax,axx,b2,cormax,gg,hs,m2m1(NCOL),mis(13),mu12rt,p1,p21,
C     &       p21l,p2p1(NCOL),pmn,rho12,rho52,rrho(NCOL),sg(78),t1,t21,
C     &       t21l,t2t1(NCOL),ttmax,u1u2(NCOL),uis(13),utwo(NCOL),uu,wmx,
C     &       ww
C      REAL*8 DABS,DEXP,DLOG,DMIN1
C      SAVE ax,axx,b2,cormax,cr12,cr52,gg,hs,i,iof,it1,it2,itr,j,m2m1,
C     &  mis,mu12rt,n,p1,p21,p21l,p2p1,pmn,refl,rho12,rho52,rrho,seql,sg,
C     &  srefl,t1,t21,t21l,t2t1,ttmax,u1u2,uis,utwo,uu,wmx,ww
CC
C      IF ( Trace.EQ.0. ) Trace = 5.E-9
C      Tp = .TRUE.
C      Cpmix = 0.
C      srefl = .FALSE.
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99001)
C        WRITE (IOOUT,99002) Incdeq,Refleq,Incdfz,Reflfz
C      ENDIF
C      IF ( Refleq.OR.Reflfz ) srefl = .TRUE.
C      seql = Incdeq
C      IF ( T(1).EQ.0. ) T(1) = Rtemp(1)
C      DO i = 1,Nsk
C        uis(i) = U1(i)
C        mis(i) = Mach1(i)
C        IF ( Mach1(i).EQ.0.0.AND.U1(i).EQ.0.0 ) GOTO 100
C      ENDDO
C 100  IF ( Nsk.GT.NCOL ) THEN
C        WRITE (IOOUT,99003) NCOL
C        Nsk = NCOL
C      ENDIF
C      IF ( .NOT.Short ) THEN
C        WRITE (IOOUT,99004) (U1(i),i=1,Nsk)
C        WRITE (IOOUT,99005) (Mach1(i),i=1,Nsk)
C      ENDIF
C      iof = 0
C 200  iof = iof + 1
C      Oxfl = Oxf(iof)
C      CALL NEWOF
C      Incdeq = seql
C 300  refl = .FALSE.
C      it2 = 2
C      it1 = 1
C      Pp = P(1)
C      Tt = T(1)
C      IF ( .NOT.Incdeq ) THEN
CC FROZEN
C        DO n = 1,Nsk
C          Dlvtp(n) = 1.
C          Dlvpt(n) = -1.
C        ENDDO
C      ENDIF
C      DO Npt = 1,Nsk
C        Ppp(Npt) = P(Npt)
C        Ttt(Npt) = T(Npt)
C        IF ( Npt.GT.1 ) THEN
C          IF ( Ppp(Npt).EQ.0. ) Ppp(Npt) = Ppp(Npt-1)
C          IF ( Ttt(Npt).EQ.0. ) Ttt(Npt) = Ttt(Npt-1)
C          Ssum(Npt) = Ssum(Npt-1)
C          Hsum(Npt) = Hsum(Npt-1)
C          IF ( Ttt(Npt).EQ.Tt.AND.Ppp(Npt).EQ.Pp ) GOTO 350
C        ENDIF
C        Pp = Ppp(Npt)
C        Tt = Ttt(Npt)
C        IF ( Tt.GE.Tg(1)*.8D0 ) THEN
C          CALL HCALC
C          Hsum(Npt) = Hsub0
C        ELSE
C          WRITE (IOOUT,99016) Tt,Npt
C          GOTO 1000
C        ENDIF
C 350    IF ( Cpmix.NE.0. ) Gamma1 = Cpmix/(Cpmix-1./Wmix)
C        A1 = (Rr*Gamma1*Tt/Wmix)**.5
C        IF ( U1(Npt).EQ.0. ) U1(Npt) = A1*Mach1(Npt)
C        IF ( Mach1(Npt).EQ.0. ) Mach1(Npt) = U1(Npt)/A1
C        Wm(Npt) = Wmix
C        Cpr(Npt) = Cpmix
C        Gammas(Npt) = Gamma1
C        Vlm(Npt) = Rr*Tt/(Wmix*Pp)
C      ENDDO
C      Npt = Nsk
CC OUTPUT--1ST CONDITION
C      WRITE (IOOUT,99006)
C      IF ( .NOT.Incdeq ) THEN
C        WRITE (IOOUT,99008)
C      ELSE
C        WRITE (IOOUT,99007)
C      ENDIF
C      Eql = .FALSE.
C      CALL OUT1
C      WRITE (IOOUT,99009)
C      Fmt(4) = '13'
C      Fmt(5) = ' '
C      Fmt(7) = '4,'
C      WRITE (IOOUT,Fmt) 'MACH NUMBER1   ',(Mach1(j),j=1,Npt)
C      Fmt(7) = '2,'
C      WRITE (IOOUT,Fmt) 'U1, M/SEC      ',(U1(j),j=1,Npt)
C      CALL OUT2
CC BEGIN CALCULATIONS FOR 2ND CONDITION
C      IF ( Incdeq ) Eql = .TRUE.
C      Npt = 1
C 400  Gamma1 = Gammas(Npt)
C      uu = U1(Npt)
C      wmx = Wm(Npt)
C      p1 = Ppp(Npt)
C      t1 = Ttt(Npt)
C      hs = Hsum(Npt)
C      IF ( refl ) uu = u1u2(Npt)
C      mu12rt = wmx*uu**2/(Rr*t1)
C      IF ( refl ) THEN
CC REFLECTED--SUBSCRIPTS 2=1, 5=2, P52=P21
C        t21 = 2.
C        b2 = (-1.-mu12rt-t21)/2.
C        p21 = -b2 + SQRT(b2**2-t21)
C      ELSE
C        p21 = (2.*Gamma1*Mach1(Npt)**2-Gamma1+1.)/(Gamma1+1.)
CC THE FOLLOWING IMPROVED FORMULATION FOR THE INITIAL ESTIMATE FOR THE
CC 2ND CONDITION WAS MADE AND TESTED BY S. GORDON 7/10/89.
C        IF ( .NOT.Eql ) THEN
C          t21 = p21*(2./Mach1(Npt)**2+Gamma1-1.)/(Gamma1+1.)
C        ELSE
C          Pp = p21*p1
C          Tp = .FALSE.
C          Hp = .TRUE.
C          Hsub0 = hs + uu**2/(2.*Rr)
C          CALL EQLBRM
C          t21 = Ttt(Npt)/t1
C          Hp = .FALSE.
C          Tp = .TRUE.
C        ENDIF
C      ENDIF
C      p21l = DLOG(p21)
C      ttmax = 1.05*Tg(4)/t1
C      t21 = DMIN1(t21,ttmax)
C      t21l = DLOG(t21)
C      itr = 1
C 500  IF ( Shkdbg ) WRITE (IOOUT,99010) itr,it2,it1,p21,it2,it1,t21,
C     &     rho52
C      Tt = t21*t1
C      Pp = p21*p1
C      IF ( .NOT.Eql ) THEN
CC FROZEN
C        Tln = DLOG(Tt)
C        IF ( .NOT.Incdeq ) THEN
C          CALL HCALC
C          IF ( Tt.EQ.0. ) GOTO 600
C          Hsum(Npt) = Hsub0
C          Cpr(Npt) = Cpmix
C        ELSE
C          CALL CPHS
C          Cpr(Npt) = Cpsum
C          Hsum(Npt) = 0.
C          DO j = 1,Ng
C            Hsum(Npt) = Hsum(Npt) + H0(j)*En(j,Npt)
C          ENDDO
C          Hsum(Npt) = Hsum(Npt)*Tt
C        ENDIF
C      ELSE
C        CALL EQLBRM
C        IF ( Tt.EQ.0. ) GOTO 800
C      ENDIF
C      rho12 = wmx*t21/(Wm(Npt)*p21)
C      gg = rho12*mu12rt
C      rho52 = 1./rho12
C      IF ( refl ) gg = -mu12rt*rho52/(rho52-1.)**2
C      G(1,1) = -gg*Dlvpt(Npt) - p21
C      G(1,2) = -gg*Dlvtp(Npt)
C      G(1,3) = p21 - 1. + gg - mu12rt
C      IF ( refl ) G(1,3) = p21 - 1. + gg*(rho52-1.)
C      gg = gg*t1/wmx
C      IF ( .NOT.refl ) gg = gg*rho12
C      G(2,1) = -gg*Dlvpt(Npt) + Tt*(Dlvtp(Npt)-1.)/Wm(Npt)
C      G(2,2) = -gg*Dlvtp(Npt) - Tt*Cpr(Npt)
C      gg = 1. - rho12**2
C      IF ( refl ) gg = (rho52+1.)/(rho52-1.)
C      G(2,3) = Hsum(Npt) - hs - uu**2*gg/(2.*Rr)
C      X(3) = G(1,1)*G(2,2) - G(1,2)*G(2,1)
C      X(1) = (G(1,3)*G(2,2)-G(2,3)*G(1,2))/X(3)
C      X(2) = (G(1,1)*G(2,3)-G(2,1)*G(1,3))/X(3)
C      IF ( Shkdbg ) THEN
C        WRITE (IOOUT,99011) G(1,1),G(1,2),G(1,3)
C        WRITE (IOOUT,99011) G(2,1),G(2,2),G(2,3)
C        WRITE (IOOUT,99012) X(1),X(2)
C        WRITE (IOOUT,99013) Hsum(Npt),hs,uu,uu*rho12
C      ENDIF
C      ax = DABS(X(1))
C      axx = DABS(X(2))
C      IF ( axx.GT.ax ) ax = axx
C      IF ( ax.GE..00005 ) THEN
C        cormax = .40546511
C        IF ( itr.GT.4 ) cormax = .22314355
C        IF ( itr.GT.12 ) cormax = .09531018
C        IF ( itr.GT.20 ) cormax = .04879016
C        ax = ax/cormax
C        IF ( ax.GT.1. ) THEN
C          X(1) = X(1)/ax
C          X(2) = X(2)/ax
C        ENDIF
C        p21l = p21l + X(1)
C        t21l = t21l + X(2)
C        p21 = DEXP(p21l)
C        t21 = DEXP(t21l)
C        IF ( Shkdbg ) WRITE (IOOUT,99014) cormax,X(1),X(2)
C        IF ( itr.NE.1.OR.t21.LT.ttmax ) THEN
C          itr = itr + 1
C          IF ( itr.LT.61 ) GOTO 500
C          WRITE (IOOUT,99015) U1(Npt)
C        ELSE
C          Tt = 0.
C          Npt = Npt - 1
C          GOTO 700
C        ENDIF
C      ENDIF
CC CONVERGED OR TOOK 60 ITERATIONS WITHOUT CONVERGING.
CC STORE RESULTS.
C 600  rrho(Npt) = rho52
C      m2m1(Npt) = Wm(Npt)/wmx
C      p2p1(Npt) = p21
C      t2t1(Npt) = t21
C      utwo(Npt) = uu*rho12
C      u1u2(Npt) = uu - utwo(Npt)
C      IF ( Tt.GE.Tg(1)*.8D0.AND.Tt.LE.Tg(4)*1.1D0 ) THEN
C        IF ( .NOT.Eql ) THEN
CC FROZEN
C          Ppp(Npt) = Pp
C          Ttt(Npt) = Tt
C          Gammas(Npt) = Cpr(Npt)/(Cpr(Npt)-1./wmx)
C          Vlm(Npt) = Rr*Tt/(wmx*Pp)
C          IF ( Incdeq ) THEN
C            Ssum(Npt) = 0.
C            DO j = 1,Ngc
C              pmn = Pp*wmx*En(j,Npt)
C              IF ( En(j,Npt).GT.0. ) Ssum(Npt) = Ssum(Npt) + En(j,Npt)
C     &             *(S(j)-DLOG(pmn))
C            ENDDO
C          ENDIF
C        ENDIF
C        GOTO 900
C      ENDIF
C 700  WRITE (IOOUT,99016) Tt,Npt
C      Tt = 0.
C 800  IF ( Npt.LT.1 ) GOTO 1000
C      Nsk = Npt
C 900  IF ( Trnspt ) CALL TRANP
C      Isv = 0
C      IF ( Npt.LT.Nsk ) Isv = Npt
C      IF ( Npt.EQ.1 ) Isv = -1
C      Npt = Npt + 1
C      IF ( Eql ) CALL SETEN
C      IF ( Npt.LE.Nsk ) GOTO 400
C      Npt = Nsk
C      IF ( refl ) THEN
C        IF ( .NOT.Eql ) WRITE (IOOUT,99020)
C        IF ( Eql ) WRITE (IOOUT,99021)
C        cr12 = '2'
C        cr52 = '5'
C      ELSE
C        IF ( .NOT.Eql ) WRITE (IOOUT,99018)
C        IF ( Eql ) WRITE (IOOUT,99019)
C        cr12 = '1'
C        cr52 = '2'
C      ENDIF
C      Fmt(7) = '2,'
C      WRITE (IOOUT,Fmt) 'U'//cr52//', M/SEC      ',(utwo(j),j=1,Npt)
C      CALL OUT2
C      IF ( Trnspt ) CALL OUT4
C      WRITE (IOOUT,99017)
C      Fmt(7) = '3,'
C      WRITE (IOOUT,Fmt) 'P'//cr52//'/P'//cr12//'           ',
C     &              (p2p1(j),j=1,Npt)
C      WRITE (IOOUT,Fmt) 'T'//cr52//'/T'//cr12//'           ',
C     &              (t2t1(j),j=1,Npt)
C      Fmt(7) = '4,'
C      WRITE (IOOUT,Fmt) 'M'//cr52//'/M'//cr12//'           ',
C     &              (m2m1(j),j=1,Npt)
C      WRITE (IOOUT,Fmt) 'RHO'//cr52//'/RHO'//cr12//'       ',
C     &              (rrho(j),j=1,Npt)
C      Fmt(7) = '2,'
C      IF ( .NOT.refl ) WRITE (IOOUT,Fmt) 'V2, M/SEC      ',(u1u2(j),
C     &               j=1,Npt)
C      IF ( refl ) WRITE (IOOUT,Fmt) 'U5+V2,M/SEC    ',(u1u2(j),j=1,Npt)
C      IF ( .NOT.Eql ) THEN
CC WRITE FROZEN MOLE (OR MASS) FRACTIONS
C        Fmt(7) = '5,'
C        IF ( .NOT.Incdeq ) THEN
C          IF ( Massf ) THEN
C            WRITE (IOOUT,99022) 'MASS'
C          ELSE
C            WRITE (IOOUT,99022) 'MOLE'
C            ww = wmx
C          ENDIF
C          DO n = 1,Nreac
C            j = Jray(n)
C            IF ( Massf ) ww = Mw(j)
C            WRITE (IOOUT,99023) Prod(j),(En(j,i)*ww,i=1,Npt)
C          ENDDO
C        ELSE
C          Eql = .TRUE.
C          CALL OUT3
C          Eql = .FALSE.
C        ENDIF
C      ELSE
C        CALL OUT3
C      ENDIF
C      Iplt = MIN(Iplt+Npt,500)
C      IF ( srefl ) THEN
C        IF ( .NOT.refl ) THEN
C          refl = .TRUE.
C          it2 = 5
C          it1 = 2
C          Eql = .TRUE.
C          IF ( Reflfz ) THEN
C            Eql = .FALSE.
C            IF ( Refleq ) THEN
C              j = 0
C              DO i = 1,Npt
C                j = j + 1
C                sg(j) = u1u2(i)
C                j = j + 1
C                sg(j) = Wm(i)
C                j = j + 1
C                sg(j) = Ppp(i)
C                j = j + 1
C                sg(j) = Ttt(i)
C                j = j + 1
C                sg(j) = Hsum(i)
C                j = j + 1
C                sg(j) = Gammas(i)
C              ENDDO
C            ENDIF
C          ENDIF
C          Npt = 1
C          GOTO 400
C        ELSEIF ( .NOT.Eql.AND.Refleq ) THEN
C          j = 1
C          DO i = 1,Npt
C            u1u2(i) = sg(j)
C            Wm(i) = sg(j+1)
C            Ppp(i) = sg(j+2)
C            Ttt(i) = sg(j+3)
C            Hsum(i) = sg(j+4)
C            Gammas(i) = sg(j+5)
C            j = j + 6
C          ENDDO
C          Eql = .TRUE.
C          Npt = 1
C          GOTO 400
C        ENDIF
C      ENDIF
C      IF ( Incdeq.AND.Incdfz ) THEN
C        Incdeq = .FALSE.
C        Eql = .FALSE.
C        GOTO 300
C      ELSEIF ( iof.GE.Nof ) THEN
C        Tp = .FALSE.
C        DO n = 1,Nreac
C          Rtemp(n) = T(1)
C        ENDDO
C      ELSE
C        DO i = 1,Nsk
C          U1(i) = uis(i)
C          Mach1(i) = mis(i)
C        ENDDO
C        GOTO 200
C      ENDIF
C 1000 RETURN
C99001 FORMAT (/'   *** INPUT FOR SHOCK PROBLEMS ***')
C99002 FORMAT (/' INCDEQ =',L2,'   REFLEQ =',L2,'   INCDFZ =',L2,
C     &        '    REFLFZ =',L2)
C99003 FORMAT (/' WARNING!!  ONLY ',I2,' u1 OR mach1 VALUES ALLOWED ',
C     &        '(SHCK)')
C99004 FORMAT (/1p,' U1 =   ',5E13.6,/(8X,5E13.6))
C99005 FORMAT (/1p,' MACH1 =',5E13.6,/(8X,5E13.6))
C99006 FORMAT (////25X,'SHOCK WAVE PARAMETERS ASSUMING')
C99007 FORMAT (/,16X,' EQUILIBRIUM COMPOSITION FOR INCIDENT SHOCKED',
C     &        ' CONDITIONS'//)
C99008 FORMAT (/,17X,' FROZEN COMPOSITION FOR INCIDENT SHOCKED',
C     &        ' CONDITI1ONS'//)
C99009 FORMAT (/' INITIAL GAS (1)')
C99010 FORMAT (/' ITR NO.=',I3,3X,'P',I1,'/P',I1,' =',F9.4,3X,'T',I1,
C     &        '/T',I1,' =',F9.4,'   RHO2/RHO1 =',F9.6)
C99011 FORMAT (/' G(I,J)  ',3E15.8)
C99012 FORMAT (/' X       ',2E15.8)
C99013 FORMAT (/' HSUM HS UU U2 ',4E15.8)
C99014 FORMAT (/' MAX.COR.=',e13.6,' X(1)=',e13.6,' X(2)=',e13.6)
C99015 FORMAT (/6x,' WARNING!!  NO CONVERGENCE FOR u1=',F8.1,
C     &        /'  ANSWERS NOT RELIABLE, SOLUTION MAY NOT EXIST (SHCK)')
C99016 FORMAT (/' TEMPERATURE=',E12.4,' IS OUT OF EXTENDED RANGE ',
C     &        'FOR POINT',I5,' (SHCK)')
C99017 FORMAT ()
C99018 FORMAT (/' SHOCKED GAS (2)--INCIDENT--FROZEN')
C99019 FORMAT (/' SHOCKED GAS (2)--INCIDENT--EQUILIBRIUM')
C99020 FORMAT (/' SHOCKED GAS (5)--REFLECTED--FROZEN')
C99021 FORMAT (/' SHOCKED GAS (5)--REFLECTED--EQUILIBRIUM')
C99022 FORMAT (/1x,A4,' FRACTIONS'/)
CC 99023 FORMAT (' ',A16,F8.5,12F9.5)
C99023 FORMAT (' ',A16,E10.5E3,12E11.5E3)
C      END
C      SUBROUTINE THERMP
CC***********************************************************************
CC ASSIGNED THERMODYNAMIC STATES.  HP,SP,TP,UV,SV, AND TV PROBLEMS.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER iof
C      LOGICAL uv,tv,sv
C      SAVE iof
CC
C      EQUIVALENCE (Hp,Uv)
C      EQUIVALENCE (Tp,Tv)
C      EQUIVALENCE (Sp,Sv)
C      Eql = .TRUE.
C      DO 100 iof = 1,Nof
C        Oxfl = Oxf(iof)
C        CALL NEWOF
CC SET ASSIGNED P OR VOLUME
C        DO Ip = 1,Np
C          Pp = P(Ip)
CC SET ASSIGNED T
C          DO It = 1,Nt
C            Vv = V(Ip)
C            Tt = T(It)
C            CALL EQLBRM
C            IF ( Npt.EQ.0 ) GOTO 200
C            IF ( Trnspt.AND.Tt.NE.0. ) CALL TRANP
C            Isv = 0
C            IF ( Ip.NE.Np.OR.It.NE.Nt.AND.Tt.NE.0. ) THEN
C              Isv = Npt
C              IF ( Npt.NE.NCOL ) GOTO 10
C            ENDIF
C            IF ( .NOT.Hp ) WRITE (IOOUT,99001)
C            IF ( Hp ) WRITE (IOOUT,99002)
C            IF ( .NOT.Vol ) THEN
C              IF ( Hp ) WRITE (IOOUT,99006)
C              IF ( Tp ) WRITE (IOOUT,99007)
C              IF ( Sp ) WRITE (IOOUT,99008)
C            ELSE
C              IF ( Uv ) WRITE (IOOUT,99003)
C              IF ( Tv ) WRITE (IOOUT,99004)
C              IF ( Sv ) WRITE (IOOUT,99005)
C            ENDIF
C            CALL OUT1
C            WRITE (IOOUT,99009)
C            CALL OUT2
C            IF ( Trnspt ) CALL OUT4
C            CALL OUT3
C            Iplt = MIN(Iplt+Npt,500)
C            IF ( Isv.EQ.0.AND.iof.EQ.Nof ) GOTO 200
C            WRITE (IOOUT,99010)
C            Npt = 0
C 10         Npt = Npt + 1
C            IF ( .NOT.Tp.AND.Tt.NE.0. ) T(1) = Tt
C            IF ( Nt.EQ.1.AND.Np.EQ.1 ) GOTO 100
C            IF ( Ip.EQ.1.AND.It.EQ.1 ) Isv = -Isv
C            IF ( Nt.NE.1 ) THEN
C              IF ( It.EQ.Nt.OR.Tt.EQ.0. ) Isv = 0
C            ENDIF
C            CALL SETEN
C          ENDDO
C        ENDDO
C 100  CONTINUE
C 200  RETURN
C99001 FORMAT (////15X,'THERMODYNAMIC EQUILIBRIUM PROPERTIES AT ASSIGNED'
C     &        )
C99002 FORMAT (////9X,
C     &     'THERMODYNAMIC EQUILIBRIUM COMBUSTION PROPERTIES AT ASSIGNED'
C     &     )
C99003 FORMAT (/36X,' VOLUME'/)
C99004 FORMAT (/28X,'TEMPERATURE AND VOLUME'/)
C99005 FORMAT (/30X,'ENTROPY AND VOLUME'/)
C99006 FORMAT (/34X,' PRESSURES'/)
C99007 FORMAT (/27X,'TEMPERATURE AND PRESSURE'/)
C99008 FORMAT (/29X,'ENTROPY AND PRESSURE'/)
C99009 FORMAT (/' THERMODYNAMIC PROPERTIES'/)
C99010 FORMAT (////)
C      END
C      SUBROUTINE TRANIN
CC***********************************************************************
CC BRINGS IN AND SORTS OUT INPUT FOR TRANSPORT CALCULATIONS
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,ii,inds(MAXTR),ir,j,jtape(2),k,k1,k2,kt,kvc,l,loop,m,nms
C      LOGICAL change,elc1,elc2,ion1,ion2,setx
C      REAL*8 coeff,debye,ekt,enel,enmin,ionic,lamda,omega,prop,qc,ratio,
C     &       stcf(MAXTR,MAXTR),stcoef(MAXTR),te,testen,testot,total,
C     &       trc(6,3,2),wmols(MAXTR),wmred,xsel,xss(MAXTR)
C      REAL*8 DABS,DEXP,DLOG,DSQRT
C      SAVE change,coeff,debye,ekt,elc1,elc2,enel,enmin,i,ii,inds,ion1,
C     &  ion2,ionic,ir,j,jtape,k,k1,k2,kt,kvc,l,lamda,loop,m,nms,omega,
C     &  prop,qc,ratio,setx,stcf,stcoef,te,testen,testot,total,trc,wmols,
C     &  wmred,xsel,xss
CC
C      IF ( .NOT.Eql ) THEN
C        IF ( .NOT.Shock ) THEN
C          IF ( .NOT.setx ) THEN
C            setx = .TRUE.
C            Nm = nms
C            DO i = 1,Nm
C              Xs(i) = xss(i)
C              Wmol(i) = wmols(i)
C              Ind(i) = inds(i)
C            ENDDO
C          ENDIF
C          GOTO 300
C        ELSEIF ( .NOT.Incdeq ) THEN
C          IF ( Npt.LE.1 ) THEN
C            Nm = Nreac
C            DO i = 1,Nm
C              j = Jray(i)
C              Ind(i) = j
C              Wmol(i) = Mw(j)
C              Xs(i) = En(j,1)*Wm(1)
C            ENDDO
C          ENDIF
C          GOTO 300
C        ENDIF
C      ENDIF
CC PICK OUT IMPORTANT SPECIES
C      Nm = 0
C      total = 0.D0
C      enmin = 1.0D-11/Wm(Npt)
C      testot = 0.999999999D0/Wm(Npt)
C      DO i = 1,Lsave
C        j = Jcm(i)
C        IF ( En(j,Npt).LE.0.D0.AND.j.LE.Ngc ) THEN
C          IF ( (Enln(j)-Ennl+25.328436D0).GT.0.D0 ) En(j,Npt)
C     &         = DEXP(Enln(j))
C        ENDIF
C        Nm = Nm + 1
C        Ind(Nm) = j
C        total = total + En(j,Npt)
C        IF ( Mw(j).LT.1.0D0 ) enel = En(j,Npt)
C        En(j,Npt) = -En(j,Npt)
C      ENDDO
C      testen = 1.D0/(Ng*Wm(Npt))
C      loop = 0
C 100  IF ( total.LE.testot.AND.loop.LE.Ng ) THEN
C        loop = loop + 1
C        testen = testen/10.
C        DO j = 1,Ng
C          IF ( En(j,Npt).GE.testen ) THEN
C            IF ( Nm.GE.MAXTR ) THEN
C              WRITE (IOOUT,99001) Nm,Npt
C              GOTO 200
C            ELSE
C              total = total + En(j,Npt)
C              Nm = Nm + 1
C              Ind(Nm) = j
C              En(j,Npt) = -En(j,Npt)
C            ENDIF
C          ENDIF
C        ENDDO
C        IF ( testen.GT.enmin ) GOTO 100
C      ENDIF
CC CALCULATE MOLE FRACTIONS FROM THE EN(J,NPT)
C 200  DO j = 1,Ng
C        En(j,Npt) = DABS(En(j,Npt))
C      ENDDO
C      DO i = 1,Nm
C        j = Ind(i)
C        Wmol(i) = Mw(j)
C        Xs(i) = En(j,Npt)/total
C      ENDDO
C      IF ( Npt.EQ.Nfz ) THEN
C        nms = Nm
C        DO i = 1,Nm
C          xss(i) = Xs(i)
C          wmols(i) = Wmol(i)
C          inds(i) = Ind(i)
C        ENDDO
C        setx = .FALSE.
C      ENDIF
CC REWRITE REACTIONS TO ELIMINATE TRACE ELEMENTS
C      Nr = Nm - Lsave
C      IF ( Nr.NE.0 ) THEN
C        DO k = 1,MAXTR
C          DO m = 1,MAXTR
C            Stc(k,m) = 0.0D0
C          ENDDO
C        ENDDO
C        k = 1
C        DO i = Lsave + 1,Nm
C          Stc(k,i) = -1.0D0
C          j = Ind(i)
C          DO m = 1,Lsave
C            Stc(k,m) = A(m,j)
C          ENDDO
C          k = k + 1
C        ENDDO
C        DO i = 1,Nm
C          IF ( Xs(i).LT.1.0D-10 ) THEN
C            m = 1
C            change = .FALSE.
C            DO 210 j = 1,Nr
C              coeff = Stc(j,i)
C              IF ( ABS(coeff).GT.1.0D-05 ) THEN
C                IF ( .NOT.change ) THEN
C                  change = .TRUE.
C                  DO k = 1,Nm
C                    stcoef(k) = Stc(j,k)/coeff
C                  ENDDO
C                  GOTO 210
C                ELSE
C                  DO k = 1,Nm
C                    Stc(j,k) = (Stc(j,k)/coeff) - stcoef(k)
C                  ENDDO
C                ENDIF
C              ENDIF
C              DO k = 1,Nm
C                stcf(m,k) = Stc(j,k)
C              ENDDO
C              m = m + 1
C 210        CONTINUE
C            DO ii = 1,Nm
C              DO j = 1,Nr
C                Stc(j,ii) = stcf(j,ii)
C              ENDDO
C            ENDDO
C            Nr = m - 1
C          ENDIF
C        ENDDO
C      ENDIF
CC FIND TRANSPORT DATA FOR IMPORTANT INTERACTIONS
C 300  DO i = 1,Nm
C        Con(i) = 0.0
C        DO j = 1,Nm
C          Eta(i,j) = 0.0
C        ENDDO
C      ENDDO
C      REWIND IOSCH
C      DO 400 ir = 1,Ntape
C        READ (IOSCH) jtape,trc
C        DO 350 k = 1,2
C          DO i = 1,Nm
C            j = Ind(i)
C            IF ( j.EQ.jtape(k) ) THEN
C              l = i
C              IF ( k.EQ.2 ) THEN
C                kvc = 1
C 302            kt = 1
C                IF ( trc(2,1,kvc).NE.0.E0 ) THEN
C                  IF ( trc(2,2,kvc).NE.0.E0 ) THEN
C                    IF ( Tt.GT.trc(2,1,kvc) ) kt = 2
C                    IF ( trc(2,3,kvc).NE.0. ) THEN
C                      IF ( Tt.GT.trc(2,2,kvc) ) kt = 3
C                    ENDIF
C                  ENDIF
C                  prop = EXP(trc(6,kt,kvc)
C     &                   +(trc(5,kt,kvc)/Tt+trc(4,kt,kvc))
C     &                   /Tt+trc(3,kt,kvc)*Tln)
C                  IF ( kvc.EQ.2 ) THEN
C                    Con(l) = prop
C                    GOTO 400
C                  ELSE
C                    Eta(l,m) = prop
C                    IF ( l.NE.m ) Eta(m,l) = Eta(l,m)
C                  ENDIF
C                ELSEIF ( kvc.EQ.2 ) THEN
C                  GOTO 400
C                ENDIF
C                kvc = 2
C                GOTO 302
C              ELSE
C                m = i
C                GOTO 350
C              ENDIF
C            ENDIF
C          ENDDO
C          GOTO 400
C 350    CONTINUE
C 400  CONTINUE
CC MAKE ESTIMATES FOR MISSING DATA
CC
CC INCLUDES ION CROSS SECTION ESTIMATES
CC ESTIMATES FOR  E-ION, ION-ION, E-NEUTRAL, ION-NEUTRAL
CC DEBYE SHIELDING WITH IONIC CUTOFF DISTANCE
C      IF ( Ions ) THEN
C        te = Tt/1000.D0
C        ekt = 4.8032D0**2/(Boltz*te)
C        qc = 100.D0*(ekt**2)
C        xsel = enel/total
C        IF ( xsel.LT.1.0D-12 ) xsel = 1.0D-12
C        debye = ((22.5D0/Pi)*(Rr/Avgdr*100.D0)*(te/xsel))/ekt**3
C        ionic = ((810.D0/(4.0D0*Pi))*(Rr/Avgdr*100D0)*(te/xsel))
C     &          **(2.0/3.0)/ekt**2
C        lamda = DSQRT(debye+ionic)
C        lamda = MAX(lamda,2.71828183D0)
C      ENDIF
C      DO i = 1,Nm
C        k = Ind(i)
C        Cprr(i) = Cp(k)
C        IF ( .NOT.(Ions.AND.(DABS(A(Nlm,k)).EQ.1.D0).AND.
C     &       (Eta(i,i).EQ.0.D0)) ) THEN
C          IF ( Eta(i,i).EQ.0.D0 ) THEN
C            omega = DLOG(50.D0*Wmol(i)**4.6/Tt**1.4)
C            omega = MAX(omega,1.D0)
C            Eta(i,i) = Viscns*DSQRT(Wmol(i)*Tt)/omega
C          ENDIF
C          IF ( Con(i).EQ.0.D0 ) Con(i) = Eta(i,i)
C     &         *Rr*(.00375D0+.00132D0*(Cprr(i)-2.5D0))/Wmol(i)
C        ENDIF
C      ENDDO
C      DO i = 1,Nm
C        DO 450 j = i,Nm
C          ion1 = .FALSE.
C          ion2 = .FALSE.
C          elc1 = .FALSE.
C          elc2 = .FALSE.
C          omega = 0.0
C          IF ( Eta(i,j).EQ.0. ) Eta(i,j) = Eta(j,i)
C          IF ( Eta(j,i).EQ.0. ) Eta(j,i) = Eta(i,j)
C          IF ( Eta(i,j).EQ.0. ) THEN
C            IF ( Ions ) THEN
CC ESTIMATE FOR IONS
C              k1 = Ind(i)
C              k2 = Ind(j)
C              IF ( ABS(A(Nlm,k1)).EQ.1.0 ) ion1 = .TRUE.
C              IF ( ABS(A(Nlm,k2)).EQ.1.0 ) ion2 = .TRUE.
C              IF ( Wmol(i).LT.1.0 ) elc1 = .TRUE.
C              IF ( Wmol(j).LT.1.0 ) elc2 = .TRUE.
C              IF ( ion1.AND.ion2 ) omega = 1.36D0*qc*DLOG(lamda)
C              IF ( (ion1.AND.elc2).OR.(ion2.AND.elc1) )
C     &             omega = 1.29D0*qc*DLOG(lamda)
C              IF ( (ion1.AND..NOT.ion2).OR.(ion2.AND..NOT.ion1) )
C     &             omega = EXP(6.776-0.4*Tln)
C              IF ( omega.NE.0. ) THEN
C                wmred = DSQRT(2.0*Tt*Wmol(i)*Wmol(j)/(Wmol(i)+Wmol(j)))
C                Eta(i,j) = Viscns*wmred*Pi/omega
C                Eta(j,i) = Eta(i,j)
C                IF ( i.EQ.j ) THEN
C                  Cprr(i) = Cp(k1)
C                  Con(i) = Eta(i,i)
C     &                     *Rr*(.00375D0+.00132D0*(Cprr(i)-2.5D0))
C     &                     /Wmol(i)
C                ENDIF
C                GOTO 450
C              ENDIF
C            ENDIF
CC ESTIMATE FOR UNLIKE INTERACTIONS FROM RIGID SPHERE ANALOGY
C            ratio = DSQRT(Wmol(j)/Wmol(i))
C            Eta(i,j) = 5.656854D0*Eta(i,i)
C     &                 *SQRT(Wmol(j)/(Wmol(i)+Wmol(j)))
C            Eta(i,j) = Eta(i,j)/(1.D0+DSQRT(ratio*Eta(i,i)/Eta(j,j)))**2
C            Eta(j,i) = Eta(i,j)
C          ENDIF
C 450    CONTINUE
C      ENDDO
C      RETURN
C99001 FORMAT (/' WARNING!!  MAXIMUM ALLOWED NO. OF SPECIES',I3,
C     &        ' WAS USED IN ',
C     &        /' TRANSPORT PROPERTY CALCULATIONS FOR POINT',I3,
C     &        '(TRANIN))')
C      END
C      SUBROUTINE TRANP
CC***********************************************************************
CC CALCULATES GAS TRANSPORT PROPERTIES
CC
CC   NUMBER OF GASEOUS SPECIES = NM   (MAXIMUM MAXTR)
CC   NUMBER OF CHEMICAL REACTIONS = NR (NM - NLM)
CC   ARRAY OF STOICHIOMETRIC COEFFICIENTS = STC
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC LOCAL VARIABLES
C      INTEGER i,i1,j,jj,k,m,mm,nlmm,nmm
C      REAL*8 cpreac,delh(MAXTR),gmat(MAXMAT,MAXMAT+1),phi(MAXTR,MAXTR),
C     &       psi(MAXTR,MAXTR),reacon,rtpd(MAXTR,MAXTR),stx(MAXTR),
C     &       stxij(MAXTR,MAXTR),sumc,sumv,wtmol,xskm(MAXTR,MAXTR)
C      REAL*8 DABS
C      SAVE cpreac,delh,gmat,i,i1,j,jj,k,m,mm,nlmm,nmm,phi,psi,reacon,
C     &  rtpd,stx,stxij,sumc,sumv,wtmol,xskm
CC
C      CALL TRANIN
CC CALCULATE VISCOSITY AND FROZEN THERMAL CONDUCTIVITY
C      nmm = Nm - 1
C      DO i = 1,Nm
C        rtpd(i,i) = 0.D0
C        phi(i,i) = 1.D0
C        psi(i,i) = 1.D0
C      ENDDO
C      Confro(Npt) = 0.D0
C      Vis(Npt) = 0.D0
C      DO i = 1,nmm
C        i1 = i + 1
CCDIR$ IVDEP
C        DO j = i1,Nm
C          sumc = 2.D0/(Eta(i,j)*(Wmol(i)+Wmol(j)))
C          phi(i,j) = sumc*Wmol(j)*Eta(i,i)
C          phi(j,i) = sumc*Wmol(i)*Eta(j,j)
C          sumc = (Wmol(i)+Wmol(j))**2
C          psi(i,j) = phi(i,j)
C     &               *(1.D0+2.41D0*(Wmol(i)-Wmol(j))*(Wmol(i)-.142D0*
C     &               Wmol(j))/sumc)
C          psi(j,i) = phi(j,i)
C     &               *(1.D0+2.41D0*(Wmol(j)-Wmol(i))*(Wmol(j)-.142D0*
C     &               Wmol(i))/sumc)
C        ENDDO
C      ENDDO
C      DO i = 1,Nm
C        sumc = 0.D0
C        sumv = 0.D0
C        DO j = 1,Nm
C          sumc = sumc + psi(i,j)*Xs(j)
C          sumv = sumv + phi(i,j)*Xs(j)
C        ENDDO
C        Vis(Npt) = Vis(Npt) + Eta(i,i)*Xs(i)/sumv
C        Confro(Npt) = Confro(Npt) + Con(i)*Xs(i)/sumc
C      ENDDO
C      IF ( Eql.AND.Nr.GT.0 ) THEN
CC CALCULATE REACTION HEAT CAPACITY AND THERMAL CONDUCTIVITY
C        m = Nr + 1
C        DO i = 1,Nr
C          delh(i) = 0.0D0
C          DO k = 1,Lsave
C            j = Jcm(k)
C            delh(i) = Stc(i,k)*H0(j) + delh(i)
C          ENDDO
C          nlmm = Lsave + 1
C          DO k = nlmm,Nm
C            j = Ind(k)
C            delh(i) = Stc(i,k)*H0(j) + delh(i)
C          ENDDO
C          G(i,m) = delh(i)
C        ENDDO
C        DO i = 1,MAXTR
C          DO j = 1,MAXTR
C            IF ( DABS(Stc(i,j)).LT.1.0D-6 ) Stc(i,j) = 0.0D0
C          ENDDO
C        ENDDO
C        jj = Nm - 1
C        DO k = 1,jj
C          mm = k + 1
C          DO m = mm,Nm
C            rtpd(k,m) = Wmol(k)*Wmol(m)/(1.1*Eta(k,m)*(Wmol(k)+Wmol(m)))
C            xskm(k,m) = Xs(k)*Xs(m)
C            xskm(m,k) = xskm(k,m)
C            rtpd(m,k) = rtpd(k,m)
C          ENDDO
C        ENDDO
C        DO i = 1,Nr
C          DO j = i,Nr
C            G(i,j) = 0.0D0
C            gmat(i,j) = 0.0D0
C          ENDDO
C        ENDDO
C        DO k = 1,jj
C          mm = k + 1
C          DO m = mm,Nm
C            IF ( Xs(k).GE.1.0D-10.AND.Xs(m).GE.1.0D-10 ) THEN
C              DO j = 1,Nr
C                IF ( (Stc(j,k).EQ.0.D0).AND.(Stc(j,m).EQ.0.D0) ) stx(j)
C     &               = 0.D0
C                IF ( (Stc(j,k).NE.0.D0).OR.(Stc(j,m).NE.0.D0) ) stx(j)
C     &               = Xs(m)*Stc(j,k) - Xs(k)*Stc(j,m)
C              ENDDO
C              DO i = 1,Nr
C                DO j = i,Nr
C                  stxij(i,j) = stx(i)*stx(j)/xskm(k,m)
C                  G(i,j) = G(i,j) + stxij(i,j)
C                  gmat(i,j) = gmat(i,j) + stxij(i,j)*rtpd(k,m)
C                ENDDO
C              ENDDO
C            ENDIF
C          ENDDO
C        ENDDO
C        m = 1 + Nr
C        DO i = 1,Nr
CCDIR$ IVDEP
C          DO j = i,Nr
C            G(j,i) = G(i,j)
C          ENDDO
C          G(i,m) = delh(i)
C        ENDDO
C        Imat = Nr
C        CALL GAUSS
C        cpreac = 0.D0
C        DO i = 1,Nr
C          G(i,m) = delh(i)
C          cpreac = cpreac + R*delh(i)*X(i)
CCDIR$ IVDEP
C          DO j = i,Nr
C            G(i,j) = gmat(i,j)
C            G(j,i) = G(i,j)
C          ENDDO
C        ENDDO
C        CALL GAUSS
C        reacon = 0.D0
C        DO i = 1,Nr
C          reacon = reacon + R*delh(i)*X(i)
C        ENDDO
C        reacon = .6D0*reacon
C      ELSE
C        cpreac = 0.D0
C        reacon = 0.D0
C      ENDIF
CC CALCULATE OTHER ANSWERS
C      Cpfro(Npt) = 0.D0
C      wtmol = 0.D0
C      DO i = 1,Nm
C        Cpfro(Npt) = Cpfro(Npt) + Xs(i)*Cprr(i)
C        wtmol = wtmol + Xs(i)*Wmol(i)
C      ENDDO
C      Cpfro(Npt) = Cpfro(Npt)*R/wtmol
C      Confro(Npt) = Confro(Npt)/1000.D0
C      IF ( .NOT.Siunit ) Confro(Npt) = Confro(Npt)/4.184D0
C      Vis(Npt) = Vis(Npt)/1000.D0
C      Prfro(Npt) = Vis(Npt)*Cpfro(Npt)/Confro(Npt)
C      IF ( Eql ) THEN
C        cpreac = cpreac/wtmol
C        reacon = reacon/1000.D0
C        Cpeql(Npt) = cpreac + Cpfro(Npt)
C        Coneql(Npt) = Confro(Npt) + reacon
C        Preql(Npt) = Vis(Npt)*Cpeql(Npt)/Coneql(Npt)
C      ENDIF
C      END
C      SUBROUTINE UTHERM(Readok)
CC***********************************************************************
CC READ THERMO DATA FROM I/O UNIT 7 IN RECORD FORMAT AND WRITE
CC UNFORMATTED ON I/O UNIT IOTHM.  DATA ARE REORDERED GASES FIRST.
CC
CC USES SCRATCH I/O UNIT IOSCH.
CC
CC UTHERM IS CALLED FROM SUBROUTINE INPUT.
CC
CC NOTE:  THIS ROUTINE MAY BE CALLED DIRECTLY AND USED BY ITSELF TO
CC PROCESS THE THERMO DATA.
CC
CC GASEOUS SPECIES:
CC THE STANDARD TEMPERATURE RANGES TGL ARE GIVEN ON THE FIRST
CC RECORD, FOLLOWED BY THE DATE OF THE LAST DATA CHANGE THDATE.
CC
CC WHEN COEFFICIENTS ARE NOT GIVEN FOR THE THIRD TEMPERATURE
CC INTERVAL, A STRAIGHT LINE FOR CP/R IS USED.  FOR HIGH TEMPS,
CC THE EXTRAPOLATION GOES BETWEEN THE LAST POINT GIVEN AND THE
CC FOLLOWING VALUES AA AT TINF=1.D06 K:
CC      MONATOMICS  2.5
CC      DIATOMICS   4.5
CC      POLYATOMICS 3*N-1.75  (AVERAGE 1.5 AND 2)
CC
CC THE FOLLOWING EXTRAPOLATION IS NOT CURRENTLY PROGRAMED (12/9/98):
CC   FOR LOW TEMPS, THE EXTRAPOLATION GOES BETWEEN THE FIRST VALUE
CC   DOWN TO THE FOLLOWING VALUES AA AT 0 K:
CC      MONATOMICS  2.5
CC      DIATOMICS   3.5
CC      POLYATOMICS 3.75 (AVERAGE 3.5 AND 4.0)
CC
CC IF DATA ARE AVAILABLE FOR THE THIRD T INTERVAL, IFAZ (SEE
CC DEFINITION) IS SET TO -1 AND THE NAME IS ALTERED TO START WITH *.
CC
CC CONDENSED SPECIES:
CC NO EXTRAPOLATIONS ARE DONE.  TEMP INTERVALS VARY.
CC
CC SOME DEFINITIONS:
CC TGL(I)  - TEMPERATURE INTERVALS FOR GASES (I.E. 200,1000,6000,20000).
CC FILL(I) - IF TRUE, DATA MISSING FOR INTERVAL.  CURRENTLY ONLY 3RD
CC           INTERVAL CHECKED.
CC NGL     - NUMBER OF GASEOUS PRODUCTS.
CC NS      - NGL + NUMBER OF CONDENSED PRODUCT PHASES.
CC NALL    - NS + NUMBER OF REACTANT SPECIES.
CC IFAZ    - PHASE INDICATOR. GASES ARE 0, CONDENSED PHASES ARE NUMBERED
CC           STARTING WITH 1 FOR THE LOWEST T RANGE, 2 FOR THE NEXT
CC           CONTIGUOUS PHASE, ETC.
CC NTL     - NUMBER OF T INTERVALS FOR A SPECIES SET.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      LOGICAL Readok
CC LOCAL VARIABLES
C      CHARACTER*15 name
C      CHARACTER*16 namee
C      CHARACTER*65 notes
C      CHARACTER*2 sym(5)
C      CHARACTER*6 date
C      INTEGER i,ifaz,ifzm1,inew,int,j,k,kk,l,nall,ncoef,ngl,ns,ntl
C      INTEGER INDEX
C      LOGICAL fill(3)
C      REAL*8 aa,atms,cpfix,dlt,expn(8),fno(5),hform,hh,mwt,templ(9),tex,
C     &       tgl(4),thermo(9,3),tinf,tl(2),ttl,tx
C      REAL*8 DBLE,DLOG
CC
C      ngl = 0
C      ns = 0
C      nall = 0
C      ifzm1 = 0
C      inew = 0
C      tinf = 1.D06
C      REWIND IOSCH
C      READ (IOINP,99001) tgl,Thdate
C 100  DO i = 1,3
C        fill(i) = .TRUE.
C        DO j = 1,9
C          thermo(j,i) = 0.
C        ENDDO
C      ENDDO
C      hform = 0.
C      tl(1) = 0.
C      tl(2) = 0.
C      READ (IOINP,99002,END=300,ERR=400) name,notes
C      IF ( name(:3).EQ.'END'.OR.name(:3).EQ.'end' ) THEN
C        IF ( INDEX(name,'ROD').EQ.0.AND.INDEX(name,'rod').EQ.0 )
C     &       GOTO 300
C        ns = nall
C        GOTO 100
C      ENDIF
C      READ (IOINP,99003,ERR=400) ntl,date,(sym(j),fno(j),j=1,5),
C     &                 ifaz,mwt,hform
C      WRITE (IOOUT,99004) name,date,hform,notes
CC IF NTL=0, REACTANT WITHOUT COEFFICIENTS
C      IF ( ntl.EQ.0 ) THEN
C        IF ( ns.EQ.0 ) GOTO 300
C        nall = nall + 1
C        READ (IOINP,99005,ERR=400) tl,ncoef,expn,hh
C        thermo(1,1) = hform
C        WRITE (IOSCH) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,mwt,
C     &                thermo
C        GOTO 100
C      ELSEIF ( name.EQ.'Air' ) THEN
C        sym(1) = 'N'
C        fno(1) = 1.56168D0
C        sym(2) = 'O'
C        fno(2) = .419590D0
C        sym(3) = 'AR'
C        fno(3) = .009365D0
C        sym(4) = 'C'
C        fno(4) = .000319D0
C      ELSEIF ( name.EQ.'e-' ) THEN
C        mwt = 5.48579903D-04
C      ENDIF
C      DO 200 i = 1,ntl
C        READ (IOINP,99005,ERR=400) tl,ncoef,expn,hh
C        READ (IOINP,99006,ERR=400) templ
C        IF ( ifaz.EQ.0.AND.i.GT.3 ) GOTO 400
C        IF ( ifaz.LE.0 ) THEN
C          IF ( tl(2).GT.tgl(4)-.01D0 ) THEN
C            ifaz = -1
C            namee = '*'//name
C            name = namee(:15)
C          ENDIF
C          IF ( tl(1).GE.tgl(i+1) ) GOTO 200
C          int = i
C          fill(i) = .FALSE.
C        ELSE
C          int = 1
C          IF ( i.GT.1 ) THEN
C            DO k = 1,7
C              thermo(k,1) = 0.D0
C            ENDDO
C          ENDIF
C        ENDIF
C        DO 150 l = 1,ncoef
C          DO k = 1,7
C            IF ( expn(l).EQ.DBLE(k-3) ) THEN
C              thermo(k,int) = templ(l)
C              GOTO 150
C            ENDIF
C          ENDDO
C 150    CONTINUE
C        thermo(8,int) = templ(8)
C        thermo(9,int) = templ(9)
C        IF ( ifaz.GT.0 ) THEN
C          nall = nall + 1
C          IF ( ifaz.GT.ifzm1 ) THEN
C            inew = inew + 1
C          ELSE
C            inew = i
C          ENDIF
C          WRITE (IOSCH) name,ntl,date,(sym(j),fno(j),j=1,5),inew,tl,mwt,
C     &                  thermo
C        ENDIF
C 200  CONTINUE
C      ifzm1 = ifaz
C      IF ( ifaz.LE.0 ) THEN
C        inew = 0
C        nall = nall + 1
C        IF ( ifaz.LE.0.AND.ns.EQ.0 ) THEN
C          ngl = ngl + 1
C          IF ( fill(3) ) THEN
C            atms = 0.
C            DO i = 1,5
C              IF ( sym(i).EQ.' '.OR.sym(i).EQ.'E' ) GOTO 210
C              atms = atms + fno(i)
C            ENDDO
CC FOR GASES WITH NO COEFFICIENTS FOR TGL(3)-TGL(4) INTERVAL,
CC CALCULATE ESTIMATED COEFFICIENTS. (STRAIGHT LINE FOR CP/R)
C 210        aa = 2.5D0
C            IF ( atms.GT.1.9 ) aa = 4.5D0
C            IF ( atms.GT.2.1 ) aa = 3.*atms - 1.75D0
C            ttl = tl(2)
C            tx = ttl - tinf
C            cpfix = 0
C            templ(8) = 0.
C            templ(9) = 0.
C            dlt = DLOG(ttl)
C            DO k = 7,1, - 1
C              kk = k - 3
C              IF ( kk.EQ.0 ) THEN
C                cpfix = cpfix + thermo(k,2)
C                templ(8) = templ(8) + thermo(k,2)
C                templ(9) = templ(9) + thermo(k,2)*dlt
C              ELSE
C                tex = ttl**kk
C                cpfix = cpfix + thermo(k,2)*tex
C                templ(9) = templ(9) + thermo(k,2)*tex/kk
C                IF ( kk.EQ.-1 ) THEN
C                  templ(8) = templ(8) + thermo(k,2)*dlt/ttl
C                ELSE
C                  templ(8) = templ(8) + thermo(k,2)*tex/(kk+1)
C                ENDIF
C              ENDIF
C            ENDDO
C            templ(2) = (cpfix-aa)/tx
C            thermo(4,3) = templ(2)
C            templ(1) = cpfix - ttl*templ(2)
C            thermo(3,3) = templ(1)
C            thermo(8,3) = thermo(8,2)
C     &                    + ttl*(templ(8)-templ(1)-.5*templ(2)*ttl)
C            thermo(9,3) = -templ(1)*dlt + thermo(9,2) + templ(9)
C     &                    - templ(2)*ttl
C          ENDIF
C        ENDIF
CC WRITE COEFFICIENTS ON SCRATCH I/O UNIT IOSCH
C        WRITE (IOSCH) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,mwt,
C     &                thermo
C      ENDIF
C      GOTO 100
CC END OF DATA. COPY CONDENSED & REACTANT DATA FROM IOSCH & ADD TO IOTHM.
C 300  REWIND IOSCH
C      IF ( ns.EQ.0 ) ns = nall
C      WRITE (IOTHM) tgl,ngl,ns,nall,Thdate
CC WRITE GASEOUS PRODUCTS ON IOTHM
C      IF ( ngl.NE.0 ) THEN
C        DO i = 1,ns
C          READ (IOSCH) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,mwt,
C     &                 thermo
C          IF ( ifaz.LE.0 ) WRITE (IOTHM) name,ntl,date,
C     &                            (sym(j),fno(j),j=1,5),ifaz,tl,mwt,
C     &                            thermo
C        ENDDO
C      ENDIF
C      IF ( ngl.NE.nall ) THEN
CC WRITE CONDENSED PRODUCTS AND REACTANTS ON IOTHM
C        REWIND IOSCH
C        DO i = 1,nall
C          READ (IOSCH) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,mwt,
C     &                 thermo
C          IF ( i.GT.ns ) THEN
C            WRITE (IOTHM) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,
C     &                    mwt,thermo(1,1)
C            IF ( ntl.GT.0 ) WRITE (IOTHM) thermo
C          ELSEIF ( ifaz.GT.0 ) THEN
C            WRITE (IOTHM) name,ntl,date,(sym(j),fno(j),j=1,5),ifaz,tl,
C     &                    mwt,(thermo(k,1),k=1,9)
C          ENDIF
C        ENDDO
C      ENDIF
C      RETURN
C 400  WRITE (IOOUT,99007) name
C      Readok = .FALSE.
C      RETURN
C99001 FORMAT (4F10.3,a10)
C99002 FORMAT (a15,a65)
C99003 FORMAT (i2,1x,a6,1x,5(a2,f6.2),i2,f13.5,f15.3)
C99004 FORMAT (' ',a15,2x,a6,e15.6,2x,a65)
C99005 FORMAT (2F11.3,i1,8F5.1,2x,f15.3)
C99006 FORMAT (5D16.8/2D16.8,16x,2D16.8)
C99007 FORMAT (/' ERROR IN PROCESSING thermo.inp AT OR NEAR ',A15,
C     &        ' (UTHERM)')
C      END
C      SUBROUTINE UTRAN(Readok)
CC***********************************************************************
CC READ TRANSPORT PROPERTIES FORM I/O UNIT 7 IN RECORD FORMAT AND WRITE
CC UNFORMATTED ON I/O UNIT IOTRN.  USES SCRATCH I/O UNIT IOSCH.
CC
CC UTRAN IS CALLED FROM SUBROUTINE INPUT AFTER A RECORD WITH 'tran'
CC IN COLUMNS 1-4 HAS BEEN READ.
CC
CC NOTE:  THIS ROUTINE MAY BE CALLED DIRECTLY  AND USED BY ITSELF TO
CC PROCESS THE TRANSPORT PROPERTY DATA.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      LOGICAL Readok
CC LOCAL VARIABLES
C      CHARACTER*16 tname(2)
C      CHARACTER*1 vorc
C      INTEGER i,ic,in,iv,j,k,ncc,nn,ns,nv
C      REAL*8 cc,tc(36),tcin(6),trcoef(6,3,2),vvl
CC
C      EQUIVALENCE (tc(1),trcoef(1,1,1))
C      ns = 0
C      REWIND IOSCH
C 100  DO i = 1,36
C        tc(i) = 0.
C      ENDDO
C      READ (IOINP,99001) tname,vvl,nv,cc,ncc
C      IF ( tname(1).EQ.'end'.OR.tname(1).EQ.'LAST' ) THEN
C        WRITE (IOTRN) ns
C        REWIND IOSCH
C        DO i = 1,ns
C          READ (IOSCH,ERR=200) tname,trcoef
C          WRITE (IOTRN) tname,trcoef
C        ENDDO
C        GOTO 300
C      ELSE
C        ic = 0
C        iv = 0
C        nn = nv + ncc
C        IF ( nv.LE.3.AND.ncc.LE.3 ) THEN
C          DO in = 1,nn
C            READ (IOINP,99002) vorc,tcin
C            IF ( vorc.EQ.'C' ) THEN
C              k = 2
C              ic = ic + 1
C              j = ic
C            ELSE
C              k = 1
C              iv = iv + 1
C              j = iv
C            ENDIF
C            IF ( j.GT.3 ) GOTO 200
C            DO i = 1,6
C              trcoef(i,j,k) = tcin(i)
C            ENDDO
C          ENDDO
C          ns = ns + 1
C          WRITE (IOSCH) tname,trcoef
C          GOTO 100
C        ENDIF
C      ENDIF
C 200  WRITE (IOOUT,99003) tname
C      Readok = .FALSE.
C 300  RETURN
C99001 FORMAT (2A16,2X,A1,I1,A1,I1)
C99002 FORMAT (1X,A1,2F9.2,4E15.8)
C99003 FORMAT (/' ERROR IN PROCESSING trans.inp AT OR NEAR (UTRAN)',/1X,
C     &        2A16)
C      END
C      SUBROUTINE VARFMT(Vx)
CC***********************************************************************
CC SET DECIMAL PLACES ACCORDING TO NUMBER SIZE FOR F-FORMAT IN
CC VARIABLE FORMAT FMT.
CC***********************************************************************
C      IMPLICIT NONE
CC***********************************************************************
CC                            cea.include  
CC***********************************************************************
CC
CC  The following parameters set the maximum dimensions for many variables
CC    They are defined in part 2, page 39 of the manuals, NASA RP-1311.
CC    The variable NCOL set the number of columns in the output.  It may
CC    be increased for wider paper or smaller fonts.
CC
C      INTEGER MAXNGC,MAXNC,NCOL,MAXMAT,MAXTR,MAXR,MAXEL,MAXNG,MAXMIX,
C     &        MAXT,MAXPV
C      PARAMETER (MAXNGC=600)
C      PARAMETER (MAXNC=300)
C      PARAMETER (NCOL=8)
C      PARAMETER (MAXMAT=50)
C      PARAMETER (MAXTR=50)
C      PARAMETER (MAXR=24)
C      PARAMETER (MAXEL=20)
C      PARAMETER (MAXNG=400)
C      PARAMETER (MAXMIX=52)
C      PARAMETER (MAXT=51)
C      PARAMETER (MAXPV=26)
CC
CC  The following parameters set the input/output unit numbers.  These
CC    numbers are also defined in the manual, part2 p39, and may be 
CC    adjusted as desired.
CC
C      INTEGER IOSCH,IOTHM,IOPLT,IOTRN,IOINP,IOOUT
C      PARAMETER (IOINP= 7)
C      PARAMETER (IOOUT= 8)
C      PARAMETER (IOSCH=13)
C      PARAMETER (IOTHM=14)
C      PARAMETER (IOPLT=15)
C      PARAMETER (IOTRN=18)
CC***********************************************************************
C      REAL*8 Enn,Ennl,Enlsav,Ensave,Sumn
C      REAL*8 Deln(MAXNGC),Enln(MAXNGC),Sln(MAXNGC)
C      REAL*8 En(MAXNGC,NCOL)
C      COMMON /COMP  / Deln,En,Enln,Enn,Ennl,Enlsav,Ensave,Sln,Sumn
CC
C      INTEGER Ip,Iplt,It,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,Nonly,Np,Npr,Npt,
C     &        Ngc,Nsert,Nspr,Nspx,Nt
C      INTEGER Jcond(45),Jx(MAXEL),Nfla(MAXR),Ifz(MAXNC)
C      COMMON /INDX  / Ip,Iplt,It,Jcond,Jx,Nc,Ng,Ngp1,Nlm,Nplt,Nof,Nomit,
C     &                Nonly,Np,Npr,Npt,Ngc,Nsert,Nspr,Nspx,Nt,Nfla,Ifz
CC
C      REAL*8 Cpmix,Wmix,Bcheck
C      REAL*8 Am(2),Hpp(2),Vmin(2),Vpls(2),Wp(2),Atmwt(100),Oxf(MAXMIX),
C     &       P(MAXPV),Rh(2),T(MAXT),V(MAXPV),Valnce(100)
C      REAL*8 B0p(MAXEL,2)
C      COMMON /INPT  / Am,B0p,Cpmix,Hpp,Vmin,Vpls,Wmix,Wp,Atmwt,Bcheck,
C     &                Oxf,P,Rh,T,V,Valnce
CC
C      INTEGER Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
C      COMMON /MISCI / Imat,Iq1,Isv,Jliq,Jsol,Lsave,Msing
CC
C      LOGICAL Convg,Debug(NCOL),Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &        Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,Vol
C      COMMON /MISCL / Convg,Debug,Detdbg,Detn,Eql,Gonly,Hp,Ions,Massf,
C     &                Moles,Newr,Pderiv,Shock,Short,Siunit,Sp,Tp,Trnspt,
C     &                Vol
CC
C      REAL*8 Avgdr,Boltz,Eqrat,Hsub0,Oxfl,Pi,Pp,R,Rr,Size,S0,Tln,Tm,
C     &       Trace,Tt,Viscns,Vv
C      REAL*8 Atwt(MAXEL),B0(MAXEL),X(MAXMAT)
C      REAL*8 A(MAXEL,MAXNGC),G(MAXMAT,MAXMAT+1)
C      COMMON /MISCR / A,Atwt,Avgdr,Boltz,B0,Eqrat,G,Hsub0,Oxfl,Pi,Pp,R,
C     &                Rr,Size,S0,Tln,Tm,Trace,Tt,Viscns,Vv,X
CC
C      CHARACTER*2 Elmt(MAXEL),Ratom(MAXR,12),Symbol(100)
C      CHARACTER*4 Fmt(30)
C      CHARACTER*8 Fox(MAXR)
C      CHARACTER*10 Thdate
C      CHARACTER*15 Case,Energy(MAXR),Omit(0:MAXNGC),Pltvar(20),
C     &             Prod(0:MAXNGC),Rname(MAXR)
C      CHARACTER*200 Pfile
C      COMMON /CDATA / Case,Elmt,Energy,Fmt,Fox,Omit,Pltvar,Prod,Ratom,
C     &                Rname,Symbol,Thdate,Pfile
CC
C      REAL*8 Cpr(NCOL),Dlvpt(NCOL),Dlvtp(NCOL),Gammas(NCOL),Hsum(NCOL),
C     &       Ppp(NCOL),Ssum(NCOL),Totn(NCOL),Ttt(NCOL),Vlm(NCOL),
C     &       Wm(NCOL)
C      REAL*8 Pltout(500,20)
C      COMMON /PRTOUT/ Cpr,Dlvpt,Dlvtp,Gammas,Hsum,Ppp,Ssum,Totn,Ttt,Vlm,
C     &                Wm,Pltout
CC
C      INTEGER Nreac
C      INTEGER Jray(MAXR)
C      REAL*8 Dens(MAXR),Enth(MAXR),Pecwt(MAXR),Rmw(MAXR),Rtemp(MAXR)
C      REAL*8 Rnum(MAXR,12)
C      COMMON /REACTN/ Dens,Enth,Pecwt,Rmw,Rnum,Rtemp,Jray,Nreac
CC
C      REAL*8 Cpsum
C      REAL*8 Cft(MAXNC,9),Coef(MAXNG,9,3),Temp(2,MAXNC)
C      REAL*8 Cp(MAXNGC),H0(MAXNGC),Mu(MAXNGC),Mw(MAXNGC),S(MAXNGC),Tg(4)
C      COMMON /THERM / Cft,Coef,Cp,Cpsum,H0,Mu,Mw,S,Temp,Tg
CC
C      INTEGER Iopt,Isup,Nfz,Npp,Nsub,Nsup
C      LOGICAL Area,Debugf,Fac,Froz,Page1,Rkt
C      REAL*8 Acat,Awt,Cstr,Tcest,Ma
C      REAL*8 Aeat(NCOL),App(NCOL),Pcp(2*NCOL),Sonvel(NCOL),Spim(NCOL),
C     &       Subar(13),Supar(13),Vmoc(NCOL)
C      COMMON /ROCKT / Acat,Aeat,App,Awt,Cstr,Ma,Pcp,Sonvel,Spim,Subar,
C     &                Supar,Vmoc,Tcest,Area,Iopt,Debugf,Fac,Froz,Isup,
C     &                Nfz,Npp,Nsub,Nsup,Page1,Rkt
CC
C      INTEGER Nsk
C      LOGICAL Incdeq,Incdfz,Refleq,Reflfz,Shkdbg
C      REAL*8 U1(NCOL),Mach1(NCOL),A1,Gamma1
C      COMMON /SHOCKS/ U1,Mach1,A1,Gamma1,Incdeq,Incdfz,Refleq,Reflfz,
C     &                Shkdbg,Nsk
CC
C      INTEGER Nm,Nr,Ntape
C      INTEGER Ind(MAXTR),Jcm(MAXEL)
C      REAL*8 Cprr(MAXTR),Con(MAXTR),Wmol(MAXTR),Xs(MAXTR)
C      REAL*8 Eta(MAXTR,MAXTR),Stc(MAXTR,MAXTR)
C      COMMON /TRNP  / Cprr,Con,Eta,Wmol,Xs,Stc,Ind,Jcm,Nm,Nr,Ntape
CC
C      REAL*8 Coneql(NCOL),Confro(NCOL),Cpeql(NCOL),Cpfro(NCOL),
C     &       Preql(NCOL),Prfro(NCOL),Vis(NCOL)
C      COMMON /TRPTS / Coneql,Confro,Cpeql,Cpfro,Preql,Prfro,Vis
C
CC   ------------- end of cea include file --------------
CC DUMMY ARGUMENTS
C      REAL*8 Vx(NCOL)
CC LOCAL VARIABLES
C      INTEGER i,k
C      REAL*8 vi
C      REAL*8 DABS
C      SAVE i,k,vi
CC
C      DO i = 1,Npt
C        vi = DABS(Vx(i))
C        k = 2*i + 3
C        Fmt(k) = '5,'
C        IF ( vi.GE.1. ) Fmt(k) = '4,'
C        IF ( vi.GE.10. ) Fmt(k) = '3,'
C        IF ( vi.GE.100. ) Fmt(k) = '3,' ! Bu satırı ben değiştirdim.
C        IF ( vi.GE.10000. ) Fmt(k) = '1,'
C        IF ( vi.GE.1000000. ) Fmt(k) = '0,'
C      ENDDO
C      Fmt(29)(2:) = ' '
C      END
C
C
