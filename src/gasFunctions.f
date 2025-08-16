      SUBROUTINE TS_XM2T(TS,XM,FAR,WAR,T)
C     THIS IS THE SUBROUTINE TO CALCULATE TOTAL TEMPERATURE
C     BY USING STATIC TEMPERATURE AND MACH NUMBER. 
C     TOTAL ENTHALPY DEFINITION IS USED TO DO CALCULATIONS. INPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
C     XM = MACH NUMBER
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,XM,FAR,WAR,T
      REAL*8 :: HS, H, VEL
      INTEGER :: TGUESS_INTEGER
      
      TGUESS_INTEGER = TS * ( 1.0D0 + 0.18D0 * XM ** 2.0D0 )
      CALL T2H(TS, FAR, WAR, HS)
      CALL XM2VEL(XM, FAR, WAR, TS, VEL)
      H = HS + ( VEL ** 2.0D0 ) / 2.0D0
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTTS_XM2T
C     THIS IS THE UNIT TEST FOR TS & XM TO T SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,XM,FAR,WAR,T,TREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Ts&Mach to T function:"
      PRINT *, " 1st Case: ISA+34K 100pctRelHum Nozzle ",
     & "Exit Reheat on"

      TREF = 2019.26D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      TS = 1566.72D0
      XM = 1.50373D0
      CALL TS_XM2T(TS,XM,FAR,WAR,T)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (T - TREF) / TREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE XM2VEL(XM, FAR, WAR, TS, VEL)
C     THIS IS THE SUBROUTINE TO CALCULATE THE VELOCITY FOR A
C     GIVEN MACH NUMBER.
C     INPUTS ARE:
C     XM = MACH NUMBER
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     TS = STATIC TEMPERATURE [K]
C     OUTPUTS ARE:
C     VEL = VELOCITY [M/S]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: XM, FAR, WAR, TS, VEL
      REAL*8 :: SONICVEL
      
      CALL T2SONICVEL(TS, FAR, WAR, SONICVEL)
      VEL = SONICVEL * XM
      
      RETURN
      END
      
      
      
      SUBROUTINE UTXM2VEL
C     THIS IS THE UNIT TEST FOR XM2VEL SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: XM, FAR, WAR, TS, VEL, VELREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Mach to velocity function:"
      PRINT *, " 1st Case: ISA+34K 100pctRelHum Reheat on ",
     & "Nozzle Exit"

      VELREF = 1152.24D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      TS = 1566.72D0
      XM = 1.50373
      CALL XM2VEL(XM, FAR, WAR, TS, VEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', VELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', VEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (VEL - VELREF) / VELREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE TS_VEL2T(TS,VEL,FAR,WAR,T)
C     THIS IS THE SUBROUTINE TO CALCULATE TOTAL TEMPERATURE
C     BY USING STATIC TEMPERATURE AND VELOCITY. 
C     TOTAL ENTHALPY DEFINITION IS USED TO DO CALCULATIONS. INPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
C     VEL = VELOCITY [M/S]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,VEL,FAR,WAR,T
      REAL*8 :: HS, H
      INTEGER :: TGUESS_INTEGER
      REAL*8 :: SONICVEL
      
      CALL T2SONICVEL(TS, FAR, WAR, SONICVEL)
      TGUESS_INTEGER = TS * ( 1.0D0 + 0.18D0 * 
     &                       (VEL/SONICVEL) ** 2.0D0 )

      CALL T2H(TS, FAR, WAR, HS)
      H = HS + ( VEL ** 2.0D0 ) / 2.0D0
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTTS_VEL2T
C     THIS IS THE UNIT TEST FOR TS & VEL TO T SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,VEL,FAR,WAR,T,TREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Ts&Vel to T function:"
      PRINT *, " 1st Case: ISA+34K 100pctRelHum Reheat on ",
     & "Nozzle Exit"    

      TREF = 2019.26D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      TS = 1566.72D0
      VEL = 1152.24D0
      CALL TS_VEL2T(TS,VEL,FAR,WAR,T)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (T - TREF) / TREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE T_XM2TS(T,XM,FAR,WAR,TS)
C     THIS IS THE SUBROUTINE TO CALCULATE STATIC TEMPERATURE
C     BY USING TOTAL TEMPERATURE AND MACH NUMBER. 
C     TOTAL ENTHALPY DEFINITION IS USED ITERATIVELY TO DO CALCULATIONS.
C     INPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
C     XM = MACH NUMBER
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,XM,FAR,WAR,TS
      REAL*8 :: HS, H, VEL
      INTEGER :: ITERCOUNTER, MAXITERNUMBER
      REAL*8 :: X1, X2, X3, FT_XM2TS
      DATA MAXITERNUMBER / 50 /
      
      CALL INITIALGUESST_XM2TS(T,XM,X1,X2)
      X3 = 0.0D0
      ITERCOUNTER = 0
      
      DO WHILE ( ( ABS( 1.0D0 - X3/X1 ) .GT. 1E-4 ) .AND.
     &                     ( ITERCOUNTER .LE. MAXITERNUMBER ) )
        X3 = X2 - FT_XM2TS(X2,XM,FAR,WAR,T) * ( ( X2 - X1 ) / 
     &   ( FT_XM2TS(X2,XM,FAR,WAR,T) - 
     &     FT_XM2TS(X1,XM,FAR,WAR,T) ) )
        X1 = X2
        X2 = X3
        ITERCOUNTER = ITERCOUNTER + 1
      ENDDO
      
      IF (ITERCOUNTER .EQ. MAXITERNUMBER) THEN
        PRINT*, "Warning: Max iter number reached on T_XM2TS",
     &" function. Be careful with your calculations."   
      ENDIF
      
      TS = X3
      
      RETURN
      END



      SUBROUTINE INITIALGUESST_XM2TS(T,XM,X1,X2)
C     THIS SUBROUTINE IS WRITTEN TO MAKE
C     INITIAL GUESSES FOR THE FUNCTION
C     TOTAL TO STATIC TEMPERATURE.
C     IF A BETTER METHOD IS FOUND FOR
C     THE ESTIMATION OF INITIAL GUESSES
C     FOR AN OPTIMIZATION PROBLEM, WE
C     CAN EMBED IT HERE, INSHA ALLAH.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X1, X2, T, XM
      
      X1 = T / ( 1.0D0 + 0.18D0 * XM ** 2.0D0 )
      X2 = X1 + 15.0D0
      
      RETURN
      END
      
      
      
      REAL*8 FUNCTION FT_XM2TS(TS,XM,FAR,WAR,TREF)
C     ITERATIVE SOLUTION FUNCTION FOR T_XM2TS SUBROUTINE.
C     INPUTS ARE:
C     TS = GUESS STATIC TEMPERATURE [K]
C     XM = MACH NUMBER
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     TREF = REFERENCE TOTAL TEMPERATURE [K]
C     OUTPUT IS THE FUNCTION ITSELF.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS, XM, FAR, WAR, TREF, T
      
      CALL TS_XM2T(TS,XM,FAR,WAR,T)
      FT_XM2TS = T - TREF      
      
      RETURN
      END
      
      
      
      SUBROUTINE UTT_XM2TS
C     THIS IS THE UNIT TEST FOR T & XM TO TS SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,XM,FAR,WAR,TS,TSREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T&Mach to Ts function:"
      PRINT *, " 1st Case: ISA+34K 100pctRelHum Reheat on ",
     & "Nozzle Exit"     

      TSREF = 1566.72D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      T = 2019.26D0
      XM = 1.50373
      CALL T_XM2TS(T,XM,FAR,WAR,TS)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TSREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', TS
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (TS - TSREF) / TSREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE T_VEL2TS(T,VEL,FAR,WAR,TS)
C     THIS IS THE SUBROUTINE TO CALCULATE STATIC TEMPERATURE
C     BY USING TOTAL TEMPERATURE AND VELOCITY. 
C     TOTAL ENTHALPY DEFINITION IS USED TO DO CALCULATIONS.
C     INPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
C     VEL = VELOCITY [M/S]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,VEL,FAR,WAR,TS
      REAL*8 :: HS, H
      INTEGER :: TGUESS_INTEGER
      REAL*8 :: SONICVEL
      
      CALL T2SONICVEL(TS, FAR, WAR, SONICVEL)
      TGUESS_INTEGER = T / ( 1.0D0 + 0.18D0 * 
     &                      (VEL/SONICVEL) ** 2.0D0 )
      CALL T2H(T, FAR, WAR, H)
      HS = H - ( VEL ** 2.0D0 ) / 2.0D0
      CALL H2T(HS, TGUESS_INTEGER, FAR, WAR, TS)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTT_VEL2TS
C     THIS IS THE UNIT TEST FOR T & VEL TO TS SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,VEL,FAR,WAR,TS,TSREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T&Velocity to Ts function:"
      PRINT *, " 1st Case: ISA+34K 100pctRelHum Reheat on ",
     & "Nozzle Exit"     

      TSREF = 1566.72D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      T = 2019.26D0
      VEL = 1152.24D0
      CALL T_VEL2TS(T,VEL,FAR,WAR,TS)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TSREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', TS
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (TS - TSREF) / TSREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE ISENTROPICPQP(T1,T2IS,FAR,WAR,PQP)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE PRESSURE RATIO
C     FOR AN ISENTROPIC PROCESS. F3.19 OF WALSH&FLETCHER IS USED.
C     INPUTS ARE:
C     T1 = PROCESS INLET TEMPERATURE [K]
C     T2IS = PROCESS EXIT TEMPERATURE IF THE PROCESS WOULD BE ISENTROPIC [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     PQP = CORRESPONDING PRESSURE RATIO (P2 / P1)
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      
      REAL*8 :: T1,T2IS,FAR,WAR,PQP
      REAL*8 :: FI1, FI2IS
      
      CALL T2FI(T1, FAR, WAR, FI1)
      CALL T2FI(T2IS, FAR, WAR, FI2IS)
      PQP = EXP(FI2IS - FI1)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTISENTROPICPQP
C     THIS IS THE UNIT TEST FOR ISENTROPICPQP FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T1,T2IS,FAR,WAR,PQP,PQPREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Isentropic PqP function:"
      PRINT *, " 1st Case: ISA 100pctRelHum PQP=30"     

      PQPREF = 30.0D0
      FAR = 0.0D0
      WAR = 0.010691D0
      T1 = 288.15D0
      T2IS = 740.994D0
      CALL ISENTROPICPQP(T1,T2IS,FAR,WAR,PQP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', PQPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', PQP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (PQP - PQPREF) / PQPREF ) * 100.0D0, ' %' 

      PRINT *, " 2nd Case: ISA+34K 100pctRelHum PQP=30"     

      PQPREF = 30.0D0
      FAR = 0.0D0
      WAR = 0.082173D0
      T1 = 322.15D0
      T2IS = 808.202D0
      CALL ISENTROPICPQP(T1,T2IS,FAR,WAR,PQP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', PQPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', PQP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (PQP - PQPREF) / PQPREF ) * 100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE ISENTROPICT2(T1,PQP,FAR,WAR,T2IS)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE EXIT TEMPERATURE
C     FOR AN ISENTROPIC PROCESS. F3.19 OF WALSH&FLETCHER IS USED.
C     INPUTS ARE:
C     T1 = PROCESS INLET TEMPERATURE [K]
C     PQP = PRESSURE RATIO
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     T2IS = PROCESS EXIT TEMPERATURE IF THE PROCESS WOULD BE ISENTROPIC [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      
      REAL*8 :: T1,PQP,FAR,WAR,T2IS
      REAL*8 :: FI1, FI2IS
      REAL*8 :: LN
      INTEGER :: TGUESS_INTEGER
      
      CALL T2FI(T1, FAR, WAR, FI1)
      FI2IS = FI1 + LN(PQP)
      TGUESS_INTEGER = PQP ** 0.27D0 * T1 ! FROM MATTINGLY ENGINE DESIGN BOOK,
C                                           (4.5B-CPG), GAMMA ASSUMED SOMEWHERE
C                                           NEAR 1.37
      CALL FI2T(FI2IS, TGUESS_INTEGER, FAR, WAR, T2IS)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTISENTROPICT2
C     THIS IS THE UNIT TEST FOR ISENTROPICT2 FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T1,PQP,FAR,WAR,T2IS,T2ISREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Isentropic T2 function:"
      PRINT *, " 1st Case: ISA 100pctRelHum PQP=30"      

      T2ISREF = 740.994D0
      FAR = 0.0D0
      WAR = 0.010691D0
      T1 = 288.15D0
      PQP = 30.0D0
      CALL ISENTROPICT2(T1,PQP,FAR,WAR,T2IS)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', T2ISREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2IS
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (T2IS - T2ISREF) / T2ISREF ) * 100.0D0, ' %'

      PRINT *, " 2nd Case: ISA+34 100pctRelHum PQP=30"      

      T2ISREF = 808.202D0
      FAR = 0.0D0
      WAR = 0.082173D0
      T1 = 322.15D0
      PQP = 30.0D0
      CALL ISENTROPICT2(T1,PQP,FAR,WAR,T2IS)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', T2ISREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2IS
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (T2IS - T2ISREF) / T2ISREF ) * 100.0D0, ' %'

      RETURN
      END
      
      
      
      SUBROUTINE TS_T2XM(TS,T,FAR,WAR,XM)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE MACH NUMBER
C     BY USING STATIC AND TOTAL TEMPERATURE VALUES. INPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
C     T = TOTAL TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     XM = MACH NUMBER
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,T,FAR,WAR,XM
      REAL*8 :: SONICVEL, VEL, HS, H
      REAL*8 :: SQRT1
      
      CALL T2SONICVEL(TS, FAR, WAR, SONICVEL)
      CALL T2H(TS, FAR, WAR, HS)
      CALL T2H(T, FAR, WAR, H)
      VEL = SQRT1( 2.0D0 * ( H - HS ) )
      XM = VEL / SONICVEL
      
      RETURN
      END
      
      
      
      SUBROUTINE UTTS_T2XM
C     THIS IS THE UNIT TEST FOR TS_T2XM FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,T,FAR,WAR,XM,XMREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T & Ts to Mach function:"
      PRINT *, " 1st Case: ISA+34 100pctRelHum Reheat on ",
     & "Nozzle Exit"

      XMREF = 1.50373D0
      FAR = 0.062328D0
      WAR = 0.082173D0
      T = 2007.78D0
      TS = 1558.15D0
      CALL TS_T2XM(TS,T,FAR,WAR,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      SUBROUTINE T_P_PS2XM(T,P,PS,FAR,WAR,XM)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE MACH NUMBER
C     FROM GIVEN TOTAL TEMPERATURE, TOTAL PRESSURE AND
C     STATIC PRESSURE. INPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
C     P = TOTAL PRESSURE [PA]
C     PS = TOTAL PRESSURE [PA]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     XM = MACH NUMBER
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,P,PS,FAR,WAR,XM
      REAL*8 :: PQP, TS
      
C     SINCE WE WILL TRY TO FIND TS FROM T, PQP WILL BE
C     IN REVERSE ORDER, PS/P.
      PQP = PS / P
      CALL ISENTROPICT2(T,PQP,FAR,WAR,TS)
      CALL TS_T2XM(TS,T,FAR,WAR,XM)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTT_P_PS2XM
C     THIS IS THE UNIT TEST FOR T_P_PS2XM FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,P,PS,FAR,WAR,XM,XMREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T, P & Ps to Mach function:"
      PRINT *, " 1st Case: ISA+34 100pctRelHum Reheat on ",
     & "Nozzle Exit"  

      XMREF = 1.50373D0
      FAR = 0.062328D0
      WAR = 0.082173D0
      T = 2007.78D0
      P = 532542.0D0
      PS = 152473.0D0
      CALL T_P_PS2XM(T,P,PS,FAR,WAR,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'

      PRINT *, " 2nd Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"  

      XMREF = 1.50538D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      T = 2010.18D0
      P = 638010.0D0
      PS = 181418.0D0
      CALL T_P_PS2XM(T,P,PS,FAR,WAR,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'

      RETURN
      END
      
      
      
      SUBROUTINE TS_P_PS2XM(TS,P,PS,FAR,WAR,XM)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE MACH NUMBER
C     FROM GIVEN STATIC TEMPERATURE, TOTAL PRESSURE AND
C     STATIC PRESSURE. INPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
C     P = TOTAL PRESSURE [PA]
C     PS = TOTAL PRESSURE [PA]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     XM = MACH NUMBER
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,P,PS,FAR,WAR,XM
      REAL*8 :: PQP, T
      
C     SINCE WE WILL TRY TO FIND T FROM TS, PQP WILL BE
C     IN NORMAL ORDER, P/PS.
      PQP = P / PS
      CALL ISENTROPICT2(TS,PQP,FAR,WAR,T)
      CALL TS_T2XM(TS,T,FAR,WAR,XM)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTTS_P_PS2XM
C     THIS IS THE UNIT TEST FOR T_P_PS2XM FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,P,PS,FAR,WAR,XM,XMREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Ts, P & Ps to Mach function:"
      PRINT *, " 1st Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"    

      XMREF = 1.50538D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      TS = 1545.72D0
      P = 638010.0D0
      PS = 181418.0D0
      CALL TS_P_PS2XM(TS,P,PS,FAR,WAR,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'
      
      RETURN
      END      
      
      

      SUBROUTINE T_TS_PS2P(T,TS,PS,FAR,WAR,P)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE TOTAL
C     PRESSURE FROM TOTAL TEMPERATURE, STATIC TEMPERATURE
C     AND STATIC PRESSURE. F3.19 OF WALSH&FLETCHER IS USED.
C     INPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
C     TS = STATIC TEMPERATURE [K]
C     PS = STATIC PRESSURE [PA]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     P = TOTAL PRESSURE [PA]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,TS,PS,FAR,WAR,P
      REAL*8 :: PQP
      
      CALL ISENTROPICPQP(T,TS,FAR,WAR,PQP)
      P = PS / PQP
      
      RETURN
      END
      
      
      
      SUBROUTINE UTT_TS_PS2P
C     THIS IS THE UNIT TEST FOR T_TS_PS2P FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS,T,PS,FAR,WAR,P,PREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T, Ts & Ps to P function:"
      PRINT *, " 1st Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"       

      PREF = 638010.0D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      TS = 1545.72D0
      T = 2010.18D0
      PS = 181418.0D0
      CALL T_TS_PS2P(T,TS,PS,FAR,WAR,P)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', PREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', P
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (P - PREF) / PREF ) * 100.0D0, ' %'
      
      RETURN
      END      
      
      
      
      SUBROUTINE T_TS_P2PS(T,TS,P,FAR,WAR,PS)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE STATIC
C     PRESSURE FROM TOTAL TEMPERATURE, STATIC TEMPERATURE
C     AND TOTAL PRESSURE. F3.19 OF WALSH&FLETCHER IS USED.
C     INPUTS ARE:
C     T = TOTAL TEMPERATURE [K]
C     TS = STATIC TEMPERATURE [K]
C     P = TOTAL PRESSURE [PA]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     PS = STATIC PRESSURE [PA]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,TS,P,FAR,WAR,PS
      REAL*8 :: PQP
      
      CALL ISENTROPICPQP(T,TS,FAR,WAR,PQP)
      PS = P * PQP
      
      RETURN
      END
      
      
      
      SUBROUTINE UTT_TS_P2PS
C     THIS IS THE UNIT TEST FOR T_TS_P2PS FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T,TS,P,FAR,WAR,PS,PSREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for T, Ts & P to Ps function:"
      PRINT *, " 1st Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"  

      PSREF = 181418.0D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      TS = 1545.72D0
      T = 2010.18D0
      P = 638010.0D0
      CALL T_TS_P2PS(T,TS,P,FAR,WAR,PS)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', PSREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', PS
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (PS - PSREF) / PSREF ) * 100.0D0, ' %'
      
      RETURN
      END  
      
      
      
      SUBROUTINE XM_PS_TS_W2A(XM,PS,TS,W,FAR,WAR,A)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE AREA OF
C     A PLANE BY USING THE MACH NUMBER, TOTAL PRESSURE,
C     TOTAL TEMPERATURE AND MASS FLOW RATE BY USING THE
C     MASS FLOW CONSERVATION AND IDEAL GAS LAW. INPUTS ARE:
C     XM = MACH NUMBER
C     PS = STATIC PRESSURE [PA]
C     TS = STATIC TEMPERATURE [K]
C     W = MASS FLOW RATE [KG/S]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     A = AREA [M^2]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: XM,PS,TS,W,FAR,WAR,A
      REAL*8 :: VEL, R
      
      CALL XM2VEL(XM, FAR, WAR, TS, VEL)
      CALL GASCONSTANT(FAR, WAR, R)
      A = W * R * TS / PS / VEL
      
      RETURN
      END
      
      
      
      SUBROUTINE UTXM_PS_TS_W2A
C     THIS IS THE UNIT TEST FOR XM_PS_TS_W2A FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: XM,PS,TS,W,FAR,WAR,A,AREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Mach, Ps, Ts, W to Area function:"
      PRINT *, " 1st Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"   

      AREF = 0.072211D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      TS = 1545.72D0
      PS = 181418.0D0
      W = 33.4084D0
      XM = 1.50538D0
      CALL XM_PS_TS_W2A(XM,PS,TS,W,FAR,WAR,A)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', AREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', A
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (A - AREF) / AREF ) * 100.0D0, ' %'
      
      RETURN
      END  
      
      
      
      SUBROUTINE PS_TS2RHO(PS,TS,FAR,WAR,RHO)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE 
C     DENSITY OF A GAS FOR GIVEN STATIC PRESSURE
C     AND STATIC TEMPERATURE. IDEAL GAS LAW IS USED.
C     INPUTS ARE:
C     PS = STATIC PRESSURE [PA]
C     TS = STATIC TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     RHO = DENSITY [KG/M^3]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: PS,TS,FAR,WAR,RHO
      REAL*8 :: R
      
      CALL GASCONSTANT(FAR, WAR, R) 
      RHO = PS / R / TS
      
      RETURN
      END
      
      
      
      SUBROUTINE UTPS_TS2RHO
C     THIS IS THE UNIT TEST FOR PS_TS2RHO FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: PS,TS,FAR,WAR,RHO,RHOREF

      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Ps, Ts to Density function:"
      PRINT *, " 1st Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Exit"    

      RHOREF = 0.409779D0
      FAR = 0.058558D0
      WAR = 0.010691D0
      TS = 1545.72D0
      PS = 181418.0D0
      CALL PS_TS2RHO(PS,TS,FAR,WAR,RHO)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', RHOREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', RHO
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (RHO - RHOREF) / RHOREF ) * 100.0D0, ' %'
      
      RETURN
      END  
      
      
      
      SUBROUTINE MIXFARS(W1,FAR1,W2,FAR2,FAR3)
C     THIS SUBROUTINE IS WRITTEN TO OBTAIN THE RESULTANT  
C     FAR VALUE OF MIXING TWO STREAMS. DUE TO FAR DEFINITION
C     AND THE FACT THAT THE MASS FLOW RATE VALUES WE ARE USING 
C     INCLUDE BOTH AIR AND FUEL, WE CANNOT DO STRAIGHT
C     MASS-WEIGHTED AVERAGE. THIS SUBROUTINE ASSUMES THAT
C     WATER TO AIR RATIOS OF BOTH STREAMS ARE THE SAME. SCOPE
C     OF THIS STUDY DOES NOT INCLUDE VARYING WATER TO AIR RATIOS
C     ALONG THE ENGINE. IF THE SCOPE IS EXPANDED, THIS SUBROUTINE
C     NEEDS TO BE DEFINED AGAIN.
C     INPUTS ARE:
C     W1 = MASS FLOW RATE OF THE FIRST STREAM [KG/S]
C     FAR1 = FUEL TO AIR RATIO OF THE FIRST STREAM
C     W2 = MASS FLOW RATE OF THE SECOND STREAM [KG/S]
C     FAR2 = FUEL TO AIR RATIO OF THE SECOND STREAM ,
C     OUTPUTS ARE:
C     FAR3 = FUEL TO AIR RATIO OF THE MIXTURE STREAM
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: W1,FAR1,W2,FAR2,FAR3
      
      FAR3 = ( W1 * FAR1 * (FAR2 + 1.0D0) + 
     &         W2 * FAR2 * (FAR1 + 1.0D0) ) /
     &       ( W1 * (FAR2 + 1.0D0) +
     &         W2 * (FAR1 + 1.0D0) )
      
      RETURN
      END
      
      
      
      SUBROUTINE UTMIXFARS
C     THIS IS THE UNIT TEST FOR MIXFARS SUBROUTINE
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: W1,FAR1,W2,FAR2,FAR3,FAR3REF
      
      W1 = 20.0D0
      W2 = -4.0D0
      FAR1 = 0.03D0
      FAR2 = 0.0D0
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for mix FAR function:"
      PRINT *, " 1st Case: w1=20, w2=-4, far1=0.03, far2=0"
      
      FAR3REF = 0.037783375D0
      
      CALL MIXFARS(W1,FAR1,W2,FAR2,FAR3)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', FAR3REF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', FAR3
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (FAR3 - FAR3REF) / FAR3REF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      SUBROUTINE W_TS_PS_A2XM(W,TS,PS,A,FAR,WAR,XM)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE 
C     MACH NUMBER AT A PLANE FOR GIVEN VALUES OF W,
C     TS, PS, A. INPUTS ARE:
C     W = MASS FLOW RATE [KG/S]
C     TS = STATIC TEMPERATURE [K]
C     PS = STATIC PRESSURE [PA]
C     A = AREA [M^2]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     XM = MACH NUMBER
      IMPLICIT NONE
      REAL*8 :: W,TS,PS,A,FAR,WAR,XM
      REAL*8 :: R, GAMA_S
      REAL*8 :: SQRT1
      
      CALL GASCONSTANT(FAR, WAR, R)
      CALL T2GAMA(TS, FAR, WAR, GAMA_S)
      
      XM = W * SQRT1(R * TS / GAMA_S) / (PS * A)
      
      RETURN
      END
      
      
      SUBROUTINE UTW_TS_PS_A2XM
C     THIS IS THE UNIT TEST FOR MASS FLOW TO MACH SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: W,TS,PS,A,FAR,WAR,XM,XMREF
      
      W = 103.135D0
      TS = 264.872D0
      PS = 66.5864D3
      A = 0.63942D0
      FAR = 0.0D0
      WAR = 0.0D0
      XMREF = 0.564423D0
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Flow, Area & Static Properties ",
     & "to Mach function:"
      PRINT *, " 1st Case: far=war=0"
      
      CALL W_TS_PS_A2XM(W,TS,PS,A,FAR,WAR,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      SUBROUTINE W_T_P_A2XM(W,T,P,A,FAR,WAR,ISSUBSONIC,XM)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE 
C     MACH NUMBER AT A PLANE FOR GIVEN VALUES OF W,
C     T, P, A. INPUTS ARE:
C     W = MASS FLOW RATE [KG/S]
C     T = TOTAL TEMPERATURE [K]
C     P = TOTAL PRESSURE [PA]
C     A = AREA [M^2]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     ISSUBSONIC = LOGICAL INPUT: TRUE = SUBSONIC INITIAL GUESS
C                                 FALSE = SUPERSONIC INITIAL GUESS
C     OUTPUTS ARE:
C     XM = MACH NUMBER
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: W,T,P,A,FAR,WAR,XM
      LOGICAL :: ISSUBSONIC
      INTEGER :: ITERCOUNTER, MAXITERNUMBER
      REAL*8 :: X1, X2, X3, FW_T_P_A2XM
      DATA MAXITERNUMBER / 50 /
      
      CALL INITIALGUESSW_T_P_A2XM(X1,X2,ISSUBSONIC)
      X3 = 0.0D0
      ITERCOUNTER = 0
      
      DO WHILE ( ( ABS( 1.0D0 - X3/X1 ) .GT. 1E-4 ) .AND.
     &                     ( ITERCOUNTER .LE. MAXITERNUMBER ) )
        X3 = X2 - FW_T_P_A2XM(X2,W,T,P,A,FAR,WAR) *  
     &   ( ( X2 - X1 ) / ( FW_T_P_A2XM(X2,W,T,P,A,FAR,WAR) - 
     &     FW_T_P_A2XM(X1,W,T,P,A,FAR,WAR) ) )
        X1 = X2
        X2 = X3
        ITERCOUNTER = ITERCOUNTER + 1
      ENDDO
      
      IF (ITERCOUNTER .EQ. MAXITERNUMBER) THEN
        PRINT*, "Warning: Max iter number reached on W_T_P_A2XM",
     &" function. Be careful with your calculations."   
      ENDIF
      
      XM = X3
      
      RETURN
      END
   
      
      
      SUBROUTINE INITIALGUESSW_T_P_A2XM(X1,X2,ISSUBSONIC)
C     THIS SUBROUTINE IS WRITTEN TO MAKE
C     INITIAL GUESSES FOR THE FUNCTION
C     FLOW, TOTAL PROPERTIES AND AREA TO MACH.
C     IF A BETTER METHOD IS FOUND FOR
C     THE ESTIMATION OF INITIAL GUESSES
C     FOR AN OPTIMIZATION PROBLEM, WE
C     CAN EMBED IT HERE, INSHA ALLAH.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X1, X2
      LOGICAL :: ISSUBSONIC
      
      IF ( ISSUBSONIC ) THEN
        X1 = 0.3D0
        X2 = 0.4D0
      ELSE
        X1 = 1.3D0
        X2 = 1.4D0
      ENDIF
      
      RETURN
      END
      
      
      
      REAL*8 FUNCTION FW_T_P_A2XM(XM,W,T,P,A,FAR,WAR)
C     ITERATIVE SOLUTION FUNCTION FOR W_T_P_A2XM SUBROUTINE.
C     INPUTS ARE:
C     XM = GUESS MACH NUMBER
C     W = MASS FLOW RATE [KG/S]
C     T = TOTAL TEMPERATURE [K]
C     P = TOTAL PRESSURE [PA]
C     A = AREA [M^2]
C     OUTPUT IS THE FUNCTION ITSELF.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: XM,W,T,P,A,FAR,WAR
      REAL*8 :: R, GAMA_S, TS, PS
      REAL*8 :: SQRT1
      
      CALL GASCONSTANT(FAR, WAR, R)
      CALL T_XM2TS(T,XM,FAR,WAR,TS)
      CALL T_TS_P2PS(T,TS,P,FAR,WAR,PS)
      
      CALL T2GAMA(TS, FAR, WAR, GAMA_S)
      
      FW_T_P_A2XM = XM - W * SQRT1(R * TS / GAMA_S) / (PS * A)
      
      RETURN
      END
      
      
      
      SUBROUTINE UTW_T_P_A2XM
C     THIS IS THE UNIT TEST FOR MASS FLOW AND 
C     TOTAL PROPERTIES TO MACH SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: W,T,P,A,FAR,WAR,XM,XMREF
      
      W = 103.135D0
      T = 782.692D0
      P = 1980.2D3
      A = 0.088514D0
      FAR = 0.0D0
      WAR = 0.0D0
      XMREF = 0.248276D0
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Flow, Area & Total Properties ",
     & "to Mach function:"
      PRINT *, " 1st Case: far=war=0"
      
      CALL W_T_P_A2XM(W,T,P,A,FAR,WAR,.TRUE.,XM)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', XMREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', XM
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (XM - XMREF) / XMREF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      SUBROUTINE TS_PS_XM_A2W(TS, PS, XM, A, FAR, WAR, W)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE MASS FLOW
C     RATE AT A PLANE FOR GIVEN VALUES OF TS, PS, MACH AND
C     AREA. INPUTS ARE:
C     TS = STATIC TEMPERATURE [K]
C     PS = STATIC PRESSURE [PA]
C     XM = MACH NUMBER
C     A = AREA [M^2]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     W = MASS FLOW RATE [KG/S]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS, PS, XM, A, FAR, WAR, W
      REAL*8 :: R, GAMA_S, SQRT1
      
      CALL GASCONSTANT(FAR, WAR, R)
      CALL T2GAMA(TS, FAR, WAR, GAMA_S)
      
      W = SQRT1(GAMA_S / ( R * TS ) ) * PS * XM * A
      
      RETURN
      END
      
      
      
      SUBROUTINE UTTS_PS_XM_A2W
C     THIS IS THE UNIT TEST FOR STATIC PROPERTIES, AREA AND 
C     MACH NUMBER TO MASS FLOW RATE FUNCTION. 
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: TS, PS, XM, A, FAR, WAR, W, WREF
      
      TS = 1050.21D0
      PS = 293.336D3 ! BE CAREFUL, [PA]
      XM = 0.4D0
      A = 0.124518D0
      FAR = 0.022458D0
      WAR = 0.065452D0
      WREF = 29.9229D0
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Mach, Area & Static Properties ",
     & "to Mass Flow Rate function:"
      PRINT *, " 1st Case: far=0.0224 war=0.0654"
      
      CALL TS_PS_XM_A2W(TS, PS, XM, A, FAR, WAR, W)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', WREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', W
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (W - WREF) / WREF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      SUBROUTINE CHOKED_W_FROM_TOTAL(P,T,A,FAR,WAR,W)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE CHOKED
C     MASS FLOW RATE THROUGH A PLANE FOR GIVEN TOTAL
C     PROPERTIES. INPUTS ARE:
C     P = TOTAL PRESSURE [PA]
C     T = TOTAL TEMPERATURE [K]
C     A = PLANE AREA [M^2]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     W = MASS FLOW RATE
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: P,T,A,FAR,WAR,W
      REAL*8 :: PS, TS, R, GAMA_S, SQRT1, XM
      
      XM = 1.0D0
      
      CALL T_XM2TS(T,XM,FAR,WAR,TS)
      CALL T_TS_P2PS(T,TS,P,FAR,WAR,PS)
      CALL T2GAMA(TS, FAR, WAR, GAMA_S)
      CALL GASCONSTANT(FAR, WAR, R)
      
      W = SQRT1( GAMA_S / ( R * TS ) ) * A * PS
      
      RETURN
      END
      
      
      
      SUBROUTINE UTCHOKED_W_FROM_TOTAL
C     THIS IS THE UNIT TEST FOR MASS FLOW RATE AT CHOKED PLANE FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: P,T,A,FAR,WAR,W, WREF
      
      T = 2010.13D0
      P = 311.124D3 ! BE CAREFUL, [PA]
      A = 0.116434D0
      FAR = 0.057733D0
      WAR = 0.065452D0
      WREF = 30.8932D0
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for Mass Flow Rate for choked plane ",
     & "from total properties function:"
      PRINT *, " 1st Case: far=0.0577 war=0.0654"
      
      CALL CHOKED_W_FROM_TOTAL(P,T,A,FAR,WAR,W)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', WREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', W
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &        ABS( (W - WREF) / WREF ) * 100.0D0, ' %'
      
      RETURN
      END
      
      
      
      
      
      
