C      USE ISO_FORTRAN_ENV
C      IMPLICIT NONE
C
C      CALL GASTABLES
C      CALL RUNUNITTESTS
C
C      END
      
      SUBROUTINE GASTABLES
C     THIS SUBROUTINE IS WRITTEN TO LOAD A LARGE
C     AMOUNT OF GAS TABLES INTO MEMORY
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8 :: R_FAR_0_00_WAR_0_00, R_FAR_0_00_WAR_0_03,
     & R_FAR_0_00_WAR_0_10, R_FAR_0_06_WAR_0_00,
     & R_FAR_0_06_WAR_0_03, R_FAR_0_06_WAR_0_10,
     & MW_FAR_0_00_WAR_0_00, MW_FAR_0_00_WAR_0_03,
     & MW_FAR_0_00_WAR_0_10, MW_FAR_0_06_WAR_0_00,
     & MW_FAR_0_06_WAR_0_03, MW_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(5661) :: T_DOMAIN,
     & H_FAR_0_00_WAR_0_00, GIBBS_FAR_0_00_WAR_0_00,
     & S_FAR_0_00_WAR_0_00, CP_FAR_0_00_WAR_0_00,
     & GAMA_FAR_0_00_WAR_0_00, SONICVEL_FAR_0_00_WAR_0_00,
     & FI_FAR_0_00_WAR_0_00,
     & H_FAR_0_00_WAR_0_03, GIBBS_FAR_0_00_WAR_0_03,
     & S_FAR_0_00_WAR_0_03, CP_FAR_0_00_WAR_0_03,
     & GAMA_FAR_0_00_WAR_0_03, SONICVEL_FAR_0_00_WAR_0_03,
     & FI_FAR_0_00_WAR_0_03,
     & H_FAR_0_00_WAR_0_10, GIBBS_FAR_0_00_WAR_0_10,
     & S_FAR_0_00_WAR_0_10, CP_FAR_0_00_WAR_0_10,
     & GAMA_FAR_0_00_WAR_0_10, SONICVEL_FAR_0_00_WAR_0_10,
     & FI_FAR_0_00_WAR_0_10,
     & H_FAR_0_06_WAR_0_00, GIBBS_FAR_0_06_WAR_0_00,
     & S_FAR_0_06_WAR_0_00, CP_FAR_0_06_WAR_0_00,
     & GAMA_FAR_0_06_WAR_0_00, SONICVEL_FAR_0_06_WAR_0_00,
     & FI_FAR_0_06_WAR_0_00,
     & H_FAR_0_06_WAR_0_03, GIBBS_FAR_0_06_WAR_0_03,
     & S_FAR_0_06_WAR_0_03, CP_FAR_0_06_WAR_0_03,
     & GAMA_FAR_0_06_WAR_0_03, SONICVEL_FAR_0_06_WAR_0_03,
     & FI_FAR_0_06_WAR_0_03,
     & H_FAR_0_06_WAR_0_10, GIBBS_FAR_0_06_WAR_0_10,
     & S_FAR_0_06_WAR_0_10, CP_FAR_0_06_WAR_0_10,
     & GAMA_FAR_0_06_WAR_0_10, SONICVEL_FAR_0_06_WAR_0_10,
     & FI_FAR_0_06_WAR_0_10
      INCLUDE 'jp-10.inc'
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAENTHALPY/ H_FAR_0_00_WAR_0_00,
     & H_FAR_0_00_WAR_0_03, H_FAR_0_00_WAR_0_10,
     & H_FAR_0_06_WAR_0_00, H_FAR_0_06_WAR_0_03,
     & H_FAR_0_06_WAR_0_10
      COMMON /CEAGIBBS/ GIBBS_FAR_0_00_WAR_0_00,
     & GIBBS_FAR_0_00_WAR_0_03, GIBBS_FAR_0_00_WAR_0_10,
     & GIBBS_FAR_0_06_WAR_0_00, GIBBS_FAR_0_06_WAR_0_03,
     & GIBBS_FAR_0_06_WAR_0_10
      COMMON /CEAENTROPY/ S_FAR_0_00_WAR_0_00,
     & S_FAR_0_00_WAR_0_03, S_FAR_0_00_WAR_0_10,
     & S_FAR_0_06_WAR_0_00, S_FAR_0_06_WAR_0_03,
     & S_FAR_0_06_WAR_0_10
      COMMON /CEACP/ CP_FAR_0_00_WAR_0_00,
     & CP_FAR_0_00_WAR_0_03, CP_FAR_0_00_WAR_0_10,
     & CP_FAR_0_06_WAR_0_00, CP_FAR_0_06_WAR_0_03,
     & CP_FAR_0_06_WAR_0_10
      COMMON /CEAGAMA/ GAMA_FAR_0_00_WAR_0_00,
     & GAMA_FAR_0_00_WAR_0_03, GAMA_FAR_0_00_WAR_0_10,
     & GAMA_FAR_0_06_WAR_0_00, GAMA_FAR_0_06_WAR_0_03,
     & GAMA_FAR_0_06_WAR_0_10
      COMMON /CEASONICVEL/ SONICVEL_FAR_0_00_WAR_0_00,
     &SONICVEL_FAR_0_00_WAR_0_03,SONICVEL_FAR_0_00_WAR_0_10,
     &SONICVEL_FAR_0_06_WAR_0_00,SONICVEL_FAR_0_06_WAR_0_03,
     & SONICVEL_FAR_0_06_WAR_0_10
      COMMON /CEAFI/ FI_FAR_0_00_WAR_0_00,
     & FI_FAR_0_00_WAR_0_03, FI_FAR_0_00_WAR_0_10,
     & FI_FAR_0_06_WAR_0_00, FI_FAR_0_06_WAR_0_03,
     & FI_FAR_0_06_WAR_0_10
      COMMON /CEAGASCONSTANT/ R_FAR_0_00_WAR_0_00,
     & R_FAR_0_00_WAR_0_03, R_FAR_0_00_WAR_0_10,
     & R_FAR_0_06_WAR_0_00, R_FAR_0_06_WAR_0_03,
     & R_FAR_0_06_WAR_0_10
      COMMON /CEAMOLECULARWEIGHT/ MW_FAR_0_00_WAR_0_00,
     & MW_FAR_0_00_WAR_0_03, MW_FAR_0_00_WAR_0_10,
     & MW_FAR_0_06_WAR_0_00, MW_FAR_0_06_WAR_0_03,
     & MW_FAR_0_06_WAR_0_10
      
      RETURN
      END
      
      
      
      SUBROUTINE T2H(T, FAR, WAR, H)
C     THIS IS CEA ENTHALPY TABLES.
C     T = TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     H = SPECIFIC ENTHALPY [J/KG]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & H_FAR_0_00_WAR_0_00, H_FAR_0_00_WAR_0_03, 
     & H_FAR_0_00_WAR_0_10, H_FAR_0_06_WAR_0_00,
     & H_FAR_0_06_WAR_0_03, H_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: H_SEARCH_ARRAY1, H_SEARCH_ARRAY2
     &, H_SEARCH_ARRAY3, T_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: H_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, H
      REAL*8 :: H1, H2, H3, H4, H5, H6, H7, H8, H9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAENTHALPY/ H_FAR_0_00_WAR_0_00,
     & H_FAR_0_00_WAR_0_03, H_FAR_0_00_WAR_0_10,
     & H_FAR_0_06_WAR_0_00, H_FAR_0_06_WAR_0_03,
     & H_FAR_0_06_WAR_0_10
      
C      PRINT*, "H AT 300 K: ", H_FAR_0_00_WAR_0_00(
C     &                INT((300 - 170.0D0) * 2 + 1))
C      
C      PRINT*, "H AT 500 K: ", H_FAR_0_00_WAR_0_00(
C     &                INT((500 - 170.0D0) * 2 + 1))
C      
C      PRINT*, "H AT 700 K: ", H_FAR_0_00_WAR_0_00(
C     &                INT((700 - 170.0D0) * 2 + 1))
C      
C      PRINT*, "H AT 900 K: ", H_FAR_0_00_WAR_0_00(
C     &                INT((900 - 170.0D0) * 2 + 1))
      
      
C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to t2h function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to t2h function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than zero is "
          PRINT*, "passed to t2h function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ELSEIF ( T .LT. T_DOMAIN(1) ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than 170 K "
          PRINT*, "passed to t2h function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .GT. 2582.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value higher than 2582 K "
          PRINT*, "passed to t2h function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF

C     GET ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_INTEGER = INT((T - 170.0D0) * 2 + 1)
C      PRINT*, "TGUESS INTEGER: ", TGUESS_INTEGER, " [K]"
      
      J = TGUESS_INTEGER
 
C     LOCATE THE TEMPERATURE
      CALL HUNT(T_DOMAIN,5661,T,J)
      T_SEARCH_ARRAY(1) = T_DOMAIN(J)
      T_SEARCH_ARRAY(2) = T_DOMAIN(J+1)
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         TEMPERATURE INTERPOLATION ALONG AN ARRAY ONLY.
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H1,DY)

          H_SEARCH_ARRAY2(1) = H_FAR_0_06_WAR_0_00(J)
          H_SEARCH_ARRAY2(2) = H_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY2,2,T,H2,DY)
          
          H_SEARCH_ARRAY3(1) = H1
          H_SEARCH_ARRAY3(2) = H2
          CALL POLINT(FAR_DOMAIN,H_SEARCH_ARRAY3,2,FAR,H,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H1,DY)

          H_SEARCH_ARRAY2(1) = H_FAR_0_00_WAR_0_03(J)
          H_SEARCH_ARRAY2(2) = H_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY2,2,T,H2,DY)
          
          H_SEARCH_ARRAY3(1) = H_FAR_0_00_WAR_0_10(J)
          H_SEARCH_ARRAY3(2) = H_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY3,2,T,H3,DY)
          
          H_SEARCH_ARRAY4(1) = H1
          H_SEARCH_ARRAY4(2) = H2
          H_SEARCH_ARRAY4(3) = H3
          
          CALL POLINT(WAR_DOMAIN,H_SEARCH_ARRAY4,3,WAR,H,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H1,DY)
C          PRINT*, "H1 (0far, 0war) is: ", H1

          H_SEARCH_ARRAY2(1) = H_FAR_0_06_WAR_0_00(J)
          H_SEARCH_ARRAY2(2) = H_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY2,2,T,H2,DY)
C          PRINT*, "H2 (0.06far, 0war) is: ", H2
          
          H_SEARCH_ARRAY3(1) = H1
          H_SEARCH_ARRAY3(2) = H2
          CALL POLINT(FAR_DOMAIN,H_SEARCH_ARRAY3,2,FAR,H7,DY)
C          PRINT*, "H7 (intermediate far, 0war) is: ", H7
C         AFTER FINDING H7, H_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS H7 VALUE.

C         FOR WAR = 0.03:
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_03(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H3,DY)
C          PRINT*, "H3 (0far, 0.03war) is: ", H3

          H_SEARCH_ARRAY2(1) = H_FAR_0_06_WAR_0_03(J)
          H_SEARCH_ARRAY2(2) = H_FAR_0_06_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY2,2,T,H4,DY)
C          PRINT*, "H4 (0.06far, 0.03war) is: ", H4
          
          H_SEARCH_ARRAY3(1) = H3
          H_SEARCH_ARRAY3(2) = H4
          CALL POLINT(FAR_DOMAIN,H_SEARCH_ARRAY3,2,FAR,H8,DY)
C          PRINT*, "H8 (intermediate far, 0.03war) is: ", H8
          
C         FOR WAR = 0.10:
          H_SEARCH_ARRAY1(1) = H_FAR_0_00_WAR_0_10(J)
          H_SEARCH_ARRAY1(2) = H_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY1,2,T,H5,DY)
C          PRINT*, "H5 (0far, 0.10war) is: ", H5

          H_SEARCH_ARRAY2(1) = H_FAR_0_06_WAR_0_10(J)
          H_SEARCH_ARRAY2(2) = H_FAR_0_06_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,H_SEARCH_ARRAY2,2,T,H6,DY)
C          PRINT*, "H6 (0.06far, 0.10war) is: ", H6
          
          H_SEARCH_ARRAY3(1) = H5
          H_SEARCH_ARRAY3(2) = H6
          CALL POLINT(FAR_DOMAIN,H_SEARCH_ARRAY3,2,FAR,H9,DY)
C          PRINT*, "H9 (intermediate far, 0.10war) is: ", H9
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          H_SEARCH_ARRAY4(1) = H7
          H_SEARCH_ARRAY4(2) = H8
          H_SEARCH_ARRAY4(3) = H9
          CALL POLINT(WAR_DOMAIN,H_SEARCH_ARRAY4,3,WAR,H,DY)
C          PRINT*, "H (intermediate far, intermediate war) is: ", H9
      ENDIF
          
      RETURN
      END
      
      
      
      SUBROUTINE UTT2H
C     UNIT TEST FOR ENTALPY FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES..

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T, FAR, WAR, H1, H2, HREF1, HREF2
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for temperature to enthalpy function:"
      PRINT *, "Enthalpy differences will be calculated."
      PRINT *, " 1st Case: 1st point: ISA Engine Inlet"      
      PRINT *, " 1st Case: 2nd point: ISA Compressor Exit"

      HREF1 = -10032.1D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 288458.0D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 580.444D0
      CALL T2H(T, FAR, WAR, H2)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
      
      PRINT *, " 2nd Case: 1st point: ISA Turbine Inlet"      
      PRINT *, " 2nd Case: 2nd point: ISA Turbine Exit"

      HREF1 = 1.31928D6
      FAR = 0.025377D0
      WAR = 0.0D0
      T = 1450.0D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 1.02815D6
      FAR = 0.025377D0
      WAR = 0.0D0
      T = 1215.12D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
     
     
      PRINT *, " 3rd Case: 1st point: FAR=0.0, WAR=0, T=2400"      
      PRINT *, " 3rd Case: 2nd point: FAR=0.0, WAR=0, T=300"

      HREF1 = 2.45856D6
      FAR = 0.0D0
      WAR = 0.0D0
      T = 2400.0D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 1855.95D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 300.0D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
      
      PRINT *, " 4th Case: 1st point: FAR=0.04, WAR=0, T=2400"      
      PRINT *, " 4th Case: 2nd point: FAR=0.04, WAR=0, T=300"

      HREF1 = 2.60638D6
      FAR = 0.04D0
      WAR = 0.0D0
      T = 2400.0D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 1891.45D0
      FAR = 0.04D0
      WAR = 0.0D0
      T = 300.0D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
      
      
      PRINT *, " 5th Case: 1st point: ISA 100pctRelHum Comp. Inlet"      
      PRINT *, " 5th Case: 2nd point: ISA 100pctRelHum Nozzle Exit"

      HREF1 = -10122.4D0
      FAR = 0.0D0
      WAR = 0.010691D0
      T = 288.15D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 1.04029D6
      FAR = 0.025955D0
      WAR = 0.010691D0
      T = 1216.65D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
     
      PRINT *, " 6th Case: 1st point: ISA 100pctRelHum Reheat on",
     & " Compressor Inlet"
      PRINT *, " 6th Case: 2nd point: ISA 100pctRelHum Reheat on",
     & " Nozzle Exit"

      HREF1 = -10122.4D0
      FAR = 0.0D0
      WAR = 0.010691D0
      T = 288.15D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 2.1669D6
      FAR = 0.058662D0
      WAR = 0.010691D0
      T = 2021.23D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
     
      PRINT *, " 7th Case: 1st point: ISA+34 100pctRelHum Reheat on",
     & " Compressor Inlet"
      PRINT *, " 7th Case: 2nd point: ISA+34 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      HREF1 = 25771.9D0
      FAR = 0.0D0
      WAR = 0.082173D0
      T = 322.15D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 2.42314D6
      FAR = 0.064845D0
      WAR = 0.082173D0
      T = 2100.00D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 

      PRINT *, " 8th Case: 1st point: ISA Compressor Inlet"      
      PRINT *, " 8th Case: 2nd point: ISA 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      HREF1 = -10032.1D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = 2.28783D6
      FAR = 0.062296D0
      WAR = 0.010691D0
      T = 2100D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 

      PRINT *, " 9th Case: 1st point: ISA-73.15K Engine Inlet"      
      PRINT *, " 9th Case: 2nd point: ISA Engine Inlet"

      HREF1 = -98465.6D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 200.0D0
      CALL T2H(T, FAR, WAR, H1)
            
      HREF2 = -10032.2D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2H(T, FAR, WAR, H2)
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', HREF2 - HREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', H2 - H1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((H2-H1)-(HREF2-HREF1))/(HREF2-HREF1)*100.0D0, ' %' 
      
      RETURN
      END
      
      
      
      SUBROUTINE H2T(H, TGUESS_INTEGER, FAR, WAR, T)
C     THIS IS CEA ENTHALPY TABLES, FROM H TO T
C     H = SPECIFIC ENTHALPY [J/KG]
C     T = TEMPERATURE [K]
C     TGUESS_INTEGER = AN INTEGER TEMPERATURE GUESS VALUE [K], [INTEGER]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     T = TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & H_FAR_0_00_WAR_0_00, H_FAR_0_00_WAR_0_03, 
     & H_FAR_0_00_WAR_0_10, H_FAR_0_06_WAR_0_00,
     & H_FAR_0_06_WAR_0_03, H_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: T_SEARCH_ARRAY1, T_SEARCH_ARRAY2
     &, T_SEARCH_ARRAY3, H_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: T_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, H
      REAL*8 :: T1, T2, T3, T4, T5, T6, T7, T8, T9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      REAL*8 :: TGUESS_REAL
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAENTHALPY/ H_FAR_0_00_WAR_0_00,
     & H_FAR_0_00_WAR_0_03, H_FAR_0_00_WAR_0_10,
     & H_FAR_0_06_WAR_0_00, H_FAR_0_06_WAR_0_03,
     & H_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to h2t function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to h2t function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      
C      PRINT*, "H2T FUNCTION INPUT H: ", H, " [J/KG]"
      
C     LOCATE THE ENTHALPY

C     GET ENTHALPY ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_REAL = TGUESS_INTEGER
C      PRINT*, "H2T TGUESS REAL: ", TGUESS_REAL, " [K]"
      
      J = (TGUESS_INTEGER - 170) * 2 + 1
C      PRINT*, "H2T J ELEMENT GUESS: ", J
      
      CALL HUNT(T_DOMAIN,5661,TGUESS_REAL,J)
C      PRINT*, "H2T J ELEMENT HUNTED: ", J

      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         ENTHALPY INTERPOLATION ALONG AN ARRAY ONLY.
          
          CALL HUNT(H_FAR_0_00_WAR_0_00,5661,H,J)
C          PRINT*, "H2T J ELEMENT HUNTED 2: ", J
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          
          CALL HUNT(H_FAR_0_00_WAR_0_00,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T1,DY)

          CALL HUNT(H_FAR_0_06_WAR_0_00,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_06_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_06_WAR_0_00(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,H,T2,DY)
          
          T_SEARCH_ARRAY3(1) = T1
          T_SEARCH_ARRAY3(2) = T2
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          
          CALL HUNT(H_FAR_0_00_WAR_0_00,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T1,DY)

          CALL HUNT(H_FAR_0_00_WAR_0_03,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_03(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_03(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,H,T2,DY)
          
          CALL HUNT(H_FAR_0_00_WAR_0_10,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_10(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_10(J+1)
          T_SEARCH_ARRAY3(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY3(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY3,2,H,T3,DY)
          
          T_SEARCH_ARRAY4(1) = T1
          T_SEARCH_ARRAY4(2) = T2
          T_SEARCH_ARRAY4(3) = T3
          
          CALL POLINT(WAR_DOMAIN,T_SEARCH_ARRAY4,3,WAR,T,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          CALL HUNT(H_FAR_0_00_WAR_0_00,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T1,DY)

          CALL HUNT(H_FAR_0_06_WAR_0_00,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_06_WAR_0_00(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_06_WAR_0_00(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,H,T2,DY)
          
          T_SEARCH_ARRAY3(1) = T1
          T_SEARCH_ARRAY3(2) = T2
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T7,DY)
C         AFTER FINDING H7, H_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS H7 VALUE.

C         FOR WAR = 0.03:
          CALL HUNT(H_FAR_0_00_WAR_0_03,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_03(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_03(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T3,DY)

          CALL HUNT(H_FAR_0_06_WAR_0_03,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_06_WAR_0_03(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_06_WAR_0_03(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,H,T4,DY)
          
          T_SEARCH_ARRAY3(1) = T3
          T_SEARCH_ARRAY3(2) = T4
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T8,DY)
          
C         FOR WAR = 0.10:
          CALL HUNT(H_FAR_0_00_WAR_0_10,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_00_WAR_0_10(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_00_WAR_0_10(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,H,T5,DY)

          CALL HUNT(H_FAR_0_00_WAR_0_10,5661,H,J)
          H_SEARCH_ARRAY(1) = H_FAR_0_06_WAR_0_10(J)
          H_SEARCH_ARRAY(2) = H_FAR_0_06_WAR_0_10(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(H_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,H,T6,DY)
          
          T_SEARCH_ARRAY3(1) = T5
          T_SEARCH_ARRAY3(2) = T6
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          T_SEARCH_ARRAY4(1) = T7
          T_SEARCH_ARRAY4(2) = T8
          T_SEARCH_ARRAY4(3) = T9
          CALL POLINT(WAR_DOMAIN,T_SEARCH_ARRAY4,3,WAR,T,DY)
      ENDIF
          
      RETURN
      END
      
      
      
      SUBROUTINE UTH2T
C     UNIT TEST FOR ENTALPY TO TEMPERATURE FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: H, FAR, WAR, T1, T2, TREF1, TREF2
      INTEGER :: TGUESS_INTEGER
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for enthalpy to temperature function:"
      PRINT *, "Temperature differences will be calculated."
      PRINT *, " 1st Case: 1st point: ISA Engine Inlet"      
      PRINT *, " 1st Case: 2nd point: ISA Compressor Exit"

      H = -10032.1D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 288458.0D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF2 = 580.444D0
      TGUESS_INTEGER = 750
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      PRINT *, " 2nd Case: 1st point: ISA Turbine Inlet"      
      PRINT *, " 2nd Case: 2nd point: ISA Turbine Exit"

      H = 1.31928D6
      FAR = 0.025377D0
      WAR = 0.0D0
      TREF1 = 1450.0D0
      TGUESS_INTEGER = 1500
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 1.02815D6
      FAR = 0.025377D0
      WAR = 0.0D0
      TREF2 = 1215.12D0
      TGUESS_INTEGER = 1000
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
     
     
      PRINT *, " 3rd Case: 1st point: FAR=0.0, WAR=0, T=2400"      
      PRINT *, " 3rd Case: 2nd point: FAR=0.0, WAR=0, T=300"

      H = 2.45856D6
      FAR = 0.0D0
      WAR = 0.0D0
      TREF1 = 2400.0D0
      TGUESS_INTEGER = 2200
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 1855.95D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF2 = 300.0D0
      TGUESS_INTEGER = 500
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      PRINT *, " 4th Case: 1st point: FAR=0.04, WAR=0, T=2400"      
      PRINT *, " 4th Case: 2nd point: FAR=0.04, WAR=0, T=300"

      H = 2.60638D6
      FAR = 0.04D0
      WAR = 0.0D0
      TREF1 = 2400.0D0
      TGUESS_INTEGER = 2350
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 1891.45D0
      FAR = 0.04D0
      WAR = 0.0D0
      TREF2 = 300.0D0
      TGUESS_INTEGER = 250
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      
      PRINT *, " 5th Case: 1st point: ISA 100pctRelHum Engine Inlet"      
      PRINT *, " 5th Case: 2nd point: ISA 100pctRelHum",
     & " Turbine Inlet"

      H = -10122.4D0
      FAR = 0.0D0
      WAR = 0.010691D0
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 1.33288D6
      FAR = 0.025955D0
      WAR = 0.010691D0
      TREF2 = 1450.0D0
      TGUESS_INTEGER = 1500
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
     
      PRINT *, " 6th Case: 1st point: ISA 100pctRelHum Engine Inlet"      
      PRINT *, " 6th Case: 2nd point: ISA 100pctRelHum Reheat on",
     & " Nozzle Throat"

      H = -10122.4D0
      FAR = 0.0D0
      WAR = 0.010691D0
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 2.28784D6
      FAR = 0.062299D0
      WAR = 0.010691D0
      TREF2 = 2100.0D0
      TGUESS_INTEGER = 2000
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
     
      PRINT *, " 7th Case: 1st point: ISA+34 100pctRelHum ",
     & "Engine Inlet"
      PRINT *, " 7th Case: 2nd point: ISA+34 100pctRelHum ",
     & "Reheat on Nozzle Inlet"

      H = 25771.9D0
      FAR = 0.0D0
      WAR = 0.082173D0
      TREF1 = 322.15D0
      TGUESS_INTEGER = 300
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 2.42314D6
      FAR = 0.064845D0
      WAR = 0.082173D0
      TREF2 = 2100.0D0
      TGUESS_INTEGER = 2200
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 

      PRINT *, " 8th Case: 1st point: ISA Engine Inlet"      
      PRINT *, " 8th Case: 2nd point: ISA+34 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      H = -10032.1D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = 2.42314D6
      FAR = 0.064845D0
      WAR = 0.082173D0
      TREF2 = 2100.0D0
      TGUESS_INTEGER = 2200
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 

      PRINT *, " 9th Case: 1st point: ISA-73.15K Engine Inlet"      
      PRINT *, " 9th Case: 2nd point: ISA Engine Inlet"

      H = -98465.6D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF1 = 200.0D0
      TGUESS_INTEGER = 210
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T1)
            
      H = -10032.2D0
      FAR = 0.0D0
      WAR = 0.0D0
      TREF2 = 288.15D0
      TGUESS_INTEGER = 210
      CALL H2T(H, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      PRINT *, "----------------------------------------------------"
      
      RETURN
      END      
      
      
      
      SUBROUTINE T2FI(T, FAR, WAR, FI)
C     THIS IS CEA FI (TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED
C     BY GAS CONSTANT) TABLES.
C     T = TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     FI = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY 
C          GAS CONSTANT [NO UNIT]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & FI_FAR_0_00_WAR_0_00, FI_FAR_0_00_WAR_0_03, 
     & FI_FAR_0_00_WAR_0_10, FI_FAR_0_06_WAR_0_00,
     & FI_FAR_0_06_WAR_0_03, FI_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: FI_SEARCH_ARRAY1, FI_SEARCH_ARRAY2
     &, FI_SEARCH_ARRAY3, T_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: FI_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, FI
      REAL*8 :: FI1, FI2, FI3, FI4, FI5, FI6, FI7, FI8, FI9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAFI/ FI_FAR_0_00_WAR_0_00,
     & FI_FAR_0_00_WAR_0_03, FI_FAR_0_00_WAR_0_10,
     & FI_FAR_0_06_WAR_0_00, FI_FAR_0_06_WAR_0_03,
     & FI_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to t2fi function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to t2fi function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than zero is "
          PRINT*, "passed to t2fi function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ELSEIF ( T .LT. T_DOMAIN(1) ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than 170 K "
          PRINT*, "passed to t2fi function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .GT. 2582.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value higher than 2582 K "
          PRINT*, "passed to t2fi function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF

C     GET ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_INTEGER = T
      J = (TGUESS_INTEGER - 170) * 2 + 1
 
C     LOCATE THE TEMPERATURE
      CALL HUNT(T_DOMAIN,5661,T,J)
      T_SEARCH_ARRAY(1) = T_DOMAIN(J)
      T_SEARCH_ARRAY(2) = T_DOMAIN(J+1)
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         TEMPERATURE INTERPOLATION ALONG AN ARRAY ONLY.
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI1,DY)

          FI_SEARCH_ARRAY2(1) = FI_FAR_0_06_WAR_0_00(J)
          FI_SEARCH_ARRAY2(2) = FI_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY2,2,T,FI2,DY)
          
          FI_SEARCH_ARRAY3(1) = FI1
          FI_SEARCH_ARRAY3(2) = FI2
          CALL POLINT(FAR_DOMAIN,FI_SEARCH_ARRAY3,2,FAR,FI,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI1,DY)

          FI_SEARCH_ARRAY2(1) = FI_FAR_0_00_WAR_0_03(J)
          FI_SEARCH_ARRAY2(2) = FI_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY2,2,T,FI2,DY)
          
          FI_SEARCH_ARRAY3(1) = FI_FAR_0_00_WAR_0_10(J)
          FI_SEARCH_ARRAY3(2) = FI_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY3,2,T,FI3,DY)
          
          FI_SEARCH_ARRAY4(1) = FI1
          FI_SEARCH_ARRAY4(2) = FI2
          FI_SEARCH_ARRAY4(3) = FI3
          
          CALL POLINT(WAR_DOMAIN,FI_SEARCH_ARRAY4,3,WAR,FI,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI1,DY)

          FI_SEARCH_ARRAY2(1) = FI_FAR_0_06_WAR_0_00(J)
          FI_SEARCH_ARRAY2(2) = FI_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY2,2,T,FI2,DY)
          
          FI_SEARCH_ARRAY3(1) = FI1
          FI_SEARCH_ARRAY3(2) = FI2
          CALL POLINT(FAR_DOMAIN,FI_SEARCH_ARRAY3,2,FAR,FI7,DY)
C         AFTER FINDING FI7, FI_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS FI7 VALUE.

C         FOR WAR = 0.03:
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_03(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI3,DY)

          FI_SEARCH_ARRAY2(1) = FI_FAR_0_06_WAR_0_03(J)
          FI_SEARCH_ARRAY2(2) = FI_FAR_0_06_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY2,2,T,FI4,DY)
          
          FI_SEARCH_ARRAY3(1) = FI3
          FI_SEARCH_ARRAY3(2) = FI4
          CALL POLINT(FAR_DOMAIN,FI_SEARCH_ARRAY3,2,FAR,FI8,DY)
          
C         FOR WAR = 0.10:
          FI_SEARCH_ARRAY1(1) = FI_FAR_0_00_WAR_0_10(J)
          FI_SEARCH_ARRAY1(2) = FI_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY1,2,T,FI5,DY)

          FI_SEARCH_ARRAY2(1) = FI_FAR_0_06_WAR_0_10(J)
          FI_SEARCH_ARRAY2(2) = FI_FAR_0_06_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,FI_SEARCH_ARRAY2,2,T,FI6,DY)
          
          FI_SEARCH_ARRAY3(1) = FI5
          FI_SEARCH_ARRAY3(2) = FI6
          CALL POLINT(FAR_DOMAIN,FI_SEARCH_ARRAY3,2,FAR,FI9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          FI_SEARCH_ARRAY4(1) = FI7
          FI_SEARCH_ARRAY4(2) = FI8
          FI_SEARCH_ARRAY4(3) = FI9
          CALL POLINT(WAR_DOMAIN,FI_SEARCH_ARRAY4,3,WAR,FI,DY)
      ENDIF
          
      RETURN
      END
      


      SUBROUTINE UTT2FI
C     UNIT TEST FOR T2FI FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T, FAR, WAR, FI1, FI2, FIREF1, FIREF2
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for temperature to fi function:"
      PRINT *, "Fi differences will be calculated."
      PRINT *, " 1st Case: 1st point: ISA Engine Inlet"      
      PRINT *, " 1st Case: 2nd point: ISA Compressor Exit"

      FIREF1 = -0.11924D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2FI(T, FAR, WAR, FI1)
            
      FIREF2 = 2.36566D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 580.444D0
      CALL T2FI(T, FAR, WAR, FI2)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', FIREF2 - FIREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', FI2 - FI1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((FI2-FI1)-(FIREF2-FIREF1))/(FIREF2-FIREF1)*100.0D0, ' %' 
      
      PRINT *, " 2nd Case: 1st point: ISA Reheat on Nozzle Throat"      
      PRINT *, " 2nd Case: 2nd point: ISA Reheat on Nozzle Exit (Ts)"

      PRINT*, "Reason for selecting nozzle throat is due to nozzle",
     & " cooling on GasTurb result. This leads to different FAR ",
     & "values, which in turn leads to different R values. It is ",
     & "evident that Fi values are defined along single R value and",
     & " Fi for different R values cannot be compared. This ",
     & "would be a wrong calculation."

      FIREF1 = 7.98285D0
      FAR = 0.057694D0
      WAR = 0.0D0
      T = 2021.1D0
      CALL T2FI(T, FAR, WAR, FI1)
            
      FIREF2 = 6.72413D0
      FAR = 0.057694D0
      WAR = 0.0D0
      T = 1551.72D0
      CALL T2FI(T, FAR, WAR, FI2)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', FIREF2 - FIREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', FI2 - FI1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((FI2-FI1)-(FIREF2-FIREF1))/(FIREF2-FIREF1)*100.0D0, ' %' 

      PRINT *, " 3rd Case: 1st point: ISA 100pctRelHum ",
     & "Reheat on Nozzle Throat" 
      PRINT *, " 3rd Case: 2nd point: ISA 100pctRelHum ",
     & "Reheat on Nozzle Exit (Ts)"

      FIREF1 = 8.013D0
      FAR = 0.058664D0
      WAR = 0.010691D0
      T = 2021.23D0
      CALL T2FI(T, FAR, WAR, FI1)
            
      FIREF2 = 6.75573D0
      FAR = 0.058664D0
      WAR = 0.010691D0
      T = 1554.72D0
      CALL T2FI(T, FAR, WAR, FI2)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', FIREF2 - FIREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', FI2 - FI1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((FI2-FI1)-(FIREF2-FIREF1))/(FIREF2-FIREF1)*100.0D0, ' %' 

      PRINT *, " 4th Case: 1st point: ISA+34K 100pctRelHum Reheat on",
     & " Nozzle Throat"
      PRINT *, " 4th Case: 2nd point: ISA+34K 100pctRelHum Reheat on",
     & " Nozzle Exit (Ts)"
     
      FIREF1 = 8.14839D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      T = 2019.26D0
      CALL T2FI(T, FAR, WAR, FI1)
            
      FIREF2 = 6.89751D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      T = 1566.72D0
      CALL T2FI(T, FAR, WAR, FI2)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', FIREF2 - FIREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', FI2 - FI1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((FI2-FI1)-(FIREF2-FIREF1))/(FIREF2-FIREF1)*100.0D0, ' %' 

      RETURN
      END



      SUBROUTINE FI2T(FI, TGUESS_INTEGER, FAR, WAR, T)
C     THIS IS CEA ENTHALPY TABLES, FROM FI TO T
C     FI = TEMPERATURE DEPENDENT PORTION OF ENTROPY DIVIDED BY 
C          GAS CONSTANT [NO UNIT]
C     TGUESS_INTEGER = AN INTEGER TEMPERATURE GUESS VALUE [K], [INTEGER]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     T = TEMPERATURE [K]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & FI_FAR_0_00_WAR_0_00, FI_FAR_0_00_WAR_0_03, 
     & FI_FAR_0_00_WAR_0_10, FI_FAR_0_06_WAR_0_00,
     & FI_FAR_0_06_WAR_0_03, FI_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: T_SEARCH_ARRAY1, T_SEARCH_ARRAY2
     &, T_SEARCH_ARRAY3, FI_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: T_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, FI
      REAL*8 :: T1, T2, T3, T4, T5, T6, T7, T8, T9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      REAL*8 :: TGUESS_REAL
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAFI/ FI_FAR_0_00_WAR_0_00,
     & FI_FAR_0_00_WAR_0_03, FI_FAR_0_00_WAR_0_10,
     & FI_FAR_0_06_WAR_0_00, FI_FAR_0_06_WAR_0_03,
     & FI_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to fi2t function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to fi2t function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
 
C     LOCATE THE FI

C     GET FI ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_REAL = TGUESS_INTEGER
      J = (TGUESS_INTEGER - 170) * 2 + 1
      CALL HUNT(T_DOMAIN,5661,TGUESS_REAL,J)

      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         ENTHALPY INTERPOLATION ALONG AN ARRAY ONLY.
          
          CALL HUNT(FI_FAR_0_00_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          
          CALL HUNT(FI_FAR_0_00_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T1,DY)

          CALL HUNT(FI_FAR_0_06_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_06_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_06_WAR_0_00(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,FI,T2,DY)
          
          T_SEARCH_ARRAY3(1) = T1
          T_SEARCH_ARRAY3(2) = T2
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          
          CALL HUNT(FI_FAR_0_00_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T1,DY)

          CALL HUNT(FI_FAR_0_00_WAR_0_03,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_03(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_03(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,FI,T2,DY)
          
          CALL HUNT(FI_FAR_0_00_WAR_0_10,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_10(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_10(J+1)
          T_SEARCH_ARRAY3(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY3(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY3,2,FI,T3,DY)
          
          T_SEARCH_ARRAY4(1) = T1
          T_SEARCH_ARRAY4(2) = T2
          T_SEARCH_ARRAY4(3) = T3
          
          CALL POLINT(WAR_DOMAIN,T_SEARCH_ARRAY4,3,WAR,T,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          CALL HUNT(FI_FAR_0_00_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_00(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T1,DY)

          CALL HUNT(FI_FAR_0_06_WAR_0_00,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_06_WAR_0_00(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_06_WAR_0_00(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,FI,T2,DY)
          
          T_SEARCH_ARRAY3(1) = T1
          T_SEARCH_ARRAY3(2) = T2
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T7,DY)
C         AFTER FINDING T7, T_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS T7 VALUE.

C         FOR WAR = 0.03:
          CALL HUNT(FI_FAR_0_00_WAR_0_03,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_03(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_03(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T3,DY)

          CALL HUNT(FI_FAR_0_06_WAR_0_03,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_06_WAR_0_03(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_06_WAR_0_03(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,FI,T4,DY)
          
          T_SEARCH_ARRAY3(1) = T3
          T_SEARCH_ARRAY3(2) = T4
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T8,DY)
          
C         FOR WAR = 0.10:
          CALL HUNT(FI_FAR_0_00_WAR_0_10,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_00_WAR_0_10(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_00_WAR_0_10(J+1)
          T_SEARCH_ARRAY1(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY1(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY1,2,FI,T5,DY)

          CALL HUNT(FI_FAR_0_00_WAR_0_10,5661,FI,J)
          FI_SEARCH_ARRAY(1) = FI_FAR_0_06_WAR_0_10(J)
          FI_SEARCH_ARRAY(2) = FI_FAR_0_06_WAR_0_10(J+1)
          T_SEARCH_ARRAY2(1) = T_DOMAIN(J)
          T_SEARCH_ARRAY2(2) = T_DOMAIN(J+1)
          CALL POLINT(FI_SEARCH_ARRAY,T_SEARCH_ARRAY2,2,FI,T6,DY)
          
          T_SEARCH_ARRAY3(1) = T5
          T_SEARCH_ARRAY3(2) = T6
          CALL POLINT(FAR_DOMAIN,T_SEARCH_ARRAY3,2,FAR,T9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          T_SEARCH_ARRAY4(1) = T7
          T_SEARCH_ARRAY4(2) = T8
          T_SEARCH_ARRAY4(3) = T9
          CALL POLINT(WAR_DOMAIN,T_SEARCH_ARRAY4,3,WAR,T,DY)
      ENDIF
          
      RETURN
      END



      SUBROUTINE UTFI2T
C     UNIT TEST FOR FI (TEMPERATURE DEPENDENT PORTION OF 
C     ENTROPY DIVIDED BY GAS CONSTANT) TO TEMPERATURE FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: FI, FAR, WAR, T1, T2, TREF1, TREF2, FIZERO
      INTEGER :: TGUESS_INTEGER
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for fi to temperature function:"
      PRINT *, "Temperature differences will be calculated."
      PRINT *, " 1st Case: 1st point: ISA Engine Inlet"      
      PRINT *, " 1st Case: 2nd point: ISA Compressor Exit"
      
      CALL T2FI(298.15D0, 0.0D0, 0.0D0, FIZERO)
      FI = -0.11924D0 + FIZERO
      FAR = 0.0D0
      WAR = 0.0D0
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T1)
            
      FI = 2.36566 + FIZERO
      FAR = 0.0D0
      WAR = 0.0D0
      TREF2 = 580.444D0
      TGUESS_INTEGER = 750
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      PRINT *, " 2nd Case: 1st point: ISA Turbine Inlet"      
      PRINT *, " 2nd Case: 2nd point: ISA Turbine Exit (Ts)"
      
      FAR = 0.025377D0
      WAR = 0.0D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = 6.15343D0 + FIZERO
      TREF1 = 1450.0D0
      TGUESS_INTEGER = 1500
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T1)
            
      FAR = 0.025377D0
      WAR = 0.0D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = 5.28425D0 + FIZERO
      TREF2 = 1186.0D0
      TGUESS_INTEGER = 1000
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
     
     
      PRINT *, " 3rd Case: 1st point: ISA 100pctRelHum ",
     & "Reheat on Nozzle Throat"      
      PRINT *, " 3rd Case: 2nd point: ISA 100pctRelHum ",
     & "Reheat on Nozzle Exit (Ts)"

      FAR = 0.058664D0
      WAR = 0.010691D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = 8.013D0 + FIZERO
      TREF1 = 2021.23D0
      TGUESS_INTEGER = 2000
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T1)
            
      FAR = 0.058664D0
      WAR = 0.010691D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = 6.75573D0 + FIZERO
      TREF2 = 1554.72D0
      TGUESS_INTEGER = 2000
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      PRINT *, " 4th Case: 1st point: ISA 100pctRelHum Engine Inlet"      
      PRINT *, " 4th Case: 2nd point: ISA 100pctRelHum", 
     & "Compressor Exit"

      FAR = 0.0D0
      WAR = 0.010691D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = -0.119533D0 + FIZERO
      TREF1 = 288.15D0
      TGUESS_INTEGER = 300
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T1)
            
      FAR = 0.0D0
      WAR = 0.010691D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      FI = 2.36537D0 + FIZERO
      TREF2 = 579.295D0
      TGUESS_INTEGER = 600
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T2)
      
C      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 

      PRINT *, " 5th Case: 1st point: ISA+34 100pctRelHum ",
     & "Reheat on Nozzle Throat"      
      PRINT *, " 5th Case: 2nd point: ISA+34 100pctRelHum ",
     & "Reheat on Nozzle Exit (Ts)"

      FAR = 0.061143D0
      WAR = 0.082173D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      PRINT*, "FIZERO is: ", FIZERO
      FI = 8.14839D0 + FIZERO
      TREF1 = 2019.26D0
      TGUESS_INTEGER = 1800
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T1)
            
      FAR = 0.061143D0
      WAR = 0.082173D0
      CALL T2FI(298.15D0, FAR, WAR, FIZERO)
      PRINT*, "FIZERO is: ", FIZERO
      FI = 6.89751D0 + FIZERO
      TREF2 = 1566.72D0
      TGUESS_INTEGER = 1200
      CALL FI2T(FI, TGUESS_INTEGER, FAR, WAR, T2)
      
      PRINT*, T1, T2
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', TREF2 - TREF1
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', T2 - T1
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS((T2-T1)-(TREF2-TREF1))/(TREF2-TREF1)*100.0D0, ' %' 
      
      RETURN
      END  



      SUBROUTINE T2CP(T, FAR, WAR, CP)
C     THIS IS CEA CP (SPECIFIC HEAT CONSTANT AT CONSTANT PRESSURE) TABLES.
C     T = TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     CP = SPECIFIC HEAT CONSTANT AT CONSTANT PRESSURE [J/(KG*K)]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & CP_FAR_0_00_WAR_0_00, CP_FAR_0_00_WAR_0_03, 
     & CP_FAR_0_00_WAR_0_10, CP_FAR_0_06_WAR_0_00,
     & CP_FAR_0_06_WAR_0_03, CP_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: CP_SEARCH_ARRAY1, CP_SEARCH_ARRAY2
     &, CP_SEARCH_ARRAY3, T_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: CP_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, CP
      REAL*8 :: CP1, CP2, CP3, CP4, CP5, CP6, CP7, CP8, CP9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEACP/ CP_FAR_0_00_WAR_0_00,
     & CP_FAR_0_00_WAR_0_03, CP_FAR_0_00_WAR_0_10,
     & CP_FAR_0_06_WAR_0_00, CP_FAR_0_06_WAR_0_03,
     & CP_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to t2Cp function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to t2Cp function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than zero is "
          PRINT*, "passed to t2Cp function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ELSEIF ( T .LT. T_DOMAIN(1) ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than 170 K "
          PRINT*, "passed to t2Cp function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .GT. 2582.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value higher than 2582 K "
          PRINT*, "passed to t2Cp function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF

C     GET ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_INTEGER = T
      J = (TGUESS_INTEGER - 170) * 2 + 1
 
C     LOCATE THE TEMPERATURE
      CALL HUNT(T_DOMAIN,5661,T,J)
      T_SEARCH_ARRAY(1) = T_DOMAIN(J)
      T_SEARCH_ARRAY(2) = T_DOMAIN(J+1)
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         TEMPERATURE INTERPOLATION ALONG AN ARRAY ONLY.
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_00(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_00(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP1,DY)

          CP_SEARCH_ARRAY2(1) = CP_FAR_0_06_WAR_0_00(J)
          CP_SEARCH_ARRAY2(2) = CP_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY2,2,T,CP2,DY)
          
          CP_SEARCH_ARRAY3(1) = CP1
          CP_SEARCH_ARRAY3(2) = CP2
          CALL POLINT(FAR_DOMAIN,CP_SEARCH_ARRAY3,2,FAR,CP,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_00(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP1,DY)

          CP_SEARCH_ARRAY2(1) = CP_FAR_0_00_WAR_0_03(J)
          CP_SEARCH_ARRAY2(2) = CP_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY2,2,T,CP2,DY)
          
          CP_SEARCH_ARRAY3(1) = CP_FAR_0_00_WAR_0_10(J)
          CP_SEARCH_ARRAY3(2) = CP_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY3,2,T,CP3,DY)
          
          CP_SEARCH_ARRAY4(1) = CP1
          CP_SEARCH_ARRAY4(2) = CP2
          CP_SEARCH_ARRAY4(3) = CP3
          
          CALL POLINT(WAR_DOMAIN,CP_SEARCH_ARRAY4,3,WAR,CP,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_00(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP1,DY)

          CP_SEARCH_ARRAY2(1) = CP_FAR_0_06_WAR_0_00(J)
          CP_SEARCH_ARRAY2(2) = CP_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY2,2,T,CP2,DY)
          
          CP_SEARCH_ARRAY3(1) = CP1
          CP_SEARCH_ARRAY3(2) = CP2
          CALL POLINT(FAR_DOMAIN,CP_SEARCH_ARRAY3,2,FAR,CP7,DY)
C         AFTER FINDING CP7, CP_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS CP7 VALUE.

C         FOR WAR = 0.03:
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_03(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP3,DY)

          CP_SEARCH_ARRAY2(1) = CP_FAR_0_06_WAR_0_03(J)
          CP_SEARCH_ARRAY2(2) = CP_FAR_0_06_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY2,2,T,CP4,DY)
          
          CP_SEARCH_ARRAY3(1) = CP3
          CP_SEARCH_ARRAY3(2) = CP4
          CALL POLINT(FAR_DOMAIN,CP_SEARCH_ARRAY3,2,FAR,CP8,DY)
          
C         FOR WAR = 0.10:
          CP_SEARCH_ARRAY1(1) = CP_FAR_0_00_WAR_0_10(J)
          CP_SEARCH_ARRAY1(2) = CP_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY1,2,T,CP5,DY)

          CP_SEARCH_ARRAY2(1) = CP_FAR_0_06_WAR_0_10(J)
          CP_SEARCH_ARRAY2(2) = CP_FAR_0_06_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,CP_SEARCH_ARRAY2,2,T,CP6,DY)
          
          CP_SEARCH_ARRAY3(1) = CP5
          CP_SEARCH_ARRAY3(2) = CP6
          CALL POLINT(FAR_DOMAIN,CP_SEARCH_ARRAY3,2,FAR,CP9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          CP_SEARCH_ARRAY4(1) = CP7
          CP_SEARCH_ARRAY4(2) = CP8
          CP_SEARCH_ARRAY4(3) = CP9
          CALL POLINT(WAR_DOMAIN,CP_SEARCH_ARRAY4,3,WAR,CP,DY)
      ENDIF
          
      RETURN
      END



      SUBROUTINE UTT2CP
C     UNIT TEST FOR T2CP FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T, FAR, WAR, CP, CPREF
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for temperature to Cp function:"
      PRINT *, " 1st Case: ISA Engine Inlet"      

      CPREF = 1004.52D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2CP(T, FAR, WAR, CP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', CPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', CP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (CP - CPREF) / CPREF ) * 100.0D0, ' %' 
      
      PRINT *, " 2nd Case: ISA Compressor Exit"      

      CPREF = 1046.8D0
      FAR = 0.0D0
      WAR = 0.0D0
      T = 580.444D0
      CALL T2CP(T, FAR, WAR, CP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', CPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', CP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (CP - CPREF) / CPREF ) * 100.0D0, ' %' 

      PRINT *, " 3rd Case: ISA Reheat on Nozzle Inlet"      

      CPREF = 1392.96D0
      FAR = 0.061284D0
      WAR = 0.0D0
      T = 2100.0D0
      CALL T2CP(T, FAR, WAR, CP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', CPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', CP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (CP - CPREF) / CPREF ) * 100.0D0, ' %' 

      PRINT *, " 4th Case: ISA 100pctRelHum Reheat on",
     & "Nozzle Inlet"

      CPREF = 1410.32D0
      FAR = 0.062299D0
      WAR = 0.010691D0
      T = 2100.0D0
      CALL T2CP(T, FAR, WAR, CP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', CPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', CP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (CP - CPREF) / CPREF ) * 100.0D0, ' %' 

      PRINT *, " 5th Case: ISA+34 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      CPREF = 1509.18D0
      FAR = 0.064845D0
      WAR = 0.082173D0
      T = 2100.0D0
      CALL T2CP(T, FAR, WAR, CP)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', CPREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', CP
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (CP - CPREF) / CPREF ) * 100.0D0, ' %' 


      RETURN
      END



      SUBROUTINE T2GAMA(T, FAR, WAR, GAMA)
C     THIS IS CEA GAMA (RATIO OF SPECIFIC HEATS, CP/CV) TABLES.
C     T = TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     GAMA = RATIO OF SPECIFIC HEATS [UNITLESS]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     & GAMA_FAR_0_00_WAR_0_00, GAMA_FAR_0_00_WAR_0_03, 
     & GAMA_FAR_0_00_WAR_0_10, GAMA_FAR_0_06_WAR_0_00,
     & GAMA_FAR_0_06_WAR_0_03, GAMA_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: GAMA_SEARCH_ARRAY1, 
     & GAMA_SEARCH_ARRAY2, GAMA_SEARCH_ARRAY3, T_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: GAMA_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, GAMA
      REAL*8 :: GAMA1, GAMA2, GAMA3, GAMA4, GAMA5, GAMA6,
     & GAMA7, GAMA8, GAMA9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAGAMA/ GAMA_FAR_0_00_WAR_0_00,
     & GAMA_FAR_0_00_WAR_0_03, GAMA_FAR_0_00_WAR_0_10,
     & GAMA_FAR_0_06_WAR_0_00, GAMA_FAR_0_06_WAR_0_03,
     & GAMA_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to t2gama function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to t2gama function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than zero is "
          PRINT*, "passed to t2gama function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ELSEIF ( T .LT. T_DOMAIN(1) ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than 170 K "
          PRINT*, "passed to t2gama function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .GT. 2582.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value higher than 2582 K "
          PRINT*, "passed to t2gama function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF

C     GET ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_INTEGER = T
      J = (TGUESS_INTEGER - 170) * 2 + 1
 
C     LOCATE THE TEMPERATURE
      CALL HUNT(T_DOMAIN,5661,T,J)
      T_SEARCH_ARRAY(1) = T_DOMAIN(J)
      T_SEARCH_ARRAY(2) = T_DOMAIN(J+1)
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         TEMPERATURE INTERPOLATION ALONG AN ARRAY ONLY.
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_00(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                          GAMA_SEARCH_ARRAY1,2,T,GAMA,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_00(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY1,2,T,GAMA1,DY)

          GAMA_SEARCH_ARRAY2(1) = GAMA_FAR_0_06_WAR_0_00(J)
          GAMA_SEARCH_ARRAY2(2) = GAMA_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY2,2,T,GAMA2,DY)
          
          GAMA_SEARCH_ARRAY3(1) = GAMA1
          GAMA_SEARCH_ARRAY3(2) = GAMA2
          CALL POLINT(FAR_DOMAIN,
     &                        GAMA_SEARCH_ARRAY3,2,FAR,GAMA,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_00(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY1,2,T,GAMA1,DY)

          GAMA_SEARCH_ARRAY2(1) = GAMA_FAR_0_00_WAR_0_03(J)
          GAMA_SEARCH_ARRAY2(2) = GAMA_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY2,2,T,GAMA2,DY)
          
          GAMA_SEARCH_ARRAY3(1) = GAMA_FAR_0_00_WAR_0_10(J)
          GAMA_SEARCH_ARRAY3(2) = GAMA_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY3,2,T,GAMA3,DY)
          
          GAMA_SEARCH_ARRAY4(1) = GAMA1
          GAMA_SEARCH_ARRAY4(2) = GAMA2
          GAMA_SEARCH_ARRAY4(3) = GAMA3
          
          CALL POLINT(WAR_DOMAIN,
     &                        GAMA_SEARCH_ARRAY4,3,WAR,GAMA,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_00(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY1,2,T,GAMA1,DY)

          GAMA_SEARCH_ARRAY2(1) = GAMA_FAR_0_06_WAR_0_00(J)
          GAMA_SEARCH_ARRAY2(2) = GAMA_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,
     &                         GAMA_SEARCH_ARRAY2,2,T,GAMA2,DY)
          
          GAMA_SEARCH_ARRAY3(1) = GAMA1
          GAMA_SEARCH_ARRAY3(2) = GAMA2
          CALL POLINT(FAR_DOMAIN,
     &                       GAMA_SEARCH_ARRAY3,2,FAR,GAMA7,DY)
C         AFTER FINDING GAMA7, GAMA_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS GAMA7 VALUE.

C         FOR WAR = 0.03:
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_03(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,GAMA_SEARCH_ARRAY1,2,T,GAMA3,DY)

          GAMA_SEARCH_ARRAY2(1) = GAMA_FAR_0_06_WAR_0_03(J)
          GAMA_SEARCH_ARRAY2(2) = GAMA_FAR_0_06_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,GAMA_SEARCH_ARRAY2,2,T,GAMA4,DY)
          
          GAMA_SEARCH_ARRAY3(1) = GAMA3
          GAMA_SEARCH_ARRAY3(2) = GAMA4
          CALL POLINT(FAR_DOMAIN,GAMA_SEARCH_ARRAY3,2,FAR,GAMA8,DY)
          
C         FOR WAR = 0.10:
          GAMA_SEARCH_ARRAY1(1) = GAMA_FAR_0_00_WAR_0_10(J)
          GAMA_SEARCH_ARRAY1(2) = GAMA_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,GAMA_SEARCH_ARRAY1,2,T,GAMA5,DY)

          GAMA_SEARCH_ARRAY2(1) = GAMA_FAR_0_06_WAR_0_10(J)
          GAMA_SEARCH_ARRAY2(2) = GAMA_FAR_0_06_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,GAMA_SEARCH_ARRAY2,2,T,GAMA6,DY)
          
          GAMA_SEARCH_ARRAY3(1) = GAMA5
          GAMA_SEARCH_ARRAY3(2) = GAMA6
          CALL POLINT(FAR_DOMAIN,GAMA_SEARCH_ARRAY3,2,FAR,GAMA9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          GAMA_SEARCH_ARRAY4(1) = GAMA7
          GAMA_SEARCH_ARRAY4(2) = GAMA8
          GAMA_SEARCH_ARRAY4(3) = GAMA9
          CALL POLINT(WAR_DOMAIN,GAMA_SEARCH_ARRAY4,3,WAR,GAMA,DY)
      ENDIF
          
      RETURN
      END



      SUBROUTINE UTT2GAMA
C     UNIT TEST FOR T2GAMA FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T, FAR, WAR, GAMA, GAMAREF
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for temperature to gamma function:"
      PRINT *, " 1st Case: ISA Engine Inlet"      

      GAMAREF = 1004.52D0 / ( 1004.52D0 - 287.05D0 )
      FAR = 0.0D0
      WAR = 0.0D0
      T = 288.15D0
      CALL T2GAMA(T, FAR, WAR, GAMA)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', GAMAREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', GAMA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (GAMA - GAMAREF) / GAMAREF ) * 100.0D0, ' %' 
      
      PRINT *, " 2nd Case: ISA Compressor Exit"      

      GAMAREF = 1046.8D0 / ( 1046.8D0 - 287.05D0 )
      FAR = 0.0D0
      WAR = 0.0D0
      T = 580.444D0
      CALL T2GAMA(T, FAR, WAR, GAMA)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', GAMAREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', GAMA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (GAMA - GAMAREF) / GAMAREF ) * 100.0D0, ' %' 

      PRINT *, " 3rd Case: ISA Reheat on Nozzle Inlet"      

      GAMAREF = 1392.96D0 / ( 1392.96D0 - 284.572D0 )
      FAR = 0.061284D0
      WAR = 0.0D0
      T = 2100.0D0
      CALL T2GAMA(T, FAR, WAR, GAMA)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', GAMAREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', GAMA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (GAMA - GAMAREF) / GAMAREF ) * 100.0D0, ' %' 

      PRINT *, " 4th Case: ISA 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      GAMAREF = 1410.32D0 / ( 1410.32D0 - 286.262D0 )
      FAR = 0.062299D0
      WAR = 0.010691D0
      T = 2100.0D0
      CALL T2GAMA(T, FAR, WAR, GAMA)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', GAMAREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', GAMA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (GAMA - GAMAREF) / GAMAREF ) * 100.0D0, ' %' 

      PRINT *, " 5th Case: ISA+34 100pctRelHum Reheat on",
     & " Nozzle Inlet"

      GAMAREF = 1509.18D0 / ( 1509.18D0 - 296.989D0 )
      FAR = 0.064845D0
      WAR = 0.082173D0
      T = 2100.0D0
      CALL T2GAMA(T, FAR, WAR, GAMA)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', GAMAREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', GAMA
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (GAMA - GAMAREF) / GAMAREF ) * 100.0D0, ' %' 


      RETURN
      END



      SUBROUTINE T2SONICVEL(T, FAR, WAR, SONICVEL)
C     THIS IS CEA SONIC VELOCITY TABLES.
C     T = TEMPERATURE [K]
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     SONICVEL = SONIC VELOCITY, SPEED OF SOUND [M/SEC]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN, 
     &SONICVEL_FAR_0_00_WAR_0_00,SONICVEL_FAR_0_00_WAR_0_03,
     &SONICVEL_FAR_0_00_WAR_0_10,SONICVEL_FAR_0_06_WAR_0_00,
     &SONICVEL_FAR_0_06_WAR_0_03,SONICVEL_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: SONICVEL_SEARCH_ARRAY1, 
     & SONICVEL_SEARCH_ARRAY2, SONICVEL_SEARCH_ARRAY3,
     & T_SEARCH_ARRAY
      REAL*8, DIMENSION(3) :: SONICVEL_SEARCH_ARRAY4
      REAL*8 :: T, FAR, WAR, SONICVEL
      REAL*8 :: SONICVEL1, SONICVEL2, SONICVEL3, SONICVEL4,
     & SONICVEL5, SONICVEL6, SONICVEL7, SONICVEL8, SONICVEL9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      INTEGER :: J, TGUESS_INTEGER
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEASONICVEL/ SONICVEL_FAR_0_00_WAR_0_00,
     &SONICVEL_FAR_0_00_WAR_0_03,SONICVEL_FAR_0_00_WAR_0_10,
     &SONICVEL_FAR_0_06_WAR_0_00,SONICVEL_FAR_0_06_WAR_0_03,
     & SONICVEL_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to t2sonicvel."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to t2sonicvel."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than zero is "
          PRINT*, "passed to t2sonicvel function."
          PRINT*, "Entered temperature value: ", T, "[K]"
          PRINT*, "Results are physically meaningless. Garbage."
      ELSEIF ( T .LT. T_DOMAIN(1) ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value less than 170 K "
          PRINT*, "passed to t2sonicvel function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( T .GT. 2582.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a temperature value higher than 2582 K "
          PRINT*, "passed to t2sonicvel function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF

C     GET ARRAY ELEMENT GUESS VALUE FROM TEMPERATURE GUESS VALUE. 
      TGUESS_INTEGER = T
      J = (TGUESS_INTEGER - 170) * 2 + 1
 
C     LOCATE THE TEMPERATURE
      CALL HUNT(T_DOMAIN,5661,T,J)
      T_SEARCH_ARRAY(1) = T_DOMAIN(J)
      T_SEARCH_ARRAY(2) = T_DOMAIN(J+1)
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         TEMPERATURE INTERPOLATION ALONG AN ARRAY ONLY.
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1
     &                                         ,2,T,SONICVEL,DY)
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1
     &                                        ,2,T,SONICVEL1,DY)

          SONICVEL_SEARCH_ARRAY2(1) = 
     &                           SONICVEL_FAR_0_06_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY2(2) = 
     &                         SONICVEL_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY2
     &                                        ,2,T,SONICVEL2,DY)
          
          SONICVEL_SEARCH_ARRAY3(1) = SONICVEL1
          SONICVEL_SEARCH_ARRAY3(2) = SONICVEL2
          CALL POLINT(FAR_DOMAIN,SONICVEL_SEARCH_ARRAY3
     &                                       ,2,FAR,SONICVEL,DY)
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1
     &                                        ,2,T,SONICVEL1,DY)

          SONICVEL_SEARCH_ARRAY2(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_03(J)
          SONICVEL_SEARCH_ARRAY2(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY2
     &                                        ,2,T,SONICVEL2,DY)
          
          SONICVEL_SEARCH_ARRAY3(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_10(J)
          SONICVEL_SEARCH_ARRAY3(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY3
     &                                        ,2,T,SONICVEL3,DY)
          
          SONICVEL_SEARCH_ARRAY4(1) = SONICVEL1
          SONICVEL_SEARCH_ARRAY4(2) = SONICVEL2
          SONICVEL_SEARCH_ARRAY4(3) = SONICVEL3
          
          CALL POLINT(WAR_DOMAIN,SONICVEL_SEARCH_ARRAY4
     &                                       ,3,WAR,SONICVEL,DY)
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1
     &                                        ,2,T,SONICVEL1,DY)

          SONICVEL_SEARCH_ARRAY2(1) = 
     &                           SONICVEL_FAR_0_06_WAR_0_00(J)
          SONICVEL_SEARCH_ARRAY2(2) = 
     &                         SONICVEL_FAR_0_06_WAR_0_00(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY2
     &                                        ,2,T,SONICVEL2,DY)
          
          SONICVEL_SEARCH_ARRAY3(1) = SONICVEL1
          SONICVEL_SEARCH_ARRAY3(2) = SONICVEL2
          CALL POLINT(FAR_DOMAIN,SONICVEL_SEARCH_ARRAY3
     &                                      ,2,FAR,SONICVEL7,DY)
C         AFTER FINDING SONICVEL7, SONICVEL_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS SONICVEL7 VALUE.

C         FOR WAR = 0.03:
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_03(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1,2
     &                                          ,T,SONICVEL3,DY)

          SONICVEL_SEARCH_ARRAY2(1) = 
     &                           SONICVEL_FAR_0_06_WAR_0_03(J)
          SONICVEL_SEARCH_ARRAY2(2) = 
     &                         SONICVEL_FAR_0_06_WAR_0_03(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY2
     &                                        ,2,T,SONICVEL4,DY)
          
          SONICVEL_SEARCH_ARRAY3(1) = SONICVEL3
          SONICVEL_SEARCH_ARRAY3(2) = SONICVEL4
          CALL POLINT(FAR_DOMAIN,SONICVEL_SEARCH_ARRAY3
     &                                      ,2,FAR,SONICVEL8,DY)
          
C         FOR WAR = 0.10:
          SONICVEL_SEARCH_ARRAY1(1) = 
     &                           SONICVEL_FAR_0_00_WAR_0_10(J)
          SONICVEL_SEARCH_ARRAY1(2) = 
     &                         SONICVEL_FAR_0_00_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY1
     &                                        ,2,T,SONICVEL5,DY)

          SONICVEL_SEARCH_ARRAY2(1) = 
     &                           SONICVEL_FAR_0_06_WAR_0_10(J)
          SONICVEL_SEARCH_ARRAY2(2) = 
     &                         SONICVEL_FAR_0_06_WAR_0_10(J+1)
          CALL POLINT(T_SEARCH_ARRAY,SONICVEL_SEARCH_ARRAY2
     &                                        ,2,T,SONICVEL6,DY)
          
          SONICVEL_SEARCH_ARRAY3(1) = SONICVEL5
          SONICVEL_SEARCH_ARRAY3(2) = SONICVEL6
          CALL POLINT(FAR_DOMAIN,SONICVEL_SEARCH_ARRAY3
     &                                      ,2,FAR,SONICVEL9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          SONICVEL_SEARCH_ARRAY4(1) = SONICVEL7
          SONICVEL_SEARCH_ARRAY4(2) = SONICVEL8
          SONICVEL_SEARCH_ARRAY4(3) = SONICVEL9
          CALL POLINT(WAR_DOMAIN,SONICVEL_SEARCH_ARRAY4
     &                                       ,3,WAR,SONICVEL,DY)
      ENDIF
          
      RETURN
      END



      SUBROUTINE UTT2SONICVEL
C     UNIT TEST FOR T2SONICVEL FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: T, FAR, WAR, SONICVEL, SONICVELREF
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for temperature to sonic velocity function:"
      PRINT *, " 1st Case: ISA Engine Inlet"      

      SONICVELREF = 178.633D0 / ( 0.54D0 )
      FAR = 0.0D0
      WAR = 0.0D0
      T = 272.246D0
      CALL T2SONICVEL(T, FAR, WAR, SONICVEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:',SONICVELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', SONICVEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (SONICVEL - SONICVELREF) / SONICVELREF ) 
     &      * 100.0D0, ' %' 
      
      PRINT *, " 2nd Case: ISA Compressor Exit"      

      SONICVELREF = 119.11D0 / ( 0.25D0 )
      FAR = 0.0D0
      WAR = 0.0D0
      T = 573.622D0
      CALL T2SONICVEL(T, FAR, WAR, SONICVEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:',SONICVELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', SONICVEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (SONICVEL - SONICVELREF) / SONICVELREF ) 
     &      * 100.0D0, ' %' 

      PRINT *, " 3rd Case: ISA Reheat on Nozzle Exit"      

      SONICVELREF = 1128.74D0 / ( 1.50563D0 )
      FAR = 0.057694D0
      WAR = 0.0D0
      T = 1551.72D0
      CALL T2SONICVEL(T, FAR, WAR, SONICVEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:',SONICVELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', SONICVEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (SONICVEL - SONICVELREF) / SONICVELREF ) 
     &      * 100.0D0, ' %' 

      PRINT *, " 4th Case: ISA 100pctRelHum Reheat on",
     & " Nozzle Throat"

      SONICVELREF = 804.292D0 / ( 1.0D0 )
      FAR = 0.058664D0
      WAR = 0.010691D0
      T = 1787.85D0
      CALL T2SONICVEL(T, FAR, WAR, SONICVEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:',SONICVELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', SONICVEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (SONICVEL - SONICVELREF) / SONICVELREF ) 
     &      * 100.0D0, ' %' 

      PRINT *, " 5th Case: ISA+34 100pctRelHum Reheat on",
     % " Nozzle Throat"

      SONICVELREF = 817.52D0 / ( 1.0D0 )
      FAR = 0.061143D0
      WAR = 0.082173D0
      T = 1793.71D0
      CALL T2SONICVEL(T, FAR, WAR, SONICVEL)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:',SONICVELREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', SONICVEL
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &          ABS( (SONICVEL - SONICVELREF) / SONICVELREF ) 
     &      * 100.0D0, ' %' 


      RETURN
      END



      SUBROUTINE GASCONSTANT(FAR, WAR, R)
C     THIS IS CEA R (GAS CONSTANT) VALUES. R IS INDEPENDENT OF T. INPUTS ARE:
C     FAR = FUEL TO AIR RATIO
C     WAR = WATER TO AIR RATIO
C     OUTPUTS ARE:
C     R = GAS CONSTANT [J/(KG*K)]
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(5661) :: T_DOMAIN 
C     TDOMAIN HAS TO BE INCLUDED DUE TO CEADOMAINS COMMON BLOCK. 
C     A PART OF COMMON BLOCK CANNOT BE LOADED, COMMON BLOCKS HAVE 
C     TO BE LOADED AS A WHOLE. 
      REAL*8 :: R_FAR_0_00_WAR_0_00, R_FAR_0_00_WAR_0_03, 
     & R_FAR_0_00_WAR_0_10, R_FAR_0_06_WAR_0_00,
     & R_FAR_0_06_WAR_0_03, R_FAR_0_06_WAR_0_10
      REAL*8, DIMENSION(2) :: FAR_DOMAIN
      REAL*8, DIMENSION(3) :: WAR_DOMAIN
      REAL*8, DIMENSION(2) :: R_SEARCH_ARRAY1
      REAL*8, DIMENSION(3) :: R_SEARCH_ARRAY2
      REAL*8 :: FAR, WAR, R
      REAL*8 :: R1, R2, R3, R4, R5, R6, R7, R8, R9
      REAL*8 :: DY
      LOGICAL :: ISFARZERO, ISWARZERO, ISZERO
      
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      COMMON /CEAGASCONSTANT/ R_FAR_0_00_WAR_0_00,
     & R_FAR_0_00_WAR_0_03, R_FAR_0_00_WAR_0_10,
     & R_FAR_0_06_WAR_0_00, R_FAR_0_06_WAR_0_03,
     & R_FAR_0_06_WAR_0_10

C     CHECK FOR POSSIBLE WRONG INPUTS
      IF ( FAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative FAR value passed to R function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      IF ( WAR .LT. 0.0D0 ) THEN
          PRINT*, "Be careful with your calculations. There"
          PRINT*, "is a negative WAR value passed to R function."
          PRINT*, "Results are physically meaningless. Garbage."
      ENDIF
      
      ISFARZERO = ISZERO(FAR)
      ISWARZERO = ISZERO(WAR)
      
      IF ( ISFARZERO .AND. ISWARZERO ) THEN
C         DIRECT VALUE. NO INTERPOLATION.
          R = R_FAR_0_00_WAR_0_00
          
      ELSEIF ( ( .NOT. ISFARZERO ) .AND. ISWARZERO ) THEN
C         LINEAR INTERPOLATION ALONG FAR
          R1 = R_FAR_0_00_WAR_0_00
          R2 = R_FAR_0_06_WAR_0_00
          
          R_SEARCH_ARRAY1(1) = R1
          R_SEARCH_ARRAY1(2) = R2
          CALL POLINT(FAR_DOMAIN,R_SEARCH_ARRAY1,2,FAR,R,DY)           
          
      ELSEIF ( ISFARZERO .AND. ( .NOT. ISWARZERO) ) THEN
C         SECOND ORDER INTERPOLATION ALONG WAR
          R1 = R_FAR_0_00_WAR_0_00
          R2 = R_FAR_0_00_WAR_0_03
          R3 = R_FAR_0_00_WAR_0_10
          
          R_SEARCH_ARRAY2(1) = R1
          R_SEARCH_ARRAY2(2) = R2
          R_SEARCH_ARRAY2(3) = R3
          
          CALL POLINT(WAR_DOMAIN,R_SEARCH_ARRAY2,3,WAR,R,DY)                  
          
      ELSE
C         9 POINT INTERPOLATION
C         (LINEAR ALONG FAR, SECOND ORDER ALONG WAR)

C         FOR WAR = 0.00:
          R1 = R_FAR_0_00_WAR_0_00
          R2 = R_FAR_0_06_WAR_0_00
          
          R_SEARCH_ARRAY1(1) = R1
          R_SEARCH_ARRAY1(2) = R2
          CALL POLINT(FAR_DOMAIN,R_SEARCH_ARRAY1,2,FAR,R7,DY)
C         AFTER FINDING R7, R_SEARCH ARRAYS CAN BE FILLED AGAIN.
C         PREVIOUS VALUES ARE OF NO USE NOW. ALL REQUIRED IS R7 VALUE.

C         FOR WAR = 0.03:
          R3 = R_FAR_0_00_WAR_0_03
          R4 = R_FAR_0_06_WAR_0_03

          R_SEARCH_ARRAY1(1) = R3
          R_SEARCH_ARRAY1(2) = R4
          CALL POLINT(FAR_DOMAIN,R_SEARCH_ARRAY1,2,FAR,R8,DY)
          
C         FOR WAR = 0.10:
          R5 = R_FAR_0_00_WAR_0_10
          R6 = R_FAR_0_06_WAR_0_10

          R_SEARCH_ARRAY1(1) = R5
          R_SEARCH_ARRAY1(2) = R6
          CALL POLINT(FAR_DOMAIN,R_SEARCH_ARRAY1,2,FAR,R9,DY)
          
C         SECOND ORDER INTERPOLATION ALONG WAR:
          R_SEARCH_ARRAY2(1) = R7
          R_SEARCH_ARRAY2(2) = R8
          R_SEARCH_ARRAY2(3) = R9
          CALL POLINT(WAR_DOMAIN,R_SEARCH_ARRAY2,3,WAR,R,DY)
      ENDIF
          
      RETURN
      END



      SUBROUTINE UTGASCONSTANT
C     UNIT TEST FOR GASCONSTANT FUNCTION.
C     GASTURB VALUES ARE USED AS REFERENCES.

      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: FAR, WAR, R, RREF
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for gas constant function:"
      PRINT *, " 1st Case: FAR=0, WAR=0"      

      RREF = 287.05D0
      FAR = 0.0D0
      WAR = 0.0D0
      CALL GASCONSTANT(FAR, WAR, R)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', RREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', R
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (R - RREF) / RREF ) * 100.0D0, ' %' 

      PRINT *, " 2nd Case: ISA Reheat on Nozzle Inlet"      

      RREF = 284.572D0
      FAR = 0.061284D0
      WAR = 0.0D0
      CALL GASCONSTANT(FAR, WAR, R)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', RREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', R
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (R - RREF) / RREF ) * 100.0D0, ' %' 

      PRINT *, " 3rd Case: ISA 100pctRelHum Reheat on ",
     & "Nozzle Inlet"

      RREF = 286.262D0
      FAR = 0.062299D0
      WAR = 0.010691D0
      CALL GASCONSTANT(FAR, WAR, R)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', RREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', R
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (R - RREF) / RREF ) * 100.0D0, ' %' 

      PRINT *, " 4th Case: ISA+34K 100pctRelHum Reheat on ",
     & "Nozzle Inlet"    

      RREF = 297.168D0
      FAR = 0.061143D0
      WAR = 0.082173D0
      CALL GASCONSTANT(FAR, WAR, R)
      
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', RREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', R
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS( (R - RREF) / RREF ) * 100.0D0, ' %' 

      RETURN
      END



      SUBROUTINE RUNUNITTESTS
C     THIS SUBROUTINE IS WRITTEN FOR CALLING
C     ALL UNIT TEST SUBROUTINES IN THIS CODE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      
C      CALL UTHUNT
C      CALL UTPOLINT
       CALL UTLOGINT
       CALL UTBILINEAR_INTERP_2D
C      CALL UTT2H
C      CALL UTH2T
C      CALL UTT2FI
C      CALL UTFI2T
C      CALL UTT2CP
C      CALL UTT2GAMA
C      CALL UTT2SONICVEL
C      CALL UTGASCONSTANT
C     --------------------------
C      CALL UTTS_VEL2T
C      CALL UTTS_XM2T
C      CALL UTXM2VEL
C      CALL UTT_XM2TS
C      CALL UTT_VEL2TS
C      CALL UTISENTROPICPQP
C      CALL UTISENTROPICT2
C      CALL UTTS_T2XM
C      CALL UTT_P_PS2XM
C      CALL UTTS_P_PS2XM
C      CALL UTT_TS_PS2P
C      CALL UTT_TS_P2PS
C      CALL UTXM_PS_TS_W2A
C      CALL UTPS_TS2RHO
C      CALL UTMIXFARS
       CALL UTW_TS_PS_A2XM
       CALL UTW_T_P_A2XM
       CALL UTTS_PS_XM_A2W
       CALL UTCHOKED_W_FROM_TOTAL
C     --------------------------
C      CALL UTCOMPRESSOR
C      CALL UTBLEEDSYSTEM
C      CALL UTCOMBUSTOR
C      CALL UTTURBINE
C      CALL UTMIXER
C      CALL UTCALCULATE_XM_FROM_TOTAL_PROPERTIES
C      CALL UTCD_NOZZLE

      CALL UTCOMPRESSOR_OD
      CALL UTTURBINE_OD
      CALL UTCONDI_NOZZLE_OD
C      CALL SIMPLE_TURBOJET_CYCLE
      RETURN
      END
