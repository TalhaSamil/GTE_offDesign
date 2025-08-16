      SUBROUTINE READMAPFILE(MAPFILENAME, RNI1, F1, RNI2, F2,  
     & W1RSTDTABLE, ETATABLE, PRTABLE, PRMINARRAY, PRMAXARRAY, 
     & SURGELINE_PR, SURGELINE_W1RSTD, XNR_ARRAY, BETA_ARRAY,
     & NCOL, NROW, N_SL)
C     THIS SUBROUTINE IS WRITTEN TO READ AND PARSE MAP FILES
C     OF GASTURB. BOTH TURBINE AND COMPRESSOR MAPS CAN BE READ.
C     INPUTS ARE:
C     MAPFILENAME = A CHARACTER ARRAY CONTAINING THE MAP FILE NAME
C     OUTPUTS ARE:
C     RNI1 = X-VALUE OF FIRST POINT OF REYNOLDS CORRECTION LINE ON MOODY CHART
C     F1 = Y-VALUE OF FIRST POINT OF REYNOLDS CORRECTION LINE ON MOODY CHART
C     RNI2 = X-VALUE OF SECOND POINT OF REYNOLDS CORRECTION LINE ON MOODY CHART
C     F2 = Y-VALUE OF SECOND POINT OF REYNOLDS CORRECTION LINE ON MOODY CHART
C     W1RSTDTABLE = CORRECTED MASS FLOW RATE TABLE VALUES, IN THE FORM
C                   OF W1RSTD(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C                   CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C                   W1RSTD(NROW,NCOL)
C     ETATABLE = ISENTROPIC EFFICIENCY TABLE VALUES, IN THE FORM
C                OF ETA(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C                CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C                ETA(NROW,NCOL)
C     PRTABLE = PRESSURE RATIO TABLE VALUES IN COMPRESSOR MAPS, 
C               IN THE FORM OF PR(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C               CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C               PR(NROW,NCOL)
C     PRMINARRAY = MINIMUM PR VALUES FOR EACH CORRECTED RPM VALUE
C                  IN TURBINE MAPS. PRMIN HAS THE SAME LENGTH AS
C                  THE NUMBER OF CORRECTED RPM'S (XNR).
C                  PRMIN(NROW)
C     PRMAXARRAY = MAXIMUM PR VALUES FOR EACH CORRECTED RPM VALUE
C                  IN TURBINE MAPS. PRMAX HAS THE SAME LENGTH AS
C                  THE NUMBER OF CORRECTED RPM'S (XNR).
C                  PRMAX(NROW)
C     SURGELINE_PR = SURGE LINE PR VALUES FOR EACH CORRECTED MASS FLOW RATE
C                    IN COMPRESSOR MAPS. SL HAS ITS OWN LENGTH DEFINED 
C                    BY A GIVEN NUMBER OF CORRECTED MASS FLOW RATE 
C                    VALUES. LENGTH IS NEITHER NCOL NOR NROW. 
C                    SL( N_SL )
C     SURGELINE_W1RSTD = IT IS THE SURGE LINE X-AXIS ARRAY. (EACH SURGE LINE 
C                        VALUE CORRESPONDS TO A W1RSTD VALUE.)
C     XNR_ARRAY = CORRECTED RPM VALUES. IT IS TAKEN FROM PR TABLE IN 
C                 COMPRESSOR MAPS AND FROM ETA TABLE IN TURBINE MAPS.
C                 I HOPE ALL TABLES HAVE THE COMMON XNR AND BETA.
C                 XNR_ARRAY(NROW)
C     BETA_ARRAY = BETA LINE VALUES. IT IS TAKEN FROM PR TABLE IN
C                  COMPRESSOR MAPS AND FROM ETA TABLE IN TURBINE MAPS.
C                  I HOPE ALL TABLES HAVE THE COMMON XNR AND BETA.
C                  BETA_ARRAY(NCOL)
C     NCOL = NUMBER OF COLUMNS (BETA VALUES) [INTEGER]
C     NROW = NUMBER OF ROWS (XNR VALUES) [INTEGER]
C     N_SL = NUMBER OF SURGE LINE ARRAY ELEMENTS

      IMPLICIT NONE
      INTEGER :: HEADER_ID, CHECK_MAP_HEADINGS
      REAL*8 :: KEY
      INTEGER :: NCOL_T, NROW_T, NCOL, NROW, N_SL
      REAL*8 :: W1RSTDTABLE(80,80), ETATABLE(80,80), 
     & PRTABLE(80,80), DUMP(80,80)
      REAL*8 :: PRMINARRAY(80), PRMAXARRAY(80), 
     & SURGELINE_PR(80)
      REAL*8 :: XNR_ARRAY(80), BETA_ARRAY(80), 
     & SURGELINE_W1RSTD(80)
      CHARACTER*200 :: MAPFILENAME
      INTEGER :: MAPFILE
      PARAMETER (MAPFILE=7)
      INTEGER :: IOSTATUS
      CHARACTER*200 :: LINE, REYNOLDSLINE
      LOGICAL :: ISMAPFILE
      INTEGER :: I, J
      INTEGER :: POS, EQUAL_POS
      REAL*8 :: RNI1, RNI2, F1, F2
      CHARACTER*50 :: FMT
      
      HEADER_ID = 0
      ISMAPFILE = .FALSE.
      
      OPEN(MAPFILE,FILE=MAPFILENAME,STATUS='old',
     &                 FORM='formatted',ACTION='READ')
      
      DO
        READ(MAPFILE, '(A)', IOSTAT=IOSTATUS) LINE
        IF (IOSTATUS .NE. 0) EXIT
        HEADER_ID = CHECK_MAP_HEADINGS(LINE)
        
        IF (HEADER_ID .EQ. 1) ISMAPFILE = .TRUE.
        
        IF (ISMAPFILE) THEN
          IF (HEADER_ID .EQ. 2) THEN
C           REYNOLDS CORRECTIONS
            BACKSPACE(MAPFILE)
            READ(MAPFILE, '(A)') REYNOLDSLINE

            pos = 1
            
            ! Find first RNI
            pos = index(REYNOLDSLINE(pos:), 'RNI') + pos - 1
            equal_pos = index(REYNOLDSLINE(pos:), '=') + pos - 1
            read(REYNOLDSLINE(equal_pos+1:), *) rni1
            
            ! Find first f
            pos = index(REYNOLDSLINE(equal_pos:), 'f') + 
     &                                             equal_pos - 1
            equal_pos = index(REYNOLDSLINE(pos:), '=') + pos - 1
            read(REYNOLDSLINE(equal_pos+1:), *) f1
            
            ! Find second RNI
            pos = index(REYNOLDSLINE(equal_pos:), 'RNI') + 
     &                                             equal_pos - 1
            equal_pos = index(REYNOLDSLINE(pos:), '=') + pos - 1
            read(REYNOLDSLINE(equal_pos+1:), *) rni2
            
            ! Find second f
            pos = index(REYNOLDSLINE(equal_pos:), 'f') + 
     &                                             equal_pos - 1
            equal_pos = index(REYNOLDSLINE(pos:), '=') + pos - 1
            read(REYNOLDSLINE(equal_pos+1:), *) f2
            
            HEADER_ID = 0
            
          ELSEIF (HEADER_ID .EQ. 3) THEN
C           MIN PR
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            XNR_ARRAY(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            
C            DO J = 2, NCOL_T+1
C              PRMINARRAY(J-1) = DUMP(J,2)
C            ENDDO
C
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            BACKSPACE(MAPFILE)
            
            ! header: key + XNR(1..NROW_T)
            READ(MAPFILE, *) KEY, (XNR_ARRAY(i), i=1,NROW_T)
            
            ! one data row: beta_dummy + PRMIN(1..NROW_T)
            READ(MAPFILE, *) F1, (PRMINARRAY(i), i=1,NROW_T)
            
            HEADER_ID = 0


          ELSEIF (HEADER_ID .EQ. 4) THEN
C           MAX PR 
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            XNR_ARRAY(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            
C            DO J = 2, NCOL_T+1
C              PRMAXARRAY(J-1) = DUMP(J,2)
C            ENDDO
C            
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            BACKSPACE(MAPFILE)
            
            ! header: key + XNR(1..NROW_T)
            READ(MAPFILE, *) KEY, (XNR_ARRAY(i), i=1,NROW_T)
            
            ! one data row: beta_dummy + PRMAX(1..NROW_T)
            READ(MAPFILE, *) F1, (PRMAXARRAY(i), i=1,NROW_T)
            
            HEADER_ID = 0

          ELSEIF (HEADER_ID .EQ. 5) THEN
C           W1RSTD
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
CC           GET THE ACTUAL NROW AND NCOL FROM W1RSTD TABLE:
C            NCOL = NCOL_T
C            NROW = NROW_T
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            BETA_ARRAY(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            XNR_ARRAY(1:NROW_T) = DUMP(1,2:NROW_T+1)
C            
C            DO I = 2, NROW_T+1
C              DO J = 2, NCOL_T+1
C                W1RSTDTABLE(I-1,J-1) = DUMP(J,I)
C              ENDDO
C            ENDDO
C
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            NCOL = NCOL_T
            NROW = NROW_T
            BACKSPACE(MAPFILE)
            
            ! header: key + BETA(1..NCOL)
            READ(MAPFILE, *) KEY, (BETA_ARRAY(j), j=1,NCOL)
            
            ! NROW rows: XNR(i) + row of W1RSTD(1..NCOL)
            DO i = 1, NROW
               READ(MAPFILE, *) XNR_ARRAY(i), (W1RSTDTABLE(i,j)
     &                                              , j=1,NCOL)
            END DO
            
            HEADER_ID = 0

          ELSEIF (HEADER_ID .EQ. 6) THEN
C           ETA
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            BETA_ARRAY(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            XNR_ARRAY(1:NROW_T) = DUMP(1,2:NROW_T+1)
C            
C            DO I = 2, NROW_T+1
C              DO J = 2, NCOL_T+1
C                ETATABLE(I-1,J-1) = DUMP(J,I)
C              ENDDO
C            ENDDO
C
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            BACKSPACE(MAPFILE)
            
            ! header: key + BETA(1..NCOL_T)
            READ(MAPFILE, *) KEY, (BETA_ARRAY(j), j=1,NCOL_T)
            
            ! NROW_T rows: XNR(i) + row of ETA(1..NCOL_T)
            DO i = 1, NROW_T
               READ(MAPFILE, *) XNR_ARRAY(i), (ETATABLE(i,j),
     &                                            j=1,NCOL_T)
            END DO
            
            HEADER_ID = 0

          ELSEIF (HEADER_ID .EQ. 7) THEN
C           PR
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            BETA_ARRAY(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            XNR_ARRAY(1:NROW_T) = DUMP(1,2:NROW_T+1)
C            
C            DO I = 2, NROW_T+1
C              DO J = 2, NCOL_T+1
C                PRTABLE(I-1,J-1) = DUMP(J,I)
C              ENDDO
C            ENDDO
C
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            BACKSPACE(MAPFILE)
            
            ! header: key + BETA(1..NCOL_T)
            READ(MAPFILE, *) KEY, (BETA_ARRAY(j), j=1,NCOL_T)
            
            ! NROW_T rows: XNR(i) + row of PR(1..NCOL_T)
            DO i = 1, NROW_T
               READ(MAPFILE, *) XNR_ARRAY(i), (PRTABLE(i,j), 
     &                                           j=1,NCOL_T)
            END DO
            
            HEADER_ID = 0

          ELSEIF (HEADER_ID .EQ. 8) THEN
C           SURGE LINE
C            READ(MAPFILE, *) KEY
C            CALL READ_KEY(KEY,NCOL_T,NROW_T)
C            N_SL = NCOL_T
C            BACKSPACE(MAPFILE)
CC           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
CC           ROWS AND COLUMNS IN DUMP ARRAY.
C            READ(MAPFILE, *) DUMP(1:NCOL_T+1,1:NROW_T+1)
C            SURGELINE_W1RSTD(1:NCOL_T) = DUMP(2:NCOL_T+1,1)
C            
C            DO J = 2, NCOL_T+1
C              SURGELINE_PR(J-1) = DUMP(J,2)
C            ENDDO
C            
C            HEADER_ID = 0

C          BELOW LINES ARE COL-WISE FIX FROM CHATGPT.
            READ(MAPFILE, *) KEY
            CALL READ_KEY(KEY, NCOL_T, NROW_T)
            N_SL = NCOL_T
            BACKSPACE(MAPFILE)
            
            ! header: key + W1RSTD along surge line (length N_SL)
            READ(MAPFILE, *) KEY, (SURGELINE_W1RSTD(j), 
     &                                                 j=1,N_SL)
            
            ! second line: beta_dummy + PR along surge line (length N_SL)
            READ(MAPFILE, *) F1, (SURGELINE_PR(j), j=1,N_SL)
            
            HEADER_ID = 0

          ENDIF
        ENDIF
      ENDDO

      CLOSE(MAPFILE)
      
C      PRINT*, "W1RSTD TABLE:"
C      DO I=1,NROW
C        write(*, '(15F10.4)') (W1RSTDTABLE(i,j), j=1,15)
C      ENDDO
      
      RETURN
      END
      
      
      
      SUBROUTINE READ_KEY(KEY,NCOL,NROW)
C     THIS SUBROUTINE IS WRITTEN ACCORDING TO 
C     PAGE 145 OF GASTURB 13 MANUAL, 5.2 COMPONENT MAP FORMAT.
C     KEY VALUE HAS ONE MORE COLUMN AND ROWS. WHAT IS RETURNED
C     HERE IS THE ACTUAL NUMBER OF DATA COLUMN AND ROWS.
C     INPUT IS:
C     KEY = THE KEY VALUE
C     OUTPUTS ARE:
C     NCOL = NUMBER OF COLUMNS OF DATA [INTEGER]
C     NROW = NUMBER OF ROWS OF DATA [INTEGER]
      IMPLICIT NONE
      REAL*8 :: KEY
      INTEGER :: NCOL, NROW
      INTEGER :: FLOOR_KEY
      REAL*8 :: NCOL_REAL
      
      FLOOR_KEY = FLOOR(KEY)
      NCOL_REAL = (KEY - FLOOR_KEY) * 1D3
      NCOL = NINT(NCOL_REAL) - 1
      
      NROW = FLOOR_KEY - 1
      
      IF (NCOL .GT. 80) PRINT*, "NCOL greater than 80!"
      IF (NROW .GT. 80) PRINT*, "NROW greater than 80!"
      
      RETURN
      END
      
      
      
      INTEGER FUNCTION CHECK_MAP_HEADINGS(TEXT)
      IMPLICIT NONE
      CHARACTER TEXT*(*) 
      
C     Initialize to 0 (no match)
      CHECK_MAP_HEADINGS = 0
      
C     Check for each string in order
      IF (INDEX(TEXT, "99 ") > 0) THEN
          CHECK_MAP_HEADINGS = 1
      ELSE IF (INDEX(TEXT, "Reynolds") > 0) THEN
          CHECK_MAP_HEADINGS = 2
      ELSE IF (INDEX(TEXT, "Min Pressure Ratio") > 0) THEN
          CHECK_MAP_HEADINGS = 3
      ELSE IF (INDEX(TEXT, "Max Pressure Ratio") > 0) THEN
          CHECK_MAP_HEADINGS = 4
      ELSE IF (INDEX(TEXT, "Mass Flow") > 0) THEN
          CHECK_MAP_HEADINGS = 5
      ELSE IF (INDEX(TEXT, "Efficiency") > 0) THEN
          CHECK_MAP_HEADINGS = 6
      ELSE IF (INDEX(TEXT, "Pressure Ratio") > 0) THEN
          CHECK_MAP_HEADINGS = 7
      ELSE IF (INDEX(TEXT, "Surge") > 0) THEN
          CHECK_MAP_HEADINGS = 8
      END IF
      
      RETURN
      END
