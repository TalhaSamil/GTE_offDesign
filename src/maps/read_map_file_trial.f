      SUBROUTINE READMAPFILE(MAPFILENAME, W2RSTD, ETA, PR,
     & PRMIN, PRMAX, SL, XNR, BETA, W2RSTD_SL)
C     THIS SUBROUTINE IS WRITTEN TO READ AND PARSE MAP FILES
C     OF GASTURB. BOTH TURBINE AND COMPRESSOR MAPS CAN BE READ.
C     INPUTS ARE:
C     MAPFILENAME = A CHARACTER ARRAY CONTAINING THE MAP FILE NAME
C     OUTPUTS ARE:
C     W2RSTD = CORRECTED MASS FLOW RATE TABLE VALUES, IN THE FORM
C              OF W2RSTD(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C              CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C     ETA = ISENTROPIC EFFICIENCY TABLE VALUES, IN THE FORM
C           OF ETA(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C           CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C     PR = PRESSURE RATIO TABLE VALUES IN COMPRESSOR MAPS, 
C          IN THE FORM OF PR(ROWS,COLUMNS), WHERE ROW VALUES ARE 
C          CORRECTED RPM'S AND COLUMN VALUES ARE BETA'S.
C     PRMIN = MINIMUM PR VALUES FOR EACH CORRECTED RPM VALUE
C             IN TURBINE MAPS. PRMIN HAS THE SAME LENGTH AS
C             THE NUMBER OF CORRECTED RPM'S (XNR).
C     PRMAX = MAXIMUM PR VALUES FOR EACH CORRECTED RPM VALUE
C             IN TURBINE MAPS. PRMAX HAS THE SAME LENGTH AS
C             THE NUMBER OF CORRECTED RPM'S (XNR).
C     SL = SURGE LINE VALUES FOR EACH CORRECTED MASS FLOW RATE
C          IN COMPRESSOR MAPS. SL HAS THE SAME LENGTH AS THE
C          NUMBER OF CORRECTED MASS FLOW RATES'S (W2RSTD)
C     XNR = CORRECTED RPM VALUES. IT IS TAKEN FROM PR TABLE IN 
C           COMPRESSOR MAPS AND FROM ETA TABLE IN TURBINE MAPS.
C           I HOPE ALL TABLES HAVE THE COMMON XNR AND BETA.
C     BETA = BETA LINE VALUES. IT IS TAKEN FROM PR TABLE IN
C            COMPRESSOR MAPS AND FROM ETA TABLE IN TURBINE MAPS.
C            I HOPE ALL TABLES HAVE THE COMMON XNR AND BETA.
C     W2RSTD_SL = IT IS THE SURGE LINE X-AXIS. (EACH SURGE LINE 
C                 VALUE CORRESPONDS TO A W2RSTD VALUE.)


      IMPLICIT NONE
      CHARACTER*99 :: AHMET
      INTEGER :: HEADER_ID, CHECK_MAP_HEADINGS
      REAL*8 :: KEY
      INTEGER :: NCOL, NROW
      REAL*8 :: W2RSTD(80,80), ETA(80,80), PR(80,80),
     & DUMP(80,80)
      REAL*8 :: PRMIN(80), PRMAX(80), SL(80)
      REAL*8 :: XNR(80), BETA(80), W2RSTD_SL(80)
      
      CHARACTER*200 :: MAPFILENAME
      INTEGER :: MAPFILE
      PARAMETER (MAPFILE=7)
      INTEGER :: IOSTATUS
      CHARACTER*200 :: LINE
      LOGICAL :: ISMAPFILE
      
      INTEGER :: I, J
      CHARACTER*50 :: FMT
      
      
      
C      AHMET = 'Ahmet eve gelince Reynolds ı gördü.'
      
C      HEADER_ID = CHECK_MAP_HEADINGS(AHMET)
C      PRINT*, HEADER_ID
      
C      KEY = 11.0210
C      CALL READ_KEY(KEY,NCOL,NROW)
C      PRINT*, "NCOL: ", NCOL, "   NROW: ", NROW
      
      
      
      MAPFILENAME = 'HighPqPTurbine.MAP'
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
C            PRINT*, "Placeholder for Reynolds Corrections."
          ELSEIF (HEADER_ID .EQ. 3) THEN
C           MIN PR
C            PRINT*, "Placeholder for Minimum PR in Turbine maps."
            
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            XNR(1:NCOL) = DUMP(2:NCOL+1,1)
            
            DO J = 2, NCOL+1
              PRMIN(J-1) = DUMP(J,2)
            ENDDO
            
C            PRINT*, "XNR VALUES: ", XNR(1:NCOL)
            
C            PRINT*, "PRMIN ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            WRITE(*, FMT)  (PRMIN(J), J=1,NCOL)

            HEADER_ID = 0
            
          ELSEIF (HEADER_ID .EQ. 4) THEN
C           MAX PR 
C            PRINT*, "Placeholder for Maximum PR in Turbine maps."
            
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            XNR(1:NCOL) = DUMP(2:NCOL+1,1)
            
            DO J = 2, NCOL+1
              PRMAX(J-1) = DUMP(J,2)
            ENDDO
            
C            PRINT*, "XNR VALUES: ", XNR(1:NCOL)
            
C            PRINT*, "PRMAX ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            WRITE(*, FMT)  (PRMAX(J), J=1,NCOL)

            HEADER_ID = 0
            
            
          ELSEIF (HEADER_ID .EQ. 5) THEN
C           W2RSTD
C            PRINT*, "Placeholder for W2RSTD."
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            BETA(1:NCOL) = DUMP(2:NCOL+1,1)
            XNR(1:NROW) = DUMP(1,2:NROW+1)
            
            DO I = 2, NROW+1
              DO J = 2, NCOL+1
                W2RSTD(I-1,J-1) = DUMP(J,I)
              ENDDO
            ENDDO
            
C            PRINT*, "BETA VALUES: ", BETA(1:NCOL)
C            PRINT*, "CORR RPM VALUES", XNR(1:NROW)
            
C            PRINT*, "W2RSTD ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            DO I = 1, NROW
C              WRITE(*, FMT)  (W2RSTD(I,J), J=1,NCOL)
C            ENDDO

            HEADER_ID = 0
            
          ELSEIF (HEADER_ID .EQ. 6) THEN
C           ETA
C            PRINT*, "Placeholder for Isentropic Efficiency."
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            BETA(1:NCOL) = DUMP(2:NCOL+1,1)
            XNR(1:NROW) = DUMP(1,2:NROW+1)
            
            DO I = 2, NROW+1
              DO J = 2, NCOL+1
                ETA(I-1,J-1) = DUMP(J,I)
              ENDDO
            ENDDO
            
C            PRINT*, "BETA VALUES: ", BETA(1:NCOL)
C            PRINT*, "CORR RPM VALUES", XNR(1:NROW)
            
C            PRINT*, "ETA ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            DO I = 1, NROW
C              WRITE(*, FMT)  (ETA(I,J), J=1,NCOL)
C            ENDDO

            HEADER_ID = 0
            
          ELSEIF (HEADER_ID .EQ. 7) THEN
C           PR
C            PRINT*, "Placeholder for PR in Compressor maps."
            
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            BETA(1:NCOL) = DUMP(2:NCOL+1,1)
            XNR(1:NROW) = DUMP(1,2:NROW+1)
            
            DO I = 2, NROW+1
              DO J = 2, NCOL+1
                PR(I-1,J-1) = DUMP(J,I)
              ENDDO
            ENDDO
            
C            PRINT*, "BETA VALUES: ", BETA(1:NCOL)
C            PRINT*, "CORR RPM VALUES", XNR(1:NROW)
            
C            PRINT*, "PR ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            DO I = 1, NROW
C              WRITE(*, FMT)  (PR(I,J), J=1,NCOL)
C            ENDDO

            HEADER_ID = 0
            
            
          ELSEIF (HEADER_ID .EQ. 8) THEN
C           SURGE LINE
C            PRINT*, "Placeholder for Surge Line in Comp. maps."
            
            READ(MAPFILE, *) KEY
C            PRINT*, "KEY: ", KEY
            CALL READ_KEY(KEY,NCOL,NROW)
C            PRINT*, "NCOL :", NCOL, " NROW :", NROW
            BACKSPACE(MAPFILE)
C           DUE TO FORTRAN'S READING LOGIC, I NEED TO SWAP
C           ROWS AND COLUMNS IN DUMP ARRAY.
            READ(MAPFILE, *) DUMP(1:NCOL+1,1:NROW+1)
C            DO I = 1, NROW+1
C              PRINT*, (DUMP(J,I), J=1,NCOL+1)
C            ENDDO
            
            W2RSTD_SL(1:NCOL) = DUMP(2:NCOL+1,1)
C            XNR(1:NROW) = DUMP(1,2:NROW+1)
            
            DO J = 2, NCOL+1
              SL(J-1) = DUMP(J,2)
            ENDDO
            
C            PRINT*, "W2RSTD_SL VALUES: ", W2RSTD_SL(1:NCOL)
            
C            PRINT*, "SURGE LINE ARRAY:"
            
C            WRITE(FMT, '(A,I0,A)') '(', NCOL, 'F10.5)'
C            WRITE(*, FMT)  (SL(J), J=1,NCOL)

            HEADER_ID = 0
            
            
          ENDIF
        ENDIF
      ENDDO

      CLOSE(MAPFILE)
      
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
      ELSE IF (INDEX(TEXT, "Surge Line") > 0) THEN
          CHECK_MAP_HEADINGS = 8
      END IF
      
      RETURN
      END
