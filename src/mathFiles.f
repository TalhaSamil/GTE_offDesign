      REAL*8 FUNCTION SQRT1(X)
C     THIS FUNCTION IS WRITTEN TO PREVENT
C     A NEGATIVE INPUT TO THE SQRT FUNCTION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X

C     I COULD NOT FIND A BETTER WAY TO FIND
C     IF A NUMBER IS NEGATIVE. WE ARE NOT
C     CONCERNING EQUALITY HERE, SO WE ARE
C     SAFE UP TO 16 DIGIT.
      IF ( X .LT. 0.0D0 ) THEN
      WRITE(*,*) 'A negative value entered to sqrt function.'
      WRITE(*,*) '  0 value will be returned.'
      WRITE(*,*) '  Be careful about your calculations.'
      SQRT1 = 0.0D0
      ELSE
      SQRT1 = SQRT(X)
      END IF
      
      RETURN
      END
      
      
      
      REAL*8 FUNCTION LN(X)
C     THIS FUNCTION IS WRITTEN TO PREVENT
C     A NEGATIVE INPUT TO THE LOG FUNCTION.
C     IT IS ACTUALLY THE WELL KNOWN LN
C     FUNCTION, BUT IT IS WRITTEN AS 
C     LOG IN THE FORTRAN DEFAULT LIBRARY.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X

C     I COULD NOT FIND A BETTER WAY TO FIND
C     IF A NUMBER IS NEGATIVE. WE ARE NOT
C     CONCERNING EQUALITY HERE, SO WE ARE
C     SAFE UP TO 16 DIGIT.
      IF ( X .LT. 0.0D0 ) THEN
      WRITE(*,*) 'A negative value entered to log function.'
      WRITE(*,*) '  0 value will be returned.'
      WRITE(*,*) '  Be careful about your calculations.'
      LN = 0.0D0
      ELSE
      LN = LOG(X)
      END IF
      
      RETURN
      END
      
      
      
      SUBROUTINE LOCATE(XX,N,X,J)
C     THIS FUNCTION IS WRITTEN TO LOCATE THE POSITION
C     OF A VALUE IN A TABLE. THIS IS TAKEN FROM THE
C     BOOK "NUMERICAL RECIPES IN FORTRAN77". 
C     THIS IS THE ALGORITHM FOR 1D TABLES.
C     THE TABLE MUST BE MONOTONICALLY INCRESING OR 
C     DECREASING.
C     INPUTS ARE:
C     XX = THE TABLE (ARRAY)
C     N = LENGTH OF THE TABLE
C     X = VALUE (POSITION OF WHICH IS SEARCHED)
C     OUTPUT IS:
C     J = ARRAY ELEMENT SUCH THAT X LIES 
C         BETWEEN XX(J) AND XX(J+1)
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER J, N, JL, JM, JU
      REAL*8 :: X, XX(N)
      
C     INITIALIZE LOWER AND UPPER LIMITS
      JL = 0
      JU = N+1
      
C     COMPUTE A MIDPOINT AND REPLACE EITHER THE LOWER OR THE 
C     UPPER LIMIT, AS APPROPRIATE
      DO WHILE ( ( JU - JL ) .GT. 1 )
      JM = ( JU + JL ) / 2
      IF ( ( XX(N) .GE. XX(1) ) .EQV. ( X . GE. XX(JM) ) ) THEN
      JL = JM
      ELSE
      JU = JM
      ENDIF
      ENDDO 
      
C     SET THE OUTPUT
      IF ( X .EQ. XX(1) ) THEN
      J = 1
      ELSEIF ( X . EQ. XX(N) ) THEN
      J = N-1
      ELSE
      J = JL
      ENDIF
      
      RETURN
      END
      
      
      
      SUBROUTINE UTLOCATE
C     THIS SUBROUTINE IS WRITTEN TO TEST THE LOCATE
C     SUBROUTINE. CO2 ENTHALPY TABLE IS USED FOR
C     THE TEST.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
C      INTEGER N, J, JREF
C      REAL*8 :: X, XX(62)
C
C      
C      CALL LOCATE(XX,N,X,J)
C      
C      PRINT *, "----------------------------------------------------"
C      PRINT *, "Unit test for table locate function:"
C      PRINT *, "1st one is reference, 2nd one is located." 
C      WRITE(*,'(I5)') JREF
C      WRITE(*,'(I5)') J
C      PRINT *, "----------------------------------------------------"
      
      RETURN
      END

      
      
      SUBROUTINE LININTERPOLATE1D(XX,N,Y,J,AA,X)
C     THIS SUBROUTINE IS WRITTEN FOR LINEAR
C     INTERPOLATION ON 1D TABULATED ARRAYS.
C     INPUTS ARE:
C     XX = THE REFERENCE ARRAY
C     N = LENGTH OF THE ARRAY
C     Y = THE SEARCHED VALUE IN REFERENCE ARRAY
C     J = INITIAL GUESS FOR THE POSITION OF THE
C         SEARCHED VALUE IN THE SEARCHED ARRAY
C     AA = TARGET ARRAY
C     X = TARGET VALUE IN TARGET ARRAY, WHICH
C     CORRESPONDS TO THE Y VALUE IN XX REFERENCE ARRAY.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER J, N
      REAL*8 :: X, Y, XX(N), Q, AA(N)
      
C      CALL LOCATE(XX,N,Y,J)
      CALL HUNT(XX,N,Y,J)
      
      Q = ( Y - XX(J) ) / ( XX(J+1) - XX(J) )
      X = AA(J) + Q * ( AA(J+1) - AA(J) )
      
      RETURN
      END


      
      SUBROUTINE UTLININTERPOLATE1D
C     TO BE WRITTEN

      RETURN
      END  



      SUBROUTINE LOGINT(X1,Y1,X2,Y2,X,Y,ERROR)
C     THIS SUBROUTINE IS WRITTEN TO CALCULATE THE LOGARITHMIC
C     INTERPOLATION BETWEEN TWO POINTS.
C     INPUTS ARE:
C     X1 = X-AXIS POSITION OF FIRST REFERENCE POINT
C     Y1 = Y-AXIS POSITION OF FIRST REFERENCE POINT
C     X2 = X-AXIS POSITION OF SECOND REFERENCE POINT
C     Y2 = Y-AXIS POSITION OF SECOND REFERENCE POINT
C     X = X-AXIS POSITION OF THE INTERROGATED VALUE
C     OUTPUTS ARE:
C     Y = INTERPOLATION RESULT OF THE INTERROGATED VALUE
C     ERROR = ERROR CODE, 0 = NO ERRORS
C                         1 = INVALID INPUT
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X1,Y1,X2,Y2,X,Y
      INTEGER :: ERROR
      LOGICAL ISZERO
      REAL*8 :: LN_Y, LN
      
      ERROR = 0
      
      IF ( ISZERO(X1-X2) ) THEN
        ERROR = 1
        Y = Y1
        RETURN
      ENDIF
      
      IF ( (X1 .LE. 0.0D0) .OR. (Y1 .LE. 0.0D0) .OR.
     &     (X2 .LE. 0.0D0) .OR. (Y2 .LE. 0.0D0) .OR. 
     &     (X  .LE. 0.0D0) ) THEN
        ERROR = 1
        Y = Y1
        RETURN
      ENDIF
      
      Y = ( Y2 - Y1 ) / ( LN(X2) - LN(X1) ) *
     &       ( LN(X) - LN(X1) ) + Y1
      
      RETURN
      END
      
      
      
      SUBROUTINE UTLOGINT
C     THIS IS THE UNIT TEST FOR LOGARITHMIC INTERPOLATION FUNCTION.
      IMPLICIT NONE
      REAL*8 :: X1,Y1,X2,Y2,X,Y,YREF
      INTEGER :: ERROR
      
      X1 = 1.0D0
      Y1 = 1.0D0
      X2 = 3.0D0
      Y2 = 5.0D0
      X = 2.0D0
      YREF = 3.523710906D0
      
      CALL LOGINT(X1,Y1,X2,Y2,X,Y,ERROR)
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for logarithmic interpolation function:"
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', YREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', Y
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS(Y-YREF)/YREF*100.0D0, ' %' 
      PRINT *, "----------------------------------------------------"
      END



      SUBROUTINE BILINEAR_INTERP_2D(TABLE, ROW_ARRAY,
     & NROW, ROW_VALUE, COL_ARRAY, NCOL, COL_VALUE, Y, ERROR)
C     THIS FUNCTION IS WRITTEN TO DO LINEAR INTERPOLATION
C     ON A MATRIX (OR 2D ARRAY, OR TABLE, HOWEVER YOU CALL).
C     METHOD IS TAKEN FROM NUMERICAL RECIPES, "3.6 INTERPOLATION
C     IN TWO OR MORE DIMENSIONS", BILINEAR INTERPOLATION.
C     INPUTS ARE:
C     TABLE = 2D ARRAY (LIKE W2RSTD TABLE)
C     ROW_ARRAY = AN ARRAY FORMED OF THE ELEMENTS OF ROW LABEL
C                 OF THE TABLE. (FOR THE W2RSTD EXAMPLE, ROW 
C                 ARRAY IS THE XNR ARRAY)
C     NROW = NUMBER OF ELEMENTS IN ROW ARRAY [INTEGER]
C     ROW_VALUE = THE ROW VALUE AT WHICH INTERPOLATION IS
C                 TO BE DONE. FOR W2RSTD EXAMPLE, WHILE READING
C                 A W2RSTD FROM COMPRESSOR MAP, IT IS THE 
C                 CORRECTED RPM VALUE (DIRECTLY OR INDIRECTLY,
C                 A CONTROL INPUT TO THE SYSTEM.).
C     COL_ARRAY = AN ARRAY FORMED OF THE ELEMENTS OF COLUMN LABEL
C                 OF THE TABLE. (FOR THE W2RSTD EXAMPLE, COLUMN 
C                 ARRAY IS THE BETA ARRAY)
C     NCOL = NUMBER OF ELEMENTS IN COLUMN ARRAY [INTEGER]
C     COL_VALUE = THE COLUMN VALUE AT WHICH INTERPOLATION IS
C                 TO BE DONE. FOR W2RSTD EXAMPLE, WHILE READING
C                 A W2RSTD FROM COMPRESSOR MAP, IT IS THE 
C                 BETA VALUE (A GUESSED VALUE WHILE SOLVING THE
C                 SYSTEM).
C     OUTPUTS ARE:
C     Y = INTERPOLATED TABLE VALUE
C     ERROR = ERROR FLAG, 0 = NO ERRORS
C                         1 = EXTRAPOLATION IN MAP, ROW DIRECTION
C                         2 = EXTRAPOLATION IN MAP, COL DIRECTION
C                         3 = EXTRAPOLATION IN MAP, BOTH DIRECTIONS
C                         ALL 1, 2 AND 3 WILL RENDER THE RESULT INVALID.
      IMPLICIT NONE
      INTEGER :: NROW, NCOL
      REAL*8 :: TABLE(NROW,NCOL), ROW_ARRAY(NROW),
     & COL_ARRAY(NCOL), ROW_VALUE, COL_VALUE, Y
      
      INTEGER :: J, K, ERROR
      REAL*8 :: Y1, Y2, Y3, Y4, T, U
      
      ERROR = 0
      
      IF ( ( ROW_VALUE .LT. ROW_ARRAY(1) ) .OR.
     &     ( ROW_VALUE .GT. ROW_ARRAY(NROW) ) ) ERROR = 1
      
      IF ( ( COL_VALUE .LT. COL_ARRAY(1) ) .OR.
     &     ( COL_VALUE .GT. COL_ARRAY(NCOL) ) ) ERROR = 2
     
      IF ( ( ( COL_VALUE .LT. COL_ARRAY(1) ) .OR.
     &       ( COL_VALUE .GT. COL_ARRAY(NCOL) ) ) .AND.
     &     ( ( ROW_VALUE .LT. ROW_ARRAY(1) ) .OR.
     &       ( ROW_VALUE .GT. ROW_ARRAY(NROW) ) ) ) ERROR = 3
     
      CALL LOCATE(ROW_ARRAY,NROW,ROW_VALUE,J)
      CALL LOCATE(COL_ARRAY,NCOL,COL_VALUE,K)
      
      Y1 = TABLE(J,K)
      Y2 = TABLE(J+1,K)
      Y3 = TABLE(J+1,K+1)
      Y4 = TABLE(J,K+1)
C      PRINT*, "Y1= ", Y1, " Y2=", Y2, "Y3= ", Y3, " Y4=", Y4
      
      T = ( ROW_VALUE - ROW_ARRAY(J) ) / 
     &    ( ROW_ARRAY(J+1) - ROW_ARRAY(J) )
      
      U = ( COL_VALUE - COL_ARRAY(K) ) /
     &    ( COL_ARRAY(K+1) - COL_ARRAY(K) )
      
      Y = ( 1.0D0 - T ) * ( 1.0D0 - U )
     &    * Y1 + T * ( 1.0D0 - U )
     &    * Y2 + T * U * Y3 +
     &    ( 1.0D0 - T ) * U * Y4
      
      RETURN
      END
      
      
      
      SUBROUTINE UTBILINEAR_INTERP_2D
C     THIS IS THE UNIT TEST FOR BILINEAR INTERPOLATION SUBROUTINE
      IMPLICIT NONE
      INTEGER :: NROW, NCOL
      PARAMETER (NROW = 2)
      PARAMETER (NCOL = 2)
      REAL*8 :: TABLE(NROW,NCOL), ROW_ARRAY(NROW),
     & COL_ARRAY(NCOL), ROW_VALUE, COL_VALUE, Y, YREF
      INTEGER :: ERROR
      
      TABLE(1,1) = 23.43754D0
      TABLE(2,1) = 25.18348D0
      TABLE(1,2) = 24.04733D0
      TABLE(2,2) = 25.83355D0
      
      ROW_ARRAY(1) = 1.000D0
      ROW_ARRAY(2) = 1.025D0
      
      COL_ARRAY(1) = 0.57143D0
      COL_ARRAY(2) = 0.64286D0
      
      ROW_VALUE = 1.0112D0
      COL_VALUE = 0.621059D0
      
      YREF = 24.6559D0
      
      CALL BILINEAR_INTERP_2D(TABLE, ROW_ARRAY,
     & NROW, ROW_VALUE, COL_ARRAY, NCOL, COL_VALUE, Y, ERROR)
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for bilinear interpolation function:"
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', YREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', Y
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS(Y-YREF)/YREF*100.0D0, ' %' 
      PRINT *, "----------------------------------------------------"
      END
      


      SUBROUTINE HUNT(XX,N,X,JLO)
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER JLO,N
      REAL*8 X,XX(N)
C     ALGORITHM TAKEN FROM NUMERICAL RECIPES.
C     HUNT IS SIMILAR TO LOCATE. THE ONLY
C     DIFFERENCE IS THAT HUNT CAN RECEIVE AN
C     INITIAL GUESS FOR THE POSITION OF THE 
C     SEARCHED VALUE, TO INCREASE SPEED.
C     GIVEN AN ARRAY XX(1:N), AND GIVEN A VALUE X,
C     RETURNS A VALUE JLO SUCH THAT X IS BETWEEN
C     XX(JLO) AND XX(JLO+1). XX(1:N) MUST BE MONOTONIC,
C     EITHER INCREASING OR DECREASING.
C     JLO=0 OR JLO=N IS RETURNED TO INDICATE THAT
C     X IS OUT OF RANGE. JLO ON INPUT IS TAKEN AS
C     THE INITIAL GUESS FOR JLO ON OUTPUT.
C     INPUTS ARE:
C     XX = THE ARRAY TO BE SEARCHED FOR
C     N = LENGTH OF XX ARRAY
C     X = THE SEARCHED VALUE
C     JLO = INITIAL GUESS FOR THE POSITION OF X.
C     OUTPUTS ARE:
C     JLO = THE POSITION OF THE X IN ARRAY XX.
C     JLO IS BOTH AN INPUT AND OUTPUT.
      INTEGER INC,JHI,JM
      LOGICAL ASCND
      

      ASCND=XX(N).GE.XX(1)
C     TRUE IF ASCENDING ORDER OF TABLE, FALSE OTHERWISE.
      
      IF(JLO.LE.0.OR.JLO.GT.N)THEN
C     INPUT GUESS NOT USEFUL. GO IMMEDIATELY TO BISECTION.
          JLO=0
          JHI=N+1
          GOTO 3
      ENDIF
      
      INC=1
C     SET THE HUNTING INCREMENT.

      IF(X.GE.XX(JLO).EQV.ASCND)THEN
C     HUNT UP:
1         JHI=JLO+INC
          IF(JHI.GT.N)THEN
C     DONE HUNTING, SINCE OFF END OF TABLE.
              JHI=N+1
          ELSE IF(X.GE.XX(JHI).EQV.ASCND)THEN
C     NOT DONE HUNTING,
              JLO=JHI
              INC=INC+INC
C     SO DOUBLE THE INCREMENT AND TRY AGAIN.
              GOTO 1
          ENDIF
C     DONE HUNTING, VALUE BRACKETED.
      ELSE
C     HUNT DOWN:
          JHI=JLO
2         JLO=JHI-INC
          IF(JLO.LT.1)THEN
C     DONE HUNTING, SINCE OFF END OF TABLE.
              JLO=0
          ELSE IF(X.LT.XX(JLO).EQV.ASCND)THEN
C     NOT DONE HUNTING,
              JHI=JLO
C     SO DOUBLE THE INCREMENT AND TRY AGAIN.
              GOTO 2
          ENDIF
      ENDIF
C     HUNT IS DONE, SO BEGIN THE FINAL BISECTION PHASE:
3     IF(JHI-JLO.EQ.1)THEN
          IF(X.EQ.XX(N))JLO=N-1
          IF(X.EQ.XX(1))JLO=1
          RETURN
      ENDIF
      JM=(JHI+JLO)/2
      IF(X.GE.XX(JM).EQV.ASCND)THEN
          JLO=JM
      ELSE
          JHI=JM
      ENDIF
      GOTO 3
      END
      
      
      
      SUBROUTINE UTHUNT
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: SEARCHED_VAL
      REAL*8, DIMENSION(5661) :: T_DOMAIN,FAR_DOMAIN,WAR_DOMAIN
      COMMON /CEADOMAINS/ T_DOMAIN, FAR_DOMAIN, WAR_DOMAIN
      INTEGER :: JLO, N, JLOREF, TGUESS_INTEGER
      
      N = 5661
      SEARCHED_VAL = 456.75D0
      TGUESS_INTEGER = SEARCHED_VAL
      JLO = (TGUESS_INTEGER - 170) * 2 + 1
      PRINT*, JLO
      JLOREF = 574
      CALL HUNT(T_DOMAIN,N,SEARCHED_VAL,JLO)
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for hunt function:"
      WRITE(*,'(A19, I4)') '    Reference  Val:', JLOREF
      WRITE(*,'(A19, I4)') '    Calculated Val:', JLO
      PRINT *, "----------------------------------------------------"
      
      RETURN
      END
      
      
      
      SUBROUTINE POLINT(XA,YA,N,X,Y,DY)
C     TAKEN FROM NUMERICAL RECIPES. INPUTS ARE:
C     XA = REFERENCE ARRAY FOR INTERPOLATION
C     YA = TARGET ARRAY FOR INTERPOLATION
C     N = ARRAY LENGTH
C     X = THE SEARCH VALUE IN THE REFERENCE ARRAY
C     OUTPUTS ARE:
C     Y = THE TARGET VALUE IN THE TARGET ARRAY
C     DY = ERROR ESTIMATE
C     AS FAR AS I UNDERSTAND, THIS SUBROUTINE FITS N-1'TH ORDER
C     POLYNOMIAL. FOR EXAMPLE, IF THE TARGET AND REFERENCE ARRAYS
C     HAVE 4 ELEMENTS, THEN THE SEARCH WILL BE WITH 3RD ORDER 
C     POLYNOMIALS.
C     WE HAVE ONLY 2 VALUES OF FAR (0 AND 0.0564), AND WE NEED LINEAR INTERPOLATION
C     ALONG FAR. THIS FITS OUR PURPOSE.
C     WE HAVE 2201 VALUES OF TEMPERATURES. BUT WE WILL BE CALLING
C     THIS FUNCTION WITH ONLY 2 TEMPERATURE VALUES BY USING THE HUNT
C     SUBROUTINE. THIS ALSO FITS OUR PURPOSE.
C     ALONG WAR, WE HAVE 3 VALUES (0, 0.03, 0.10). WE NEED A SECOND ORDER
C     INTERPOLATION ALONG WAR, AND HENCE THIS SUBROUTINE FITS OUR PURPOSE.
C     AS FAR AS NUMERICAL RECIPES SAYS, THIS SUBROUTINE ALSO DOES EXTRAPOLATION.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N,NMAX
      REAL*8 DY,X,Y,XA(N),YA(N)
      PARAMETER (NMAX=10)
C     LARGEST ANTICIPATED VALUE OF N.
C     GIVEN ARRAYS XA AND YA, EACH OF LENGTH N, AND GIVEN A VALUE X, THIS ROUTINE RETURNS A
C     VALUE Y, AND AN ERROR ESTIMATE DY. IF P (X) IS THE POLYNOMIAL OF DEGREE N − 1 SUCH THAT
C     P (XAI ) = YAI , I = 1, . . . , N, THEN THE RETURNED VALUE Y = P (X).
      INTEGER I,M,NS
      REAL*8 DEN,DIF,DIFT,HO,HP,W,C(NMAX),D(NMAX)
      LOGICAL ISZERO
      NS=1
      DIF=ABS(X-XA(1))
      DO I=1,N
C      HERE WE FIND THE INDEX NS OF THE CLOSEST TABLE ENTRY,
          DIFT=ABS(X-XA(I))
          IF (DIFT.LT.DIF) THEN
              NS=I
              DIF=DIFT
          ENDIF
          C(I)=YA(I)
C      AND INITIALIZE THE TABLEAU OF C’S AND D’S.
          D(I)=YA(I)
      ENDDO
      Y=YA(NS)
C      THIS IS THE INITIAL APPROXIMATION TO Y.
      NS=NS-1
      DO M=1,N-1
C      FOR EACH COLUMN OF THE TABLEAU,
          DO I=1,N-M
C      WE LOOP OVER THE CURRENT C’S AND D’S AND UPDATE THEM.
              HO=XA(I)-X
              HP=XA(I+M)-X
              W=C(I+1)-D(I)
              DEN=HO-HP
              IF( ISZERO(DEN) ) 
     &              CALL WAITWITHPROMPT("FAILURE IN POLINT",17)
C      THIS ERROR CAN OCCUR ONLY IF TWO INPUT XA’S ARE (TO WITHIN ROUNDOFF) IDENTICAL.
              DEN=W/DEN
              D(I)=HP*DEN
C      HERE THE C’S AND D’S ARE UPDATED.
              C(I)=HO*DEN
          ENDDO
          IF (2*NS.LT.N-M)THEN
C      AFTER EACH COLUMN IN THE TABLEAU IS COMPLETED, WE DECIDE
              DY=C(NS+1)
C      WHICH CORRECTION, C OR D, WE WANT TO ADD TO OUR ACCU-
          ELSE
C      MULATING VALUE OF Y, I.E., WHICH PATH TO TAKE THROUGH
              DY=D(NS)
C      THE TABLEAU—FORKING UP OR DOWN. WE DO THIS IN SUCH A
              NS=NS-1
C      WAY AS TO TAKE THE MOST “STRAIGHT LINE” ROUTE THROUGH THE
C      TABLEAU TO ITS APEX, UPDATING NS ACCORDINGLY TO KEEP TRACK
          ENDIF
          Y=Y+DY
C      OF WHERE WE ARE. THIS ROUTE KEEPS THE PARTIAL APPROXIMA-
      ENDDO
C      TIONS CENTERED (INSOFAR AS POSSIBLE) ON THE TARGET X. THE
C      LAST DY ADDED IS THUS THE ERROR INDICATION.
      RETURN
      END      
      
      
      
      SUBROUTINE UTPOLINT
C     THIS IS THE UNIT TEST FOR POLINT.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8, DIMENSION(3) :: XA,YA
      INTEGER :: N
      REAL*8 :: X,Y,DY, YREF
      DATA N/3/
      DATA XA/0.0D0, 3.0D0, 10.0D0/
      DATA YA/0.0D0, 9.0D0, 100.0D0/
      DATA X/15.0D0/
      DATA YREF/225.0D0/
      
      CALL POLINT(XA,YA,N,X,Y,DY)
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit tests for polint function:"
      WRITE(*,'(A19, F25.16)') '    Reference  Val:', YREF
      WRITE(*,'(A19, F25.16)') '    Calculated Val:', Y
      WRITE(*,'(A19, F25.16, A2)') '    Percent  Error:', 
     &    ABS(Y-YREF)/YREF*100.0D0, ' %' 
      PRINT *, "----------------------------------------------------"
      END
      
      

      LOGICAL FUNCTION ISZERO(X)
C     THIS FUNCTION IS WRITTEN TO CHECK WHETHER A GIVEN
C     VALUE EQUALS TO ZERO. THIS IS HARD TO DO IN REAL
C     VARIABLES. ONE HAS TO CHECK WHETHER IT IS ABOVE 
C     MINUS EPSILON AND BELOW EPSILON.
C     GNU FORTRAN COMPILER HAS ITS OWN EPSILON FUNCTION,
C     I DON'T WANT TO USE IT. LET'S DEFINE ANOTHER
C     EPSILON WITH NUMBER 0 INSTEAD OF LETTER O.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X, EPSIL0N
      
      EPSIL0N = 0.00000001D0
      
      IF ( (X .GT. -EPSIL0N) .AND. (X .LT. EPSIL0N) ) THEN
      ISZERO = .TRUE.
      ELSE
      ISZERO = .FALSE.
      END IF
      
      RETURN
      END
      
      
      
      LOGICAL FUNCTION ISONE(X)
C     THIS FUNCTION IS WRITTEN TO CHECK WHETHER A GIVEN
C     VALUE EQUALS TO ONE. THIS IS HARD TO DO IN REAL
C     VARIABLES. ONE HAS TO CHECK WHETHER IT IS ABOVE 
C     MINUS EPSILON AND BELOW EPSILON.
C     GNU FORTRAN COMPILER HAS ITS OWN EPSILON FUNCTION,
C     I DON'T WANT TO USE IT. LET'S DEFINE ANOTHER
C     EPSILON WITH NUMBER 0 INSTEAD OF LETTER O.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      REAL*8 :: X, EPSIL0NUPPER, EPSIL0NLOWER
      
      EPSIL0NUPPER = 1.00001D0
      EPSIL0NLOWER = 0.99999D0
      
      IF ( (X .GT. EPSIL0NLOWER) .AND. (X .LT. EPSIL0NUPPER) ) THEN
      ISONE = .TRUE.
      ELSE
      ISONE = .FALSE.
      END IF
      
      RETURN
      END
      
      
      
      SUBROUTINE WAITWITHPROMPT(PROMPT,N)
C     THIS SUBROUTINE IS WRITTEN TO SUBSTITUTE THE "PAUSE" OF 
C     FORTRAN 66 WITH A NEWER VERSION. SOME NEW FORTRAN COMPILERS
C     DO NOT SUPPORT IT.
      IMPLICIT NONE
      INTEGER :: N      
      CHARACTER(LEN = N) :: PROMPT
      
      WRITE(*,*) PROMPT
      WRITE(*,*) "Press Enter to continue..."
      READ(*,*)
      
      RETURN
      END
      
      
      
      SUBROUTINE BROYDN(X, N, CHECK)
C     THIS IS TAKEN FROM NUMERICAL RECIPES IN FORTRAN.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N, NN, NP, MAXITS
      REAL*8 :: X(N),FVEC,EPS,TOLF,TOLMIN,TOLX,STPMX 
      LOGICAL CHECK, ISZERO
      CHARACTER(LEN = 27) :: STR_SING_JAC 
      CHARACTER(LEN = 20) :: STR_SING_R
      CHARACTER(LEN = 25) :: STR_MAXITS
      
C     BELOW COMMENTED LINES ARE CHANGED TOLERANCES BY ME.
C      PARAMETER (NP=20, MAXITS=200, EPS=0.00000000001D0,
C     & TOLF=0.00000001D0, TOLMIN=0.0000000001D0,
C     & TOLX = EPS, STPMX=100.)
      PARAMETER (NP=20, MAXITS=200, EPS=0.0000001D0,
     & TOLF=0.0001D0, TOLMIN=0.000001D0,
     & TOLX = EPS, STPMX=100.)
C     COMMUNICATES WITH FMIN
      COMMON /NEWTV/ FVEC(NP), NN
      SAVE /NEWTV/
C     THIS SUBROUTINE USES FDJAC, FMIN, LNSRCH,
C     QRDCMP, QRUPDT, RSOLV
C     Given an initial guess x(1:n) for a root in n 
C     dimensions, ﬁnd the root by Broyden’s method
C     embedded in a globally convergent strategy. The 
C     vector of functions to be zeroed, called
C     fvec(1:n) in the routine below, is returned by a 
C     user-supplied subroutine that must be
C     called funcv and have the declaration subroutine 
C     funcv(n,x,fvec) . The subroutine
C     fdjac and the function fmin from newt are used. 
C     The output quantity check is false on
C     a normal return and true if the routine has 
C     converged to a local minimum of the function
C     fmin or if Broyden’s method can make no further 
C     progress. In this case try restarting from
C     a different initial guess.
C     Parameters: NP is the maximum expected value 
C     of n; MAXITS is the maximum number of
C     iterations; EPS is close to the machine 
C     precision; TOLF sets the convergence criterion on
C     function values; TOLMIN sets the criterion for 
C     deciding whether spurious convergence to a
C     minimum of fmin has occurred; TOLX is the 
C     convergence criterion on δx; STPMX is the
C     scaled maximum step length allowed in line searches.
      INTEGER I, ITS, J, K
      REAL*8 :: DEN,F,FOLD,STPMAX,SUM,TEMP,TEST,C(NP),
     & D(NP), FVCOLD(NP), G(NP), P(NP), QT(NP, NP), R(NP,NP),
     & S(NP), T(NP), W(NP), XOLD(NP), FMIN, SQRT1
      LOGICAL RESTRT, SING, SKIP
      EXTERNAL FMIN
C     FORM ERROR STRINGS HERE (THIS IS ADDED BY ME):
      STR_SING_JAC = "Singular Jacobian in Broydn"
      STR_SING_R = "r singular in Broydn"
      STR_MAXITS = "MAXITS exceeded in Broydn"
      
      NN = N
C     THE VECTOR FVEC IS ALSO COMPUTED BY THIS CALL. 
      F = FMIN(X)
C     TEST FOR INITIAL GUESS BEING A ROOT. USE MORE 
C     STRINGENT TEST THAN SIMPLY TOLF.
      TEST = 0.0D0
      DO I = 1, N
        IF( ABS( FVEC(I) ) .GT. TEST ) TEST=ABS( FVEC(I) )
      ENDDO
      IF ( TEST .LT. 0.01D0 * TOLF ) THEN
        CHECK = .FALSE.
        RETURN
      ENDIF
      SUM = 0.0D0
C     CALCULATE STPMAX FOR LINE SEARCHES
      DO I = 1, N
        SUM = SUM + X(I) ** 2
      ENDDO
      STPMAX = STPMX * MAX(SQRT1(SUM),FLOAT(N))
C     ENSURE INITIAL JACOBIAN GETS COMPUTED.
      RESTRT = .TRUE.
C     START OF ITERATION LOOP.
      DO ITS = 1, MAXITS
        IF(RESTRT) THEN
C         INITIALIZE OR REINITIALIZE JACOBIAN IN R.
          CALL FDJAC(N, X, FVEC, NP, R)
C         QR DECOMPOSITION OF JACOBIAN
          CALL QRDCMP(R, N, NP, C, D, SING)
          IF(SING) CALL WAITWITHPROMPT(STR_SING_JAC,27)
C         FORM Q_VEC^T EXPLICITLY
          DO I = 1, N
            DO J = 1, N
              QT(I,J) = 0.0D0
            ENDDO
            QT(I,I) = 1.0D0
          ENDDO
          DO K = 1, N-1
            IF( .NOT. ISZERO( C(K) ) ) THEN
              DO J = 1, N
                SUM = 0.0D0
                DO I = K, N
                  SUM = SUM + R(I,K) * QT(I,J)
                ENDDO
                SUM = SUM / C(K)
                DO I = K, N
                  QT(I,J) = QT(I,J) - SUM * R(I,K)
                ENDDO
              ENDDO
            ENDIF
          ENDDO
C         FORM R_VEC EXPLICITLY
          DO I = 1, N
            R(I,I) = D(I)
            DO J=1, I-1
              R(I,J) = 0.0D0
            ENDDO
          ENDDO
C       CARRY OUT BROYDEN UPDATE
        ELSE
C         S_VEC = DELTA_X_VEC
          DO I = 1, N
            S(I) = X(I) - XOLD(I)
          ENDDO
C         T_VEC = R_VEC DOT_PRDCT S_VEC
          DO I = 1, N
            SUM = 0.0D0
            DO J = I, N
              SUM = SUM + R(I,J) * S(J)
            ENDDO
            T(I) = SUM
          ENDDO
          SKIP = .TRUE.
C         W_VEC = DELTA_F_VEC - B_VEC DOT_PRDCT S_VEC
          DO I = 1, N
            SUM = 0.0D0
            DO J = 1, N
              SUM = SUM + QT(J,I) * T(J)
            ENDDO
            W(I) = FVEC(I) - FVCOLD(I) - SUM
            IF( ABS( W(I) ) .GE. EPS * ( ABS ( FVEC(I) ) + 
     &          ABS( FVCOLD(I) ) ) ) THEN
C           DON'T UPDATE WITH NOISY COMPONENTS OF W_VEC
              SKIP = .FALSE.
            ELSE
              W(I) = 0.0D0
            ENDIF
          ENDDO
          IF ( .NOT. SKIP ) THEN
C           T_VEC = Q_VEC^T DOT_PRDCT W_VEC
            DO I = 1, N
              SUM = 0.0D0
              DO J = 1, N
                SUM = SUM + QT(I,J) * W(J)
              ENDDO
              T(I) = SUM
            ENDDO
            DEN = 0.0D0
            DO I = 1, N
              DEN = DEN + S(I) ** 2
            ENDDO
C           STORE S_VEC / ( S_VEC DOT_PRDCT S_VEC ) IN S
            DO I = 1, N
              S(I) = S(I) / DEN
            ENDDO
C           UPDATE R_VEC AND Q_VEC^T
            CALL QRUPDT(R,QT, N, NP, T, S)
            DO I = 1, N
              IF( ISZERO(R(I,I)) ) 
     &            CALL WAITWITHPROMPT(STR_SING_R,20)
C             DIAGONAL OF R_VEC STORED IN D
              D(I) = R(I,I)
            ENDDO
          ENDIF
        ENDIF
C       RIGHT HAND SIDE FOR LINEAR EQUATIONS IS -Q_VEC^T DOT_PRDCT F_VEC
        DO I = 1, N
          SUM = 0.0D0
          DO J = 1, N
            SUM = SUM + QT(I,J) * FVEC(J)
          ENDDO
          P(I) = -SUM
        ENDDO
C       COMPUTE GRAD(f) ~~ (Q_VEC DOT_PRDCT R_VEC)^T DOT_PRDCT F_VEC
C       FOR THE LINE SEARCH
        DO I = N, 1, -1
          SUM = 0.0D0
          DO J = 1, I
            SUM = SUM - R(J,I) * P(J)
          ENDDO
          G(I) = SUM
        ENDDO
C       STORE X_VEC AND F_VEC
        DO I = 1, N
          XOLD(I) = X(I)
          FVCOLD(I) = FVEC(I)
        ENDDO
C       STORE f
        FOLD = F
C       SOLVE LINEAR EQUATIONS
        CALL RSOLV(R, N, NP, D, P)
        CALL LNSRCH(N,XOLD,FOLD,G,P,X,F,STPMAX,CHECK,
     &  FMIN)
C       LNSRCH RETURNS NEW X_VEC AND f. IT ALSO CALCULATES FVEC
C       AT THE NEW X_VEC WHEN IT CALLS FMIN.
        TEST = 0.0D0
C       TEST FOR CONVERGENCE ON FUNCTION VALUES
        DO I = 1, N
          IF( ABS( FVEC(I) ) .GT. TEST ) TEST = ABS( FVEC(I) )
        ENDDO
        IF ( TEST .LT. TOLF ) THEN
          CHECK = .FALSE.
          RETURN
        ENDIF
        IF ( CHECK ) THEN
C       TRUE IF LINE SEARCH FAILED TO FIND A NEW X_VEC.
          IF ( RESTRT ) THEN
C       FAILURE; ALREADY TRIED REINITIALIZING THE JACOBIAN.
            RETURN
          ELSE
C         CHECK FOR GRADIENT OF f ZERO, I.E, SPURIOUS CONVERGENCE
            TEST = 0.0D0
            DEN = MAX(F, 0.5D0 * N)
            DO I = 1, N
              TEMP = ABS( G(I) ) * MAX( ABS( X(I) ), 
     &               1.0D0 ) / DEN
              IF( TEMP .GT. TEST ) TEST = TEMP
            ENDDO
            IF( TEST .LT. TOLMIN ) THEN
              RETURN
            ELSE
C           TRY REINITIALIZING THE JACOBIAN
              RESTRT = .TRUE.
            ENDIF
          ENDIF
        ELSE
C       SUCCESSFUL STEP; WILL USE BROYDEN UPDATE FOR NEXT STEP
          RESTRT = .FALSE.
C         TEST FOR CONVERGENCE ON DELTA_X_VEC
          TEST = 0.0D0
          DO I = 1, N
            TEMP = ( ABS( X(I) - XOLD(I) ) ) /
     &             MAX( ABS( X(I) ), 1.0D0 )
            IF( TEMP .GT. TEST ) TEST = TEMP
          ENDDO
          IF( TEST .LT. TOLX ) RETURN
        ENDIF
      ENDDO
      CALL WAITWITHPROMPT(STR_MAXITS,25)
      END
        
          
C     LOOK AT PAGE 773 (930 OF PDF) OF NUMERICAL RECIPES
C     FOR AN EXAMPLE OF RETURNING ERROR VALUES IN 
C     FUNCV (THE FUNCTION IS NAMED SCORE THERE.). IN PAGE 750
C     (904 OF PDF) THE SUBROUTINE TAKES FUNCTION ERROR VECTOR
C     FROM SCORE SUBROUTINE.

      SUBROUTINE FDJAC(N,X,FVEC,NP,DF)
C     TAKEN FROM NUMERICAL RECIPES BOOK.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE   
      INTEGER N,NP,NMAX
      REAL*8 :: DF(NP,NP),FVEC(N),X(N),EPS
      PARAMETER (NMAX=20,EPS=0.0001D0)
C      USES funcv
C      Computes forward-difference approximation to Jacobian.
C      On input, x(1:n) is the point
C      at which the Jacobian is to be evaluated,
C      fvec(1:n) is the vector of function values at
C      the point, and np is the physical dimension 
C      of the Jacobian array df(1:n,1:n) which is
C      output. subroutine funcv(n,x,f) is a 
C      ﬁxed-name, user-supplied routine that returns
C      the vector of functions at x.
C      Parameters: NMAX is the maximum value of n;
C      EPS is the approximate square root of the
C      machine precision.
      INTEGER I,J
      REAL*8 :: H,TEMP,F(NMAX)
      LOGICAL ISZERO
      DO J=1,N
        TEMP=X(J)
        H=EPS*ABS(TEMP)
        IF( ISZERO(H) ) H=EPS
C       TRICK TO REDUCE FINITE PRECISION ERROR.
        X(J)=TEMP+H
        H=X(J)-TEMP
        CALL FUNCV(N,X,F)
        X(J)=TEMP
C     FORWARD DIFFERENCE FORMULA.
        DO I=1,N
          DF(I,J)=(F(I)-FVEC(I))/H
        ENDDO
      ENDDO
      RETURN
      END



      FUNCTION FMIN(X)
C     TAKEN FROM NUMERICAL RECIPES BOOK.  
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE    
      INTEGER N,NP
      REAL*8 :: FMIN,X(*),FVEC
      PARAMETER (NP=20)
      COMMON /NEWTV/ FVEC(NP),N
      SAVE /NEWTV/
C     USES funcv
C     Returns f = 12 F · F at x. subroutine 
C     funcv(n,x,f) is a ﬁxed-name, user-supplied
C     routine that returns the vector of functions
C     at x. The common block newtv communicates
C     the function values back to newt.
      INTEGER I
      REAL*8 ::  SUM
      CALL FUNCV(N,X,FVEC)
      SUM=0.0D0
      DO I=1,N
        SUM=SUM+FVEC(I)**2
      ENDDO
      FMIN=0.5D0*SUM
      RETURN
      END


C     I CHANGED 4 INSTANCES OF "FUNC" TO "FMIN" BELOW.
C     NO CHANGES IN COMMENTS.
      SUBROUTINE LNSRCH(N,XOLD,FOLD,G,P,X,F,STPMAX,
     & CHECK,FMIN)
C     TAKEN FROM NUMERICAL RECIPES BOOK
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N
      LOGICAL CHECK, ISZERO, ISONE
      REAL*8 :: F,FOLD,STPMAX,G(N),P(N),X(N),
     & XOLD(N),FMIN,ALF,TOLX
      CHARACTER(LEN = 26) :: STR_ROUNDOFF_ERR
C     BELOW COMMENTED LINES ARE THE TOLERANCES CHANGED BY ME.
C      PARAMETER (ALF=0.0001D0,
C     & TOLX=0.00000000001D0)
      PARAMETER (ALF=0.0001D0,
     & TOLX=0.0000001D0)
      EXTERNAL FMIN
C     USES FUNC
C     GIVEN AN N-DIMENSIONAL POINT XOLD(1:N), 
C     THE VALUE OF THE FUNCTION AND GRADIENT THERE,
C     FOLD AND G(1:N), AND A DIRECTION P(1:N), FINDS 
C     A NEW POINT X(1:N) ALONG THE DIRECTION
C     P FROM XOLD WHERE THE FUNCTION FUNC HAS DECREASED
C     “SUFFICIENTLY.” THE NEW FUNCTION VALUE
C     IS RETURNED IN F. STPMAX IS AN INPUT QUANTITY 
C     THAT LIMITS THE LENGTH OF THE STEPS SO THAT YOU
C     DO NOT TRY TO EVALUATE THE FUNCTION IN REGIONS 
C     WHERE IT IS UNDEFINED OR SUBJECT TO OVERFLOW.
C     P IS USUALLY THE NEWTON DIRECTION. THE OUTPUT 
C     QUANTITY CHECK IS FALSE ON A NORMAL EXIT.
C     IT IS TRUE WHEN X IS TOO CLOSE TO XOLD. IN A 
C     MINIMIZATION ALGORITHM, THIS USUALLY SIGNALS
C     CONVERGENCE AND CAN BE IGNORED. HOWEVER, IN 
C     A ZERO-FINDING ALGORITHM THE CALLING PROGRAM
C     SHOULD CHECK WHETHER THE CONVERGENCE IS SPURIOUS.
C     PARAMETERS: ALF ENSURES SUFFICIENT DECREASE 
C     IN FUNCTION VALUE; TOLX IS THE CONVERGENCE
C     CRITERION ON DELTAX.
      INTEGER I
      REAL*8 :: A,ALAM,ALAM2,ALAMIN,B,DISC,
     & F2,RHS1,RHS2,SLOPE,SUM,TEMP,TEST,TMPLAM,SQRT1
C     LET'S DEFINE THE ERROR STRING BELOW (THIS IS WRITTEN BY ME):
      STR_ROUNDOFF_ERR = "Roundoff problem in lnsrch"
     
      CHECK=.FALSE.
      SUM=0.0D0
      DO I=1,N
        SUM=SUM+P(I)*P(I)
      ENDDO
      SUM=SQRT1(SUM)
      IF(SUM .GT. STPMAX) THEN
C      SCALE IF ATTEMPTED STEP IS TOO BIG.
        DO I=1,N
          P(I)=P(I)*STPMAX/SUM
        ENDDO
      ENDIF
      SLOPE=0.0D0
      DO I=1,N
        SLOPE=SLOPE+G(I)*P(I)
      ENDDO
      IF(SLOPE .GE. 0.0D0) 
     & CALL WAITWITHPROMPT(STR_ROUNDOFF_ERR,26)
      TEST=0.0D0
C      COMPUTE LAMBDA_MIN .
      DO I=1,N
        TEMP=ABS(P(I))/MAX(ABS(XOLD(I)),1.0D0)
        IF(TEMP .GT. TEST) TEST=TEMP
      ENDDO
      ALAMIN=TOLX/TEST
      ALAM=1.0D0
C      ALWAYS TRY FULL NEWTON STEP FIRST.
1     CONTINUE
C      START OF ITERATION LOOP.
      DO I=1,N
        X(I)=XOLD(I)+ALAM*P(I)
      ENDDO
      F=FMIN(X)
      IF(ALAM .LT. ALAMIN) THEN
C       CONVERGENCE ON DELTA_X. FOR ZERO FINDING,
C       THE CALLING PROGRAM SHOULD VERIFY THE
C       CONVERGENCE.
        DO I=1,N
          X(I)=XOLD(I)
        ENDDO
        CHECK = .TRUE.
        RETURN
      ELSE IF(F .LE. FOLD+ALF*ALAM*SLOPE) THEN
C       SUFFICIENT FUNCTION DECREASE.
        RETURN
      ELSE
C       BACKTRACK.
C       THERE IS A COMPARISON BELOW. INSHA ALLAH IT WILL
C       NOT CAUSE A PROBLEM.
        IF( ISONE(ALAM) ) THEN
C         FIRST TIME.
          TMPLAM=-SLOPE/(2.0D0*(F-FOLD-SLOPE))
        ELSE
C         SUBSEQUENT BACKTRACKS.
          RHS1=F-FOLD-ALAM*SLOPE
          RHS2=F2-FOLD-ALAM2*SLOPE
          A=(RHS1/ALAM**2-RHS2/ALAM2**2)/(ALAM-ALAM2)
          B=(-ALAM2*RHS1/ALAM**2+ALAM*RHS2/ALAM2**2)/
     &      (ALAM-ALAM2)
          IF( ISZERO(A) ) THEN
            TMPLAM=-SLOPE/(2.0D0*B)
          ELSE
            DISC=B*B-3.0D0*A*SLOPE
            IF(DISC .LT. 0.0D0) THEN
              TMPLAM=.5*ALAM
            ELSE IF(B .LE. 0.D0) THEN
              TMPLAM=(-B+SQRT1(DISC))/(3.*A)
            ELSE
              TMPLAM=-SLOPE/(B+SQRT1(DISC))
            ENDIF
          ENDIF
          IF(TMPLAM .GT. 0.5D0*ALAM)
     &       TMPLAM=0.5D0*ALAM
C      LAMBDA <= 0.5 * LAMBDA_1 .
        ENDIF
      ENDIF
      ALAM2=ALAM
      F2=F
      ALAM=MAX(TMPLAM,0.1D0*ALAM)
C      LAMBDA >= 0.1 * LAMBDA_1 .
      GOTO 1
C      TRY AGAIN.
      END



      SUBROUTINE QRDCMP(A,N,NP,C,D,SING)
C     TAKEN FROM NUMERICAL RECIPES BOOK
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N,NP
      REAL*8 :: A(NP,NP),C(N),D(N)
      LOGICAL SING, ISZERO
C     Constructs the QR decomposition of a(1:n,1:n),
C     with physical dimension np. The upper
C     triangular matrix R is returned in the upper
C     triangle of a, except for the diagonal elements
C     of R which are returned in d(1:n). The 
C     orthogonal matrix Q is represented as a product of
C     n − 1 Householder matrices Q1 . . . Qn−1 , 
C     where Qj = 1 − uj ⊗ uj /cj . The ith component
C     of uj is zero for i = 1, . . . , j − 1 while 
C     the nonzero components are returned in a(i,j) for
C     i = j, . . . , n. sing returns as true if 
C     singularity is encountered during the decomposition,
C     but the decomposition is still completed in this case.
      INTEGER I,J,K
      REAL*8 :: SCALE,SIGMA,SUM,TAU,SQRT1
      SING = .FALSE.
      DO K=1,N-1
        SCALE=0.0D0
        DO I=K,N
          SCALE=MAX(SCALE,ABS(A(I,K)))
        ENDDO
        IF( ISZERO(SCALE) ) THEN
C         SINGULAR CASE.
          SING= .TRUE.
          C(K)=0.0D0
          D(K)=0.0D0
        ELSE
C        FORM QK AND QK · A.
          DO I=K,N
            A(I,K)=A(I,K)/SCALE
          ENDDO
          SUM=0.0D0
          DO I=K,N
            SUM=SUM+A(I,K)**2
          ENDDO
          SIGMA=SIGN(SQRT1(SUM),A(K,K))
          A(K,K)=A(K,K)+SIGMA 
          C(K)=SIGMA*A(K,K)
          D(K)=-SCALE*SIGMA
          DO J=K+1,N
            SUM=0.0D0
            DO I=K,N
              SUM=SUM+A(I,K)*A(I,J)
            ENDDO
            TAU=SUM/C(K)
            DO I=K,N
              A(I,J)=A(I,J)-TAU*A(I,K)
            ENDDO
          ENDDO
        ENDIF
      ENDDO
      D(N)=A(N,N)
      IF( ISZERO(D(N)) )SING= .TRUE.
      RETURN
      END
      
      
      
      SUBROUTINE QRUPDT(R,QT,N,NP,U,V)
C     TAKEN FROM NUMERICAL RECIPES BOOK
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N,NP
      REAL*8 :: R(NP,NP),QT(NP,NP),U(NP),V(NP)
      LOGICAL ISZERO
C     USES ROTATE
C     GIVEN THE QR DECOMPOSITION OF SOME N × N
C     MATRIX, CALCULATES THE QR DECOMPOSITION OF
C     THE MATRIX Q · (R + U ⊗ V). THE MATRICES 
C     R AND QT HAVE PHYSICAL DIMENSION NP. NOTE THAT
C     QT IS INPUT AND RETURNED IN QT.
      INTEGER I,J,K
      DO K=N,1,-1
C     FIND LARGEST K SUCH THAT U(K) != 0.
        IF( .NOT. ISZERO(U(K)) ) GOTO 2
      ENDDO
      K=1
2     DO I=K-1,1,-1
C     TRANSFORM R + U ⊗ V TO UPPER HESSENBERG
        CALL ROTATE(R,QT,N,NP,I,U(I),-U(I+1))
        IF( ISZERO( U(I) ) ) THEN
          U(I)=ABS(U(I+1))
        ELSE IF(ABS(U(I)) .GT. ABS(U(I+1))) THEN
          U(I)=ABS(U(I))*SQRT(1.0D0+(U(I+1)/U(I))**2)
        ELSE
          U(I)=ABS(U(I+1))*SQRT(1.0D0+(U(I)/U(I+1))**2)
        ENDIF
      ENDDO
      DO J=1,N
        R(1,J)=R(1,J)+U(1)*V(J)
      ENDDO
      DO I=1,K-1
C     TRANSFORM UPPER HESSENBERG MATRIX
C     TO UPPER TRIANGULAR.
        CALL ROTATE(R,QT,N,NP,I,R(I,I),-R(I+1,I))
      ENDDO
      RETURN
      END
      
      
      
      SUBROUTINE ROTATE(R,QT,N,NP,I,A,B)
C     TAKEN FROM NUMERICAL RECIPES BOOK
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N,NP,I
      REAL*8 :: A,B,R(NP,NP),QT(NP,NP)
C     THE GIVEN NOTE INCLUDES SOME EQUATIONS THAT
C     CANNOT BE SHOWN IN HERE DUE TO CHARACTER LIMITATIONS.
C     SEE PAGE 95 OF NUMERICAL RECIPES (PAGE 145 OF PDF)
      INTEGER J
      REAL*8 :: C,FACT,S,W,Y,SQRT1
      LOGICAL ISZERO
      IF( ISZERO(A) ) THEN
C     AVOID UNNECESSARY OVERFLOW OR UNDERFLOW.
        C=0.D0
        S=SIGN(1.0D0,B)
      ELSE IF(ABS(A) .GT. ABS(B)) THEN
        FACT=B/A
        C=SIGN(1.0D0/SQRT1(1.0D0+FACT**2),A)
        S=FACT*C
      ELSE
        FACT=A/B
        S=SIGN(1.0D0/SQRT1(1.0D0+FACT**2),B)
        C=FACT*S
      ENDIF
      DO J=I,N
C     PREMULTIPLY R BY JACOBI ROTATION.
        Y=R(I,J)
        W=R(I+1,J)
        R(I,J)=C*Y-S*W
        R(I+1,J)=S*Y+C*W
      ENDDO
      DO J=1,N
C     PREMULTIPLY QT BY JACOBI ROTATION.
        Y=QT(I,J)
        W=QT(I+1,J)
        QT(I,J)=C*Y-S*W
        QT(I+1,J)=S*Y+C*W
      ENDDO
      RETURN
      END
      
      
      
      SUBROUTINE RSOLV(A,N,NP,D,B)
C     TAKEN FROM NUMERICAL RECIPES BOOK
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N,NP
      REAL*8 :: A(NP,NP),B(N),D(N)
C     Solves the set of n linear equations R · x = b,
C     where R is an upper triangular matrix stored
C     in a and d. a and d are input as the output 
C     of the routine qrdcmp and are not modified.
C     b(1:n) is input as the right-hand side vector, 
C     and is overwritten with the solution vector
C     on output.
      INTEGER I,J
      REAL*8 :: SUM
      B(N)=B(N)/D(N)
      DO I=N-1,1,-1
        SUM=0.0D0
        DO J=I+1,N
          SUM=SUM+A(I,J)*B(J)
        ENDDO
        B(I)=(B(I)-SUM)/D(I)
      ENDDO
      RETURN
      END
      
      
      SUBROUTINE FUNCV(N,X,FVEC)
C     THIS IS THE USER-SUPPLIED SUBROUTINE MENTIONED IN
C     NUMERICAL RECIPES BOOK. I AM JUST LOOKING AT AN EXAMPLE
C     GIVEN IN PAGE 750 (PDF PAGE 904).
C     INPUTS ARE:
C     N = NUMBER OF EQUATIONS TO SOLVE (INTEGER)
C     X = X POINTS (CONSIDER DEL_F / DEL_X1 IN JACOBIAN.
C         THERE ARE MANY X'S WE ARE USING. ESPECIALLY,
C         WHEN NUMBER OF EQUATIONS AND NUMBER OF UNKNOWNS
C         ARE THE SAME, WE HAVE SAME NUMBER OF VARIABLES
C         AS THE EQUATIONS. THIS X CONTAINS THE VALUES OF
C         THESE "INDEPENDENT" VARIABLES.)
C     OUTPUTS ARE:
C     FVEC = RESULTING VALUES OF FUNCTIONS WITH INPUT X.
C     BOTH X AND FVEC ARE VECTORS, HAVE N ELEMENTS.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N
      REAL*8 :: X(N), FVEC(N)

      ! dummy:
      CALL FUNCV_CHATGPT_1(N,X,FVEC)

      RETURN
      END
      
      
      
      SUBROUTINE FUNCV_CHATGPT_1(N,X,FVEC)
C     THIS IS A UNIT TEST CASE FOR BROYDEN SOLVER. 
C     3 EQUATIONS WITH 3 UNKNOWNS. TAKEN FROM CHATGPT.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N
      REAL*8 :: X(N), FVEC(N)
      
      FVEC(1) = X(1) ** 2 + X(2) ** 2 + 
     &          X(3) ** 2 - 9.0D0
      FVEC(2) = X(1) ** 2 + X(2) ** 2 - X(3) - 3.0D0
      FVEC(3) = X(1) - X(2) + X(3) - 1.0D0
      
      RETURN
      END
      
      
      
      SUBROUTINE FUNCV_CHATGPT_2(N,X,FVEC)
C     THIS IS A UNIT TEST CASE FOR BROYDEN SOLVER. 
C     5 EQUATIONS WITH 5 UNKNOWNS. TAKEN FROM CHATGPT.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
      INTEGER N
      REAL*8 :: X(N), FVEC(N)
      
        FVEC(1) = X(1) ** 2 + X(2) ** 2 +
     &            X(3) - X(4) + X(5) - 10.0D0
        FVEC(2) = X(1) * X(2) - 10.0D0 * X(3) + X(4)
        FVEC(3) = X(3) ** 2 - 3.0D0 * X(1) * X(5) 
     &            - 5.0D0
        FVEC(4) = X(2) ** 2 - 2.0D0 * X(1) * X(5) +
     &            2.0D0 * X(4) - 7.0D0
        FVEC(5) = X(1) * X(3) + X(2) - X(5) ** 2 - 1.0D0
      
      RETURN
      END
      
      
      
      SUBROUTINE UTBROYDEN
C     THIS IS THE UNIT TEST FOR BROYDEN'S METHOD.
C     SAMPLE PROBLEM IS TAKEN FROM CHATGPT, SEE
C     FUNCV SUBROUTINE.
      USE ISO_FORTRAN_ENV
      IMPLICIT NONE
C     X INCLUDES THE INITIAL GUESSES FOR EACH 
C       INDEPENDENT VARIABLE
C     
      REAL*8 :: X(5)
      INTEGER N
      LOGICAL CHECK
      
C      BELOW LINES ARE FOR 3 SET OF EQUATIONS. 
C      N = 3
C      EQNUMBER = 1
      
C     INITIAL GUESS SET FOR SINGULARITY
C      X(1) = 0.0000D0
C      X(2) = 0.0000D0
C      X(3) = 0.0000D0
      
C     INITIAL GUESS SET FOR SINGULARITY
C      X(1) = 1.0000D0
C      X(2) = 1.0000D0
C      X(3) = -3.0000D0
      
C     INITIAL GUESS SET NEAR  CRITICAL POINT
C      X(1) = -1.0000D0
C      X(2) = 2.0000D0
C      X(3) = 2.0000D0

C     INITIAL GUESS VALUES THAT MAXIMIZE/MINIMIZE ONE VARIABLE EXCESSIVELY
C      X(1) = 3.0000D0
C      X(2) = 3.0000D0
C      X(3) = -1.0000D0

C      CALL BROYDN(X, N, CHECK, EQNUMBER)
C
C      PRINT *, "----------------------------------------------------"
C      PRINT *, "Unit test for Broyden's Method:"
C      WRITE(*,*) "z1Ref: ", 9.0, " z1Val: ", X(1) ** 2 
C     &            + X(2) ** 2 + X(3) ** 2
C      WRITE(*,*) "z2Ref: ", 3.0, " z2Val: ", X(1) ** 2 
C     &            + X(2) ** 2 - X(3)
C      WRITE(*,*) "z3Ref: ", 1.0, " z3Val: ", X(1) 
C     &            - X(2) +  X(3)
C      IF ( CHECK ) THEN
C      WRITE(*,*) "The Broydn routine has converged to a local "
C      WRITE(*,*) "minimum of the function fmin or the Broyden’s "
C      WRITE(*,*) "method can make no further progress. Please try"
C      WRITE(*,*) "restarting from a different initial guess."
C      ELSE
C      WRITE(*,*) "The Broydn routine has returned normally."
C      ENDIF
C      PRINT *, "----------------------------------------------------"

C      BELOW LINES ARE FOR 5 SET OF EQUATIONS.       
      N = 5
C      EQNUMBER = 2

C     1ST INITIAL GUESS SET
C      X(1) = 0.5000D0
C      X(2) = 0.5000D0
C      X(3) = 0.5000D0
C      X(4) = 0.5000D0
C      X(5) = 0.5000D0

C      INITIAL GUESS SET - ALL ZEROS
C      X(1) = 0.0000D0
C      X(2) = 0.0000D0
C      X(3) = 0.0000D0
C      X(4) = 0.0000D0
C      X(5) = 0.0000D0

C      INITIAL GUESS SET - HIGH SYMMETRY
C      X(1) = 1.0000D0
C      X(2) = 1.0000D0
C      X(3) = 1.0000D0
C      X(4) = 1.0000D0
C      X(5) = 1.0000D0

C      INITIAL GUESS SET - EXTREME VALUES
C      X(1) = 10.0000D0
C      X(2) = -10.0000D0
C      X(3) = 10.0000D0
C      X(4) = -10.0000D0
C      X(5) = 10.0000D0

C      INITIAL GUESS SET - NEAR SINGULAR POINT
      X(1) = 0.1000D0
      X(2) = 0.1000D0
      X(3) = 0.1000D0
      X(4) = 10.0000D0
      X(5) = -10.0000D0
      
      CALL BROYDN(X, N, CHECK)
      
      PRINT *, "----------------------------------------------------"
      PRINT *, "Unit test for Broyden's Method:"
      WRITE(*,*) "z1Ref: ", 10.0, " z1Val: ", X(1) ** 2 + X(2) 
     &            ** 2 + X(3) - X(4) + X(5)
      WRITE(*,*) "z2Ref: ", 0.0, " z2Val: ", X(1) * X(2) -
     &            10.0D0 * X(3) + X(4)
      WRITE(*,*) "z3Ref: ", 5.0, " z3Val: ", X(3) ** 2 - 
     &            3.0D0 * X(1) * X(5)
      WRITE(*,*) "z4Ref: ", 7.0, " z4Val: ", X(2) ** 2 - 
     &            2.0D0 * X(1) * X(5) + 2.0D0 *X(4)
      WRITE(*,*) "z5Ref: ", 1.0, " z5Val: ", X(1) * X(3) + X(2)
     &            - X(5) ** 2
      WRITE(*,*) "x1Val: ", X(1)
      WRITE(*,*) "x2Val: ", X(2)
      WRITE(*,*) "x3Val: ", X(3)
      WRITE(*,*) "x4Val: ", X(4)
      WRITE(*,*) "x5Val: ", X(5)
      IF ( CHECK ) THEN
      WRITE(*,*) "The Broydn routine has converged to a local "
      WRITE(*,*) "minimum of the function fmin or the Broyden’s "
      WRITE(*,*) "method can make no further progress. Please try"
      WRITE(*,*) "restarting from a different initial guess."
      ELSE
      WRITE(*,*) "The Broydn routine has returned normally."
      ENDIF
      PRINT *, "----------------------------------------------------"



      RETURN
      END

        
