!                   *******************
                    SUBROUTINE RAIN_INTERPOL
!                   *******************
     &(NPOIN,MM_AT2_S2,AT11,AT22,FILES,HAS_SWI,SWI_NODE,
     & RAINDEF_SCS,DS_VIDANGE,ALPHA_SWI)
!
!***********************************************************************
! TELEMAC2D   V8P3                                   09/11/2022
!***********************************************************************
!
!brief    USES MINIMUM DISTANCE TO INTERPOLATE SPATIAL RAINFALL
!			 ON MESH NODES 
!
!history  N.HOCINI (CEREMA MED)
!+        09/11/2022
!+        V8P3
!+   Initial version.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOIN          |-->| NUMBER OF NODES IN THE MESH
!| AT11           |<->| FIRST TIMESTEP IN RAIN FILE 
!| AT22           |<->| SECOND TIME STEP IN RAIN FILE
!| MM_AT2_S2      |<->| RAIN VECTOR IN MM 
!| FILES          |-->| BIEF_FILES STRUCTURES OF ALL FILES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY: T2DFO1,X,Y,AT,DT,I_ORIG,J_ORIG
 
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     VARIABLES THAT ARE USED BY THE SUBROUTINE TO PASS DATA IN AND OUT
      INTEGER,INTENT(IN) :: NPOIN ! NUMBER OF MESH NODES
	  DOUBLE PRECISION, INTENT(INOUT) :: AT11,AT22 ! RAINFALL TIMES TO READ
	  DOUBLE PRECISION, INTENT(INOUT) :: MM_AT2_S2(NPOIN) ! RAINFALL FOR EVERY NODE TO EXPORT 
	  TYPE(BIEF_FILE), INTENT(IN) :: FILES(*) ! IMPORTED TO READ RAIN FILE 
      INTEGER, INTENT(INOUT) :: HAS_SWI, RAINDEF_SCS
      DOUBLE PRECISION, INTENT(INOUT) :: SWI_NODE(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DS_VIDANGE, ALPHA_SWI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+


!     VARIABLES THAT ARE INTERNAL TO THE SOUBROUTINE
	! INTEGERS USED IN LOOPS
      INTEGER NUMPIXELS, NUMTIME,IDIST_MIN(1),UC, NLINE 
	  INTEGER BB, KK, JJ,I, J, NLINE_SWI, NP_SWI, IBEST_SWI, IOS_SWI
      CHARACTER(LEN=80) :: LINE1
      CHARACTER(LEN=256) :: LINE2_SWI
      DOUBLE PRECISION X_REEL, Y_REEL, DMIN_SWI, DIST_SWI
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X_SWI, Y_SWI, V_SWI

	! VARIABLES FROM RAIN FILE 
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: XX, YY, DIST ! COORDS OF RAIN POINTS AND DISTANCES  
	  DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE, SAVE :: MAT_R ! MATRIX FOR X, Y AND RAIN VALUE 
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: MM_AT2_SA ! FOR READNIG RAIN VECTOR 
	  INTEGER, DIMENSION(:), ALLOCATABLE :: IND_MIN ! INDEX OF NEAREST RAIN POINT 
	  INTEGER, DIMENSION(:), ALLOCATABLE, SAVE :: IDM ! VECTOR OF NPOIN INDICES OF RAIN POINTS 
	  
	! SAVING NUMBER OF LINES READ FROM RAIN FILE? AND NUMBER OF RAIN POINTS 
	  SAVE NLINE,NUMPIXELS 
!
!-----------------------------------------------------------------------

!

! CONDITION ON TIME SO THAT THE COORDINATES ARE ONLY READ 
! ONE TIME WHERE THE NEAREST RAIN POINT INDICES IS CREATED 

	  IF(AT.EQ.DT) THEN
	  
!		LOGICAL UNIT OF RAIN FILE	  
	    UC = FILES(T2DFO1)%LU
		REWIND(UC)
        HAS_SWI = 0
        NLINE_SWI = 0
	   
!	    READING FIRST LINE (EITHER #SWI HEADER OR #Pluie spatialisee)
        READ(UC,'(A)') LINE1
        IF(INDEX(LINE1,'#SWI').GT.0) THEN
          READ(UC,'(A)') LINE2_SWI
          RAINDEF_SCS = 4
          DS_VIDANGE = 0.15D0
          ALPHA_SWI = 1.D0
          READ(LINE2_SWI,*,IOSTAT=IOS_SWI) HAS_SWI, NP_SWI,
     &                                    RAINDEF_SCS, DS_VIDANGE,
     &                                    ALPHA_SWI
          IF(IOS_SWI.NE.0) THEN
            RAINDEF_SCS = 4
            DS_VIDANGE = 0.15D0
            ALPHA_SWI = 1.D0
            READ(LINE2_SWI,*) HAS_SWI, NP_SWI
          ENDIF
          NLINE_SWI = 2
          IF(HAS_SWI.EQ.1 .AND. NP_SWI.GT.0) THEN
            ALLOCATE(X_SWI(NP_SWI), Y_SWI(NP_SWI), V_SWI(NP_SWI))
            DO BB = 1, NP_SWI
              READ(UC,*) X_SWI(BB), Y_SWI(BB), V_SWI(BB)
            ENDDO
            NLINE_SWI = NLINE_SWI + NP_SWI
            DO J = 1, NPOIN
              X_REEL = X(J) + DBLE(I_ORIG)
              Y_REEL = Y(J) + DBLE(J_ORIG)
              DMIN_SWI = 1.D30
              IBEST_SWI = 1
              DO BB = 1, NP_SWI
                DIST_SWI = (X_SWI(BB)-X_REEL)**2 + (Y_SWI(BB)-Y_REEL)**2
                IF(DIST_SWI.LT.DMIN_SWI) THEN
                  DMIN_SWI = DIST_SWI
                  IBEST_SWI = BB
                ENDIF
              ENDDO
              SWI_NODE(J) = V_SWI(IBEST_SWI)
            ENDDO
            DEALLOCATE(X_SWI, Y_SWI, V_SWI)
          ELSE
            HAS_SWI = 0
          ENDIF
          READ(UC,'(A)') LINE1
        ENDIF
!       READING NUMPIXELS AND NUMTIME 
        READ(UC,*) NUMPIXELS, NUMTIME

!		ALLOCATE THE ARRAYS
        ALLOCATE(XX(NUMPIXELS), YY(NUMPIXELS))
	    ALLOCATE(MAT_R(NUMPIXELS,3))
        ALLOCATE(IDM(NPOIN))
	    ALLOCATE(MM_AT2_SA(NUMPIXELS))
        ALLOCATE(DIST(NUMPIXELS))  
!   	READ RAIN COORDINATES
        DO BB = 1,NUMPIXELS
          READ(UC,*) XX(BB), YY(BB)
        ENDDO
!		READ RAIN TIME STEPS AND FIRST VECTOR OF RAIN VALUES 
	    READ(UC,*) AT11 !HERE WE DON'T NEED TO READ THE RAINFALL QUANTITY
        READ(UC,*) AT22,MM_AT2_SA
		
!       SAVING LAST LINE READ NUMBER 
	    NLINE = NLINE_SWI + 4 + NUMPIXELS

!		FILLING THE RAIN TABLE	    
	    MAT_R(:,1) = XX
        MAT_R(:,2) = YY
	    MAT_R(:,3) = MM_AT2_SA

!		LOOP TO CALCULATE MINIMUM DISTANCES 	    
	    DO J = 1, NPOIN
          DIST=SQRT((MAT_R(:,1)-X(J))**2 +
     &      (MAT_R(:,2)-Y(J))**2)		  
		  IND_MIN = MINLOC(DIST)

		  
          IDM(J) = IND_MIN(1)
		  MM_AT2_S2(J) = MAT_R(IDM(J),3)
          DO I = 1,NUMPIXELS
            DIST(I) = -999.0
          END DO

        END DO 
!       AFTER FIRST TIME STEP 
	  ELSE
	  	UC = FILES(T2DFO1)%LU
		REWIND(UC)
 	

		DO JJ = 1,NLINE
		  READ(UC,*)
		ENDDO
!		READING RAIN TIMESTEP AND VALUES         
        READ(UC,*) AT22,MM_AT2_SA
		MAT_R(:,3) = MM_AT2_SA
		  
!       RAIN VECTOR OF NPOIN 
        DO KK = 1,NPOIN
          MM_AT2_S2(KK) = MAT_R(IDM(KK),3)
        ENDDO

!		INCREMENT THE LAST LINE READ NUMBER 
		NLINE =  NLINE + 1 

      ENDIF	  	  

!-----------------------------------------------------------------------
!
      RETURN
      END
