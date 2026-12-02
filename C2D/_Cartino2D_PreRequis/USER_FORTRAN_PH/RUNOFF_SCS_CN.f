!                   ************************
                    SUBROUTINE RUNOFF_SCS_CN
!                   ************************
!
!
     & (PLUIE,ACCFA,ACCIA,ACCROFF,ACCROF_OLD,RAIN_MPS,AMC,CN,ZF,ZFSLOP,
     &  RAIN_HDUR,FILES,FO2,NPOIN,MASKEL,MSK,IELM,MESH)
!
!***********************************************************************
! TELEMAC2D   V8P4
!***********************************************************************
!
!brief    RAINFALL-RUNOFF CALCULATION BASED ON THE SCS METHOD FOR
!+        ABSTRACTIONS (REFERENCE: APPLIED HYDROLOGY,
!+        CHOW, MAIDMENT, MAYS, McGraw-Hill Publishing 1988).
!+        SPATIALLY VARIABLE CURVE NUMBER DEFINED IN FORMATTED DATA FILE
!+        OR ON THE MESH.
!+        EXAMPLES OF RAINFALL DEFINED BY:
!+        - IDF PARAMETERS (CDS-TYPE HYETOGRAPH)
!+        - HYETOGRAPH READ IN FORMATTED DATA FILE
!
!
!history  PIERRE-LOUIS LIGIER (SWECO)
!+        24/07/2016
!+        V7P2
!+        First version
!
!history  N.HOCINI, F.PONS (CEREMA MED)
!+        09/11/2022
!+        V8P3
!+   READING OF SPATIAL RAINFALL FILE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| ACCFA          |<->| ACCUMULATED CONTINUING ABSTRACTION
!| ACCIA          |<->| ACCUMULATED INITIAL ABSTRACTION
!| ACCROFF        |<->| ACCUMULATED RUNOFF AT TIME AT
!| ACCROF_OLD     |<->| ACCUMULATED RUNOFF AT LAST TIME STEP
!| AMC            |-->| ANTECEDENT MOISTURE CONDITIONS FOR SCS CN MODEL
!|                |   | OPTIONS FOR ANTECEDENT MOISTURE CONDITIONS:
!|                |   |   +> 1: DRY ANTECEDENT MOISTURE CONDITIONS
!|                |   |   +> 2: NORMAL ANTECEDENT MOISTURE CONDITIONS
!|                |   |   +> 3: WET ANTECEDENT MOISTURE CONDITIONS
!| CN             |-->| CURVE NUMBER
!| COUPLING       |-->| STRING WITH THE LIST OF COUPLED PROGRAMMES
!| FILES          |-->| BIEF_FILES STRUCTURES OF ALL FILES
!| FO2            |-->| LOGICAL UNIT OF THE FORMATTED DATA FILE
!| IELM           |-->| TYPE OF ELEMENT
!| MASKEL         |-->| MASKING OF ELEMENTS
!|                |   | =1. : NORMAL   =0. : MASKED ELEMENT
!| MESH           |-->| MESH
!| MSK            |-->| IF YES, THERE ARE MASKED ELEMENTS.
!| NPOIN          |-->| NUMBER OF NODES IN THE MESH
!| PLUIE          |-->| BIEF_OBJ STRUCTURE WITH RAIN OR EVAPORATION.
!| RAIN_HDUR      |-->| RAIN OR EVAPORATION DURATION IN HOURS
!| RAIN_MPS       |<->| RAIN OR EVAPORATION IN M PER SECONDS
!| ZF             |-->| BOTTOM ELEVATION
!| ZFSLOP         |<->| BOTTOM SLOPE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: DT,LT,AT,HN,POTMAXRET,IABST,
     &                                  ACCR,T8,T9,T10,IASCNOPT,ENTET,
     &                                  T2DFO1,PRIVE,I_ORIG,J_ORIG
      USE INTERFACE_TELEMAC2D, EX_RUNOFF_SCS_CN => RUNOFF_SCS_CN
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER            , INTENT(IN)    :: NPOIN,AMC,FO2,IELM
      LOGICAL            , INTENT(IN)    :: MSK
      DOUBLE PRECISION   , INTENT(IN)    :: RAIN_MPS,RAIN_HDUR
      DOUBLE PRECISION   , INTENT(INOUT) :: ACCIA(NPOIN),ACCFA(NPOIN)
      DOUBLE PRECISION   , INTENT(INOUT) :: ACCROFF(NPOIN)
      TYPE(BIEF_OBJ)     , INTENT(IN)    :: ZF,MASKEL
      TYPE(BIEF_OBJ)     , INTENT(INOUT) :: PLUIE,ACCROF_OLD,CN,ZFSLOP
      TYPE(BIEF_FILE)    , INTENT(IN)    :: FILES(*)
      TYPE(BIEF_MESH)    , INTENT(INOUT) :: MESH
!
!
!
!
!-------------------------------------------------------------------------
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!
!
      INTEGER I,AA,UL     ! N.HOCINI : AA LOOP ON 1:NPOIN
      INTEGER HAS_SWI, NLINE_SWI, NP_SWI, BB, IBEST_SWI
      INTEGER RAINDEF_SCS, IOS_SWI
      CHARACTER(LEN=80) :: LINE1
      CHARACTER(LEN=256) :: LINE2_SWI
      DOUBLE PRECISION ALPHA_SWI, DS_VIDANGE, CN1, S_MAX, SWI_EFF, S_LOC
      DOUBLE PRECISION X_REEL, Y_REEL, DMIN_SWI, DIST_SWI
      DOUBLE PRECISION DP_MM(NPOIN)
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X_SWI, Y_SWI, V_SWI
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: SWI_NODE
!     TO CHANGE TO KEYWORD, IF NECESSARY
!
!
!********** SPECIFIC TO THIS CASE
!
!
      INTEGER, PARAMETER ::RAINDEF=3
!********** END OF SPECIFIC TO THIS CASE
!
!
      LOGICAL STEEPSLOPECOR
!
      DOUBLE PRECISION RAIN_MPS_GEO,PEAK_TIME,CC,IA_S
      DOUBLE PRECISION, PARAMETER::EPS=1.E-6
      DOUBLE PRECISION A,B,C,R,RELT,IMMH,RFM,RF_HDUR
      DOUBLE PRECISION AT1,AT2,MM_AT2
	  DOUBLE PRECISION RFM_S(NPOIN) ! N.HOCINI : RFM_S RAINFALL VECTOR OF NPOIN 
	  DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: MM_AT2_S ! N.HOCINI : VECTOR OF RAINFALL READ FROM FILE AT AT2
!
!
!      
      SAVE AT1,AT2,HAS_SWI,NLINE_SWI,RAINDEF_SCS,DS_VIDANGE,ALPHA_SWI
	  
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!     INITIALIZATION
      IF(LT.EQ.1)THEN
        IF(.NOT.ALLOCATED(SWI_NODE)) ALLOCATE(SWI_NODE(NPOIN))
        HAS_SWI = 0
        NLINE_SWI = 0
        RAINDEF_SCS = 4
        DS_VIDANGE = 0.15D0
        ALPHA_SWI = 1.D0
        SWI_NODE = 0.D0
        CALL OV('X=C     ', X=POTMAXRET%R, C=0.D0, DIM1=NPOIN)
        CALL OV('X=C     ', X=IABST%R, C=0.D0, DIM1=NPOIN)
        CALL OV('X=C     ', X=ACCR%R, C=0.D0, DIM1=NPOIN)
        CALL OV('X=C     ', X=ACCROF_OLD%R, C=0.D0, DIM1=NPOIN)
      ENDIF
      CALL OV('X=C     ', X=ACCIA, C=0.D0, DIM1=NPOIN)
      CALL OV('X=C     ', X=ACCFA, C=0.D0, DIM1=NPOIN)
      CALL OV('X=C     ', X=ACCROFF, C=0.D0, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     OPTIONS FOR RAINFALL DEFINITION:
!     -------------------------------
!     +> 1: STANDARD RAINFALL (CONSTANT VALUE IN MM/DAY, KEYWORD)
!     +> 2: RAINFALL DEFINED AS A CDS-TYPE HYETOGRAPH BY IDF PARAMETERS
!     +> 3: RAINFALL DEFINED AS A BLOCK-TYPE HYETOGRAPH READ IN A
!           FORMATTED DATA FILE
!     +> 4: RAINFALL DEFINED AS A SPACE-TIME MATRIX READ IN A
!           FORMATTED DATA FILE
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     1. STANDARD RAINFALL (CONSTANT VALUE IN MM/DAY GIVEN BY KEYWORD)
!     ================================================================
      IF(RAINDEF.EQ.1) THEN
!       RAINFALL AT TIME AT OVER ONE TIME-STEP, M
        RFM = RAIN_MPS * DT
!
!     2. EXAMPLE A: CDS-TYPE HYETOGRAPH DEFINED BY IDF PARAMETERS
!     ===========================================================
      ELSEIF(RAINDEF.EQ.2) THEN
!
!       EXAMPLE A: IDF CURVE OF TYPE I = A / (T**B + C), MM/H
!       RAINFALL STARTS AT AT = 0.D0 SECONDS
!       RAINFALL DURATION DEFINED IN HOURS BY RAIN_HDUR (KEYWORD)

!       IDF CONSTANTS, MM/H
        A = 59.9916D0
        B = 0.9737D0
        C = 0.2235D0
!
        IF(LT.EQ.1) THEN
          RF_HDUR = RAIN_HDUR * A / (RAIN_HDUR**B + C)
          WRITE(LU,*) 'RUNOFF_SCS_CN: TOTAL RAINFALL VOLUME ACCORDING'
          WRITE(LU,*) '               TO USER DATA:', RF_HDUR, 'MM'
        ENDIF
!
!       PEAK DECENTERING PARAMETER R, 0. =< R =< 1.
!       FOR SYMMETRICAL RAINFALL (PEAK AT RAIN_HDUR/2: R = 0.5)
        R = 0.5D0
        PEAK_TIME=R*RAIN_HDUR*3600.D0
!
!       TIME RELATIVE TO PEAK, SECONDS
        IF(AT.LT.(PEAK_TIME)) THEN
          RELT = ABS(AT-PEAK_TIME) / MAX(R,EPS)
        ELSE
          RELT = ABS(AT-PEAK_TIME) / MAX((1.D0-R),EPS)
        ENDIF
!
!       RAINFALL INTENSITY AT TIME AT, MM/H
!       EQUATION BELOW VALID ONLY FOR IDF CURVE OF TYPE I = A / (T**B + C)
        IF(AT.LE.(RAIN_HDUR*3600.D0)) THEN
          IMMH = A*((1.D0-B)*(RELT/3600.D0)**B + C ) /
     &           ((RELT/3600.D0)**B + C)**2
        ELSE
!         FORCE RAINFALL = 0 FOR AT>RAIN_HDUR, IDF RELATIONSHIP NO MORE VALID
          IMMH = 0.D0
        ENDIF
!       RAINFALL AT TIME AT OVER ONE TIME-STEP RFM, M
        RFM = (IMMH / 1000.D0 / 3600.D0) * DT
!
!
!     3. EXAMPLE B: BLOCK-TYPE HYETOGRAPH READ IN A FORMATTED DATA FILE
!     =================================================================
      ELSEIF(RAINDEF.EQ.3) THEN
	  
!
!       THE HYETOGRAPH IS DEFINED IN A FORMATTED DATA FILE WITH THE
!       FOLLOWING STRUCTURE:
!
!       #HYETOGRAPH FILE
!       #T (s) RAINFALL (mm)
!       0. 0.
!       3600. 10.
!       7200. 20.
!       etc...
!
!       NOTE THAT THE KEYWORD 'DURATION OF RAIN OR EVAPORATION IN HOURS'
!       IS NOT TAKEN INTO ACCOUNT IN THIS EXAMPLE.
!
!       THE BLOCK-TYPE DEFINITION ASSUMES THAT THE RAINFALL RATE IS
!       CONSTANT BETWEEN THE GIVEN TIME STEPS. FOR THE FILE EXAMPLE
!       ABOVE, THE PROGRAM WILL THEN ASSUME THAT THERE IS A 10 MM
!       RAINFALL BETWEEN T = 0 AND 3600 S, THEN 20 MM BETWEEN 3600 AND
!       7200 S AND SO ON.
!

!       THE HYETOGRAPH IS READ FROM FORMATTED DATA FILE 1 (T2DFO1)
        UL = FILES(T2DFO1)%LU
        REWIND(UL)
!
!       READ OR SKIP OPTIONAL SWI HEADER BEFORE HYETOGRAPH
        IF(LT.EQ.1) THEN
          READ(UL,'(A)') LINE1
          IF(INDEX(LINE1,'#SWI').GT.0) THEN
            READ(UL,'(A)') LINE2_SWI
            RAINDEF_SCS = 4
            DS_VIDANGE = 0.15D0
            ALPHA_SWI = 1.D0
            READ(LINE2_SWI,*,IOSTAT=IOS_SWI) HAS_SWI, NP_SWI,
     &                                      RAINDEF_SCS, DS_VIDANGE,
     &                                      ALPHA_SWI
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
                READ(UL,*) X_SWI(BB), Y_SWI(BB), V_SWI(BB)
              ENDDO
              NLINE_SWI = NLINE_SWI + NP_SWI
              DO I = 1, NPOIN
                X_REEL = MESH%X%R(I) + DBLE(I_ORIG)
                Y_REEL = MESH%Y%R(I) + DBLE(J_ORIG)
                DMIN_SWI = 1.D30
                IBEST_SWI = 1
                DO BB = 1, NP_SWI
                  DIST_SWI = (X_SWI(BB)-X_REEL)**2
     &                     + (Y_SWI(BB)-Y_REEL)**2
                  IF(DIST_SWI.LT.DMIN_SWI) THEN
                    DMIN_SWI = DIST_SWI
                    IBEST_SWI = BB
                  ENDIF
                ENDDO
                SWI_NODE(I) = V_SWI(IBEST_SWI)
              ENDDO
              DEALLOCATE(X_SWI, Y_SWI, V_SWI)
            ELSE
              HAS_SWI = 0
            ENDIF
            READ(UL,'(A)') LINE1
          ENDIF
          READ(UL,*)
        ELSE
          IF(NLINE_SWI.GT.0) THEN
            DO BB = 1, NLINE_SWI
              READ(UL,*)
            ENDDO
          ENDIF
          READ(UL,*)
          READ(UL,*)
        ENDIF
!       READING THE FIRST TWO LINES OF DATA
        READ(UL,*) AT1 !HERE WE DON'T NEED TO READ THE RAINFALL QUANTITY
        READ(UL,*) AT2,MM_AT2

		
		
        IF(AT.LT.AT1) THEN
          WRITE(LU,*)' '
          WRITE(LU,*)'RUNOFF_SCS_CN : LATE BEGINNING OF HYETOGRAPH'
          WRITE(LU,*)'                FILE'
          CALL PLANTE(1)
          STOP
        ENDIF
!
10      CONTINUE
        IF(AT.GE.AT1.AND.AT.LE.AT2) THEN
!         RAINFALL AT TIME AT OVER ONE TIME-STEP RFM, M
          RFM = (MM_AT2 / 1000.D0 / MAX((AT2-AT1),EPS)) * DT
        ELSE
          AT1=AT2
          READ(UL,*,ERR=100,END=200) AT2,MM_AT2
          GO TO 10
!
100       CONTINUE
          WRITE(LU,*) ' '
          WRITE(LU,*)'RUNOFF_SCS_CN : ERROR IN THE HYETOGRAPH FILE'
          CALL PLANTE(1)
          STOP
!
200       CONTINUE
          WRITE(LU,*) ' '
          WRITE(LU,*)'RUNOFF_SCS_CN : HYETOGRAPH FILE TOO SHORT'
          CALL PLANTE(1)
          STOP
!
        ENDIF
      ELSEIF(RAINDEF.EQ.4) THEN  ! N.HOCINI : OPTION 4 FOR RAINDEF SPATIAL RAINFALL FILE
!		CALLING RAIN_INTERPOL SUBROUTINE AT FIRST TIMESTEP 		
        IF(AT.EQ.DT) THEN
          ALLOCATE(MM_AT2_S(NPOIN))
	      CALL RAIN_INTERPOL(NPOIN,MM_AT2_S,AT1,AT2,FILES,
     &                       HAS_SWI,SWI_NODE,RAINDEF_SCS,
     &                       DS_VIDANGE,ALPHA_SWI)
	    ENDIF
!
        IF(AT.LT.AT1) THEN
          WRITE(LU,*)' '
          WRITE(LU,*)'RUNOFF_SCS_CN : LATE BEGINNING OF HYETOGRAPH'
          WRITE(LU,*)'                FILE'
          CALL PLANTE(1)
          STOP
        ENDIF
		
!
11      CONTINUE
        IF(AT.GE.AT1.AND.AT.LE.AT2) THEN
!         RAINFALL AT TIME AT OVER ONE TIME-STEP RFM_S, M
          RFM_S = (MM_AT2_S / 1000.D0 / MAX((AT2-AT1),EPS)) * DT
        ELSE
		  AT1=AT2	
		  CALL RAIN_INTERPOL(NPOIN,MM_AT2_S,AT1,AT2,FILES,
     &                       HAS_SWI,SWI_NODE,RAINDEF_SCS,
     &                       DS_VIDANGE,ALPHA_SWI)
          GO TO 11

        ENDIF		
	  ELSE
        WRITE(LU,*) ' '
        WRITE(LU,*)'RUNOFF_SCS_CN : OPTION OF RAIN DEFINITION NOT'
        WRITE(LU,*)'                IMPLEMENTED YET              '
        CALL PLANTE(1)
        STOP
      ENDIF
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!     CHECK THAT RAINFALL IS POSITIVE (EVAPORATION NOT SUPPORTED)
!-------------------------------------------------------------------------
      IF(RAINDEF.EQ.4) THEN
	    DO AA = 1,NPOIN
          IF(RFM_S(AA).LT.0.D0) THEN
            WRITE(LU,*) ' '
            WRITE(LU,*)'RUNOFF_SCS_CN : NEGATIVE RAINFALL FOUND'
            WRITE(LU,*)'                AT TIME', AT
            WRITE(LU,*)'                EVAPORATION NOT SUPPORTED'
            CALL PLANTE(1)
            STOP
		  ENDIF
		ENDDO
	  ELSE
        IF(RFM.LT.0.D0) THEN
          WRITE(LU,*) ' '
          WRITE(LU,*)'RUNOFF_SCS_CN : NEGATIVE RAINFALL FOUND'
          WRITE(LU,*)'                AT TIME', AT
          WRITE(LU,*)'                EVAPORATION NOT SUPPORTED'
          CALL PLANTE(1)
          STOP
        ENDIF
	  ENDIF
!------------------------------------------------------------------------	  

!
!-----------------------------------------------------------------------
!
!     CN PARAMETERS:
!     =============
!
!     - CN VALUE FOR NORMAL ANTECEDENT MOISTURE CONDITIONS (CN2) GIVEN
!       IN FORMATED FILE 2, HEREAFTER AN INTERPOLATION OF THESE CN
!       ON THE MESH IS ACHIEVED
!
!********** SPECIFIC TO THIS CASE
!      IF(LT.EQ.1)THEN
!        CALL HYDROMAP(CN%R,MESH%X%R,MESH%Y%R,MESH%NPOIN,FILES(FO2)%LU,
!     &                MESH%NBOR%I,MESH%KP1BOR%I,MESH%NPTFR)
!      ENDIF
!********** END SPECIFIC TO THIS CASE
!
!       NOTE: CN VALUE FOR NORMAL ANTECEDENT MOISTURE CONDITIONS (CN2)
!       ****  CAN ALSO BE READ FROM A USER VARIABLE STORED IN THE
!             GEOMETRY FILE USING THE FOLLOWING KEYWORDS:
!              +>  NUMBER OF PRIVATE VARIABLES
!              +>  NAMES OF PRIVATE VARIABLES
!             IN THE EXAMPLE BELOW CN IS READ FROM PRIVE%ADR(1)%P%R:
!
!********** SPECIFIC TO THIS CASE
      IF(LT.EQ.1) THEN
        CALL OV('X=Y     ', X=CN%R, Y=PRIVE%ADR(1)%P%R, DIM1=NPOIN)
      ENDIF
!********** END OF SPECIFIC TO THIS CASE
!
!     CHECK THAT CN IS NOT GREATER THAN 100
      DO I=1,NPOIN
        IF((CN%R(I)-100.D0).GT.1.D-6) THEN
          WRITE(LU,*) ' '
          WRITE(LU,*) 'RUNOFF_SCS_CN : AT LEAST ONE NODE WITH'
          WRITE(LU,*) '                CN VALUE > 100 FOUND IN'
          WRITE(LU,*) '                INPUT DATA. FOR INSTANCE:'
          WRITE(LU,*) '                NODE:',I,'WITH CN=',CN%R(I)
          CALL PLANTE(1)
          STOP
        ENDIF
!
!     CHECK THAT CN IS NOT NEGATIVE
        IF(CN%R(I).LT.0.D0) THEN
          WRITE(LU,*) ' '
          WRITE(LU,*) 'RUNOFF_SCS_CN : AT LEAST ONE NODE WITH'
          WRITE(LU,*) '                NEGATIVE CN VALUE FOUND IN'
          WRITE(LU,*) '          INPUT DATA. FOR INSTANCE:'
          WRITE(LU,*) '                NODE:',I,'WITH CN=',CN%R(I)
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDDO
!
!     - OPTION FOR STEEP SLOPE CORRECTION:
!       +> REFERENCE: Huang, Gallichand, Wang and Goulet. A modification
!                     to the Soil Conservation Service curve number
!                     method for steep slopes in the Loess Plateau of
!                     China. Hydrological Processes 20, 579-589 (2006).
!       +> CORRECTION FOR SLOPES BETWEEN 0.14 AND 1.4 M/M DEFINED BY A
!          CORRECTION FACTOR CN2A/CN2 (VARIABLE TCN2A_CN2=T10%R)
!       +> TERRAIN SLOPE (M/M) COMPUTED BY SUBROUTINE ZSLOPE
!       +> WARNING: THE STEEP SLOPE CORRECTION IS PERFORMED AT THE
!          *******  BEGINNING OF THE COMPUTATION ONLY - DOES NOT TAKE
!                   INTO ACOUNT TERRAIN EVOLUTIONS IN CASE OF COUPLING
!                   WITH SISYPHE.
!
!     TO ACTIVATE OPTION FOR STEEP SLOPE CORRECTION: STEEPSLOPECOR = .TRUE.
      STEEPSLOPECOR = .FALSE. !CAN BE A KEYWORD?
!
      IF(STEEPSLOPECOR) THEN
!
        IF(LT.EQ.1)THEN
!        IF(LT.EQ.1.OR.INCLUS(COUPLING,'SISYPHE'))THEN
!        PL: CORRECTION IN CASE OF COUPLING REMOVED! IN THAT CASE
!            THE CORRECTION MUST BE DONE ON THE INITIAL CN VALUE,
!            NOT ON THE VALUE AT PREVIOUS DT
!         COMPUTE THE BOTTOM SLOPE
          CALL ZSLOPE(ZFSLOP,ZF,T8,T9,MSK,MASKEL,IELM,MESH)
!         COMPUTE STEEP SLOPE CORRECTION COEFFICIENT CN2A_CN2 (STOCKED IN T10)
          CC=(322.79D0+15.63D0*1.4D0)/(1.4D0+323.52D0)
          DO I=1,NPOIN
            IF(ZFSLOP%R(I).GE.0.14D0.AND.ZFSLOP%R(I).LE.1.4D0) THEN
              T10%R(I) = (322.79D0+15.63D0*ZFSLOP%R(I))
     &                    /(ZFSLOP%R(I)+323.52D0)
            ELSEIF(ZFSLOP%R(I).GT.1.4D0) THEN
!             FOR SLOPES > 1.4, CN2A_CN2 = CC (MAX VALUE FOR SLOPE = 1.4)
              T10%R(I) = CC
            ELSE
!             FOR SLOPES < 0.14, NO CORRECTION (CN2A_CN2 = 1)
              T10%R(I) = 1.D0
            ENDIF
          ENDDO
        ENDIF
      ELSE
!       CN2A_CN2 = 1 IF STEEPSLOPECOR = .FALSE.
        CALL OS('X=C     ',X=T10,C=1.D0)
      ENDIF
!
!     FILL NODAL RAINFALL DEPTH DP_MM (MM) FOR PRODUCTION BRANCHES
      IF(RAINDEF.EQ.4) THEN
        DO I=1,NPOIN
          DP_MM(I) = RFM_S(I) * 1000.D0
        ENDDO
      ELSE
        DO I=1,NPOIN
          DP_MM(I) = RFM * 1000.D0
        ENDDO
      ENDIF
!
!     MARCHANDISE (2007) CONTINUOUS RESERVOIR MODEL (RAINDEF_SCS = 5 OR 6)
      IF(RAINDEF_SCS.EQ.5 .OR. RAINDEF_SCS.EQ.6) THEN
        CALL STEP_SCS_MARCHANDISE()
        RETURN
      ENDIF
!
!     OPTIONAL CONTINUOUS SWI MODULATION (TRAMBLAY ET AL., 2010)
!     MUST RUN BEFORE HAWKINS INITIAL ABSTRACTION CONVERSION (IASCNOPT=2)
      IF(LT.EQ.1 .AND. HAS_SWI.EQ.1) THEN
        DO I=1,NPOIN
          IF(CN%R(I).LT.95.D0) THEN
            CN1 = (4.2D0 * CN%R(I)) / (10.D0 - 0.058D0 * CN%R(I))
            CN1 = MIN(MAX(CN1, 1.D0), 99.9D0)
            S_MAX = 25.4D0 * (1000.D0 / CN1 - 10.D0)
            SWI_EFF = MIN(MAX(SWI_NODE(I), 0.D0), 1.D0)
            S_LOC = S_MAX * ((1.D0 - SWI_EFF) ** ALPHA_SWI)
            CN%R(I) = 1000.D0 / (10.D0 + S_LOC / 25.4D0)
            CN%R(I) = MIN(MAX(CN%R(I), 1.D0), 99.9D0)
          ENDIF
        ENDDO
      ENDIF
!
!     - OPTION FOR INITIAL ABSTRACTION RATIO:
!       +> REFERENCE: Woodward, Hawkins, Jiang, Hjelmfelt, Van Mullem
!                     and Quan. Runoff Curve Number Method: Examination
!                     of the initial abstraction ratio. World Water and
!                     Environmental Resources Congress 2003.
!       +> TWO OPTIONS DEFINED IN KEYWORD 'OPTION FOR INITIAL ABSTRACTION
!          RATIO':
!          - OPTION 1: IA/S = 0.2 (STANDARD METHOD) - DEFAULT
!          - OPTION 2: IA/S = 0.05 (FROM ABOVE REFERENCE) WITH
!                      AUTOMATIC CONVERSION OF CN COEFFICIENTS (INPUT CN
!                      VALUES MUST BE GIVEN ACCORDING TO THE STANDARD
!                      METHOD)
!
      IF(IASCNOPT.EQ.1) THEN
        IA_S = 0.2D0
      ELSEIF(IASCNOPT.EQ.2) THEN
        IA_S = 0.05D0
        IF(LT.EQ.1) THEN
          DO I=1,NPOIN
            CN%R(I) = 100.D0 / (1.879D0*
     &                (100.D0/MAX(CN%R(I),EPS)-1.D0)**1.15D0+1.D0)
          ENDDO
        ENDIF
      ELSE
        WRITE(LU,*) ' '
        WRITE(LU,*) 'RUNOFF_SCS_CN : INVALID OPTION FOR INITIAL'
        WRITE(LU,*) '                ABSTRACTION RATIO: ', IASCNOPT
        WRITE(LU,*) '                AVAILABLE OPTIONS: 1 OR 2'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!***********************************************************************
!
!     COMPUTE CN DEPENDING ON THE CHOSEN AMC OPTION (GIVEN BY KEYWORD)
!     CN IS FORCED TO 100 MAXIMUM IN CASE OF STEEP SLOPE CORRECTION
!
      IF(LT.EQ.1 .AND. HAS_SWI.EQ.0) THEN
!
      IF(AMC.EQ.1) THEN
        DO I=1,NPOIN
          CN%R(I)=4.2D0*MIN(100.D0,CN%R(I)*T10%R(I))/
     &           (10.D0 - 0.058D0 *
     &           MIN(100.D0,CN%R(I)*T10%R(I)))
        ENDDO
      ELSEIF(AMC.EQ.2) THEN
        DO I=1,NPOIN
          CN%R(I) = MIN(100.D0,CN%R(I)*T10%R(I))
        ENDDO
      ELSEIF(AMC.EQ.3) THEN
        DO I=1,NPOIN
          CN%R(I) = 23.D0 * MIN(100.D0,CN%R(I)*T10%R(I))/
     &             (10.D0 + 0.13D0* MIN(100.D0,CN%R(I)*T10%R(I)))
        ENDDO
      ELSE
        WRITE(LU,*) ' '
        WRITE(LU,*) 'RUNOFF_SCS_CN : INVALID AMC OPTION: ',AMC
        WRITE(LU,*) '                AVAILABLE OPTIONS: 1, 2 OR 3'
        CALL PLANTE(1)
        STOP
      ENDIF
!
      ENDIF
!
!     POTENTIAL MAXIMAL RETENTION (POTMAXRET), M (STOCKED IN POTMAXRET)
!     INITIAL ABSTRACTION IA, M (STOCKED IN IABST)
!
      CC=25.4D0/1000.D0
!
      DO I=1,NPOIN
!       POTMAXRET(I) = 25.4D0*(1000.D0/CN%R(I)-10.D0)/1000.D0
!       IA(I) = POTMAXRET(I) * IA_S
        POTMAXRET%R(I)=CC*(1000.D0/MAX(CN%R(I),EPS)-10.D0)
        IABST%R(I)=IA_S*POTMAXRET%R(I)
      ENDDO
!
!
!-----------------------------------------------------------------------
!
!     ABSTRACTION CALCULATION
!     =======================
!
!     Description of the abstraction calculation (see reference)
!     ----------------------------------------------------------
!
!     In a first step, the (accumulated) rainfall volume ACCRF is
!     entirely stored in the "initial abstraction" reservoir IA, which
!     is defined by the method as 20% of the total maximal retention
!     POTMAXRET (see above).
!     While ACCRF =< IA, all the rainfall volume is stored in the ground
!     (in ACCIA) and there is no runoff.
!     In a second step, ie. when the accumulated rainfall ACCRF has
!     become larger than the initial abstraction IA, the rainfall volume
!     is divided in two parts:
!       1. A first part stored in the ground in a second abstraction
!          step called continuing abstraction (FA). Its accumulated
!          value, ACCFA, tends towards POTMAXRET when ACCRF tends to
!          infinity.
!       2. The remaining volume is not infiltrated and becomes direct
!          runoff (ACCROFF = ACCRF - ACCIA - ACCFA).
!
!
!     ACCUMULATED RAINFALL AT TIME AT (ACCRF), M (ACCRF STOCKED IN  ACCR)
!     ACCRF = ACCRF + RFM
      IF(RAINDEF.EQ.4) THEN
	    CALL OV('X=X+Y   ', X=ACCR%R, Y=RFM_S, DIM1=NPOIN)
	  ELSE
        CALL OV('X=X+C   ', X=ACCR%R, C=RFM, DIM1=NPOIN)
	  ENDIF
	  
!
!     ACCUMULATED INITIAL ABSTRACTION AT TIME AT (ACCIA), M
!
      DO I=1,NPOIN
        IF(ACCR%R(I).LT.IABST%R(I)) THEN !IF ACCRF<IA
!         ACCIA = ACCRF
          ACCIA(I) = ACCR%R(I)
        ELSE
!         ACCIA = IA
          ACCIA(I) = IABST%R(I)
        ENDIF
      ENDDO
!
!     ACCUMULATED FA AT TIME AT (ACCFA), M
      DO I=1,NPOIN
        IF(ACCR%R(I).GT.IABST%R(I)) THEN !IF ACCRF>IA
!         ACCFA = POTMAXRET * (ACCRF - IA) / (ACCRF - IA + POTMAXRET)
          ACCFA(I)=POTMAXRET%R(I)*(ACCR%R(I)-IABST%R(I))/
     &            (ACCR%R(I)-IABST%R(I)+POTMAXRET%R(I))
        ELSE
          ACCFA(I) = 0.D0
        ENDIF
      ENDDO
!
!     ACCUMULATED RUNOFF AT TIME AT (ACCROFF), M
!     ACCROFF = ACCRF (=ACCR) - ACCIA - ACCFA
      CALL OV('X=Y-Z   ', X=ACCROFF, Y=ACCR%R, Z=ACCIA, DIM1=NPOIN)
      CALL OV('X=X-Y   ', X=ACCROFF, Y=ACCFA, DIM1=NPOIN)
!
!     HYETOGRAPH RAIN_MPS_GEO, M/S
      DO I=1,NPOIN
        RAIN_MPS_GEO = (ACCROFF(I) - ACCROF_OLD%R(I))/DT
        PLUIE%R(I)=MAX(RAIN_MPS_GEO,-MAX(HN%R(I),0.D0)/DT)
      ENDDO
!
!     ACCUMULATED RAINFALL PRINTED TO THE LISTING (INDEPENDENT OF NODE NUMBER)
      IF(ENTET) THEN
        WRITE(LU,*) ' '
        WRITE(LU,50)ACCR%R(1)
      ENDIF
!
!-----------------------------------------------------------------------
!
!*****VALIDATION: SAVING PARAMETERS TO RESULTS FILE**********
      DO I=1,NPOIN
!       COEFFICIENT CN        => USER VARIABLE 'O' (NO. 24)
        PRIVE%ADR(2)%P%R(I)=CN%R(I)
!       ACCUMULATED RAINFALL  => USER VARIABLE 'R' (NO. 25)
        PRIVE%ADR(3)%P%R(I)=ACCR%R(I)
!       ACCUMULATED RUNOFF    => USER VARIABLE 'Z' (NO. 26)
        PRIVE%ADR(4)%P%R(I)=ACCROFF(I)
      ENDDO
!************************************************************
!     KEEP ACCROFF IN ACCROF_OLD
      CALL OV('X=Y     ', X=ACCROF_OLD%R, Y=ACCROFF, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!
50    FORMAT(/,80('-'),/,5X,'RUNOFF_SCS_CN : ACCUMULATED RAINFALL : ',
     &        G16.7,' M'/,80('-'),/)
!
!-----------------------------------------------------------------------
!
!
      RETURN
!
      CONTAINS
!
      SUBROUTINE STEP_SCS_MARCHANDISE()
        DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: S_MAX_ARR
        DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: H_RES
        INTEGER :: II
        DOUBLE PRECISION :: CN_LOC, CN1_M, CN3_M, S2_M, S3_M, SWI_M
        DOUBLE PRECISION :: DS_SEC, C_RUNOFF, DP_NET, H_TMP, R_MPS
!
        IF(LT.EQ.1) THEN
          IF(.NOT.ALLOCATED(S_MAX_ARR)) ALLOCATE(S_MAX_ARR(NPOIN))
          IF(.NOT.ALLOCATED(H_RES)) ALLOCATE(H_RES(NPOIN))
          DO II=1,NPOIN
            CN_LOC = CN%R(II)
            IF(CN_LOC.GE.95.D0) THEN
              S_MAX_ARR(II) = 0.D0
              H_RES(II) = 0.D0
            ELSE
              IF(IASCNOPT.EQ.2) THEN
                CN_LOC = 100.D0 / (1.879D0 *
     &            (100.D0 / MAX(CN_LOC, 1.D-6) - 1.D0)**1.15D0 + 1.D0)
              ENDIF
              CN1_M = (4.2D0 * CN_LOC) / (10.D0 - 0.058D0 * CN_LOC)
              CN1_M = MIN(MAX(CN1_M, 1.D0), 99.9D0)
              S_MAX_ARR(II) = 25.4D0 * (1000.D0 / CN1_M - 10.D0)
              IF(RAINDEF_SCS.EQ.5) THEN
                IF(AMC.EQ.1) THEN
                  H_RES(II) = 0.D0
                ELSEIF(AMC.EQ.2) THEN
                  S2_M = 25.4D0 *
     &              (1000.D0 / MIN(MAX(CN_LOC,1.D0),99.9D0) - 10.D0)
                  H_RES(II) = MAX(0.D0, S_MAX_ARR(II) - S2_M)
                ELSEIF(AMC.EQ.3) THEN
                  CN3_M = (23.D0 * CN_LOC) / (10.D0 + 0.13D0 * CN_LOC)
                  CN3_M = MIN(MAX(CN3_M, 1.D0), 99.9D0)
                  S3_M = 25.4D0 * (1000.D0 / CN3_M - 10.D0)
                  H_RES(II) = MAX(0.D0, S_MAX_ARR(II) - S3_M)
                ELSE
                  WRITE(LU,*) 'RUNOFF_SCS_CN : INVALID AMC OPTION: ',AMC
                  CALL PLANTE(1)
                  STOP
                ENDIF
              ELSE
                SWI_M = MIN(MAX(SWI_NODE(II), 0.D0), 1.D0)
                H_RES(II) = S_MAX_ARR(II) *
     &                      (1.D0 - (1.D0 - SWI_M) ** ALPHA_SWI)
              ENDIF
            ENDIF
          ENDDO
          IF(ENTET) THEN
            WRITE(LU,*) 'RUNOFF_SCS_CN : MARCHANDISE (2007) RAINDEF=',
     &                  RAINDEF_SCS, ' DS_VIDANGE=', DS_VIDANGE,
     &                  ' ALPHA_SWI=', ALPHA_SWI
          ENDIF
        ENDIF
!
        DS_SEC = DS_VIDANGE / 86400.D0
        DO II=1,NPOIN
          IF(S_MAX_ARR(II).LE.0.D0) THEN
            C_RUNOFF = 1.D0
            DP_NET = DP_MM(II)
          ELSE
            C_RUNOFF = (H_RES(II) / S_MAX_ARR(II)) ** 2
            C_RUNOFF = MIN(MAX(C_RUNOFF, 0.D0), 1.D0)
            DP_NET = C_RUNOFF * DP_MM(II)
            H_TMP = MIN(S_MAX_ARR(II),
     &                  H_RES(II) + (1.D0 - C_RUNOFF) * DP_MM(II))
            H_RES(II) = H_TMP * EXP(-DS_SEC * DT)
          ENDIF
          R_MPS = (DP_NET / 1000.D0) / DT
          PLUIE%R(II) = MAX(R_MPS, -MAX(HN%R(II), 0.D0) / DT)
          ACCR%R(II) = ACCR%R(II) + DP_MM(II) / 1000.D0
          ACCROFF(II) = ACCROF_OLD%R(II) + DP_NET / 1000.D0
          PRIVE%ADR(2)%P%R(II) = CN%R(II)
          PRIVE%ADR(3)%P%R(II) = ACCR%R(II)
          PRIVE%ADR(4)%P%R(II) = ACCROFF(II)
          ACCROF_OLD%R(II) = ACCROFF(II)
        ENDDO
!
        IF(ENTET) THEN
          WRITE(LU,*) ' '
          WRITE(LU,50) ACCR%R(1)
        ENDIF
50      FORMAT(/,80('-'),/,5X,'RUNOFF_SCS_CN : ACCUMULATED RAINFALL : ',
     &          G16.7,' M'/,80('-'),/)
      END SUBROUTINE STEP_SCS_MARCHANDISE
!
      END
