!> @brief RAINFALL-RUNOFF CALCULATION BASED ON THE GREEN-AMPT MODEL
!!        (GREEN & AMPT, 1911) - CARTINO2D UNIFIED VERSION:
!!        - AUTO-DETECTS UNIFORM HYETOGRAPH (RAINDEF=3) OR SPATIAL RAIN (RAINDEF=4)
!!        - SUPPORTS OPTIONAL #SWI HEADER FOR SPATIAL THETAI = SWI * ALPHA_SWI * THETAS
!!        - ADVANCES IN RAIN FILE WITHOUT REWINDING
!!        - KS (IN MM/H) READ FROM PRIVE%ADR(1)
      SUBROUTINE RUNOFF_GREENAMPT
     & (PLUIE,ACCINF,ACCROFF,ACCROF_OLD,RAIN_MPS,KS,
     &  RAIN_HDUR,FILES,FO2,NPOIN,MESH,RFM,FCAPA)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY: DT,LT,AT,HN,ACCR,ENTET,
     &                                  T2DFO1,THETAI,THETAS,HF,PRIVE,
     &                                  I_ORIG,J_ORIG
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER            , INTENT(IN)    :: NPOIN,FO2
      DOUBLE PRECISION   , INTENT(IN)    :: RAIN_MPS,RAIN_HDUR
      DOUBLE PRECISION   , INTENT(INOUT) :: ACCROFF(NPOIN),RFM(NPOIN)
      DOUBLE PRECISION   , INTENT(INOUT) :: FCAPA(NPOIN)
      TYPE(BIEF_OBJ)     , INTENT(INOUT) :: PLUIE,ACCROF_OLD,KS
      TYPE(BIEF_OBJ)     , INTENT(INOUT) :: ACCINF
      TYPE(BIEF_FILE)    , INTENT(IN)    :: FILES(*)
      TYPE(BIEF_MESH)    , INTENT(INOUT) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: I,UL_RAIN,K,BEST_K,IOS_H,NP_SWI
      INTEGER, SAVE :: RAINDEF = 0
      INTEGER, SAVE :: HAS_SWI = 0
      INTEGER, SAVE :: RAINDEF_HDR = 7
      DOUBLE PRECISION, SAVE :: DS_VID_HDR = 0.15D0
      DOUBLE PRECISION, SAVE :: ALPHA_SWI_HDR = 1.D0
      DOUBLE PRECISION, PARAMETER :: EPS = 1.D-6
      DOUBLE PRECISION :: RAIN_MPS_GEO,CC,RFM_RATE,THETAI_LOC
      DOUBLE PRECISION :: AVAIL,DINF,CN_LOC,S_MM
      DOUBLE PRECISION :: DIST_SQ,MIN_DIST_SQ,XI,YI,X_REEL,Y_REEL
      CHARACTER(LEN=256) :: LINE1,LINE2
!
!     SAVED VARIABLES FOR UNIFORM (3) & SPATIAL (4) RAINFALL
      INTEGER, SAVE :: NUMPIXELS = 0, NUMTIME = 0
      DOUBLE PRECISION, SAVE :: AT1_R = 0.D0, AT2_R = 0.D0
      DOUBLE PRECISION, SAVE :: MM_AT2 = 0.D0
      INTEGER, DIMENSION(:), ALLOCATABLE, SAVE :: NEAREST_PIX
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: RAIN_PIX
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE, SAVE :: SWI_NODE
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X_PIX,Y_PIX
      DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: X_SWI,Y_SWI,V_SWI
!
      INTRINSIC MAX,MIN,ABS
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     INITIALIZATION AT LT=1
      IF(LT.EQ.1) THEN
        CALL OV('X=C     ', X=ACCROF_OLD%R, C=0.D0, DIM1=NPOIN)
        CALL OV('X=C     ', X=ACCR%R, C=0.D0, DIM1=NPOIN)
        CALL OV('X=C     ', X=ACCINF%R, C=0.D0, DIM1=NPOIN)
!
!       OPEN T2DFO1, PARSE OPTIONAL #SWI HEADER AND AUTO-DETECT RAINDEF (3 vs 4)
        UL_RAIN = FILES(T2DFO1)%LU
        REWIND(UL_RAIN)
        HAS_SWI = 0
        ALPHA_SWI_HDR = 1.D0
        READ(UL_RAIN,'(A)',IOSTAT=IOS_H) LINE1
        IF(IOS_H.NE.0) THEN
          WRITE(LU,*) 'RUNOFF_GREENAMPT: ERROR READING RAIN FILE HEADER'
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(INDEX(LINE1,'#SWI').GT.0) THEN
          READ(UL_RAIN,'(A)',IOSTAT=IOS_H) LINE2
          RAINDEF_HDR = 7
          DS_VID_HDR = 0.15D0
          ALPHA_SWI_HDR = 1.D0
          READ(LINE2,*,IOSTAT=IOS_H) HAS_SWI, NP_SWI, RAINDEF_HDR,
     &                               DS_VID_HDR, ALPHA_SWI_HDR
          IF(IOS_H.NE.0) THEN
            ALPHA_SWI_HDR = 1.D0
            READ(LINE2,*) HAS_SWI, NP_SWI
          ENDIF
          IF(HAS_SWI.EQ.1 .AND. NP_SWI.GT.0) THEN
            ALLOCATE(X_SWI(NP_SWI), Y_SWI(NP_SWI), V_SWI(NP_SWI))
            ALLOCATE(SWI_NODE(NPOIN))
            DO K = 1, NP_SWI
              READ(UL_RAIN,*) X_SWI(K), Y_SWI(K), V_SWI(K)
            ENDDO
            DO I = 1, NPOIN
              X_REEL = MESH%X%R(I) + DBLE(I_ORIG)
              Y_REEL = MESH%Y%R(I) + DBLE(J_ORIG)
              MIN_DIST_SQ = 1.D30
              BEST_K = 1
              DO K = 1, NP_SWI
                DIST_SQ = (X_SWI(K)-X_REEL)**2 + (Y_SWI(K)-Y_REEL)**2
                IF(DIST_SQ.LT.MIN_DIST_SQ) THEN
                  MIN_DIST_SQ = DIST_SQ
                  BEST_K = K
                ENDIF
              ENDDO
              SWI_NODE(I) = V_SWI(BEST_K)
            ENDDO
            DEALLOCATE(X_SWI, Y_SWI, V_SWI)
            WRITE(LU,*) 'RUNOFF_GREENAMPT: SWI ACTIVE (', NP_SWI,
     &                  ' PTS, ALPHA_SWI=', ALPHA_SWI_HDR, ')'
          ELSE
            HAS_SWI = 0
          ENDIF
          READ(UL_RAIN,'(A)',IOSTAT=IOS_H) LINE1
        ENDIF
!
        READ(UL_RAIN,'(A)',IOSTAT=IOS_H) LINE2
        LINE2 = ADJUSTL(LINE2)
        IF(LINE2(1:1).EQ.'#') THEN
          RAINDEF = 3
          READ(UL_RAIN,*) AT1_R
          READ(UL_RAIN,*) AT2_R, MM_AT2
        ELSE
          READ(LINE2,*,IOSTAT=IOS_H) NUMPIXELS, NUMTIME
          IF(IOS_H.EQ.0 .AND. NUMPIXELS.GT.0 .AND. NUMTIME.GT.0) THEN
            RAINDEF = 4
            ALLOCATE(X_PIX(NUMPIXELS), Y_PIX(NUMPIXELS))
            ALLOCATE(NEAREST_PIX(NPOIN))
            ALLOCATE(RAIN_PIX(NUMPIXELS))
            DO K = 1, NUMPIXELS
              READ(UL_RAIN,*) X_PIX(K), Y_PIX(K)
            ENDDO
            DO I = 1, NPOIN
              XI = MESH%X%R(I)
              YI = MESH%Y%R(I)
              MIN_DIST_SQ = 1.D30
              BEST_K = 1
              DO K = 1, NUMPIXELS
                DIST_SQ = (X_PIX(K)-XI)**2 + (Y_PIX(K)-YI)**2
                IF(DIST_SQ.LT.MIN_DIST_SQ) THEN
                  MIN_DIST_SQ = DIST_SQ
                  BEST_K = K
                ENDIF
              ENDDO
              NEAREST_PIX(I) = BEST_K
            ENDDO
            DEALLOCATE(X_PIX, Y_PIX)
            READ(UL_RAIN,*) AT1_R
            READ(UL_RAIN,*) AT2_R, (RAIN_PIX(K), K=1,NUMPIXELS)
          ELSE
            RAINDEF = 3
            READ(LINE2,*) AT1_R
            READ(UL_RAIN,*) AT2_R, MM_AT2
          ENDIF
        ENDIF
!       INITIALIZE KS (MM/H) FROM PRIVE%ADR(1):
!       - RAINDEF_HDR = 7 ou 8   : PRIVE(1) est directement KS (mm/h)
!       - RAINDEF_HDR = 17 ou 18 : repli empirique CN -> KS (mm/h)
        IF(RAINDEF_HDR.EQ.17 .OR. RAINDEF_HDR.EQ.18) THEN
          DO I = 1, NPOIN
            CN_LOC = PRIVE%ADR(1)%P%R(I)
            IF(CN_LOC.GE.98.D0) THEN
              KS%R(I) = 0.D0
            ELSE
              CN_LOC = MAX(CN_LOC, 30.D0)
              S_MM = 25.4D0 * (1000.D0 / CN_LOC - 10.D0)
              KS%R(I) = MIN(0.006D0 * (S_MM**1.5D0), 120.D0)
            ENDIF
          ENDDO
          WRITE(LU,*) 'RUNOFF_GREENAMPT: KS (MM/H) ESTIME DEPUIS CN'
        ELSE
          CALL OV('X=Y     ', X=KS%R, Y=PRIVE%ADR(1)%P%R, DIM1=NPOIN)
        ENDIF
      ENDIF
!
      CALL OV('X=C     ', X=FCAPA, C=0.D0, DIM1=NPOIN)
      CALL OV('X=C     ', X=ACCROFF, C=0.D0, DIM1=NPOIN)
      CALL OV('X=C     ', X=RFM, C=0.D0, DIM1=NPOIN)
!
!     ADVANCE IN RAINFALL FILE WITHOUT REWINDING
      UL_RAIN = FILES(T2DFO1)%LU
      IF(AT.LT.AT1_R) THEN
        WRITE(LU,*) 'RUNOFF_GREENAMPT: LATE BEGINNING OF RAIN FILE'
        CALL PLANTE(1)
        STOP
      ENDIF
!
      IF(RAINDEF.EQ.3) THEN
 10     CONTINUE
        IF(AT.GT.AT2_R) THEN
          AT1_R = AT2_R
          READ(UL_RAIN,*,ERR=101,END=201) AT2_R, MM_AT2
          GO TO 10
        ENDIF
        RFM_RATE = (MM_AT2 / 1000.D0 / MAX(AT2_R-AT1_R,EPS)) * DT
        CALL OV('X=C     ', X=RFM, C=RFM_RATE, DIM1=NPOIN)
      ELSEIF(RAINDEF.EQ.4) THEN
 11     CONTINUE
        IF(AT.GT.AT2_R) THEN
          AT1_R = AT2_R
          READ(UL_RAIN,*,ERR=101,END=201) AT2_R,
     &                                    (RAIN_PIX(K), K=1,NUMPIXELS)
          GO TO 11
        ENDIF
        RFM_RATE = DT / (1000.D0 * MAX(AT2_R-AT1_R,EPS))
        DO I = 1, NPOIN
          RFM(I) = RAIN_PIX(NEAREST_PIX(I)) * RFM_RATE
        ENDDO
      ENDIF
      GO TO 300
!
 101  CONTINUE
      WRITE(LU,*) 'RUNOFF_GREENAMPT: ERROR READING RAINFALL FILE'
      CALL PLANTE(1)
      STOP
 201  CONTINUE
      WRITE(LU,*) 'RUNOFF_GREENAMPT: RAINFALL FILE TOO SHORT'
      CALL PLANTE(1)
      STOP
!
 300  CONTINUE
!
!     CHECK POSITIVE RAINFALL AND KS
      DO I = 1, NPOIN
        IF(RFM(I).LT.0.D0) THEN
          WRITE(LU,*) 'RUNOFF_GREENAMPT: NEGATIVE RAINFALL AT T=', AT
          CALL PLANTE(1)
          STOP
        ENDIF
        IF(KS%R(I).LT.0.D0) THEN
          WRITE(LU,*) 'RUNOFF_GREENAMPT: NEGATIVE KS AT NODE', I
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDDO
!
!     GREEN-AMPT INFILTRATION CAPACITY (KS IN MM/H -> M/S)
!     RAINDEF_HDR = 8 : PONDING MODE COUPLED TO SURFACE DEPTH HN
      DO I = 1, NPOIN
        IF(HAS_SWI.EQ.1) THEN
          THETAI_LOC = MIN(MAX(SWI_NODE(I)*ALPHA_SWI_HDR,0.D0),0.99D0)
     &                 * THETAS
        ELSE
          THETAI_LOC = THETAI
        ENDIF
        IF(ACCINF%R(I).LE.0.D0) THEN
          FCAPA(I) = 1000000.D0
        ELSE
          IF(RAINDEF_HDR.EQ.8 .OR. RAINDEF_HDR.EQ.18) THEN
            CC = MAX(HN%R(I), 0.D0)
          ELSE
            CC = ACCR%R(I) - ACCINF%R(I)
          ENDIF
          FCAPA(I) = 1.D0 + (HF + CC) * MAX(THETAS - THETAI_LOC, 0.D0)
     &               / ACCINF%R(I)
          FCAPA(I) = FCAPA(I) * KS%R(I) / 3600.D0 / 1000.D0
        ENDIF
      ENDDO
!
!     ACCUMULATED RAINFALL, INFILTRATION AND RUNOFF
      CALL OV('X=X+Y   ', X=ACCR%R, Y=RFM, DIM1=NPOIN)
      IF(RAINDEF_HDR.EQ.8 .OR. RAINDEF_HDR.EQ.18) THEN
        DO I = 1, NPOIN
          AVAIL = RFM(I) + MAX(HN%R(I), 0.D0)
          DINF = MIN(FCAPA(I)*DT, AVAIL)
          ACCINF%R(I) = ACCINF%R(I) + DINF
          PLUIE%R(I) = MAX((RFM(I) - DINF) / DT,
     &                     -MAX(HN%R(I), 0.D0) / DT)
        ENDDO
        CALL OV('X=Y-Z   ', X=ACCROFF, Y=ACCR%R, Z=ACCINF%R, DIM1=NPOIN)
      ELSE
        DO I = 1, NPOIN
          IF(FCAPA(I)*DT.GE.RFM(I)) THEN
            ACCINF%R(I) = ACCINF%R(I) + RFM(I)
          ELSE
            ACCINF%R(I) = ACCINF%R(I) + FCAPA(I)*DT
          ENDIF
        ENDDO
        CALL OV('X=Y-Z   ', X=ACCROFF, Y=ACCR%R, Z=ACCINF%R, DIM1=NPOIN)
        DO I = 1, NPOIN
          RAIN_MPS_GEO = (ACCROFF(I) - ACCROF_OLD%R(I)) / DT
          PLUIE%R(I) = MAX(RAIN_MPS_GEO, -MAX(HN%R(I),0.D0)/DT)
        ENDDO
      ENDIF
!
      IF(ENTET) THEN
        WRITE(LU,*) ' '
        WRITE(LU,50) ACCR%R(1)
      ENDIF
!
      DO I = 1, NPOIN
        PRIVE%ADR(2)%P%R(I) = KS%R(I)
        PRIVE%ADR(3)%P%R(I) = ACCR%R(I)
        PRIVE%ADR(4)%P%R(I) = ACCROFF(I)
      ENDDO
      CALL OV('X=Y     ', X=ACCROF_OLD%R, Y=ACCROFF, DIM1=NPOIN)
!
 50   FORMAT(/,80('-'),/,5X,'RUNOFF_GREENAMPT: ACCUMULATED RAINFALL: ',
     &        G16.7,' M'/,80('-'),/)
!
      RETURN
      END
