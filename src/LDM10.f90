!       TENTH FILE FOR LENS DATABASE MANAGER FILES

SUBROUTINE CTOA(AM1,AM2,AM3,AM4,AM5,AM6,AM7,AM8,AM9,AM10,SYSA,ALENA,SLVA,PIKA,FT01A,LIA,LICA,GLANMA,ALBL ,LLTYPEA,INNIA,MULTCLAPA,MULTCOBSA,AIPOLYX,AIPOLYY)
!     COPIES THE CURRENT LENS TO THE ARCHIEVE LENS
!
   use DATLEN
   use mod_surface
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
   INTEGER III,IIII,II,AM1,AM2,AM3,AM4,AM5,AM6,AM7,AM8,AM9 ,AM10,I,J,K,L
!
!
!     ADDED 1/1/96 FOR LENADD BUG FIX
!       VARIABLES FOR THE ARCHIEVE LENS USED IN LENADD
   CHARACTER LICA*80,LIA*80,GLANMA*13,LLTYPEA*80,INNIA*80 ,ALBL*80
!
   DIMENSION LICA(AM6),GLANMA(AM10:AM3,AM9),ALBL(AM10:AM3)
!
   real(real64) SYSA,ALENA,AIPOLYX,AIPOLYY,SLVA,PIKA,FT01A,MULTCLAPA,MULTCOBSA
!
   DIMENSION SYSA(AM1),ALENA(AM2,AM10:AM3),SLVA(AM5:AM6,AM10:AM3),PIKA(AM7,AM10:AM3,AM4),FT01A(AM8,AM10:AM3),MULTCLAPA(1:1000,1:3,0:AM3),MULTCOBSA(1:1000,1:3,0:AM3),AIPOLYX(1:200,AM10:AM3,1:4),AIPOLYY(1:200,AM10:AM3,1:4)
!
!     DO THE MULTIPLE FIELD DEFINITIONS
!
   AFLDTYPE=CFLDTYPE
   AFLDCNT=CFLDCNT
   AFLDS=CFLDS
!
   LIA(1:80)=LI(1:80)
   LLTYPEA(1:80)=LLTYPE(1:80)
   INNIA(1:80)=INNIP(1:80)
   LICA(1:4)(1:80)=LIC(1:4)(1:80)
   SYSA(1:AM1)=SYSTEM(1:AM1)
   ALBL(0:AM3)=LBL(0:AM3)
   FT01A(1:AM8,AM10:AM3)=FTFL01(1:AM8,AM10:AM3)
   SLVA(AM5:AM6,AM10:AM3)=SOLVE(AM5:AM6,AM10:AM3)
   GLANMA(AM10:AM3,1:AM9)=GLANAM(AM10:AM3,1:AM9)
   ALENA(1:AM2,AM10:AM3)=ALENS(1:AM2,AM10:AM3)
   AIPOLYX(1:200,AM10:AM3,1:4)=IPOLYX(1:200,AM10:AM3,1:4)
   AIPOLYY(1:200,AM10:AM3,1:4)=IPOLYY(1:200,AM10:AM3,1:4)
   PIKA(1:AM7,AM10:AM3,1:AM4)=PIKUP(1:AM7,AM10:AM3,1:AM4)
   MULTCLAPA(1:1000,1:3,0:AM3)=MULTCLAP(1:1000,1:3,0:AM3)
   MULTCOBSA(1:1000,1:3,0:AM3)=MULTCOBS(1:1000,1:3,0:AM3)
   RETURN
END
SUBROUTINE ATOC(AM1,AM2,AM3,AM4,AM5,AM6,AM7,AM8,AM9,AM10,SYSA,ALENA,SLVA,PIKA,FT01A,LIA,LICA,GLANMA,ALBL,LLTYPEA,INNIA,MULTCLAPA,MULTCOBSA,AIPOLYX,AIPOLYY)
   use DATLEN
   use mod_surface
!     COPIES THE ARCHIEVE LENS TO THE CURRENT LENS
!
!      IMPLICIT NONE
!
   INTEGER III,IIII,II,AM1,AM2,AM3,AM4,AM5,AM6,AM7,AM8,AM9 ,AM10,I,J,K,L
!
!
!
!     ADDED 1/1/96 FOR LENADD BUG FIX
!       VARIABLES FOR THE ARCHIEVE LENS USED IN LENADD
   CHARACTER LICA*80,LIA*80,GLANMA*13 ,ALBL*80,LLTYPEA*80,INNIA*80
!
   DIMENSION LICA(AM6),GLANMA(AM10:AM3,AM9),ALBL(AM10:AM3)
!
   real(real64) SYSA,ALENA,AIPOLYX,AIPOLYY,SLVA,PIKA,FT01A,MULTCLAPA,MULTCOBSA
!
   DIMENSION SYSA(AM1),ALENA(AM2,AM10:AM3),SLVA(AM5:AM6,AM10:AM3),PIKA(AM7,AM10:AM3,AM4),FT01A(AM8,AM10:AM3),MULTCLAPA(1:1000,1:3,0:AM3),MULTCOBSA(1:1000,1:3,0:AM3),AIPOLYX(1:200,AM10:AM3,1:4),AIPOLYY(1:200,AM10:AM3,1:4)
!
!     DO THE MULTIPLE FIELD DEFINITIONS
!
   CFLDTYPE=AFLDTYPE
   CFLDCNT=AFLDCNT
   CFLDS=AFLDS
!
   LI(1:80)=LIA(1:80)
   LLTYPE(1:80)=LLTYPEA(1:80)
   INNI(1:80)=INNIA(1:80)
   LIC(1:4)(1:80)=LICA(1:4)(1:80)
   SYSTEM(1:AM1)=SYSA(1:AM1)
   LBL(0:AM3)=ALBL(0:AM3)
   FTFL01(1:AM8,AM10:AM3)=FT01A(1:AM8,AM10:AM3)
   SOLVE(AM5:AM6,AM10:AM3)=SLVA(AM5:AM6,AM10:AM3)
   GLANAM(AM10:AM3,1:AM9)=GLANMA(AM10:AM3,1:AM9)
   ALENS(1:AM2,AM10:AM3)=ALENA(1:AM2,AM10:AM3)
   IPOLYX(1:200,AM10:AM3,1:4)=AIPOLYX(1:200,AM10:AM3,1:4)
   IPOLYY(1:200,AM10:AM3,1:4)=AIPOLYY(1:200,AM10:AM3,1:4)
   PIKUP(1:AM7,AM10:AM3,1:AM4)=PIKA(1:AM7,AM10:AM3,1:AM4)
   MULTCLAP(1:1000,1:3,0:AM3)=MULTCLAPA(1:1000,1:3,0:AM3)
   MULTCOBS(1:1000,1:3,0:AM3)=MULTCOBSA(1:1000,1:3,0:AM3)
   RETURN
END
SUBROUTINE PTOC
!     COPIES THE PERMANENT LENS TO THE CURRENT LENS
!
   use DATLEN
   use mod_surface
   use mod_system, only: sys_last_surf
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
   INTEGER I,III,IIII,II,SYS20
!
!
!     DO THE MULTIPLE FIELD DEFINITIONS
!
   SYS20=INT(sys_last_surf())
   CFLDTYPE=PFLDTYPE
   CFLDCNT=PFLDCNT
   CFLDS(1:2,1:10)=PFLDS(1:2,1:10)
!
   LI(1:80)=LIP(1:80)
   LLTYPE(1:80)=LLTYPEP(1:80)
   INNI(1:80)=INNIP(1:80)
   LIC(1:4)(1:80)=LICP(1:4)(1:80)
   SYSTEM(1:SSIZ)=SYSP(1:SSIZ)
   LBL(0:SYS20)=PLBL(0:SYS20)
   FTFL01(1:96,0:SYS20)=FT01P(1:96,0:SYS20)
   SOLVE(1:9,0:SYS20)=SLVP(1:9,0:SYS20)
   GLANAM(0:SYS20,1:2)=GLANMP(0:SYS20,1:2)
   ALENS(1:LSIZ,0:SYS20)=ALENP(1:LSIZ,0:SYS20)
   PIKUP(1:6,0:SYS20,1:PSIZ)=PIKP(1:6,0:SYS20,1:PSIZ)
   MULTCLAP(1:1000,1:3,0:SYS20)=MULTCLAPP(1:1000,1:3,0:SYS20)
   MULTCOBS(1:1000,1:3,0:SYS20)=MULTCOBSP(1:1000,1:3,0:SYS20)
   RETURN
END
SUBROUTINE CTOP
!     COPIES THE CURRENT LENS TO THE PERMANENT LENS
!
   use DATLEN
   use mod_surface
   use mod_system, only: sys_last_surf
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
   INTEGER I,III,IIII,II,SYS20
!
!
!     DO THE MULTIPLE FIELD DEFINITIONS
!
   PFLDTYPE=CFLDTYPE
   PFLDCNT=CFLDCNT
   PFLDS=CFLDS
   SYS20=INT(sys_last_surf())

   LIP(1:80)=LI(1:80)
   LLTYPEP(1:80)=LLTYPE(1:80)
   INNIP(1:80)=INNI(1:80)
   LICP(1:4)(1:80)=LIC(1:4)(1:80)
   SYSP(1:SSIZ)=SYSTEM(1:SSIZ)
   PLBL(0:SYS20)=LBL(0:SYS20)
   FT01P(1:96,0:SYS20)=FTFL01(1:96,0:SYS20)
   SLVP(1:9,0:SYS20)=SOLVE(1:9,0:SYS20)
   GLANMP(0:SYS20,1:2)=GLANAM(0:SYS20,1:2)
   ALENP(1:LSIZ,0:SYS20)=ALENS(1:LSIZ,0:SYS20)
   PIKP(1:6,0:SYS20,1:PSIZ)=PIKUP(1:6,0:SYS20,1:PSIZ)
   MULTCLAPP(1:1000,1:3,0:SYS20)=MULTCLAP(1:1000,1:3,0:SYS20)
   MULTCOBSP(1:1000,1:3,0:SYS20)=MULTCOBS(1:1000,1:3,0:SYS20)

   RETURN
END

! SUB PRSLV.FOR
SUBROUTINE PRSLV
   use solve_manager, only: surf_has_any_solve, surf_has_yz_thi_solve, surf_has_xz_thi_solve, surf_has_yz_curv_solve, surf_has_xz_curv_solve
!
   use DATLEN
   use mod_surface
   use DATMAI
   use mod_surface, only: surf_thickness, surf_curvature
   use mod_system, only: sys_last_surf
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
!       THIS IS SUBROUTINE PRSLV WHICH IMPLEMENTS THE SLV
!       COMMAND AT THE CMD LEVEL
!       THE ONLY VALID QUALIFIERS ARE (BLANK) AND "ALL","OB" AND "OBJ"
!       THE NUMERIC ENTRY W1, IS THE SURFACE DESIGNATOR
!       FOR PRINTOUT OF ONE SURFACE'S DATA ONLY
!
   CHARACTER TYPE1*4,TYPE2*3,TYPE3*4,TYPE4*3
!
   INTEGER SLVCNT,SUR,SURFF
!
   real(real64) PARVAL,SLVVAL
!
!
!               THIS IS A CMD LEVEL COMMAND ONLY
!
!               CHECK FOR ADDITIONAL INPUT AND
!               PRINT ERROR AND RETURN IF DISCOVERED
!
   TYPE1='    '
   TYPE2='   '
   TYPE3='    '
   TYPE4='   '
   IF(SST.EQ.1.OR.S2.EQ.1.OR.S3.EQ.1.OR.S4.EQ.1.OR.S5.EQ.1) THEN
      CALL REPORT_ERROR_AND_FAIL(&
      & '"SLV" TAKES NO NUMERIC WORD #2 THROUGH #5 OR STRING INPUT'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   IF(SQ.EQ.1.AND.S1.EQ.1) THEN
      S1=0
      DF1=0
      W1=0.0D0
      CALL REPORT_ERROR_AND_FAIL(&
      & '"SLV" TAKES EITHER QUALIFIER OR'//'\n'//&
      & 'NUMERIC WORD #1 INPUT BUT NOT BOTH'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
!
!       WHAT IF NO SURFACES EXIST
   IF(sys_last_surf().EQ.0.0D0) THEN
      CALL REPORT_ERROR_AND_FAIL('NO SOLVES EXIST'//'\n'//'LENS SYSTEM HAS NO SURFACES', 1)
      RETURN
   END IF
!       W1 DESIGNATES THE SURFACE FOR WHICH THE SLV
!       DATA IS TO BE OUTPUT.
!       IF THE QUALIFIER "ALL" IS USED, THEN THE SOLVE DATA FOR
!       THE ENTIRE LENS IS PRINTED. IF THE QUALIFIER IS "OB" OR "OBJ"
!       THEN DATA FOR THE OBJECT SURFACE IS PRINTED.
!
!       IF THE DEFAULT BLANK ENTRY FOR W1 IS USED, THEN SET
!       W1 TO THE VALUE OF THE CURRENT SURFACE
!
!
   IF(WQ.EQ.'OB'.OR.WQ.EQ.'OBJ') THEN
!
!       THIS IS SAME AS SLV,0
      S1=1
      DF1=0
      SQ=0
      WQ='        '
      W1=0.0D0
   ELSE
!       WQ NOT OB OR OBJ
   END IF
   IF(SQ.EQ.1.AND.WQ.NE.'ALL') THEN
!
!       WE HAVE INVALID QUALIFIER
      CALL REPORT_ERROR_AND_FAIL('INVALID QUALIFIER INPUT'//'\n'//'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   IF(SQ.EQ.0) THEN
!       HANDEL AN INDIVIDUAL SURFACE INCLUDING "OB" AND "OBJ"
      IF(DF1.EQ.1) W1=DBLE(INT(sys_last_surf()))
      SURFF=INT(W1)
      IF(SURFF.GT.(INT(sys_last_surf())).OR.SURFF.LT.0) THEN
         CALL REPORT_ERROR_AND_FAIL('SURFACE NUMBER BEYOND LEGAL RANGE', 1)
         RETURN
      END IF
! FIRST PRINT ALL THICKNESS SOLVES,THEN ALL CURVATURE SOLVES
!       THE ORDER OF RESOLUTION IS
!       PY,PCY,CAY,PX,PCX,CAX,APY,PIY,PUY,APCY,PICY,PUCY,COCY,
!       APX,PIX,PUX,APCX,PICX,PUCX,COCX
!
!       OUTPUT FORM IS:
!
!       SURFACE NUMBER,SOLVE TYPE,SOLVE PARAMETER(TH,CV,CVY OR CVX)
!       PARAMETER VALUE AND SOLVE DATUM(TARGET VALUE OF SOLVE)
!
!       FIRST DETERMINE IF THERE ARE SOLVES ON A SURFACE
!
      IF(.NOT.surf_has_any_solve(SURFF)) THEN
!       NO SOLVES
         WRITE(OUTLYNE,110) SURFF
         CALL SHOWIT(0)
         RETURN
      ELSE
      END IF
!       THERE ARE SOLVES
      IF(surf_has_yz_thi_solve(SURFF)) THEN
!       THERE ARE YZ PLANE THICKNESS SOLVES TO PRINT
         IF(SOLVE(6,SURFF).EQ.1.0D0) TYPE1='PY'
         IF(SOLVE(6,SURFF).EQ.2.0D0) TYPE1='PCY'
         IF(SOLVE(6,SURFF).EQ.3.0D0) TYPE1='CAY'
         CALL SLVNAME(6, SURFF, TYPE1, TYPE2)
         PARVAL=surf_thickness(SURFF)
         SLVVAL=SOLVE(7,SURFF)
         IF(HEADIN) WRITE(OUTLYNE,2000)
         IF(HEADIN) CALL SHOWIT(0)
         WRITE(OUTLYNE,200) SURFF,TYPE1,TYPE2,PARVAL,SLVVAL
         CALL SHOWIT(0)
      ELSE
!       NO YZ THICKNESS SOLVES
      END IF
!       NOW HOW ABOUT XZ PLANE
      IF(surf_has_xz_thi_solve(SURFF)) THEN
!       THERE ARE XZ PLANE THICKNESS SOLVES TO PRINT
         IF(SOLVE(4,SURFF).EQ.4.0D0) TYPE1='PX'
         IF(SOLVE(4,SURFF).EQ.5.0D0) TYPE1='PCX'
         IF(SOLVE(4,SURFF).EQ.6.0D0) TYPE1='CAX'
         CALL SLVNAME(4, SURFF, TYPE1, TYPE2)
         PARVAL=surf_thickness(SURFF)
         SLVVAL=SOLVE(3,SURFF)
         IF(HEADIN) WRITE(OUTLYNE,2000)
         IF(HEADIN) CALL SHOWIT(0)
         WRITE(OUTLYNE,200) SURFF,TYPE1,TYPE2,PARVAL,SLVVAL
         CALL SHOWIT(0)
      ELSE
      END IF
!       CHECK FOR CURVATURE SOLVES
      IF(surf_has_yz_curv_solve(SURFF)) THEN
!       YZ PLANE CURVATURE SOLVES TO PRINT
         IF(SOLVE(8,SURFF).EQ.1.0D0)  TYPE3='APY'
         IF(SOLVE(8,SURFF).EQ.2.0D0)  TYPE3='PIY'
         IF(SOLVE(8,SURFF).EQ.3.0D0)  TYPE3='PUY'
         IF(SOLVE(8,SURFF).EQ.4.0D0)  TYPE3='APCY'
         IF(SOLVE(8,SURFF).EQ.5.0D0)  TYPE3='PICY'
         IF(SOLVE(8,SURFF).EQ.6.0D0)  TYPE3='PUCY'
         IF(SOLVE(8,SURFF).EQ.7.0D0)  TYPE3='COCY'
         CALL SLVNAME(8, SURFF, TYPE3, TYPE4)
         PARVAL=surf_curvature(SURFF)
         SLVVAL=SOLVE(9,SURFF)
         IF(HEADIN) WRITE(OUTLYNE,2000)
         IF(HEADIN) CALL SHOWIT(0)
         WRITE(OUTLYNE,200) SURFF,TYPE3,TYPE4,PARVAL,SLVVAL
         CALL SHOWIT(0)
      ELSE
!       NO YZ PLANE CURVATURE SOLVES TO PRINT
      END IF
!       CHECK FOR XZ PLANE CURVATURE SOLVE
      IF(surf_has_xz_curv_solve(SURFF)) THEN
!       XZ PLANE CURVATURE SOLVES TO PRINT
         IF(SOLVE(2,SURFF).EQ.8.0D0)  TYPE3='APX'
         IF(SOLVE(2,SURFF).EQ.9.0D0)  TYPE3='PIX'
         IF(SOLVE(2,SURFF).EQ.10.0D0)  TYPE3='PUX'
         IF(SOLVE(2,SURFF).EQ.11.0D0)  TYPE3='APCX'
         IF(SOLVE(2,SURFF).EQ.12.0D0)  TYPE3='PICX'
         IF(SOLVE(2,SURFF).EQ.13.0D0)  TYPE3='PUCX'
         IF(SOLVE(2,SURFF).EQ.14.0D0)  TYPE3='COCX'
         CALL SLVNAME(2, SURFF, TYPE3, TYPE4)
         PARVAL=surf_curvature(SURFF)
         SLVVAL=SOLVE(1,SURFF)
         IF(HEADIN) WRITE(OUTLYNE,2000)
         IF(HEADIN) CALL SHOWIT(0)
         WRITE(OUTLYNE,200) SURFF,TYPE3,TYPE4,PARVAL,SLVVAL
         CALL SHOWIT(0)
      ELSE
!       NO XZ PLANE CURVATURE SOLVES TO PRINT
      END IF
   ELSE
!*********************************************************************
!       SQ=1 AND ONLY ALLOWED WQ BY NOW IS "ALL"
!       HANDEL THE WHOLE LENS
      SLVCNT=0
!       PRINT HEADING DATA
!
!       SET THE SOLVE COUNTER. IT IS USED TO DETERMINE
!       THE CASE OF NO SOLVES IN A LENS
      DO 16 SUR=0,INT(sys_last_surf())
         IF(surf_has_any_solve(SUR)) THEN
            SLVCNT=SLVCNT+1
         ELSE
         END IF
16    CONTINUE
      IF(SLVCNT.EQ.0) THEN
         WRITE(OUTLYNE,100)
         CALL SHOWIT(0)
         RETURN
      ELSE
!       PROCEED WITH PRINTOUT
      END IF
      WRITE(OUTLYNE,1000)
      CALL SHOWIT(0)
      WRITE(OUTLYNE,1500)
      CALL SHOWIT(0)
      WRITE(OUTLYNE,2000)
      CALL SHOWIT(0)
      DO 15 SUR=0,INT(sys_last_surf())
!
!       CHECK FOR A SOLVE ON CURRENT SURFACE
         IF(.NOT.surf_has_any_solve(SUR)) THEN
!       NO SOLVES, GO TO NEXT SURFACE BY A (GO TO 15)
            GO TO 15
         ELSE
         END IF
!       THERE ARE SOLVES
         IF(surf_has_yz_thi_solve(SUR)) THEN
!       THERE ARE YZ PLANE THICKNESS SOLVES TO PRINT
            IF(SOLVE(6,SUR).EQ.1.0D0) TYPE1='PY'
            IF(SOLVE(6,SUR).EQ.2.0D0) TYPE1='PCY'
            IF(SOLVE(6,SUR).EQ.3.0D0) TYPE1='CAY'
            CALL SLVNAME(6, SUR, TYPE1, TYPE2)
            PARVAL=surf_thickness(SUR)
            SLVVAL=SOLVE(7,SUR)
            WRITE(OUTLYNE,200) SUR,TYPE1,TYPE2,PARVAL,SLVVAL
            CALL SHOWIT(0)
         ELSE
         END IF
         IF(surf_has_xz_thi_solve(SUR)) THEN
!       THERE ARE XZ PLANE THICKNESS SOLVES TO PRINT
            IF(SOLVE(4,SUR).EQ.4.0D0) TYPE1='PX'
            IF(SOLVE(4,SUR).EQ.5.0D0) TYPE1='PCX'
            IF(SOLVE(4,SUR).EQ.6.0D0) TYPE1='CAX'
            CALL SLVNAME(4, SUR, TYPE1, TYPE2)
            PARVAL=surf_thickness(SUR)
            SLVVAL=SOLVE(3,SUR)
            WRITE(OUTLYNE,200) SUR,TYPE1,TYPE2,PARVAL,SLVVAL
            CALL SHOWIT(0)
         ELSE
         END IF
!       CHECK FOR CURVATURE SOLVES
         IF(surf_has_yz_curv_solve(SUR)) THEN
!       YZ PLANE CURVATURE SOLVES TO PRINT
            IF(SOLVE(8,SUR).EQ.1.0D0)  TYPE3='APY'
            IF(SOLVE(8,SUR).EQ.2.0D0)  TYPE3='PIY'
            IF(SOLVE(8,SUR).EQ.3.0D0)  TYPE3='PUY'
            IF(SOLVE(8,SUR).EQ.4.0D0)  TYPE3='APCY'
            IF(SOLVE(8,SUR).EQ.5.0D0)  TYPE3='PICY'
            IF(SOLVE(8,SUR).EQ.6.0D0)  TYPE3='PUCY'
            IF(SOLVE(8,SUR).EQ.7.0D0)  TYPE3='COCY'
            CALL SLVNAME(8, SUR, TYPE3, TYPE4)
            PARVAL=surf_curvature(SUR)
            SLVVAL=SOLVE(9,SUR)
            WRITE(OUTLYNE,200) SUR,TYPE3,TYPE4,PARVAL,SLVVAL
            CALL SHOWIT(0)
         ELSE
!       NO YZ PLANE CURVATURE SOLVES TO PRINT
         END IF
!       CHECK FOR XZ PLANE CURVATURE SOLVE
         IF(surf_has_xz_curv_solve(SUR)) THEN
!       XZ PLANE CURVATURE SOLVES TO PRINT
            IF(SOLVE(2,SUR).EQ.8.0D0)  TYPE3='APX'
            IF(SOLVE(2,SUR).EQ.9.0D0)  TYPE3='PIX'
            IF(SOLVE(2,SUR).EQ.10.0D0)  TYPE3='PUX'
            IF(SOLVE(2,SUR).EQ.11.0D0)  TYPE3='APCX'
            IF(SOLVE(2,SUR).EQ.12.0D0)  TYPE3='PICX'
            IF(SOLVE(2,SUR).EQ.13.0D0)  TYPE3='PUCX'
            IF(SOLVE(2,SUR).EQ.14.0D0)  TYPE3='COCX'
            CALL SLVNAME(2, SUR, TYPE3, TYPE4)
            PARVAL=surf_curvature(SUR)
            SLVVAL=SOLVE(1,SUR)
            WRITE(OUTLYNE,200) SUR,TYPE3,TYPE4,PARVAL,SLVVAL
            CALL SHOWIT(0)
         ELSE
!       NO XZ PLANE CURVATURE SOLVES TO PRINT
         END IF
!
15    CONTINUE
   END IF
!
200 FORMAT(I3,2X,A4,6X,A3,7X,G12.5,4X,G12.5)
!
110 FORMAT('SURF',1X,I3,1X,':NO SOLVE DATA')
100 FORMAT('NO SOLVE DATA')
1000 FORMAT('SOLVES')
2000 FORMAT('SURF',1X,'TYPE',3X,'PARAMETER',7X,'VALUE',11X,'SLV DATUM')
1500 FORMAT(1X)
   RETURN
CONTAINS
!     CODE V names for the solve in SOLVE type-slot SLOT of surface S:
!     TYP = the qualifier (HMY, UCY, ...), PAR = the command (THI/CUY/CUX).
!     Kinds CODE V has no spelling for (CAY/CAX, COCY/COCX) keep the KDP word.
   SUBROUTINE SLVNAME(SLOT, S, TYP, PAR)
      use solve_manager, only: solve_kind_at, solve_code, SOLVE_KINDS
      INTEGER, INTENT(IN) :: SLOT, S
      CHARACTER(LEN=*), INTENT(INOUT) :: TYP, PAR
      INTEGER :: I
      I = solve_kind_at(SLOT, solve_code(S, SLOT))
      IF(I.EQ.0) RETURN
      TYP = SOLVE_KINDS(I)%kdp_cmd
      IF(LEN_TRIM(SOLVE_KINDS(I)%codev_qual).GT.0) TYP = SOLVE_KINDS(I)%codev_qual
      IF(LEN_TRIM(SOLVE_KINDS(I)%codev_cmd).GT.0) THEN
         PAR = SOLVE_KINDS(I)%codev_cmd
      ELSE IF(SLOT.EQ.2) THEN
         PAR = 'CUX'
      ELSE IF(SLOT.EQ.8) THEN
         PAR = 'CUY'
      ELSE
         PAR = 'THI'
      END IF
   END SUBROUTINE SLVNAME
END
! SUB PRES.FOR
SUBROUTINE PRES
!
   use DATLEN
   use mod_surface
   use DATMAI
   use command_utils, only: is_command_query
   use mod_system, only: sys_wavelength, sys_last_surf
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
   INTEGER I
!
   LOGICAL GONOGO
!
   real(real64) A,B,LM1,DUMA,DUMB,DUML,LA1,LA2,LA3,LA4,LA5,DSGN ,LA6,LA7,LA8,LA9,LA10
!
   EXTERNAL DSGN
!
!
!       LM1
   LM1(DUMA,DUMB,DUML)=DUMA*(1.0D0+(DUMB/(DUML**2)))
!
   IF(SST.EQ.1) THEN
      WRITE(OUTLYNE,*)'"PRES" TAKES NO STRING INPUT'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
   IF(is_command_query()) THEN
      WRITE(OUTLYNE,*)'NO ADDITIONAL INFORMATION'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
   IF(S5.EQ.1) THEN
      WRITE(OUTLYNE,*)'"PRES" TAKES NO NUMERIC WORD #5 INPUT'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
   IF(S5.EQ.1.AND.WQ.EQ.'GAS'.OR.S4.EQ.1.AND.WQ.EQ.'GAS') THEN
      WRITE(OUTLYNE,*)'"PRES GAS" TAKES NO NUMERIC WORD #4 OR #5 INPUT'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
   IF(SQ.EQ.0) THEN
      WRITE(OUTLYNE,*)'"PRES" REQUIRES EXPLICIT QUALIFIER INPUT'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
   IF(WQ.NE.'GAS'.AND.WQ.NE.'AIR'.AND.WQ.NE.'NITROGEN'.AND.WQ.NE.'HELIUM'.AND.WQ.NE.'HYDROGEN'.AND.WQ.NE.'ARGON'.AND.WQ.NE.'OXYGEN'.AND.WQ.NE.'METHANE'.AND.WQ.NE.'ETHANE') THEN
      WRITE(OUTLYNE,*)'INVALID QUALIFIER USED WITH "PRES"'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
   IF(DF1.EQ.1) W1=0.0D0
   IF(DF2.EQ.1) W2=sys_last_surf()
   IF(DF3.EQ.1) THEN
      WRITE(OUTLYNE,*)'"PRES" REQUIRES EXPLICIT NUMERIC WORD #3'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
   IF(DF4.EQ.1.AND.WQ.EQ.'GAS') THEN
      WRITE(OUTLYNE,*)'"PRES GAS" REQUIRES EXPLICIT NUMERIC WORD #4'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
   IF(W1.LT.0.0D0) THEN
      WRITE(OUTLYNE,*)'STARTING SURFACE NUMBER MUST BE 0 OR GREATER'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
   IF(W2.GT.sys_last_surf()) THEN
      WRITE(OUTLYNE,*)'ENDING SURFACE NUMBER MUST BE LESS THAN',INT(sys_last_surf()+1.0D0)
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
   IF(W2.LT.W1) THEN
      WRITE(OUTLYNE,*)'ERROR:'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'ENDING SURFACE NUMBER LESS THAN STARTING SURFACE NUMBER'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
! DO THE PRES OPERATION
   IF(WQ.EQ.'GAS') THEN
      IF(INT(W1).EQ.INT(W2)) THEN
         I=INT(W1)
         CALL CHKGLSP(GONOGO,I)
         IF(.NOT.GONOGO) THEN
         ELSE
            RETURN
         END IF
         IF(GLANAM(2,I).EQ.'REFLTIR      '.OR.GLANAM(2,I).EQ.'REFLTIRO     '.OR.GLANAM(2,I).EQ.'REFL         ') THEN
            WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "REFL" SURFACE # ',I
            CALL SHOWIT(1)
            RETURN
         END IF
         IF(GLANAM(2,I).EQ.'PERFECT      ') THEN
            WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "PERFECT" SURFACE # ',I
            CALL SHOWIT(1)
            RETURN
         END IF
         IF(GLANAM(2,I).EQ.'IDEAL        ') THEN
            WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "IDEAL" SURFACE # ',I
            CALL SHOWIT(1)
            RETURN
         END IF
         IF(GLANAM(2,I).NE.'REFL         '.AND.GLANAM(2,I).NE.'PERFECT      '.AND.GLANAM(2,I).NE.'REFLTIR      '.AND.GLANAM(2,I).NE.'REFLTIRO     '.AND.GLANAM(2,I).NE.'IDEAL        ') THEN
            IF(DABS(surf_refractive_index(I, 1)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 2)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 3)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 4)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 5)).LE.1.1D0) THEN
               IF(sys_wavelength(1).NE.0.0D0)call set_surf_refractive_index(I, 1, surf_refractive_index(I, 1)+(DSGN(surf_refractive_index(I, 1))*W3*W4))
               IF(sys_wavelength(2).NE.0.0D0)call set_surf_refractive_index(I, 2, surf_refractive_index(I, 2)+(DSGN(surf_refractive_index(I, 2))*W3*W4))
               IF(sys_wavelength(3).NE.0.0D0)call set_surf_refractive_index(I, 3, surf_refractive_index(I, 3)+(DSGN(surf_refractive_index(I, 3))*W3*W4))
               IF(sys_wavelength(4).NE.0.0D0)call set_surf_refractive_index(I, 4, surf_refractive_index(I, 4)+(DSGN(surf_refractive_index(I, 4))*W3*W4))
               IF(sys_wavelength(5).NE.0.0D0)call set_surf_refractive_index(I, 5, surf_refractive_index(I, 5)+(DSGN(surf_refractive_index(I, 5))*W3*W4))
               GLANAM(1,I)='GLASS'
               GLANAM(2,I)='GAS'
            END IF
            IF(DABS(surf_refractive_index(I, 6)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 7)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 8)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 9)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 10)).LE.1.1D0) THEN
               IF(sys_wavelength(6).NE.0.0D0)call set_surf_refractive_index(I, 6, surf_refractive_index(I, 6)+(DSGN(surf_refractive_index(I, 6))*W3*W4))
               IF(sys_wavelength(7).NE.0.0D0)call set_surf_refractive_index(I, 7, surf_refractive_index(I, 7)+(DSGN(surf_refractive_index(I, 7))*W3*W4))
               IF(sys_wavelength(8).NE.0.0D0)call set_surf_refractive_index(I, 8, surf_refractive_index(I, 8)+(DSGN(surf_refractive_index(I, 8))*W3*W4))
               IF(sys_wavelength(9).NE.0.0D0)call set_surf_refractive_index(I, 9, surf_refractive_index(I, 9)+(DSGN(surf_refractive_index(I, 9))*W3*W4))
               IF(sys_wavelength(10).NE.0.0D0)call set_surf_refractive_index(I, 10, surf_refractive_index(I, 10)+(DSGN(surf_refractive_index(I, 10))*W3*W4))
               GLANAM(1,I)='GLASS'
               GLANAM(2,I)='GAS'
            END IF
         END IF
      ELSE
         DO I=INT(W1),INT(W2)
            CALL CHKGLSP(GONOGO,I)
            IF(.NOT.GONOGO) THEN
            ELSE
               IF(GLANAM(2,I).EQ.'REFL         '.OR.GLANAM(2,I).EQ.'REFLTIRO     '.OR.GLANAM(2,I).EQ.'REFLTIR      ') THEN
                  WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "REFL" SURFACE # ',I
                  CALL SHOWIT(1)
               END IF
               IF(GLANAM(2,I).EQ.'PERFECT      ') THEN
                  WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "PERFECT" SURFACE # ',I
                  CALL SHOWIT(1)
               END IF
               IF(GLANAM(2,I).EQ.'IDEAL        ') THEN
                  WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "IDEAL" SURFACE # ',I
                  CALL SHOWIT(1)
                  RETURN
               END IF
               IF(GLANAM(2,I).NE.'REFL         '.AND.GLANAM(2,I).NE.'PERFECT      '.AND.GLANAM(2,I).NE.'REFLTIR      '.AND.GLANAM(2,I).NE.'REFLTIRO     '.AND.GLANAM(2,I).NE.'IDEAL        ') THEN
                  IF(DABS(surf_refractive_index(I, 1)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 2)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 3)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 4)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 5)).LE.1.1D0) THEN
                     IF(sys_wavelength(1).NE.0.0D0)call set_surf_refractive_index(I, 1, surf_refractive_index(I, 1)+(DSGN(surf_refractive_index(I, 1))*W3*W4))
                     IF(sys_wavelength(2).NE.0.0D0)call set_surf_refractive_index(I, 2, surf_refractive_index(I, 2)+(DSGN(surf_refractive_index(I, 2))*W3*W4))
                     IF(sys_wavelength(3).NE.0.0D0)call set_surf_refractive_index(I, 3, surf_refractive_index(I, 3)+(DSGN(surf_refractive_index(I, 3))*W3*W4))
                     IF(sys_wavelength(4).NE.0.0D0)call set_surf_refractive_index(I, 4, surf_refractive_index(I, 4)+(DSGN(surf_refractive_index(I, 4))*W3*W4))
                     IF(sys_wavelength(5).NE.0.0D0)call set_surf_refractive_index(I, 5, surf_refractive_index(I, 5)+(DSGN(surf_refractive_index(I, 5))*W3*W4))
                     GLANAM(1,I)='GLASS'
                     GLANAM(2,I)='GAS'
                  END IF
                  IF(DABS(surf_refractive_index(I, 6)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 7)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 8)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 9)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 10)).LE.1.1D0) THEN
                     IF(sys_wavelength(6).NE.0.0D0)call set_surf_refractive_index(I, 6, surf_refractive_index(I, 6)+(DSGN(surf_refractive_index(I, 6))*W3*W4))
                     IF(sys_wavelength(7).NE.0.0D0)call set_surf_refractive_index(I, 7, surf_refractive_index(I, 7)+(DSGN(surf_refractive_index(I, 7))*W3*W4))
                     IF(sys_wavelength(8).NE.0.0D0)call set_surf_refractive_index(I, 8, surf_refractive_index(I, 8)+(DSGN(surf_refractive_index(I, 8))*W3*W4))
                     IF(sys_wavelength(9).NE.0.0D0)call set_surf_refractive_index(I, 9, surf_refractive_index(I, 9)+(DSGN(surf_refractive_index(I, 9))*W3*W4))
                     IF(sys_wavelength(10).NE.0.0D0)call set_surf_refractive_index(I, 10, surf_refractive_index(I, 10)+(DSGN(surf_refractive_index(I, 10))*W3*W4))
                     GLANAM(1,I)='GLASS'
                     GLANAM(2,I)='GAS'
                  END IF
               END IF
            END IF
         END DO
      END IF
      F1=0
      F6=1
      F22=1
      LNSTYP=1
      CALL LNSEOS
   END IF
   IF(WQ.EQ.'ARGON') THEN
      A=27.92D-5
      B=5.6D-5
   END IF
   IF(WQ.EQ.'NITROGEN') THEN
      A=29.19D-5
      B=7.7D-5
   END IF
   IF(WQ.EQ.'HELIUM') THEN
      A=3.48D-5
      B=2.3D-5
   END IF
   IF(WQ.EQ.'HYDROGEN') THEN
      A=13.6D-5
      B=7.7D-5
   END IF
   IF(WQ.EQ.'OXYGEN') THEN
      A=26.63D-5
      B=5.07D-5
   END IF
   IF(WQ.EQ.'AIR') THEN
      A=28.79D-5
      B=5.67D-5
   END IF
   IF(WQ.EQ.'ETHANE') THEN
      A=73.65D-5
      B=9.08D-5
   END IF
   IF(WQ.EQ.'METHANE') THEN
      A=42.6D-5
      B=14.41D-5
   END IF
!     LA1 TO LA5 ARE THE BASE N-1 VALUES AT THE 5 WAVELENGTHS AT
!     760 MM OF MERCURY. IF THE PRESSURE GOES UP, THE DENSITY GOES UP
!     IN LINEAR PROPORTION AND THE N-1 VALUE SCALES LINEARLY
!
   IF(INT(W1).EQ.INT(W2)) THEN
      I=INT(W1)
      CALL CHKGLSP(GONOGO,I)
      IF(.NOT.GONOGO) THEN
      ELSE
         RETURN
      END IF
!
      IF(GLANAM(2,I).EQ.'REFLTIRO     '.OR.GLANAM(2,I).EQ.'REFLTIR      '.OR.GLANAM(2,I).EQ.'REFL         ') THEN
         WRITE(OUTLYNE,*)'"PRES ',WQ,'" DID NOT MODIFY "REFL" SURFACE # ',I
         CALL SHOWIT(1)
         RETURN
      END IF
      IF(GLANAM(2,I).EQ.'PERFECT      ') THEN
         WRITE(OUTLYNE,*)'"PRES ',WQ,'" DID NOT MODIFY "PERFECT" SURFACE # ',I
         CALL SHOWIT(1)
         RETURN
      END IF
      IF(GLANAM(2,I).EQ.'IDEAL        ') THEN
         WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "IDEAL" SURFACE # ',I
         CALL SHOWIT(1)
         RETURN
      END IF
      IF(GLANAM(2,I).NE.'REFL         '.AND.GLANAM(2,I).NE.'PERFECT      '.AND.GLANAM(2,I).NE.'REFLTIR      '.AND.GLANAM(2,I).NE.'REFLTIRO     '.AND.GLANAM(2,I).NE.'IDEAL        ') THEN
         IF(DABS(surf_refractive_index(I, 1)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 2)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 3)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 4)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 5)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 6)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 7)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 8)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 9)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 10)).LE.1.1D0) THEN
            IF(sys_wavelength(1).NE.0.0D0) THEN
               LA1=LM1(A,B,sys_wavelength(1))
               call set_surf_refractive_index(I, 1, surf_refractive_index(I, 1)+(((LA1*((W3+760.00)/760.0D0))-LA1)*DSGN(surf_refractive_index(I, 1))))
            END IF
            IF(sys_wavelength(2).NE.0.0D0) THEN
               LA2=LM1(A,B,sys_wavelength(2))
               call set_surf_refractive_index(I, 2, surf_refractive_index(I, 2)+(((LA2*((W3+760.00)/760.0D0))-LA2)*DSGN(surf_refractive_index(I, 2))))
            END IF
            IF(sys_wavelength(3).NE.0.0D0) THEN
               LA3=LM1(A,B,sys_wavelength(3))
               call set_surf_refractive_index(I, 3, surf_refractive_index(I, 3)+(((LA3*((W3+760.00)/760.0D0))-LA3)*DSGN(surf_refractive_index(I, 3))))
            END IF
            IF(sys_wavelength(4).NE.0.0D0) THEN
               LA4=LM1(A,B,sys_wavelength(4))
               call set_surf_refractive_index(I, 4, surf_refractive_index(I, 4)+(((LA4*((W3+760.00)/760.0D0))-LA4)*DSGN(surf_refractive_index(I, 4))))
            END IF
            IF(sys_wavelength(5).NE.0.0D0) THEN
               LA5=LM1(A,B,sys_wavelength(5))
               call set_surf_refractive_index(I, 5, surf_refractive_index(I, 5)+(((LA5*((W3+760.00)/760.0D0))-LA5)*DSGN(surf_refractive_index(I, 5))))
            END IF
            IF(sys_wavelength(6).NE.0.0D0) THEN
               LA6=LM1(A,B,sys_wavelength(6))
               call set_surf_refractive_index(I, 6, surf_refractive_index(I, 6)+(((LA6*((W3+760.00)/760.0D0))-LA6)*DSGN(surf_refractive_index(I, 6))))
            END IF
            IF(sys_wavelength(7).NE.0.0D0) THEN
               LA7=LM1(A,B,sys_wavelength(7))
               call set_surf_refractive_index(I, 7, surf_refractive_index(I, 7)+(((LA7*((W3+760.00)/760.0D0))-LA7)*DSGN(surf_refractive_index(I, 7))))
            END IF
            IF(sys_wavelength(8).NE.0.0D0) THEN
               LA8=LM1(A,B,sys_wavelength(8))
               call set_surf_refractive_index(I, 8, surf_refractive_index(I, 8)+(((LA8*((W3+760.00)/760.0D0))-LA8)*DSGN(surf_refractive_index(I, 8))))
            END IF
            IF(sys_wavelength(9).NE.0.0D0) THEN
               LA9=LM1(A,B,sys_wavelength(9))
               call set_surf_refractive_index(I, 9, surf_refractive_index(I, 9)+(((LA9*((W3+760.00)/760.0D0))-LA9)*DSGN(surf_refractive_index(I, 9))))
            END IF
            IF(sys_wavelength(10).NE.0.0D0) THEN
               LA10=LM1(A,B,sys_wavelength(10))
               call set_surf_refractive_index(I, 10, surf_refractive_index(I, 10)+(((LA10*((W3+760.00)/760.0D0))-LA10)*DSGN(surf_refractive_index(I, 10))))
            END IF
            GLANAM(1,I)='GLASS'
            GLANAM(2,I)='WQ'
            RETURN
         ELSE
            RETURN
         END IF
      END IF
   ELSE
      DO I=INT(W1),INT(W2)
         CALL CHKGLSP(GONOGO,I)
         IF(.NOT.GONOGO) THEN
         ELSE
            IF(GLANAM(2,I).EQ.'REFL         '.OR.GLANAM(2,I).EQ.'REFLTIRO     '.OR.GLANAM(2,I).EQ.'REFLTIR      ') THEN
               WRITE(OUTLYNE,*)'"PRES ',WQ,'" DID NOT MODIFY "REFL" SURFACE # ',I
               CALL SHOWIT(1)
            END IF
            IF(GLANAM(2,I).EQ.'PERFECT      ') THEN
               WRITE(OUTLYNE,*)'"PRES ',WQ,'" DID NOT MODIFY "PERFECT" SURFACE # ',I
               CALL SHOWIT(1)
            END IF
            IF(GLANAM(2,I).EQ.'IDEAL        ') THEN
               WRITE(OUTLYNE,*)'"PRES GAS" DID NOT MODIFY "IDEAL" SURFACE # ',I
               CALL SHOWIT(1)
               RETURN
            END IF
            IF(GLANAM(2,I).NE.'REFL         '.AND.GLANAM(2,I).NE.'PERFECT      '.AND.GLANAM(2,I).NE.'REFLTIR      '.AND.GLANAM(2,I).NE.'REFLTIRO     '.AND.GLANAM(2,I).NE.'IDEAL        ') THEN
               IF(DABS(surf_refractive_index(I, 1)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 2)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 3)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 4)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 5)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 6)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 7)).LE.1.1D0 .OR.DABS(surf_refractive_index(I, 8)).LE.1.1D0.AND.DABS(surf_refractive_index(I, 9)).LE.1.1D0 .AND.DABS(surf_refractive_index(I, 10)).LE.1.1D0) THEN
                  IF(sys_wavelength(1).NE.0.0D0) THEN
                     LA1=LM1(A,B,sys_wavelength(1))
                     call set_surf_refractive_index(I, 1, surf_refractive_index(I, 1)+(((LA1*((W3+760.00)/760.0D0))-LA1)*DSGN(surf_refractive_index(I, 1))))
                  END IF
                  IF(sys_wavelength(2).NE.0.0D0) THEN
                     LA2=LM1(A,B,sys_wavelength(2))
                     call set_surf_refractive_index(I, 2, surf_refractive_index(I, 2)+(((LA2*((W3+760.00)/760.0D0))-LA2)*DSGN(surf_refractive_index(I, 2))))
                  END IF
                  IF(sys_wavelength(3).NE.0.0D0) THEN
                     LA3=LM1(A,B,sys_wavelength(3))
                     call set_surf_refractive_index(I, 3, surf_refractive_index(I, 3)+(((LA3*((W3+760.00)/760.0D0))-LA3)*DSGN(surf_refractive_index(I, 3))))
                  END IF
                  IF(sys_wavelength(4).NE.0.0D0) THEN
                     LA4=LM1(A,B,sys_wavelength(4))
                     call set_surf_refractive_index(I, 4, surf_refractive_index(I, 4)+(((LA4*((W3+760.00)/760.0D0))-LA4)*DSGN(surf_refractive_index(I, 4))))
                  END IF
                  IF(sys_wavelength(5).NE.0.0D0) THEN
                     LA5=LM1(A,B,sys_wavelength(5))
                     call set_surf_refractive_index(I, 5, surf_refractive_index(I, 5)+(((LA5*((W3+760.00)/760.0D0))-LA5)*DSGN(surf_refractive_index(I, 5))))
                  END IF
                  IF(sys_wavelength(6).NE.0.0D0) THEN
                     LA1=LM1(A,B,sys_wavelength(6))
                     call set_surf_refractive_index(I, 6, surf_refractive_index(I, 6)+(((LA6*((W3+760.00)/760.0D0))-LA6)*DSGN(surf_refractive_index(I, 6))))
                  END IF
                  IF(sys_wavelength(7).NE.0.0D0) THEN
                     LA2=LM1(A,B,sys_wavelength(7))
                     call set_surf_refractive_index(I, 7, surf_refractive_index(I, 7)+(((LA7*((W3+760.00)/760.0D0))-LA7)*DSGN(surf_refractive_index(I, 7))))
                  END IF
                  IF(sys_wavelength(8).NE.0.0D0) THEN
                     LA3=LM1(A,B,sys_wavelength(8))
                     call set_surf_refractive_index(I, 8, surf_refractive_index(I, 8)+(((LA8*((W3+760.00)/760.0D0))-LA8)*DSGN(surf_refractive_index(I, 8))))
                  END IF
                  IF(sys_wavelength(9).NE.0.0D0) THEN
                     LA4=LM1(A,B,sys_wavelength(9))
                     call set_surf_refractive_index(I, 9, surf_refractive_index(I, 9)+(((LA9*((W3+760.00)/760.0D0))-LA9)*DSGN(surf_refractive_index(I, 9))))
                  END IF
                  IF(sys_wavelength(10).NE.0.0D0) THEN
                     LA5=LM1(A,B,sys_wavelength(10))
                     call set_surf_refractive_index(I, 10, surf_refractive_index(I, 10)+(((LA10*((W3+760.00)/760.0D0))-LA10)*DSGN(surf_refractive_index(I, 10))))
                  END IF
                  GLANAM(1,I)='GLASS'
                  GLANAM(2,I)='WQ'
               END IF
            END IF
         END IF
      END DO
   END IF
   RETURN
END
SUBROUTINE ANGLECALC(ALPHA,BETA,LL1,MM1,NN1)
   use DATMAI
   use iso_fortran_env, only: real64
   IMPLICIT NONE
   real(real64) ALPHA,BETA,LL1,MM1,NN1,D31,D32,D33,COSB,SINB
!
!
!     LL1,MM1,NN1 ARE THE L,M AND N-DIRECTION COSINES OF THE
!     ROTATED COORDINATE SYSTEM. 0.0, 0.0 AND 1.0 ARE THE DIRECTION
!     COSINES OF THE UNROTATED SYSTEM. ONLY AN ALPHA AND A BETA ROTATION
!     RELATE THE TWO SYSTEMS. GAMMA IS ALWAYS ZERO.
   D31=LL1
   D32=MM1
   D33=NN1
!
!     NOW CALCULATE ALPHA,BETA
!     CALCULATE BETA
   BETA=DASIN(-D31)
   COSB=DCOS(BETA)
   IF(COSB.NE.0.0D0) THEN
!     COSINE OF BETA IS NOT ZERO
!     COSINE OF BETA IS NOT ZERO
      IF((D32/COSB).EQ.0.0D0.AND.(D33/COSB).NE.0.0D0) ALPHA=0.0D0
      IF((D32/COSB).EQ.0.0D0.AND.(D33/COSB).EQ.0.0D0) ALPHA=0.0D0
      IF((D32/COSB).NE.0.0D0.AND.(D33/COSB).EQ.0.0D0) ALPHA=PII/2.0D0
      IF((D32/COSB).NE.0.0D0.AND.(D33/COSB).NE.0.0D0)ALPHA=DATAN2((D32/COSB),(D33/COSB))
   END IF
   IF(COSB.EQ.0.0D0) THEN
!     COSINE OF BETA IS ZERO
      IF(D31.EQ.-1.0D0) SINB=1
      IF(D31.EQ.1.0D0) SINB=-1
      IF(SINB.EQ.1) BETA=PII/2.0D0
      IF(SINB.EQ.-1) BETA=-PII/2.0D0
      IF(SINB.EQ.1) THEN
         IF((D32).EQ.0.0D0.AND.(D33).NE.0.0D0) ALPHA=0.0D0
         IF((D32).EQ.0.0D0.AND.(D33).EQ.0.0D0) ALPHA=0.0D0
         IF((D32).NE.0.0D0.AND.(D33).EQ.0.0D0) ALPHA=PII/2.0D0
         IF((D32).NE.0.0D0.AND.(D33).NE.0.0D0)ALPHA=DATAN2((D32),(D33))
      END IF
      IF(SINB.EQ.-1) THEN
         IF((D32).EQ.0.0D0.AND.(D33).NE.0.0D0) ALPHA=0.0D0
         IF((D32).EQ.0.0D0.AND.(D33).EQ.0.0D0) ALPHA=0.0D0
         IF((D32).NE.0.0D0.AND.(D33).EQ.0.0D0) ALPHA=PII/2.0D0
         IF((D32).NE.0.0D0.AND.(D33).NE.0.0D0)ALPHA=DATAN2((-D32),(-D33))
      END IF
   END IF
!     CONVERT TO DEGREES
   ALPHA=(180.0D0/PII)*ALPHA
   BETA=(180.0D0/PII)*BETA
   RETURN
END
SUBROUTINE NEWANGLES(AEEA,BEEB,CEEC,LX,MX,NX,LY,MY,NY,LZ,MZ,NZ)
   use DATLEN
   use mod_surface
   use DATMAI
   use iso_fortran_env, only: real64
   IMPLICIT NONE
   INTEGER SINB
   real(real64) D11,D12,D13,LX,MX,NX,LY,MY,NY,LZ,MZ,NZ
   real(real64) D21,D22,D23
   real(real64) D31,D32,D33,BEEB,AEEA,CEEC,COSB
!
!
   D11=LX
   D12=MX
   D13=NX
   D21=LY
   D22=MY
   D23=NY
   D31=LZ
   D32=MZ
   D33=NZ

!     NOW CALCULATE AEEA,BEEB AND CEEC AND RETURN
!     CALCULATE BEEB
   BEEB=DASIN(-D31)
   COSB=DCOS(BEEB)
   IF(COSB.NE.0.0D0) THEN
!     COSINE OF BEEB IS NOT ZERO
      IF((D32/COSB).EQ.0.0D0.AND.(D33/COSB).NE.0.0D0) AEEA=0.0D0
      IF((D32/COSB).EQ.0.0D0.AND.(D33/COSB).EQ.0.0D0) AEEA=0.0D0
      IF((D32/COSB).NE.0.0D0.AND.(D33/COSB).EQ.0.0D0) AEEA=PII/2.0D0
      IF((D32/COSB).NE.0.0D0.AND.(D33/COSB).NE.0.0D0)AEEA=DATAN2((D32/COSB),(D33/COSB))
      IF((D21/COSB).EQ.0.0D0.AND.(D11/COSB).NE.0.0D0) CEEC=0.0D0
      IF((D21/COSB).EQ.0.0D0.AND.(D11/COSB).EQ.0.0D0) CEEC=0.0D0
      IF((D21/COSB).NE.0.0D0.AND.(D11/COSB).EQ.0.0D0) CEEC=PII/2.0D0
      IF((D21/COSB).NE.0.0D0.AND.(D11/COSB).NE.0.0D0)CEEC=DATAN2((-D21/COSB),(D11/COSB))
   END IF
   IF(COSB.EQ.0.0D0) THEN
!     COSINE OF BEEB IS ZERO
      IF(D31.EQ.-1.0D0) SINB=1
      IF(D31.EQ.1.0D0) SINB=-1
      IF(SINB.EQ.1) BEEB=PII/2.0D0
      IF(SINB.EQ.-1) BEEB=-PII/2.0D0
      CEEC=0.0D0
      IF(SINB.EQ.1) THEN
         IF((D12).EQ.0.0D0.AND.(D13).NE.0.0D0) AEEA=0.0D0
         IF((D12).EQ.0.0D0.AND.(D13).EQ.0.0D0) AEEA=0.0D0
         IF((D12).NE.0.0D0.AND.(D13).EQ.0.0D0) AEEA=PII/2.0D0
         IF((D12).NE.0.0D0.AND.(D13).NE.0.0D0)AEEA=DATAN2((D12),(D13))
      END IF
      IF(SINB.EQ.-1) THEN
         IF((D12).EQ.0.0D0.AND.(D13).NE.0.0D0) AEEA=0.0D0
         IF((D12).EQ.0.0D0.AND.(D13).EQ.0.0D0) AEEA=0.0D0
         IF((D12).NE.0.0D0.AND.(D13).EQ.0.0D0) AEEA=PII/2.0D0
         IF((D12).NE.0.0D0.AND.(D13).NE.0.0D0)AEEA=DATAN2((-D12),(-D13))
      END IF
   END IF
   AEEA=(180.0D0/PII)*AEEA
   BEEB=(180.0D0/PII)*BEEB
   CEEC=(180.0D0/PII)*CEEC
   RETURN
END
! SUB OCD.FOR
SUBROUTINE OCD

   use global_widgets
!
   use DATLEN
   use mod_surface
   use DATMAI
   use mod_surface, only: surf_thickness, surf_pickup_count
   use mod_system, only: sys_wl_ref, sys_last_surf, sys_mode, sys_set_wl_ref
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
!       THIS IS SUBROUTINE OCD. THIS SUBROUTINE IMPLEMENTS
!       THE OPERATING CONDITION PRINTOUT AT THE CMD LEVEL
!       USING CMD LEVEL COMMAND "OCDY" AND "OCDX". PRINTOUT
!       IS FOR CURRENT LENS FILE AND CURRENT CONFIGURATION ONLY.
!
   INTEGER I,J,K
!
   real(real64) EFLY,EFLX,BFD ,FNY,FNX,LENGTH,GIHY,GIHX,SYSP11,OAL,TMAGY,TMAGX,ERELY,ERELX,EPY,EPX,AMAGY,AMAGX
!
!
   IF(WC.EQ.'OCDY') THEN
      IF(SQ.EQ.1.OR.SST.EQ.1.OR.S2.EQ.1.OR.S3.EQ.1.OR.S4.EQ.1 .OR.S5.EQ.1) THEN
         WRITE(OUTLYNE,*)'"OCDY" ONLY TAKES NUMERIC WORD #1 INPUT'
         CALL SHOWIT(1)
         WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
         CALL SHOWIT(1)
         CALL MACFAL
         RETURN
      END IF
      IF(DF1.EQ.1) THEN
!       SET DEFAULT TO CONTROL WAVELENGTH
         W1=sys_wl_ref()
      END IF
      IF(W1.LT.1.0D0.OR.W1.GT.5.0D0) THEN
         WRITE(OUTLYNE,*)'"OCDY" TAKES NUMERIC VALUES 1,2,3,4 OR 5 ONLY'
         CALL SHOWIT(1)
         WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
         CALL SHOWIT(1)
         CALL MACFAL
         RETURN
      END IF
   END IF
   IF(WC.EQ.'OCDX') THEN
      IF(SQ.EQ.1.OR.SST.EQ.1.OR.S2.EQ.1.OR.S3.EQ.1.OR.S4.EQ.1 .OR.S5.EQ.1) THEN
         WRITE(OUTLYNE,*)'"OCDX" ONLY TAKES NUMERIC WORD #1 INPUT'
         CALL SHOWIT(1)
         WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
         CALL SHOWIT(1)
         CALL MACFAL
         RETURN
      END IF
      IF(DF1.EQ.1) THEN
!       SET DEFAULT FOR CONTROL WAVELENGTH
         W1=sys_wl_ref()
      END IF
      IF(W1.LT.1.0D0.OR.W1.GT.5.0D0) THEN
         WRITE(OUTLYNE,*)'"OCDX" TAKES NUMERIC VALUES 1,2,3,4 OR 5 ONLY'
         CALL SHOWIT(1)
         WRITE(OUTLYNE,*)'RE-ENTER COMMAND'
         CALL SHOWIT(1)
         CALL MACFAL
         RETURN
      END IF
   END IF
   IF(sys_last_surf().EQ.0.0) THEN
      WRITE(OUTLYNE,*)'LENS SYSTEM HAS NO SURFACES'
      CALL SHOWIT(1)
      WRITE(OUTLYNE,*)'NO OPERATING CODITIONS EXIST'
      CALL SHOWIT(1)
      CALL MACFAL
      RETURN
   END IF
!
!       CALCULATE ALL DATA AT WAVELENGTH INT(W1)
!       IS INT(W1) THE CURRENT CONTROL WAVELENGTH?
   IF(INT(W1).NE.INT(sys_wl_ref())) THEN
!       CHANGE CW AND RECALC ALL PARAX QUANTITIES
      SYSP11=sys_wl_ref()
      call sys_set_wl_ref(DABS(W1))
      F1=0
      F6=1
      F22=0
      LNSTYP=1
      CALL LNSEOS
!       NOW ALL PARAX. QUANTITIES ARE AT DESIRES WAVELENGTH
   ELSE
      SYSP11=sys_wl_ref()
   END IF
!
!       DEPENDING ON THE "STATE" OF THE CURRENT LENS FILE
!       DIFFERENT THINGS ARE PRINTED OUT.
!
!       STATE 1:FOCAL LENS, OBJECT AT INFINITY, FINAL PUY
!               NOT ZERO. (FOCAL/UFOCAL MODE)
!       PRINT OUT EFL, BACK FOCUS (TH(IMAGE-1)), F-NUMBER,
!       LENGTH(SURF 1 TO IMAGE-1), GAUSSIAN IMAGE HEIGHT
!
!       STATE 2: FOCAL LENS AT FINITE CONJUGATES (FOCAL/UFOCAL MODE)
!       PRINT EFL,BACK FOCUS,IMGAE SPACE F-NUMBER,LENGTH AS
!       IN STATE 1, OAL OBJECT TO IMAGE, T-MAG (TRANSVERSE MAG)
!
!       STATE 3: AFOCAL MODE (UAFOCAL AS WELL)
!       EXIT PUPIL TO IMAGE DIST, EXIT PUPIL RADIUS,
!       ANGULAR MAG, OAL 1 TO IMAGE)
!
!       STATE 1 AND 2
!
   IF(sys_mode().EQ.1.0D0.OR.sys_mode().EQ.2.0D0) THEN
!       FOCAL MODE
!               IS IT STATE 1 OR 2?
      IF(DABS(surf_thickness(0)).GE.1.0D10) THEN
!       STATE 1
!               EFL
         I=0
         J=INT(sys_last_surf())
         EFLY=-(((PXTRAY(2,I)*PXTRAY(5,I+1))-(PXTRAY(1,I+1)*PXTRAY(6,I)))/((PXTRAY(2,I)*PXTRAY(6,J))-(PXTRAY(6,I)*PXTRAY(2,J))))
         EFLX=-(((PXTRAX(2,I)*PXTRAX(5,I+1))-(PXTRAX(1,I+1)*PXTRAX(6,I)))/((PXTRAX(2,I)*PXTRAX(6,J))-(PXTRAX(6,I)*PXTRAX(2,J))))
!               BACK FOCAL DISTANCE
         BFD=surf_thickness(J-1)
!               F-NUMBER YZ
         IF(DABS(PXTRAY(2,J)).GE.1.0D-15) THEN
            FNY=-1.0D0/(2.0D0*PXTRAY(2,J))
         ELSE
            FNY=0.0D0
         END IF
!               F-NUMBER XZ
         IF(DABS(PXTRAX(2,J)).GE.1.0D-15) THEN
            FNX=-1.0D0/(2.0D0*PXTRAX(2,J))
         ELSE
            FNX=0.0
         END IF
!       DIST FROM 1 TO IMAGE-1
         LENGTH=0.0
         DO 10 K=1,(J-1)
            LENGTH=LENGTH+surf_thickness(K)
10       CONTINUE
!       GIH
         GIHY=PXTRAY(5,J)
         GIHX=PXTRAX(5,J)
         IF(WC.EQ.'OCDY')THEN
            IF(DABS(PXTRAY(2,J)).GE.1.0D-15) THEN
               WRITE(OUTLYNE,80)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,100)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,101)EFLY,BFD,FNY,LENGTH,GIHY
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
               RETURN
            ELSE
               WRITE(OUTLYNE,99)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,80)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,100)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,102)EFLY,BFD,LENGTH
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
            END IF
            RETURN
         END IF
         IF(WC.EQ.'OCDX')THEN
            IF(DABS(PXTRAX(2,J)).GE.1.0D-15) THEN
               WRITE(OUTLYNE,90)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,200)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,201)EFLX,BFD,FNX,LENGTH,GIHX
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
               RETURN
            ELSE
               WRITE(OUTLYNE,99)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,90)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,200)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,202)EFLX,BFD,LENGTH
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
            END IF
            RETURN
         END IF
      ELSE
!       STATE 2
!               EFL
         I=0
         J=INT(sys_last_surf())
         EFLY=-(((PXTRAY(2,I)*PXTRAY(5,I+1))-(PXTRAY(1,I+1)*PXTRAY(6,I)))/((PXTRAY(2,I)*PXTRAY(6,J))-(PXTRAY(6,I)*PXTRAY(2,J))))
         EFLX=-(((PXTRAX(2,I)*PXTRAX(5,I+1))-(PXTRAX(1,I+1)*PXTRAX(6,I)))/((PXTRAX(2,I)*PXTRAX(6,J))-(PXTRAX(6,I)*PXTRAX(2,J))))
!               BACK FOCAL DISTANCE
         BFD=surf_thickness(J-1)
!               F-NUMBER YZ IN IMGAE SPACE
         IF(DABS(PXTRAY(2,J)).GE.1.0D-15) THEN
            FNY=-1.0D0/(2.0D0*PXTRAY(2,J))
         ELSE
            FNY=0.0
         END IF
!               F-NUMBER XZ IN IMAGE SPACE
         IF(DABS(PXTRAX(2,J)).GE.1.0D-15) THEN
            FNX=-1.0D0/(2.0D0*PXTRAX(2,J))
         ELSE
            FNX=0.0
         END IF
!       DIST FROM 1 TO IMAGE-1
         LENGTH=0.0
         DO 11 K=1,(J-1)
            LENGTH=LENGTH+surf_thickness(K)
11       CONTINUE
!       OAL
         OAL=0.0
         DO 12 K=0,J
            OAL=OAL+surf_thickness(K)
12       CONTINUE
!       TMAG
         IF(DABS(PXTRAY(5,0)).GE.1.0D-15) THEN
            TMAGY=PXTRAY(5,J)/PXTRAY(5,0)
         ELSE
            TMAGY=0.0
         END IF
!               DUMP DATA TO PARAX Module
         curr_par_ray_trace%t_mag = TMAGY
         IF(DABS(PXTRAX(5,0)).GE.1.0D-15) THEN
            TMAGX=PXTRAX(5,J)/PXTRAX(5,0)
         ELSE
            TMAGX=0.0
         END IF
         IF(WC.EQ.'OCDY')THEN
            IF(DABS(PXTRAY(2,J)).GE.1.0D-15) THEN
               WRITE(OUTLYNE,80)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,300)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,301)EFLY,BFD,FNY,LENGTH,OAL,TMAGY
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
               RETURN
            ELSE
               WRITE(OUTLYNE,99)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,80)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,300)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,302)EFLY,BFD,LENGTH,OAL
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
            END IF
            RETURN
         END IF
         IF(WC.EQ.'OCDX')THEN
            IF(DABS(PXTRAX(2,J)).GE.1.0D-15) THEN
               WRITE(OUTLYNE,90)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,400)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,401)EFLX,BFD,FNX,LENGTH,OAL,TMAGX
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
               RETURN
            ELSE
               WRITE(OUTLYNE,99)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,90)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,400)
               CALL SHOWIT(0)
               WRITE(OUTLYNE,402)EFLX,BFD,LENGTH,OAL
               CALL SHOWIT(0)
               call sys_set_wl_ref(SYSP11)
            END IF
            RETURN
         END IF
      END IF
   ELSE
!       MUST BE AFOCAL OR UAFOCAL, STATE 3
!       STATE 3:
      J=INT(sys_last_surf())
!       EX P DIST
      IF(DABS(PXTRAY(6,J)).GE.1E-15) THEN
         ERELY=-PXTRAY(5,J)/PXTRAY(6,J)
      ELSE
         ERELY=0.0
      END IF
      IF(DABS(PXTRAX(6,J)).GE.1E-15) THEN
         ERELX=-PXTRAX(5,J)/PXTRAX(6,J)
      ELSE
         ERELX=0.0
      END IF
!       CALCULATE EXIT PUPIL RADIUS
      EPY=PXTRAY(1,J)+(PXTRAY(2,J)*ERELY)
      EPX=PXTRAX(1,J)+(PXTRAX(2,J)*ERELX)
!       ANGULAR MAG
      IF(DABS(PXTRAY(6,0)).GE.1E-15) THEN
         AMAGY=PXTRAY(6,J)/PXTRAY(6,0)
      ELSE
         AMAGY=0.0
      END IF
      IF(DABS(PXTRAX(6,0)).GE.1E-15) THEN
         AMAGX=PXTRAX(6,J)/PXTRAX(6,0)
      ELSE
         AMAGX=0.0
      END IF

!       DIST FROM 1 TO IMAGE
      LENGTH=0.0
      DO 15 K=1,J
         LENGTH=LENGTH+surf_thickness(K)
15    CONTINUE
      IF(WC.EQ.'OCDY')THEN
         IF(DABS(PXTRAY(6,J)).GT.1.0D-15) THEN
            WRITE(OUTLYNE,80)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,500)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,501)ERELY,EPY,AMAGY,LENGTH
            CALL SHOWIT(0)
            call sys_set_wl_ref(SYSP11)
            RETURN
         ELSE
            WRITE(OUTLYNE,99)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,80)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,500)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,502) EPY,LENGTH
            CALL SHOWIT(0)
            call sys_set_wl_ref(SYSP11)
         END IF
         RETURN
      END IF
      IF(WC.EQ.'OCDX')THEN
         IF(DABS(PXTRAX(6,J)).GT.1.0D-15) THEN
            WRITE(OUTLYNE,90)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,600)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,601)ERELX,EPX,AMAGX,LENGTH
            CALL SHOWIT(0)
            call sys_set_wl_ref(SYSP11)
            RETURN
         ELSE
            WRITE(OUTLYNE,99)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,90)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,600)
            CALL SHOWIT(0)
            WRITE(OUTLYNE,602)EPX,LENGTH
            CALL SHOWIT(0)
            call sys_set_wl_ref(SYSP11)
         END IF
         RETURN
      END IF
   END IF
   RETURN
!
100 FORMAT(2X,'EFL',10X,'BFD',10X,'F-NUM',8X ,'LENGTH',6X,'GIH')
200 FORMAT(2X,'EFL',10X,'BFD',10X,'F-NUM',8X ,'LENGTH',6X,'GIH')
300 FORMAT(2X,'EFL',10X,'BFD',10X,'IMG F-NUM',4X ,'LENGTH',7X,'OAL',10X,'T-MAG')
400 FORMAT(2X,'EFL',10X,'BFD',10X,'IMG F-NUM',4X ,'LENGTH',7X,'OAL',10X,'T-MAG')
500 FORMAT(2X,'EX PUP DIST',2X,'EX PUP RAD',4X ,'A-MAG',8X,'OAL')
600 FORMAT(2X,'EX PUP DIST',2X,'EX PUP RAD',4X ,'A-MAG',8X,'OAL')
!
101 FORMAT(G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5)
102 FORMAT(G12.5,1X,G12.5,1X,'NOT DEFINED ',1X,G12.5,1X,'NOT DEFINED')
201 FORMAT(G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5)
202 FORMAT(G12.5,1X,G12.5,1X,'NOT DEFINED ',1X,G12.5,1X,'NOT DEFINED')
301 FORMAT(G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5)
302 FORMAT(G12.5,1X,G12.5,1X,'NOT DEFINED ',1X,G12.5,1X,G12.5,1X,'NOT DEFINED ')
401 FORMAT(G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5,1X,G12.5)
402 FORMAT(G12.5,1X,G12.5,1X,'NOT DEFINED ',1X,G12.5,1X,G12.5,1X,'NOT DEFINED ')
501 FORMAT(G12.5,1X,G12.5,2X,G12.5,1X,G12.5)
502 FORMAT('NOT DEFINED ',1X,G12.5,2X ,'NOT DEFINED ',1X,G12.5)
601 FORMAT(G12.5,1X,G12.5,2X,G12.5,1X,G12.5)
602 FORMAT('NOT DEFINED ',1X,G12.5,2X ,'NOT DEFINED ',1X,G12.5)
99 FORMAT(1X)
80 FORMAT('YZ-PLANE FIRST ORDER OPERATING CONDITIONS')
90 FORMAT('XZ-PLANE FIRST ORDER OPERATING CONDITIONS')
END



! SUB PRPIK.FOR
SUBROUTINE PRPIK
!
   use DATLEN
   use mod_surface
   use DATMAI
   use mod_surface, only: surf_pickup_count
   use mod_system, only: sys_last_surf
   use iso_fortran_env, only: real64
   IMPLICIT NONE
!
!       THIS IS SUBROUTINE PRPIK WHICH IMPLEMENTS THE PIK
!       COMMAND AT THE CMD LEVEL
!       THE ONLY VALID QUALIFIERS ARE (BLANK) AND "ALL","OB" AND "OBJ"
!       THE NUMERIC ENTRY W1, IS THE SURFACE DESIGNATOR
!       FOR PRINTOUT OF ONE SURFACE'S DATA ONLY
!
   CHARACTER TYPE*7,A10*10,B10*10
!
   INTEGER PIKCNT,JSURF,KSURF,I
!
!
!               THIS IS A CMD LEVEL COMMAND ONLY
!
!               CHECK FOR ADDITIONAL INPUT AND
!               PRINT ERROR AND RETURN IF DISCOVERED
!
   A10='FROM CFG#1'
   B10='          '
!
   IF(SST.EQ.1.OR.S2.EQ.1.OR.S3.EQ.1.OR.S4.EQ.1.OR.S5.EQ.1) THEN
      CALL REPORT_ERROR_AND_FAIL(&
      & '"PIK" TAKES NO NUMERIC WORD #2 THROUGH #5 OR STRING INPUT'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   IF(SQ.EQ.1.AND.S1.EQ.1) THEN
      S1=0
      DF1=0
      W1=0.0D0
      CALL REPORT_ERROR_AND_FAIL(&
      & '"PIK" TAKES EITHER QUALIFIER OR'//'\n'//&
      & 'NUMERIC WORD #1 INPUT BUT NOT BOTH'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
!
!       WHAT IF NO SURFACES EXIST
   IF(sys_last_surf().EQ.0.0D0) THEN
      CALL REPORT_ERROR_AND_FAIL('NO PIKUPS EXIST'//'\n'//'LENS SYSTEM HAS NO SURFACES', 1)
      RETURN
   END IF
!       W1 DESIGNATES THE SURFACE FOR WHICH THE PIKUP
!       DATA IS TO BE OUTPUT.
!       IF THE QUALIFIER "ALL" IS USED, THEN THE PIKUP DATA FOR
!       THE ENTIRE LENS IS PRINTED. IF THE QUALIFIER IS "OB" OR "OBJ"
!       THEN DATA FOR THE OBJECT SURFACE IS PRINTED.
!
   IF(WQ.EQ.'OB'.OR.WQ.EQ.'OBJ') THEN
!
!       THIS IS SAME AS SLV,0
      S1=1
      DF1=0
      SQ=0
      WQ='        '
      W1=0.0
   ELSE
!       WQ NOT OB OR OBJ
   END IF
   IF(SQ.EQ.1.AND.WQ.NE.'ALL') THEN
!
!       WE HAVE INVALID QUALIFIER
      CALL REPORT_ERROR_AND_FAIL('INVALID QUALIFIER INPUT'//'\n'//'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   IF(SQ.EQ.0) THEN
!       HANDEL AN INDIVIDUAL SURFACE INCLUDING "OB" AND "OBJ"
      IF(DF1.EQ.1) W1=DBLE(INT(sys_last_surf()))
      SURF=INT(W1)
      IF(SURF.GT.(INT(sys_last_surf())).OR.SURF.LT.0) THEN
         CALL REPORT_ERROR_AND_FAIL('SURFACE NUMBER BEYOND LEGAL RANGE', 1)
         RETURN
      END IF
!       PIKUP DATA IS PRINTED OUT IN THE ORDER THAT IT IS STORED
!       AS DESIGNATED BY THE THIRD DIMENSION OF THE PIKUP ARRAY
!       PIKUP(I,SURF,1) IS PRINTED BEFORE PIKUP(I,SURF,2), WHERE HERE
!       I RUNS FROM 1 TO 6 FOR ALL THE DATA FOR ONE PIKUP
!
!       OUTPUT FORM IS:
!
!       SURFACE NUMBER,PIKUP TYPE,SURFACE NUMBER FROM WHICH DATA
!       IS PIKED UP,THE MULTIPLIER A,THE ADDITIVE CONSTANT B
!
!       FIRST DETERMINE IF THERE ARE PIKUPS ON A SURFACE
!
      IF(surf_pickup_count(SURF) == 0) THEN
!       NO PIKUPS
         WRITE(OUTLYNE,110) SURF
         CALL SHOWIT(0)
         RETURN
      END IF
!       THERE ARE PIKUPS
!       SWEEP THROUGH THE LIST AND PRINT ALL PIKUPS
!       PRESENT FOR A SURFACE
!
!       NOTE: GO TO 11 AND GO TO 21 ARE USED TO JUMP TO THE
!       BOTTOM OF THE
!       SEARCH LOOP. I CORNERED MYSELF INTO A (GO TO). SORRY
!       IF THAT MAKES THE CODE HARDER TO FOLLOW.
!
      IF(HEADIN) WRITE(OUTLYNE,2000)
      CALL SHOWIT(0)
      DO 10 I=1,PSIZ
         IF(PIKUP(1,SURF,I).NE.0.0D0) THEN
!       PRINT THE PIKUP
            IF(I.EQ.1) THEN
               TYPE='RD     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.2) THEN
               TYPE='CV     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.3) THEN
               TYPE='TH     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.32) THEN
               TYPE='THOAL  '
               JSURF=INT(PIKUP(2,SURF,I))
               KSURF=INT(PIKUP(3,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,202) SURF,TYPE,JSURF,KSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,202) SURF,TYPE,JSURF,KSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.34) THEN
               TYPE='PIVX   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.35) THEN
               TYPE='PIVY   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.36) THEN
               TYPE='PIVZ   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.4) THEN
               TYPE='CCK    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.5) THEN
               TYPE='AD     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.6) THEN
               TYPE='AE     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.7) THEN
               TYPE='AF     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.8) THEN
               TYPE='AG     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.9) THEN
               TYPE='CVTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.10)  THEN
               TYPE='RDTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.11) THEN
               TYPE='PRO    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.12) THEN
               TYPE='NPRO   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.37)  THEN
               TYPE='GDX    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.38)  THEN
               TYPE='GDY    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.39)  THEN
               TYPE='GDZ    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.13)  THEN
               TYPE='YD     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.14) THEN
               TYPE='XD     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.33) THEN
               TYPE='ZD     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.15) THEN
               TYPE='ALPHA  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.16) THEN
               TYPE='BETA   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.17) THEN
               TYPE='GAMMA  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.40) THEN
               TYPE='GALPHA '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.41) THEN
               TYPE='GBETA  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.42) THEN
               TYPE='GGAMMA '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.18) THEN
               TYPE='CLAP   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.19) THEN
               TYPE='COBS   '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.20) THEN
               TYPE='GLASS  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
               IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.44) THEN
               TYPE='COATING'
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
               IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.43) THEN
               TYPE='GRT    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
               IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.21) THEN
               TYPE='CCTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.22) THEN
               TYPE='ADTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.23) THEN
               TYPE='AETOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.24) THEN
               TYPE='AFTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.25) THEN
               TYPE='AGTOR  '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.27) THEN
               TYPE='AH     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.28) THEN
               TYPE='AI     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.29) THEN
               TYPE='AJ     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.30) THEN
               TYPE='AK     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.31) THEN
               TYPE='AL     '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
            IF(I.EQ.26) THEN
               TYPE='ACK    '
               JSURF=INT(PIKUP(2,SURF,I))
               IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
               ELSE
                  WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
               END IF
               CALL SHOWIT(0)
               GO TO 11
            END IF
         END IF
11       CONTINUE
10    CONTINUE
!       ALL DONE FOR THIS SURFACE, JUST RETURN
      RETURN
!
   ELSE
!*********************************************************************
!       SQ=1 AND ONLY ALLOWED WQ BY NOW IS "ALL"
!       HANDEL THE WHOLE LENS
      PIKCNT=0
!       PRINT HEADING DATA
!
!       SET THE PIKUP COUNTER. IT IS USED TO DETERMINE
!       THE CASE OF NO PIKUPS IN A LENS
      DO 16 SURF=0,INT(sys_last_surf())
         IF(surf_pickup_count(SURF) /= 0) THEN
            PIKCNT=PIKCNT+1
         ELSE
         END IF
16    CONTINUE
      IF(PIKCNT.EQ.0) THEN
         WRITE(OUTLYNE,100)
         CALL SHOWIT(0)
         RETURN
      ELSE
!       PROCEED WITH PRINTOUT
      END IF
      WRITE(OUTLYNE,1000)
      CALL SHOWIT(0)
      WRITE(OUTLYNE,1500)
      CALL SHOWIT(0)
      WRITE(OUTLYNE,2000)
      CALL SHOWIT(0)
      DO 17 SURF=0,INT(sys_last_surf())
!
!       CHECK FOR A PIKUP ON CURRENT SURFACE
         IF(surf_pickup_count(SURF) == 0) THEN
!       NO PIKUPS
!       GO TO NEXT SURFACE IN LOOP
            GO TO 17
         END IF
!       THERE ARE PIKUPS
!       SWEEP THROUGH THE LIST AND PRINT ALL PIKUPS
!       PRESENT FOR A SURFACE
         DO 20 I=1,PSIZ
            IF(PIKUP(1,SURF,I).NE.0.0D0) THEN
!       PRINT THE PIKUP
               IF(I.EQ.1) THEN
                  TYPE='RD     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.2) THEN
                  TYPE='CV     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.3) THEN
                  TYPE='TH     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.32) THEN
                  TYPE='THOAL  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  KSURF=INT(PIKUP(3,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,202) SURF,TYPE,JSURF,KSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,202) SURF,TYPE,JSURF,KSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.34) THEN
                  TYPE='PIVX   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.35) THEN
                  TYPE='PIVY   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.36) THEN
                  TYPE='PIVZ   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.4) THEN
                  TYPE='CCK    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.5) THEN
                  TYPE='AD     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.6) THEN
                  TYPE='AE     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.7) THEN
                  TYPE='AF     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.8) THEN
                  TYPE='AG     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.9) THEN
                  TYPE='CVTOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.11) THEN
                  TYPE='PRO    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.12) THEN
                  TYPE='NPRO   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.37)  THEN
                  TYPE='GDX    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.38)  THEN
                  TYPE='GDY    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.39)  THEN
                  TYPE='GDZ    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.13)  THEN
                  TYPE='YD     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.14) THEN
                  TYPE='XD     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.33) THEN
                  TYPE='ZD     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(4,SURF,I),PIKUP(5,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.15) THEN
                  TYPE='ALPHA  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF ,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.16) THEN
                  TYPE='BETA   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.17) THEN
                  TYPE='GAMMA  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.40) THEN
                  TYPE='GALPHA '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF ,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.41) THEN
                  TYPE='GBETA  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I)
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.42) THEN
                  TYPE='GGAMMA '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.18) THEN
                  TYPE='CLAP   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.19) THEN
                  TYPE='COBS   '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.20) THEN
                  TYPE='GLASS  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
                  IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.44) THEN
                  TYPE='COATING'
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
                  IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.43) THEN
                  TYPE='GRT    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,B10
                  IF(PIKUP(6,SURF,I).NE.0.0D0)WRITE(OUTLYNE,201) SURF,TYPE,JSURF,A10
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.21) THEN
                  TYPE='CCTOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.22) THEN
                  TYPE='ADTOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.23) THEN
                  TYPE='AETOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.24) THEN
                  TYPE='AFTOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  CALL SHOWIT(0)
                  GO TO 21
               END IF
               IF(I.EQ.25) THEN
                  TYPE='AGTOR  '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.27) THEN
                  TYPE='AH     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.28) THEN
                  TYPE='AI     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.29) THEN
                  TYPE='AJ     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.30) THEN
                  TYPE='AK     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.31) THEN
                  TYPE='AL     '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
               IF(I.EQ.26) THEN
                  TYPE='ACK    '
                  JSURF=INT(PIKUP(2,SURF,I))
                  IF(PIKUP(6,SURF,I).EQ.0.0D0) THEN
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),B10
                  ELSE
                     WRITE(OUTLYNE,200) SURF,TYPE,JSURF,PIKUP(3,SURF,I),PIKUP(4,SURF,I),A10
                  END IF
                  GO TO 21
               END IF
            END IF
21          CONTINUE
20       CONTINUE
!       LOOK AT NEXT SURFACE NOW
17    CONTINUE
   END IF
!
200 FORMAT(I3,3X,A7,1X,I3,3X,5X,3X,G12.5,3X,G12.5,1X,A10)
202 FORMAT(I3,3X,A7,1X,I3,4X,I3,4X,G12.5,3X,G12.5,1X,A10)
201 FORMAT(I3,3X,A7,1X,I3,3X,23X,3X,12X,1X,A10)
110 FORMAT('SURF',1X,I3,1X,':NO PIKUP DATA')
100 FORMAT('NO PIKUP DATA')
1000 FORMAT('PIKUP DATA')
2000 FORMAT('SURF',1X,'TYPE  ',4X,'J',6X,'K',8X,'A',14X,'B')
1500 FORMAT(1X)
   RETURN
END
