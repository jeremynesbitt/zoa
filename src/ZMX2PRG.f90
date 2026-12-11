
! Unsupported commands notes
! GFAC - related to apodization setting
! GFAC 0 0 - Uniform
! GFAC 0 1 - Gaussian
! GFAC 0 2 - Cosine cubed
! ROPD - reference for OPD
! ROPD 0 - Absolute
! ROPD 1 - Infinity
! ROPD 2 - Exit Pupil (recommended)
! ROPD 3 - Absolute 2
! PICB - Paraxial Rays
! PICB 0 - Consider Coordinate Breaks
! PICB 1 - Ignore Coordinate Breaks (recommended)
! GLRS - global coordinate reference surface
! MNUM - number of configurations and active one
! eg MNUM 2 1 - two configs 1 active


! SUB ZMX2PRG.FOR
SUBROUTINE ZMX2PRG
   USE GLOBALS
   use zoa_file_handler
   use kdp_data_types, only: RAYAIM_PARAX, RAYAIM_REAL
   use global_widgets, only : sysConfig
!
   use DATLEN
   use mod_system, only: sys_units
   use DATMAI
   use command_utils, only: is_command_query
   use mod_lens_data_manager, only: ldm
   use undo_manager, only: undo_reset_baseline
   use codeV_commands, only: resetToNewLensTemplate
   use zoa_ui_callbacks, only: notify_close_all_tabs
   use iso_fortran_env, only: real64
   use zmx_import, only: zmx_decode_file, zmx_read_lines, zmx_import_variables, &
   &   zmx_import_fields, zmx_import_wavelengths, zmx_import_aperture, &
   &   zmx_import_configs, zmx_report_skipped, zmx_import_merit
   use zoa_output, only: zoa_emit
   IMPLICIT NONE
!
   CHARACTER ZMXFILENAME*80,KDPFILENAME*80,ZMX_INPUT_STRING*1024 &
   &,SURFTYPE*8
!
   CHARACTER TEMPA*1024,TEMPB*1024,CVA*23,THA*23 &
   &,GLASSA*60,VALA*23,AA23*23,SUMSTRING*1024 &
   &,TEMPC*1024,BL1024*1024,TIL*1,TEMPER*1024,PREV*80 &
   &,FIELDTYPE*3,CLTYPE*1,COTYPE*1,TEMPCC*1024,TEMPCCC*1024

   CHARACTER OUTLYNE2*1024
   character(len=6) :: readformat
   character(len=1024) :: filePath, srcPath
   character(len=1024), allocatable :: zlines(:)
   character(len=:), allocatable :: varNotDone, allNotes
   integer :: nzl, nVar, nMeritIn, nMeritOut
   logical :: zok
!
   LOGICAL EXIS37,EXIS38,OPEN37,OPEN38,SEMI,ADD,OLDADD
!
   LOGICAL ZMXERROR
!     Enter lens input once: a real Zemax file has VERS before NAME, and a
!     second LENS inside lens input threw the rest of the file out at the
!     CMD level (every file with a VERS line imported nothing)
   LOGICAL LENSOPEN
!     MACFAIL off while translating: a lens-input error is reported but the
!     rest of the file still imports (with it on, MACFAL drops to CMD level
!     and every later line was rejected -- e.g. one zero SAY lost the lens)
   LOGICAL SAVEMACFAIL
!     Zemax OBNA (object NA) and FLOA (float by stop size): applied after the
!     lens is built, as the NAO / FLOAT commands -- they need the object
!     distance and the stop's clear aperture, which come later in the file
   LOGICAL HASNAO, HASFLOAT
   real(real64) PENDNAO
   CHARACTER(len=40) NAOSTR
!
   LOGICAL DOWV,DOWV2,CLAP1,CLAP2,CLDX,CLDY
!
   LOGICAL SURFIT,COBS1,COBS2,COBX,COBY
!
   INTEGER I,ZMXFILENAMELENGTH,KDPFILENAMELENGTH,N,NPERIOD,ALLOERR
!
   INTEGER J,K,L,NADD,II,IC,OLDNADD,STRINGEND,WDEXIS(1:100),M
!
   INTEGER NJ,J1,J2,IVALV,IWD(1:100),SURFER,FLDTYP,IPAR, SUB

   INTEGER :: RAIM(5)

   CHARACTER(len=1) :: IS(5)
!
   real(real64) CV,TH,VALV,WD(1:100),MAX,CL1,CL2,CL3,CL4,CL5

   real(real64) :: rayError
!
   real(real64) CO1,CO2,CO3,CO4,CO5,VPAR
   character(len=3) :: substr
!
   DIMENSION TEMPA(:),TEMPB(:),TEMPC(:)
!
   ALLOCATABLE :: TEMPA,TEMPB,TEMPC
!

   SUB = 256
   write(substr, "(I3)") SUB
   readformat = '(A' // substr // ')'
   SURFER=0
   LENSOPEN=.FALSE.
   HASNAO=.FALSE.
   HASFLOAT=.FALSE.
   PENDNAO=0.0D0
   GLASSA='AIR                        '
   SURFIT=.FALSE.
!
   TIL='?'
   CLTYPE='?'
   CLAP1=.FALSE.
   CLAP2=.FALSE.
   CLDX=.FALSE.
   CLDY=.FALSE.
   CL1=0.0D0
   CL2=0.0D0
   CL3=0.0D0
   CL4=0.0D0
   CL5=0.0D0
   COTYPE='?'
   COBS1=.FALSE.
   COBS2=.FALSE.
   COBX=.FALSE.
   COBY=.FALSE.
   CO1=0.0D0
   CO2=0.0D0
   CO3=0.0D0
   CO4=0.0D0
   CO5=0.0D0
!
!       THIS SUBROUTINE IS CALLED CONVERT A FILE FROM ZMX TO PROGRAM
!     LENS INPUT FORMAT
!
   AA23='                       '
   BL1024=AA//AA//AA//AA//AA//AA//AA//AA//AA//AA &
   &//AA//AA//AA//AA//AA//AA//AA//AA//AA//AA &
   &//AA//AA//AA//AA//AA//AA//AA//AA//AA//AA &
   &//AA//AA//AA//AA//AA//AA//AA//AA//AA//AA &
   &//AA//AA//AA//AA//AA//AA//AA//AA//AA//AA &
   &//AA//'    '
!
   IF(is_command_query()) THEN
      OUTLYNE='"ZMX2PRG" CONVERTS THE NAMED FILE (STRING INPUT)'
      CALL SHOWIT(1)
      OUTLYNE='FROM ZEMAX TO PROGRAM FORMAT'
      CALL SHOWIT(1)
      RETURN
   END IF
   IF(SN.EQ.1.OR.SQ.EQ.1) THEN
      CALL REPORT_ERROR_AND_FAIL(&
      & '"ZMX2PRG" TAKES NO NUMERIC OR QUALIFIER INPUT'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   IF(SST.EQ.0) THEN
      CALL REPORT_ERROR_AND_FAIL(&
      & '"ZMX2PRG" REQUIRES EXPLICIT STRING (FILE NAME) INPUT'//'\n'//&
      & 'RE-ENTER COMMAND', 1)
      RETURN
   END IF
   ZMXFILENAME=WS
   DO I=80,1,-1
      IF(ZMXFILENAME(I:I).NE.' ') THEN
         N=I
         GO TO 10
      END IF
   END DO
   CALL REPORT_ERROR_AND_FAIL('INVALID (ZERO LENGTH) ZEMAX FILE NAME'//'\n'//'NO ACTION TAKEN', 1)
   RETURN
10 CONTINUE
   ZMXFILENAMELENGTH=N
   EXIS37=.FALSE.
   ! the CODE V folder first, then the search path
   filePath = findDataFile('CodeV', ZMXFILENAME(1:N))
   IF(len_trim(filePath).EQ.0) filePath = trim(getCodeVDir())//getFileSep()//&
   &ZMXFILENAME(1:N)

   INQUIRE(FILE=trim(filePath),EXIST=EXIS37)

   IF(.NOT.EXIS37) THEN
      CALL REPORT_ERROR_AND_FAIL('NO ZEMAX INPUT FILE EXISTS TO READ'//'\n'//'NO ACTION TAKEN', 1)
      RETURN
   END IF

   call notify_close_all_tabs("You are about to open a new " //&
   &"lens system.  This will invalidate all plots.   " //&
   &"Press yes to close them.")

!     The lens is being replaced: run the shared newlens.zoa reset (DCON ALL,
!     DEL VIG, DEL APE SA, zoom reset, template lens) so the Zemax import
!     clears the same state the same way as LEN NEW and CV2PRG.  (Previously
!     ZMX2PRG performed no reset at all and inherited whatever per-lens state
!     the prior lens left behind.)
   call resetToNewLensTemplate()

!     FILES EXISTS, CREATE PROGRAM FILE NAME
   NPERIOD=9
   DO I=1,80
      IF(ZMXFILENAME(I:I).EQ.'.') THEN
         NPERIOD=I
         GO TO 20
      END IF
   END DO
20 CONTINUE
   IF(NPERIOD.GT.9) NPERIOD=9
   KDPFILENAME=ZMXFILENAME(1:NPERIOD)//'DAT'
   KDPFILENAMELENGTH=NPERIOD+4
!     OPEN THE ZMXFILENAME TO READ IT AS ASCII
!
   DEALLOCATE (TEMPA,TEMPB,TEMPC &
   &,STAT=ALLOERR)
   ALLOCATE (TEMPA(1:5000),TEMPB(1:5000),TEMPC(1:5000)&
   &,STAT=ALLOERR)
   TEMPA(1:5000)=BL1024
   TEMPB(1:5000)=BL1024
   TEMPC(1:5000)=BL1024
!
!     The line reader below takes 8-bit text with numbers of at most 23
!     characters: read a cleaned copy (UTF-16 decoded -- such a file used to
!     import nothing -- and long OpticStudio numbers shortened, which were
!     cut off: a curvature came in 1000 times too big)
   srcPath = filePath
   IF(zmx_decode_file(trim(srcPath), trim(writePath)//'zmx_import_decoded.zmx')) &
   &   filePath = trim(writePath)//'zmx_import_decoded.zmx'
!     CLOSE IT IF OPEN AND KEEP IT
   CALL CLOSE_FILE(37,1)
   CALL CLOSE_FILE(38,0)
   OPEN(UNIT=37,ACCESS='SEQUENTIAL',BLANK='NULL'&
   &,FORM='FORMATTED',FILE=trim(filePath)&
   &,STATUS='OLD')
   OPEN(UNIT=38,ACCESS='SEQUENTIAL',BLANK='NULL'&
   &,FORM='FORMATTED',FILE=trim(writePath)//'CONVERT.ERR'&
   &,STATUS='UNKNOWN')
   CALL CLOSE_FILE(38,0)
   OPEN(UNIT=38,ACCESS='SEQUENTIAL',BLANK='NULL'&
   &,FORM='FORMATTED',FILE=trim(writePath)//'CONVERT.ERR'&
   &,STATUS='UNKNOWN')
   SAVEMACFAIL=MACFAILURE
   MACFAILURE=.FALSE.
   II=1
   ADD=.FALSE.
   OLDADD=.FALSE.
   DO I=1,5000
!     READ A LINE OF THE FILE AS A 132 CHARACTER, CHARACTER
      ZMX_INPUT_STRING=BL1024
      READ(37,100,ERR=75,END=76) ZMX_INPUT_STRING(1:132)
      GO TO 77
76    ZMX_INPUT_STRING(1:132)='GO'
      GO TO 78
77    CONTINUE
!     IS THERE A CONTINUATION MARK AT THE END ?
!     REMEMBER IF ADD WAS ON LAST TIME
      OLDADD=ADD
      DO J=1024,1,-1
         ADD=.FALSE.
         IF(ZMX_INPUT_STRING(J:J).EQ.'&') THEN
!     YES
            ADD=.TRUE.
            NADD=J
            GO TO 11
         ELSE
         END IF
      END DO
11    CONTINUE
      IF(.NOT.ADD.AND..NOT.OLDADD) THEN
!     NOTHING TO ADD, WRITE A TEMPA VALUE
         TEMPA(II)(1:132)=ZMX_INPUT_STRING(1:132)
!     BLANK OUT ALL &
         DO J=1024,1,-1
            IF(TEMPA(II)(J:J).EQ.'&') TEMPA(II)(J:J)=' '
         END DO
         II=II+1
         ADD=.FALSE.
         OLDADD=.FALSE.
      END IF
!
      IF(ADD.AND..NOT.OLDADD) THEN
!     THEN WRITE AN INITIAL SUMSTRING AND GET ITS LENGTH
         SUMSTRING(1:1024)=ZMX_INPUT_STRING(1:1024)
         DO J=1024,1,-1
            IF(SUMSTRING(J:J).NE.' ') THEN
               STRINGEND=J
               GO TO 15
            END IF
         END DO
15       CONTINUE
      END IF
      IF(.NOT.ADD.AND.OLDADD) THEN
!     ADD, THEN WRITE A TEMPA VALUE
         IF(STRINGEND.LT.1024) THEN
            SUMSTRING(1:1024)=SUMSTRING(1:STRINGEND)//&
            &ZMX_INPUT_STRING(1:(1024-STRINGEND))
         END IF
!     GET THE NEW STRINGEND
         DO J=1024,1,-1
            IF(SUMSTRING(J:J).NE.' ') THEN
               STRINGEND=J
               GO TO 25
            END IF
         END DO
25       CONTINUE
         TEMPA(II)(1:1024)=SUMSTRING(1:1024)
!     BLANK OUT ALL &
         DO J=1024,1,-1
            IF(TEMPA(II)(J:J).EQ.'&') TEMPA(II)(J:J)=' '
         END DO
         II=II+1
         ADD=.FALSE.
         OLDADD=.FALSE.
      END IF
      IF(ADD.AND.OLDADD) THEN
!     ADD, TO MAKE A NEW SUMSTRING
         IF(STRINGEND.LT.1024) THEN
            SUMSTRING(1:1024)=SUMSTRING(1:STRINGEND)//&
            &ZMX_INPUT_STRING(1:(1024-STRINGEND))
         END IF
!     GET THE NEW STRINGEND
         DO J=1024,1,-1
            IF(SUMSTRING(J:J).NE.' ') THEN
               STRINGEND=J
               GO TO 30
            END IF
         END DO
30       CONTINUE
      END IF
   END DO
   GO TO 78
75 CONTINUE
   MACFAILURE=SAVEMACFAIL
   CALL REPORT_ERROR_AND_FAIL(&
   & 'ERROR READING ZEMAX INPUT FILE'//'\n'//&
   & 'NO FILE CONVERSION PERFORMED', 1)
   CALL CLOSE_FILE(37,1)
   CALL CLOSE_FILE(38,0)
   DEALLOCATE (TEMPA,TEMPB,TEMPC,STAT=ALLOERR)
   RETURN
78 CONTINUE
!     NOW REMOVE ALL VIRTUAL RETURNS (SEMI-COLONS) AND LOAD TEMPB
!     CYCLE THROUGH THE II-1 ENTRIES IN TEMPA
   K=1
   DO I=1,II-1
!     ARE THERE ANY SEMICOLONS
      L=1
      SEMI=.FALSE.
      DO J=1,1024
         IF(TEMPA(I)(J:J).EQ.';') SEMI=.TRUE.
      END DO
      IF(SEMI) THEN
!     MULTIPLE COMMANDS PER LINE
         DO J=1,1024
            IF(TEMPA(I)(J:J).EQ.';') THEN
               TEMPB(K)=TEMPA(I)(L:J-1)
               L=J+1
               K=K+1
            END IF
            IF(J.EQ.1024) THEN
               TEMPB(K)=TEMPA(I)(L:1024)
               K=K+1
               L=J+1
            END IF
         END DO
      ELSE
!     ONLY ONE INSTRUCTION ON THE LINE
         TEMPB(K)=TEMPA(I)
         K=K+1
      END IF
   END DO
!     NOW REMOVE ALL EVIL CHARACTERS AND LEADING BLANKS
   DO I=1,K-1
      DO J=1,1024
         IF(ICHAR(TEMPB(I)(J:J)).LT.32.OR.&
         &ICHAR(TEMPB(I)(J:J)).GT.126) TEMPB(I)(J:J)=' '
      END DO
      DO J=1,1024
         IF(TEMPB(I)(1:1).EQ.' ') TEMPB(I)(1:1024)=TEMPB(I)(2:1024)//' '
      END DO
   END DO
   L=1
   DO I=1,K-1
      IF(TEMPB(I)(1:20).NE.'                    ') THEN
         TEMPC(L)(1:1024)=TEMPB(I)(1:1024)
         L=L+1
      END IF
   END DO
   L=L-1
!
!     INSTRUCTION TRASNLATION
!
4000 FORMAT(' THE FOLLOWING ZEMAX DID NOT TRANSLATE:')
   WRITE(38,4000)
!******************************************************************************
!
   PREV=AA//AA//AA//AA
   DO I=1,L
      TEMPCC(1:1024)=TEMPC(I)(1:1024)
      TEMPCCC(1:1024)=TEMPC(I)(1:1024)
      IF(SURFTYPE.EQ.'EVENASPH') THEN
!     Zemax EVENASPH PARM n is the r**(2n) coefficient: PARM 1 = r**2 (KDP
!     ACK), PARM 2 = r**4 (AD), ... PARM 8 = r**16 (AJ).  (Was shifted one
!     order up, PARM 1 -> AD; unnoticed because PARM never parsed.)
2054     FORMAT('ACK,',D23.15)
2154     FORMAT('AD,',D23.15)
2055     FORMAT('AE,',D23.15)
2056     FORMAT('AF,',D23.15)
2057     FORMAT('AG,',D23.15)
2058     FORMAT('AH,',D23.15)
2059     FORMAT('AI,',D23.15)
2060     FORMAT('AJ,',D23.15)
         IF(TEMPCC(1:4).EQ.'PARM') THEN
            ZMXERROR=.FALSE.
            TEMPCC(1:1024)=TEMPC(I)(1:1024)
            CALL PARAMOUT(IPAR,VPAR,TEMPCC,ZMXERROR)
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
!     A zero term is no term (writing it would make the surface aspheric,
!     and ACK 0 warns on every curved surface)
            IF(VPAR.EQ.0.0D0) GO TO 8888
!
!     PROCEED PROCESSING THE PARAMETER INPUT WITH COORDBRK SURFACE
            IF(IPAR.EQ.1) THEN
               WRITE(OUTLYNE,2054) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.2) THEN
               WRITE(OUTLYNE,2154) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.3) THEN
               WRITE(OUTLYNE,2055) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.4) THEN
               WRITE(OUTLYNE,2056) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.5) THEN
               WRITE(OUTLYNE,2057) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.6) THEN
               WRITE(OUTLYNE,2058) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.7) THEN
               WRITE(OUTLYNE,2059) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.8) THEN
               WRITE(OUTLYNE,2060) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         ELSE
!     NOT PARM
         END IF
      END IF
      IF(SURFTYPE.EQ.'DGRATING') THEN
2091     FORMAT('GRT,',D23.15)
2092     FORMAT('GRO,',D23.15)
         IF(TEMPCC(1:4).EQ.'PARM') THEN
            ! PARM import for this surface type is not verified (sign and
            ! order conventions); PARAMOUT never parsed a PARM line before
            ! 2026-12-11, so these stay untranslated until they are checked
            ! (test/KNOWN_ISSUES.md "Zemax import fidelity")
            ZMXERROR=.TRUE.
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
!
!     PROCEED PROCESSING THE PARAMETER INPUT WITH COORDBRK SURFACE
            IF(IPAR.EQ.1) THEN
               IF(sys_units().EQ.1.0D0) VPAR=(1.0D-3/VPAR)/25.4D0
               IF(sys_units().EQ.2.0D0) VPAR=(1.0D-4/VPAR)
               IF(sys_units().EQ.3.0D0) VPAR=(1.0D-3/VPAR)
               IF(sys_units().EQ.4.0D0) VPAR=1.0D-6/VPAR
               WRITE(OUTLYNE,2091) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.2) THEN
               WRITE(OUTLYNE,2092) VPAR
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         ELSE
!     NOT PARM
         END IF
      END IF
!     TYPE STANDARD OR TYPE EVENASPH
      IF(TEMPC(I)(1:13).EQ.'TYPE STANDARD'.OR.&
      &TEMPC(I)(1:13).EQ.'TYPE EVENASPH') THEN
         IF(TEMPC(I)(1:13).EQ.'TYPE STANDARD') SURFTYPE='STANDARD'
         IF(TEMPC(I)(1:13).EQ.'TYPE EVENASPH') SURFTYPE='EVENASPH'
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     TYPE DIFFRACTION GRATING
      IF(TEMPC(I)(1:13).EQ.'TYPE DGRATING') THEN
         IF(TEMPC(I)(1:13).EQ.'TYPE DGRATING') SURFTYPE='DGRATING'
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     VERS
      IF(TEMPC(I)(1:4).EQ.'VERS') THEN
         IF(.NOT.LENSOPEN) CALL KDP_EXEC('LENS')
         LENSOPEN=.TRUE.
!     SET DEFAULT UNITS TO MM SINCE THAT IS HOW ZEMAX WAKES UP
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=BL1024(1:132)
         INPUT(1:132)='UNITS MM'
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     NAME
      IF(TEMPC(I)(1:4).EQ.'NAME') THEN
         ! Enter lens input here when there was no VERS line
         IF(.NOT.LENSOPEN) CALL PROCESKDP('LENS')
         LENSOPEN=.TRUE.
         ! (an empty NAME line: a bare LI is an error that ends lens input)
         IF(LEN_TRIM(TEMPC(I)(5:80)).GT.0) CALL KDP_EXEC('LI '//TEMPC(I)(5:80))
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
      IF(INDEX(TEMPC(I),'NOTE 1').GT.0) THEN
         INPUT = 'LIC '//TEMPC(I)(8:80)
         CALL PROCES
         GO TO 8888
      END IF
!     COMM
      IF(TEMPC(I)(1:4).EQ.'COMM') THEN
         INPUT='LBL'//TEMPC(I)(5:80)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     ENPD
      IF(TEMPC(I)(1:4).EQ.'ENPD') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2001) VALV/2.0D0
2001     FORMAT('SAY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
      IF(INDEX(TEMPC(I),'RAIM').GT.0) THEN
         ! Parse Ray aiming.  Looks like the format is
         ! REAL INT INT INT INT INT
         ! For Zoa, only the first INT is of interest (I think)
         ! 0 is no ray aiming, 1 is paraxial, 2 is real
         PRINT *, "String to Parse is ", TEMPC(I)(6:80)
3023     FORMAT(E6.1,A1,I1,A1,I1,A1,I1,A1,I1,A1,I1)
         READ(TEMPC(I)(6:80), 3023) rayError, IS(1), RAIM(1), IS(2),&
         &RAIM(2), IS(3), RAIM(3), IS(4), RAIM(4), IS(5), RAIM(5)
         PRINT *, "RayError is ", rayError
         PRINT *, "IS is ", IS
         PRINT *, "RAIM(1) is ", RAIM(1)
         PRINT *, "RAIM is ", RAIM

         select case (RAIM(1))

          case (0) ! Ray Aim off

          case (1) ! Paraxial
            PRINT *, "Paraxial Ray Aiming Set"
            call sysConfig%updateRayAimSelectionByCode(RAYAIM_PARAX)

          case (2) ! Real
            PRINT *, "Real Ray Aiming Set"
            call sysConfig%updateRayAimSelectionByCode(RAYAIM_REAL)

         end select

         GO TO 8888
      END IF
!     FLOA
      IF(TEMPC(I)(1:4).EQ.'FLOA') THEN
         HASFLOAT=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     OBNA
      IF(TEMPC(I)(1:4).EQ.'OBNA') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODCODEV(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
!        (was sent as 'NAO,', which the engine does not have -- the object NA
!        was silently dropped)
         HASNAO=.TRUE.
         PENDNAO=VALV
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     PWAV
      IF(TEMPC(I)(1:4).EQ.'PWAV') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATOIZMX(VALA,IVALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2003) IVALV
2003     FORMAT('CW,',I2)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     FTYP
      IF(TEMPC(I)(1:4).EQ.'FTYP') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATOIZMX(VALA,IVALV,ZMXERROR)
         FLDTYP=IVALV
!     0 = FIELD ANGLE
!     1 = OBJECT HT.
!     2 = PARAX IMAGE HT.
!     3 = REAL IMAGE HT.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     FIELDS: XFLN/YFLN (and the older XFLD/YFLD) are imported after the lens
!     is built, as YAN/YOB/YIM/YRI + weights + vignetting (zmx_import_fields).
!     The translator here only took the largest value, and its image-height
!     branch fired on every line after the field line (FIELDTYPE stayed set),
!     sending PYIM for each and wrecking lens input -- the import crashed.
      IF(TEMPC(I)(1:4).EQ.'XFLN'.OR.TEMPC(I)(1:4).EQ.'YFLN'.OR.&
      &TEMPC(I)(1:4).EQ.'XFLD'.OR.TEMPC(I)(1:4).EQ.'YFLD') THEN
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     WAVL
      IF(TEMPC(I)(1:4).EQ.'WAVL') THEN
!     BREAK OUT UP TO 10 NUMERIC WORDS AND RETURN THEM RIGHT ADJUSTED
!     IN THE ARRAY WD WITH 0/1 OCCUPANCY FLAGS IN ARRAY WDEXIS
!     THEN CONVERT THEM TO NUMERIC WORDS AND ISSUE THE WV AND WV2 COMMANDS
!     AS NEEDED.
!     STRIP OFF FOUR CHARACTERS
         TEMPC(I)(1:1024)=TEMPC(I)(5:1024)//'    '
!     STRIP LEADING BLANKS
         DO J=1,1024
            IF(TEMPC(I)(1:1).EQ.' ') TEMPC(I)(1:1024)=TEMPC(I)(2:1024)//' '
         END DO
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPC(I)(1:1024),10,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         DOWV=.FALSE.
         DOWV2=.FALSE.
         DO J=1,5
            IF(WDEXIS(J).NE.0) DOWV =.TRUE.
         END DO
         DO J=6,10
            IF(WDEXIS(J).NE.0) DOWV2 =.TRUE.
         END DO
         IF(DOWV) THEN
            WRITE(OUTLYNE,2008) WD(1),WD(2),WD(3)&
            &,WD(4),WD(5)
2008        FORMAT('WV,',D23.15,',',D23.15,',',D23.15,',',D23.15,','&
            &,D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
         END IF
         IF(DOWV2) THEN
            WRITE(OUTLYNE,2009) WD(6),WD(7),WD(8)&
            &,WD(9),WD(10)
2009        FORMAT('WV2,',D23.15,',',D23.15,',',D23.15,',',D23.15,','&
            &,D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
         END IF
         GO TO 8888
      END IF
!     WWGT
      IF(TEMPC(I)(1:4).EQ.'WWGT') THEN
!     BREAK OUT UP TO 10 NUMERIC WORDS AND RETURN THEM RIGHT ADJUSTED
!     IN THE ARRAY WD WITH 0/1 OCCUPANCY FLAGS IN ARRAY WDEXIS
!     THEN CONVERT THEM TO NUMERIC WORDS AND ISSUE THE SPTWT/SPTWT2 COMMANDS
!     AS NEEDED.
!     STRIP OFF WWGT
         TEMPC(I)(1:1024)=TEMPC(I)(5:1024)//'    '
!     STRIP LEADING BLANKS
         DO J=1,1024
            IF(TEMPC(I)(1:1).EQ.' ') TEMPC(I)(1:1024)=TEMPC(I)(2:1024)//' '
         END DO
         ZMXERROR=.FALSE.
!     Weights are reals (0.5, 1.44): was parsed as integers into IWD, then
!     WD -- left over from an earlier line -- was sent as the weights
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPC(I)(1:1024),10,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         DOWV=.FALSE.
         DOWV2=.FALSE.
         DO J=1,5
            IF(WDEXIS(J).NE.0) DOWV =.TRUE.
         END DO
         DO J=6,10
            IF(WDEXIS(J).NE.0) DOWV2 =.TRUE.
         END DO
         IF(DOWV) THEN
            WRITE(OUTLYNE,2010) WD(1),WD(2),WD(3),WD(4),WD(5)
2010        FORMAT('SPTWT,',D23.15,',',D23.15,',',D23.15,',',D23.15,','&
            &,D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
         END IF
         IF(DOWV2) THEN
            WRITE(OUTLYNE,2011) WD(6),WD(7),WD(8),WD(9),WD(10)
2011        FORMAT('SPTWT2,',D23.15,',',D23.15,',',D23.15,',',D23.15,','&
            &,D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
         END IF
         GO TO 8888
      END IF
!     STOP
      IF(TEMPC(I)(1:4).EQ.'STOP') THEN
                  CALL KDP_EXEC('ASTOP')
                  CALL KDP_EXEC('REFS')
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     UNIT
      IF(TEMPC(I)(1:4).EQ.'UNIT') THEN
!     Only the first word is the lens unit: OpticStudio writes
!     UNIT MM X W X CM MR CPMM (source, analysis ... units follow), and
!     matching 'CM' anywhere on the line imported every such lens in cm
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         SELECT CASE (TEMPER(1:INDEX(TEMPER,' ')-1))
         CASE ('MM')
            CALL KDP_EXEC('UNITS MM')
         CASE ('CM')
            CALL KDP_EXEC('UNITS CM')
         CASE ('IN')
            CALL KDP_EXEC('UNITS IN')
         CASE ('METER', 'M')
            CALL KDP_EXEC('UNITS M')
         CASE DEFAULT
            WRITE(38,4001) TEMPCC(1:78)
         END SELECT


         GO TO 8888
      END IF
!
!     PROCESS EACH LINE INTO A KDP COMMAND AND THEN DISPLAY IT
      IF(TEMPC(I)(1:4).EQ.'SURF') THEN
         IF(.NOT.SURFIT) THEN
            SURFIT=.TRUE.
            GO TO 8888
         END IF
!
!     WRITE CLAP DATA, COBS DATA, THEN GLASS DATA
!     CLAP DATA
         IF(CLTYPE.EQ.'C') THEN
            WRITE(OUTLYNE,2012) CL1,CL4,CL3,CL2
2012        FORMAT('CLAP,',D23.15,',',D23.15,',',D23.15,',',D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            CLTYPE='?'
            CLAP1=.FALSE.
            CLAP2=.FALSE.
            CLDX=.FALSE.
            CLDY=.FALSE.
            CL1=0.0D0
            CL2=0.0D0
            CL3=0.0D0
            CL4=0.0D0
            CL5=0.0D0
         END IF
         IF(CLTYPE.EQ.'R') THEN
            WRITE(OUTLYNE,2013) CL2,CL1,CL4,CL3
2013        FORMAT('CLAP RECT,',D23.15,',',D23.15,',',D23.15,',',D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            CLTYPE='?'
            CLAP1=.FALSE.
            CLAP2=.FALSE.
            CLDX=.FALSE.
            CLDY=.FALSE.
            CL1=0.0D0
            CL2=0.0D0
            CL3=0.0D0
            CL4=0.0D0
            CL5=0.0D0
         END IF
         IF(CLTYPE.EQ.'E') THEN
            WRITE(OUTLYNE,2014) CL2,CL1,CL4,CL3
2014        FORMAT('CLAP ELIP,',D23.15,',',D23.15,',',D23.15,',',D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            CLTYPE='?'
            CLAP1=.FALSE.
            CLAP2=.FALSE.
            CLDX=.FALSE.
            CLDY=.FALSE.
            CL1=0.0D0
            CL2=0.0D0
            CL3=0.0D0
            CL4=0.0D0
            CL5=0.0D0
         END IF
!     COBS DATA
         IF(COTYPE.EQ.'C') THEN
            WRITE(OUTLYNE,4012) CO1,CO4,CO3
4012        FORMAT('COBS,',D23.15,',',D23.15,',',D23.15,',,,')
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            COTYPE='?'
            COBS1=.FALSE.
            COBS2=.FALSE.
            COBX=.FALSE.
            COBY=.FALSE.
            CO1=0.0D0
            CO2=0.0D0
            CO3=0.0D0
            CO4=0.0D0
            CO5=0.0D0
         END IF
         IF(COTYPE.EQ.'R') THEN
            WRITE(OUTLYNE,4013) CO2,CO1,CO4,CO3
4013        FORMAT('COBS RECT,',D23.15,',',D23.15,',',D23.15,',',D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            COTYPE='?'
            COBS1=.FALSE.
            COBS2=.FALSE.
            COBX=.FALSE.
            COBY=.FALSE.
            CO1=0.0D0
            CO2=0.0D0
            CO3=0.0D0
            CO4=0.0D0
            CO5=0.0D0
         END IF
         IF(COTYPE.EQ.'E') THEN
            WRITE(OUTLYNE,4014) CO2,CO1,CO4,CO3
4014        FORMAT('COBS ELIP,',D23.15,',',D23.15,',',D23.15,',',D23.15)
            SAVE_KDP(1)=SAVEINPT(1)
            INPUT(1:132)=OUTLYNE(1:132)
            CALL PROCES
            REST_KDP(1)=RESTINPT(1)
            COTYPE='?'
            COBS1=.FALSE.
            COBS2=.FALSE.
            COBX=.FALSE.
            COBY=.FALSE.
            CO1=0.0D0
            CO2=0.0D0
            CO3=0.0D0
            CO4=0.0D0
            CO5=0.0D0
         END IF
!     GLASS DATA
         IF(GLASSA(1:3).EQ.'   ') GLASSA='AIR                        '
         WRITE(OUTLYNE,2016) GLASSA
2016     FORMAT(A60)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         SURFER=SURFER+1
         GLASSA='AIR                        '
         TEMPC(I)(1:1024)=BL1024(1:1024)
         TIL='?'
         GO TO 8888
      END IF
!
!     TILTS AND DECENTERS GO HERE
      IF(TEMPC(I)(1:13).EQ.'TYPE TILTSURF') THEN
         WRITE(OUTLYNE,2019)
2019     FORMAT('TILT DAR')
         SURFTYPE='TILTSURF'
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TIL='T'
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
      IF(TEMPC(I)(1:13).EQ.'TYPE COORDBRK') THEN
         SURFTYPE='COORDBRK'
         WRITE(OUTLYNE,2021)
2021     FORMAT('TILT')
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TIL='T'
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!
      IF(SURFTYPE.EQ.'COORDBRK') THEN
!
         IF(TEMPCC(1:4).EQ.'PARM') THEN
            ! PARM import for this surface type is not verified (sign and
            ! order conventions); PARAMOUT never parsed a PARM line before
            ! 2026-12-11, so these stay untranslated until they are checked
            ! (test/KNOWN_ISSUES.md "Zemax import fidelity")
            ZMXERROR=.TRUE.
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
!
!     PROCEED PROCESSING THE PARAMETER INPUT WITH COORDBRK SURFACE
            IF(IPAR.EQ.3) THEN
               WRITE(OUTLYNE,2023) -VPAR
2023           FORMAT('ALPHA,',D23.15)
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.4) THEN
               WRITE(OUTLYNE,2024) -VPAR
2024           FORMAT('BETA,',D23.15)
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.5) THEN
               WRITE(OUTLYNE,2025) VPAR
2025           FORMAT('GAMMA,',D23.15)
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.1) THEN
               WRITE(OUTLYNE,2026) VPAR
2026           FORMAT('XD,',D23.15)
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.2) THEN
               WRITE(OUTLYNE,2027) VPAR
2027           FORMAT('YD,',D23.15)
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         ELSE
!     NOT PARM
         END IF
      ELSE
!     NOT COORDBRK
      END IF
!
      IF(SURFTYPE.EQ.'TILTSURF') THEN
!
         IF(TEMPCC(1:4).EQ.'PARM') THEN
            ! PARM import for this surface type is not verified (sign and
            ! order conventions); PARAMOUT never parsed a PARM line before
            ! 2026-12-11, so these stay untranslated until they are checked
            ! (test/KNOWN_ISSUES.md "Zemax import fidelity")
            ZMXERROR=.TRUE.
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
!
!     PROCEED PROCESSING THE PARAMETER INPUT WITH COORDBRK SURFACE
            IF(IPAR.EQ.1) THEN
               WRITE(OUTLYNE,2024) -(180.0D0*DATAN(VPAR))/PII
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            IF(IPAR.EQ.2) THEN
               WRITE(OUTLYNE,2023) -(180.0D0*DATAN(VPAR))/PII
               SAVE_KDP(1)=SAVEINPT(1)
               INPUT(1:132)=OUTLYNE(1:132)
               CALL PROCES
               REST_KDP(1)=RESTINPT(1)
            END IF
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         ELSE
!     NOT PARM
         END IF
      ELSE
!     NOT TILTSURF
      END IF
!
!     TILTS AND DECENTERD DONE
!
!     THICKNESS DISZ
!
      IF(TEMPC(I)(1:4).EQ.'DISZ') THEN
         TEMPER=TEMPC(I)(6:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         IF(VALA(1:8).EQ.'INFINITY') THEN
            VALV=1.0D20
         ELSE
            CALL RIGHTJUST(VALA)
            ZMXERROR=.FALSE.
            CALL ATODZMX(VALA,VALV,ZMXERROR)
         END IF
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2030) VALV
2030     FORMAT('TH,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     THICKNESS DONE
!
!     CHIEF RAY THICKNESS SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'CHZH') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2040) VALV
2040     FORMAT('PCY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CHIEF RAY THICKNESS SOLVE DONE
!
!     MARGINAL RAY THICKNESS SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'MAZH') THEN
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPC(I)(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2038) WD(1)
2038     FORMAT('PY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     MARGINAL RAY THICKNESS SOLVE DONE
!
      IF(TEMPC(I)(1:4).EQ.'EDGE') THEN
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPC(I)(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,3038) WD(1)
3038     FORMAT('CAY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     EDGE THICKNESS SOLVE DONE
!
!
!
!     CHIEF RAY CURVATURE SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'CHIA') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2082) VALV
2082     FORMAT('PUCY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CHIEF RAY CURVATURE SOLVE DONE
!
!
!     MARGINAL RAY CURVATURE SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'MARA') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2080) VALV
2080     FORMAT('PUY,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!
!     CENTER OF CURVATURE SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'TOCO') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATOIZMX(VALA,IVALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2083) IVALV
2083     FORMAT('PUY,',I3)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CENTER OF CURVATURE SOLVE DONE
!
!     APLANATIC MARGINAL CURVATURE SOLVE
!
      IF(TEMPC(I)(1:4).EQ.'APLA') THEN
         WRITE(OUTLYNE,2081)
2081     FORMAT('APY')
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     MARGINAL RAY CURVATURE SOLVE DONE
!
!     CURVATURE CURV
!
      IF(TEMPC(I)(1:4).EQ.'CURV') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2042) VALV
2042     FORMAT('CV,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CURVATURE DONE
!
!     CURVATURE PIKUP
!
      IF(TEMPC(I)(1:4).EQ.'PCUP') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2086) INT(WD(1)),WD(2)
2086     FORMAT('PIKUP CV,',I3,',',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CURVATURE PIKUP DONE
!
!     CONIC PIKUP
!
      IF(TEMPC(I)(1:4).EQ.'PKUP') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2087) INT(WD(1)),WD(2)
2087     FORMAT('PIKUP CC,',I3,',',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CONIC PIKUP DONE
!
!     THICKNESS PIKUP
!
      IF(TEMPC(I)(1:4).EQ.'PZUP') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2088) INT(WD(1)),WD(2)
2088     FORMAT('PIKUP TH,',I3,',',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     THICKNESS PIKUP DONE
!
!     RADII RADI
!
      IF(TEMPC(I)(1:4).EQ.'RADI') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2084) VALV
2084     FORMAT('RD,',D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     RADII DONE
!
!     CONIC CONI
!
      IF(TEMPC(I)(1:4).EQ.'CONI') THEN
         TEMPER=TEMPC(I)(5:1024)
         CALL LEFTJUST(TEMPER)
         VALA=TEMPER(1:23)
         CALL RIGHTJUST(VALA)
         ZMXERROR=.FALSE.
         CALL ATODZMX(VALA,VALV,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         WRITE(OUTLYNE,2053) VALV
2053     FORMAT('CCK,'D23.15)
         SAVE_KDP(1)=SAVEINPT(1)
         INPUT(1:132)=OUTLYNE(1:132)
         CALL PROCES
         REST_KDP(1)=RESTINPT(1)
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CONIC DONE
!
!     DETERMINE GLASS TYPE
!
      IF(TEMPC(I)(1:4).EQ.'GLAS') THEN
         TEMPER=TEMPC(I)(5:1024)
!     REMOVE UP TO 10 LEADING BLANKS
         DO J=1,10
            IF(TEMPER(1:1).EQ.' ') TEMPER(1:1024)=TEMPER(2:1024)//' '
         END DO
!     FIND NEXT BLANK
         J=1
         DO WHILE(TEMPER(J:J).NE.' ')
            J=J+1
         END DO
         IF(TEMPER(1:3).EQ.'AIR') GLASSA='AIR                        '
         IF(TEMPER(1:4).EQ.'REFL') GLASSA='REFL                       '
         IF(TEMPER(1:6).EQ.'MIRROR') GLASSA='REFL                       '
         IF(TEMPER(1:3).NE.'AIR'.AND.TEMPER(1:4).NE.'REFL'.AND.&
         &TEMPER(1:6).NE.'MIRROR')&
         &GLASSA='GLAK '//TEMPER(1:J-1)
!     GLAS name mode pickup nd vd ...: mode 1 is a model glass, given by
!     nd and vd -- named like CV2PRG's (G + the 6-digit glass code).  Was
!     looked up by name in the catalogs and, not found, left at index 1.0
!     (42% of the .zmx files surveyed use one).
         block
            integer :: gmode, gpick, gios
            real(real64) :: gnd, gvd
            character(len=24) :: gnds, gvds, gcode
            read(TEMPER(J:), *, iostat=gios) gmode, gpick, gnd, gvd
            if (gios == 0 .and. gmode == 1 .and. gnd > 1.0d0 .and. gvd > 0.0d0) then
               write(gcode, '(I3.3,I3.3)') nint((gnd-1.0d0)*1000.0d0), nint(gvd*10.0d0)
               write(gnds, '(G0.10)') gnd
               write(gvds, '(G0.10)') gvd
               GLASSA='MODEL G'//trim(gcode)//','//trim(adjustl(gnds))//','//trim(adjustl(gvds))
            end if
         end block
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      ELSE
!     NOT GLAS
      END IF
!     GLASSA DETERMINED
!
!     CIRCULAR CLAP DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'CLAP') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         CLTYPE='C'
         CL1=WD(2)
         CL2=WD(2)
         CLAP1=.TRUE.
         CLAP2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CIRCULAR CLAP DIMENSIONS DONE
!
!     CIRCULAR DIAM DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'DIAM') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),3,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         CLTYPE='C'
         CL1=WD(1)
         CL2=WD(1)
         CLAP1=.TRUE.
         CLAP2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CIRCULAR CLAP DIMENSIONS DONE
!
!     ELLIPTICAL CLAP DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'ELAP') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         CLTYPE='E'
         CL1=WD(2)
         CL2=WD(1)
         CLAP1=.TRUE.
         CLAP2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     ELIPTICAL CLAP DIMENSIONS DONE
!
!     RECTANGULAR CLAP DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'SQAP') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         CLTYPE='R'
         CL1=WD(2)
         CL2=WD(1)
         CLAP1=.TRUE.
         CLAP2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     RECTANGULAR CLAP DIMENSIONS DONE
!
!     APERTURE DECENTERS
!
      IF(PREV(1:4).EQ.'CLAP'.OR.&
      &PREV(1:4).EQ.'ELAP'.OR.&
      &PREV(1:4).EQ.'SQAP') THEN
         IF(TEMPC(I)(1:4).EQ.'OBDC') THEN
!     PROCEED
            TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
            ZMXERROR=.FALSE.
            CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
            CLDX=.TRUE.
            CLDY=.TRUE.
            CL3=WD(2)
            CL4=WD(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         END IF
      END IF
!
!     COBS DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'OBSC') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         COTYPE='C'
         CO1=WD(2)
         CO2=WD(2)
         COBS1=.TRUE.
         COBS2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     CIRCULAR COBS DIMENSIONS DONE
!
!     ELLIPTICAL CLAP DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'ELOB') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         COTYPE='E'
         CO1=WD(2)
         CO2=WD(1)
         COBS1=.TRUE.
         COBS2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     ELIPTICAL COBS DIMENSIONS DONE
!
!     RECTANGULAR COBS DIMENSIONS
!
      IF(TEMPC(I)(1:4).EQ.'SQOB') THEN
!     PROCEED
         TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
         ZMXERROR=.FALSE.
         CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
         IF(ZMXERROR) THEN
            WRITE(38,4001) TEMPCC(1:78)
            GO TO 8888
         END IF
         COTYPE='R'
         CO1=WD(2)
         CO2=WD(1)
         COBS1=.TRUE.
         COBS2=.TRUE.
         TEMPC(I)(1:1024)=BL1024(1:1024)
         GO TO 8888
      END IF
!     RECTANGULAR COBS DIMENSIONS DONE
!
!     OBSCURATION DECENTERS
!
      IF(PREV.EQ.'OBSC'.OR.&
      &PREV(1:4).EQ.'ELOB'.OR.&
      &PREV(1:4).EQ.'SQOB') THEN
         IF(TEMPC(I)(1:4).EQ.'OBDC') THEN
!     PROCEED
            TEMPER=TEMPC(I)(5:1024)
!     PROCESS MULTI ENTRY
            ZMXERROR=.FALSE.
            CALL DMULTIPROCESS(WD,WDEXIS,TEMPER(1:1024),2,ZMXERROR)
            IF(ZMXERROR) THEN
               WRITE(38,4001) TEMPCC(1:78)
               GO TO 8888
            END IF
            COBX=.TRUE.
            COBY=.TRUE.
            CO3=WD(2)
            CO4=WD(1)
            TEMPC(I)(1:1024)=BL1024(1:1024)
            GO TO 8888
         END IF
      END IF
!
      IF(TEMPC(I)(1:2).EQ.'GO') THEN
         TEMPC(I)(1:1024)=BL1024(1:1024)
      END IF
!     IF WE ARE HERE, THE COMMAND DID NOT TRANSLATE
      IF(TEMPC(I)(1:75).NE.BL1024(1:78)) THEN
         WRITE(38,4001) TEMPCC(1:78)
      END IF
4001  FORMAT(' ',A78)
!     DO NEXT LINE IN THE ZEMAX FILE
8888  CONTINUE
      PREV(1:80)=TEMPCCC(1:80)
   END DO
   IF(GLASSA(1:3).EQ.'   ') GLASSA='AIR                        '
   WRITE(OUTLYNE,2016) GLASSA

   CALL KDP_EXEC(OUTLYNE(1:132))

   SURFER=SURFER+1
!     Refresh the typed surface store from the fully imported ALENS BEFORE the
!     finalizing EOS: the YZ paraxial trace/solve at EOS reads ldm%surfaces
!     geometry, and without this it runs on the PREVIOUS lens's surfaces
!     (same stale-store fix as CV2PRG).
   call ldm%load_surfaces_from_alens()
   WRITE(OUTLYNE,2089)
2089 FORMAT('EOS')
   CALL KDP_EXEC(OUTLYNE(1:132))
   MACFAILURE=SAVEMACFAIL
   CALL CLOSE_FILE(37,1)
   CALL CLOSE_FILE(38,1)
   DEALLOCATE (TEMPA,TEMPB,TEMPC,STAT=ALLOERR)
!     Importing a Zemax file replaces the lens: rebuild the typed store and
!     reset the undo history with the imported lens as the new baseline.
   call ldm%load_surfaces_from_alens()
!     The aperture definitions that need the finished lens.
   IF(HASNAO) THEN
      WRITE(NAOSTR,'(G0)') PENDNAO
      CALL PROCESKDP('NAO '//TRIM(NAOSTR))
   END IF
   IF(HASFLOAT) CALL PROCESKDP('FLOAT')
!     What needs the finished lens: fields, wavelengths (newer WAVM form),
!     F/#, variables, then the configurations (ZOO materializes each one on
!     top of the base lens); then one console line of what did not import.
   call zmx_read_lines(trim(srcPath), zlines, nzl, zok)
   IF(zok) THEN
      allNotes = ''
      call zmx_import_fields(zlines, nzl, varNotDone)
      call addNote(varNotDone)
      call zmx_import_wavelengths(zlines, nzl, varNotDone)
      call addNote(varNotDone)
      call zmx_import_aperture(zlines, nzl)
      call zmx_import_variables(zlines, nzl, nVar, varNotDone)
      IF(len(varNotDone).GT.0) call addNote('variables '//varNotDone)
      IF(nVar.GT.0) THEN
         WRITE(NAOSTR,'(I0)') nVar
         call zoa_emit('ZMX2PRG: '//trim(NAOSTR)//' variables imported', 'black')
      END IF
      call zmx_import_configs(zlines, nzl, varNotDone)
      call addNote(varNotDone)
!     The merit function, last: it refers to the fields, wavelengths and
!     configurations set above
      call zmx_import_merit(zlines, nzl, nMeritIn, nMeritOut, varNotDone)
      IF(nMeritIn.GT.0) THEN
         WRITE(NAOSTR,'(I0," of ",I0)') nMeritOut, nMeritIn
         call zoa_emit('ZMX2PRG: merit function: '//trim(NAOSTR)//' rows imported', 'black')
      END IF
      IF(len(varNotDone).GT.0) call addNote('merit rows '//varNotDone)
      call zmx_report_skipped(trim(writePath)//'CONVERT.ERR', zlines, nzl, allNotes)
   END IF
   call undo_reset_baseline()
   RETURN
100 FORMAT(A132)
contains
   subroutine addNote(t)
      character(len=*), intent(in) :: t
      if (len_trim(t) == 0) return
      if (len(allNotes) > 0) then
         allNotes = allNotes//'; '//t
      else
         allNotes = t
      end if
   end subroutine addNote
END

