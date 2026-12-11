! Zemax .zmx import, the parts the legacy line translator (ZMX2PRG) does not
! do.  ZMX2PRG builds the lens; afterwards it hands the same file here, and
! these routines add what needs the finished lens -- issued as user-level
! commands through PROCESKDP, so an import is the same as typing them:
!
!   * zmx_decode_file     the copy the legacy reader takes: UTF-16 (how
!                         OpticStudio saves .zmx) decoded to 8-bit text, and
!                         numbers too long for its 23-character fields shortened.
!   * zmx_import_fields   the field points, weights and vignetting (the
!                         legacy translator only took the largest field)
!   * zmx_import_wavelengths  newer files' WAVM lines (the translator reads WAVL)
!   * zmx_import_aperture image-space F/# (FNUM)
!   * zmx_import_configs  the multi-configuration editor (MNUM + rows) -> ZOO
!   * zmx_import_merit    the Merit Function Editor rows -> a TAR block (D1-D3
!                         of the Zemax merit-import plan; see the routine)
!   * zmx_report_skipped  one summary of what did not import (the translator's
!                         CONVERT.ERR plus the notes above), on the console
!   * zmx_import_variables  CURV v 1 / VDSZ / VCON / VPAR n -> CCY / THC / KC /
!                         asphere variable codes (CODE V code 0 = variable).
!
! Every .zmx item this module handles is either translated or reported as not
! translated: nothing is dropped silently.
module zmx_import
  use iso_fortran_env, only: real64
  implicit none
  private
  external :: PROCESKDP
  public :: zmx_decode_file, zmx_read_lines, zmx_import_variables, zmx_import_fields, &
            zmx_import_wavelengths, zmx_import_aperture, zmx_import_configs, &
            zmx_report_skipped, zmx_import_merit

  integer, parameter :: LINE_LEN = 1024

contains

  ! Read a .zmx file as text lines, decoding UTF-16 (with or without a byte
  ! order mark) to 8-bit text.  A character outside ASCII becomes '?'.
  subroutine zmx_read_lines(path, lines, n, ok, wasUtf16)
    character(len=*), intent(in) :: path
    character(len=LINE_LEN), allocatable, intent(out) :: lines(:)
    integer, intent(out) :: n
    logical, intent(out) :: ok
    logical, intent(out), optional :: wasUtf16
    character(len=:), allocatable :: raw, txt
    integer :: u, ios, sz, i, k, m, start
    integer :: lo, hi, code
    logical :: utf16, bigEndian

    ok = .false.
    n = 0
    allocate(lines(0))
    if (present(wasUtf16)) wasUtf16 = .false.
    open(newunit=u, file=path, access='stream', form='unformatted', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) return
    inquire(unit=u, size=sz)
    if (sz <= 0) then
      close(u)
      ok = .true.
      return
    end if
    allocate(character(len=sz) :: raw)
    read(u, iostat=ios) raw
    close(u)
    if (ios /= 0) return

    ! UTF-16: a byte order mark, or (no mark) a zero in every other byte of
    ! the first characters
    utf16 = .false.
    bigEndian = .false.
    start = 1
    if (sz >= 2) then
      if (ichar(raw(1:1)) == 255 .and. ichar(raw(2:2)) == 254) then
        utf16 = .true.; start = 3
      else if (ichar(raw(1:1)) == 254 .and. ichar(raw(2:2)) == 255) then
        utf16 = .true.; bigEndian = .true.; start = 3
      else if (sz >= 4) then
        if (ichar(raw(2:2)) == 0 .and. ichar(raw(4:4)) == 0 .and. ichar(raw(1:1)) /= 0) then
          utf16 = .true.
        else if (ichar(raw(1:1)) == 0 .and. ichar(raw(3:3)) == 0 .and. ichar(raw(2:2)) /= 0) then
          utf16 = .true.; bigEndian = .true.
        end if
      end if
    end if
    if (present(wasUtf16)) wasUtf16 = utf16

    if (utf16) then
      allocate(character(len=(sz - start + 1)/2) :: txt)
      k = 0
      i = start
      do while (i + 1 <= sz)
        if (bigEndian) then
          hi = ichar(raw(i:i)); lo = ichar(raw(i+1:i+1))
        else
          lo = ichar(raw(i:i)); hi = ichar(raw(i+1:i+1))
        end if
        code = hi*256 + lo
        k = k + 1
        if (code < 128) then
          txt(k:k) = achar(code)
        else
          txt(k:k) = '?'
        end if
        i = i + 2
      end do
      txt = txt(1:k)
    else
      ! UTF-8 BOM
      if (sz >= 3) then
        if (ichar(raw(1:1)) == 239 .and. ichar(raw(2:2)) == 187 .and. ichar(raw(3:3)) == 191) then
          raw = raw(4:)
        end if
      end if
      txt = raw
    end if

    ! split on LF; drop CR
    m = 0
    do i = 1, len(txt)
      if (txt(i:i) == achar(10)) m = m + 1
    end do
    deallocate(lines)
    allocate(lines(m + 1))
    lines = ''
    n = 1
    k = 0
    do i = 1, len(txt)
      select case (iachar(txt(i:i)))
      case (10)
        n = n + 1
        k = 0
      case (13)
        cycle
      case default
        k = k + 1
        if (k <= LINE_LEN) lines(n)(k:k) = txt(i:i)
      end select
    end do
    if (len_trim(lines(n)) == 0) n = n - 1
    ok = .true.
  end subroutine zmx_read_lines

  ! Write the 8-bit copy the legacy line translator reads (ZMX2PRG): UTF-16
  ! decoded, and every number longer than its 23-character value fields
  ! rewritten in a compact form with full double precision (OpticStudio
  ! writes 3.126970682051152285E-03 -- 24 characters, which the legacy
  ! fields cut to 3.126970682051152285E-0, a curvature 1000 times too big).
  ! Returns .false. when the file cannot be read.
  logical function zmx_decode_file(path, outPath) result(written)
    character(len=*), intent(in) :: path, outPath
    character(len=LINE_LEN), allocatable :: lines(:)
    integer :: n, i, u, ios
    logical :: ok

    written = .false.
    call zmx_read_lines(path, lines, n, ok)
    if (.not. ok) return
    open(newunit=u, file=outPath, status='replace', action='write', iostat=ios)
    if (ios /= 0) return
    do i = 1, n
      write(u, '(A)') trim(shortenNumbers(lines(i)))
    end do
    close(u)
    written = .true.
  end function zmx_decode_file

  ! Each unquoted token longer than 22 characters that reads as a number is
  ! rewritten as ES23.16E2: 17 significant digits (exact for a double) in at
  ! most 23 characters with the sign.
  function shortenNumbers(line) result(out)
    character(len=*), intent(in) :: line
    character(len=LINE_LEN) :: out
    character(len=32) :: num
    integer :: i, j, k, ios
    logical :: inQuote
    real(real64) :: v

    out = ''
    k = 0
    i = 1
    inQuote = .false.
    do while (i <= len_trim(line))
      if (line(i:i) == '"') then
        inQuote = .not. inQuote
        call put(line(i:i)); i = i + 1
        cycle
      end if
      if (inQuote .or. line(i:i) == ' ') then
        call put(line(i:i)); i = i + 1
        cycle
      end if
      j = i
      do while (j < len_trim(line))
        if (line(j+1:j+1) == ' ' .or. line(j+1:j+1) == '"') exit
        j = j + 1
      end do
      if (j - i + 1 > 22) then
        read(line(i:j), *, iostat=ios) v
        if (ios == 0 .and. scan(line(i:j), '0123456789') > 0 .and. &
            verify(line(i:j), '0123456789+-.EeDd') == 0) then
          if (v /= 0.0_real64 .and. (abs(v) >= 1.0e99_real64 .or. abs(v) < 1.0e-99_real64)) then
            write(num, '(ES23.15E3)') v
          else
            write(num, '(ES23.16E2)') v
          end if
          call put(trim(adjustl(num)))
        else
          call put(line(i:j))
        end if
      else
        call put(line(i:j))
      end if
      i = j + 1
    end do

  contains

    subroutine put(s)
      character(len=*), intent(in) :: s
      if (k + len(s) <= LINE_LEN) out(k+1:k+len(s)) = s
      k = k + len(s)
    end subroutine

  end function shortenNumbers

  ! Variables: CURV <value> 1 (curvature), a VDSZ line (thickness), a VCON
  ! line (conic), VPAR n (parameter n) -- each in its SURF block.  Issued as
  ! the CODE V variable-code commands, after the lens exists.  nVar is the
  ! number set; the ones with no Zoa equivalent are listed in notDone.
  subroutine zmx_import_variables(lines, n, nVar, notDone)
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    integer, intent(out) :: nVar
    character(len=:), allocatable, intent(out) :: notDone
    character(len=*), parameter :: ASPH_CODES(2:8) = &
      [character(len=2) :: 'AC', 'BC', 'CC', 'DC', 'EC', 'FC', 'GC']
    character(len=LINE_LEN) :: t
    character(len=16) :: typ
    character(len=32) :: w(4)
    integer :: i, surf, ios, ip, flag
    real(real64) :: v

    nVar = 0
    notDone = ''
    surf = -1
    typ = 'STANDARD'
    do i = 1, n
      t = adjustl(lines(i))
      w = ''
      read(t, *, iostat=ios) w
      select case (trim(w(1)))
      case ('SURF')
        read(w(2), *, iostat=ios) surf
        if (ios /= 0) surf = -1
        typ = 'STANDARD'
      case ('TYPE')
        typ = w(2)
      case ('CURV')
        read(t(5:), *, iostat=ios) v, flag
        if (ios == 0 .and. flag == 1 .and. surf >= 0) call setVar('CCY', surf)
      case ('VDSZ')
        if (surf >= 0) call setVar('THC', surf)
      case ('VCON')
        if (surf >= 0) call setVar('KC', surf)
      case ('VPAR')
        read(w(2), *, iostat=ios) ip
        if (ios /= 0 .or. surf < 0) cycle
        if (trim(typ) == 'EVENASPH' .and. ip >= 2 .and. ip <= 8) then
          call setVar(ASPH_CODES(ip), surf)
        else
          call note('S'//itoa(surf)//' '//trim(typ)//' parameter '//itoa(ip))
        end if
      end select
    end do

  contains

    subroutine setVar(code, k)
      character(len=*), intent(in) :: code
      integer, intent(in) :: k
      call PROCESKDP(trim(code)//' S'//itoa(k)//' 0')
      nVar = nVar + 1
    end subroutine

    subroutine note(s)
      character(len=*), intent(in) :: s
      if (len(notDone) > 0) then
        notDone = notDone//'; '//s
      else
        notDone = s
      end if
    end subroutine

  end subroutine zmx_import_variables


  ! Fields: FTYP <type> <?> <number of fields> ..., XFLN/YFLN (newer files pad
  ! them to 12 entries, so the count comes from FTYP; old two-value FTYP lines
  ! list just the fields), FWGN weights, and vignetting as Zemax decenter and
  ! compression VDXN/VDYN/VCXN/VCYN, which are CODE V's VUY = VCY - VDY,
  ! VLY = VCY + VDY (X likewise).  Issued as YAN/YOB/YIM/YRI + XAN/..., WTF,
  ! VUY/VLY/VUX/VLX.
  subroutine zmx_import_fields(lines, n, notDone)
    use mod_kdp_api, only: kdp_silent_begin, kdp_silent_end
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    character(len=:), allocatable, intent(out) :: notDone
    integer, parameter :: MXF = 25
    real(real64) :: xf(MXF), yf(MXF), wf(MXF), vdx(MXF), vdy(MXF), vcx(MXF), vcy(MXF), van(MXF)
    integer :: nx, ny, nw, nvdx, nvdy, nvcx, nvcy, nvan, nf, ftype, i, ios
    integer :: nxOld, nyOld, nwOld
    integer :: ftv(8), nft
    character(len=LINE_LEN) :: t
    character(len=4) :: key
    character(len=3) :: xc, yc
    logical :: haveFtyp

    notDone = ''
    xf = 0; yf = 0; wf = 1; vdx = 0; vdy = 0; vcx = 0; vcy = 0; van = 0
    nx = 0; ny = 0; nw = 0; nvdx = 0; nvdy = 0; nvcx = 0; nvcy = 0; nvan = 0
    nxOld = 0; nyOld = 0; nwOld = 0
    haveFtyp = .false.
    ftype = 0
    nft = 0
    do i = 1, n
      t = adjustl(lines(i))
      key = t(1:4)
      if (t(5:5) /= ' ') cycle
      select case (key)
      case ('FTYP')
        call readInts(t(5:), ftv, nft)
        if (nft >= 1) then
          ftype = ftv(1); haveFtyp = .true.
        end if
      case ('XFLN'); call readReals(t(5:), xf, nx)
      case ('YFLN'); call readReals(t(5:), yf, ny)
      case ('FWGN'); call readReals(t(5:), wf, nw)
      ! older files: XFLD/YFLD/FWGT (just the fields), used when no ...N line
      case ('XFLD'); if (nx == 0) call readReals(t(5:), xf, nxOld)
      case ('YFLD'); if (ny == 0) call readReals(t(5:), yf, nyOld)
      case ('FWGT'); if (nw == 0) call readReals(t(5:), wf, nwOld)
      case ('VDXN'); call readReals(t(5:), vdx, nvdx)
      case ('VDYN'); call readReals(t(5:), vdy, nvdy)
      case ('VCXN'); call readReals(t(5:), vcx, nvcx)
      case ('VCYN'); call readReals(t(5:), vcy, nvcy)
      case ('VANN'); call readReals(t(5:), van, nvan)
      end select
    end do
    ! a ...N line read after an older ...D line wins (it set nx/ny/nw)
    if (ny == 0) ny = nyOld
    if (nx == 0) nx = nxOld
    if (nw == 0) nw = nwOld
    if (ny == 0) return
    if (nft >= 3) then
      nf = min(ftv(3), MXF)
    else
      nf = max(nx, ny)
    end if
    if (nf < 1) return
    if (nf > 10) then
      call note(itoa(nf)//' fields: only the first 10 imported (the most Zoa holds)')
      nf = 10
    end if

    select case (ftype)
    case (0); xc = 'XAN'; yc = 'YAN'
    case (1); xc = 'XOB'; yc = 'YOB'
    case (2); xc = 'XIM'; yc = 'YIM'
    case (3); xc = 'XRI'; yc = 'YRI'
    case default
      call note('field type '//itoa(ftype)//' (FTYP) has no CODE V equivalent; fields not imported')
      return
    end select

    ! (YAN/XAN and kin print a blank line each: keep the import quiet)
    call kdp_silent_begin()
    call PROCESKDP(yc//list(yf, nf))
    call PROCESKDP(xc//list(xf, nf))
    call kdp_silent_end()
    if (nw > 0 .and. any(wf(1:nf) /= 1.0_real64)) call PROCESKDP('WTF'//list(wf, nf))
    if (any(vdy(1:nf) /= 0) .or. any(vcy(1:nf) /= 0)) then
      call PROCESKDP('VUY'//list(vcy - vdy, nf))
      call PROCESKDP('VLY'//list(vcy + vdy, nf))
    end if
    if (any(vdx(1:nf) /= 0) .or. any(vcx(1:nf) /= 0)) then
      call PROCESKDP('VUX'//list(vcx - vdx, nf))
      call PROCESKDP('VLX'//list(vcx + vdx, nf))
    end if
    if (any(van(1:nf) /= 0)) call note('vignetting angle VANN (rotated vignetting) not imported')

  contains

    subroutine note(s)
      character(len=*), intent(in) :: s
      if (len(notDone) > 0) then
        notDone = notDone//'; '//s
      else
        notDone = s
      end if
    end subroutine

    function list(v, m) result(s)
      real(real64), intent(in) :: v(:)
      integer, intent(in) :: m
      character(len=:), allocatable :: s
      character(len=32) :: b
      integer :: k
      s = ''
      do k = 1, m
        write(b, '(G0.17)') v(k)
        s = s//' '//trim(adjustl(b))
      end do
    end function

  end subroutine zmx_import_fields

  ! Newer files: WAVM i wavelength(um) weight for 24 slots, the number in use
  ! from FTYP's 4th value (the translator handles the older WAVL/WWGT).
  ! Issued as WL (nm), WTW, REF (PWAV).
  subroutine zmx_import_wavelengths(lines, n, notDone)
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    character(len=:), allocatable, intent(out) :: notDone
    real(real64) :: wl(30), wt(30), r(4)
    integer :: i, m, k, nw, ftv(8), nft, pwav
    character(len=LINE_LEN) :: t

    notDone = ''
    wl = 0; wt = 1; nw = 0; nft = 0; pwav = 0
    do i = 1, n
      t = adjustl(lines(i))
      if (t(5:5) /= ' ') cycle
      select case (t(1:4))
      case ('FTYP')
        call readInts(t(5:), ftv, nft)
      case ('PWAV')
        call readReals(t(5:), r, m)
        if (m >= 1) pwav = nint(r(1))
      case ('WAVM')
        call readReals(t(5:), r, m)
        if (m >= 2) then
          k = nint(r(1))
          if (k >= 1 .and. k <= 30) then
            wl(k) = r(2)
            if (m >= 3) wt(k) = r(3)
            nw = max(nw, k)
          end if
        end if
      end select
    end do
    if (nw == 0) return
    if (nft >= 4) nw = min(nw, ftv(4))
    if (nw > 10) then
      notDone = itoa(nw)//' wavelengths: only the first 10 imported (the most Zoa holds)'
      nw = 10
    end if
    call PROCESKDP('WL'//numList(wl*1000.0_real64, nw))
    if (any(wt(1:nw) /= 1.0_real64)) call PROCESKDP('WTW'//numList(wt, nw))
    if (pwav >= 1 .and. pwav <= nw) call PROCESKDP('REF '//itoa(pwav))
  end subroutine zmx_import_wavelengths

  ! FNUM f: image-space F/# (the translator handles ENPD, OBNA, FLOA)
  subroutine zmx_import_aperture(lines, n)
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    real(real64) :: r(2)
    integer :: i, m
    character(len=LINE_LEN) :: t
    do i = 1, n
      t = adjustl(lines(i))
      if (t(1:5) /= 'FNUM ') cycle
      call readReals(t(5:), r, m)
      if (m >= 1) then
        if (r(1) > 0.0_real64) call PROCESKDP('FNO'//numList(r, 1))
      end if
    end do
  end subroutine zmx_import_aperture

  ! The multi-configuration editor: MNUM n [active], then rows
  !   OP param config value [solve ...]
  ! to the end of the file (or CSUM/TOL).  THIC/CRVT/CONN/GLSS become ZOO
  ! THI/CUY/K/GLA (Zoa's zoom table holds those); MOFF (an empty row) and
  ! MCOM (a comment) carry nothing, TEMP/PRES at 20 C / 1 atm and equal
  ! config weights (CWGT) are the defaults; everything else is reported.
  subroutine zmx_import_configs(lines, n, notDone)
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    character(len=:), allocatable, intent(out) :: notDone
    integer, parameter :: MXROW = 400, MXC = 32
    character(len=4) :: rkey(MXROW)
    integer :: rpar(MXROW), nrow, i, j, k, ios, nc, active, cfg, par, iq1, iq2
    real(real64) :: rval(MXC, MXROW), r(4), v
    character(len=64) :: sval(MXC, MXROW)
    logical :: isStr(MXROW), varFlag(MXROW)
    character(len=LINE_LEN) :: t
    character(len=:), allocatable :: cmd, w
    character(len=4) :: key
    integer :: m, nskipVar
    character(len=4) :: otherKey(MXROW)
    integer :: otherCnt(MXROW), nOther
    character(len=:), allocatable :: varNotes

    notDone = ''
    varNotes = ''
    nOther = 0
    nc = 0; active = 1; nrow = 0; nskipVar = 0
    do i = 1, n
      t = adjustl(lines(i))
      if (nc == 0) then
        if (t(1:5) == 'MNUM ') then
          call readReals(t(5:), r, m)
          if (m >= 1) nc = nint(r(1))
          if (m >= 2) active = max(1, nint(r(2)))
          if (nc <= 1) return
          if (nc > MXC) then
            call note(itoa(nc)//' configurations: more than Zoa handles; not imported')
            return
          end if
        end if
        cycle
      end if
      key = t(1:4)
      if (key == 'CSUM' .or. key == 'TOL ' .or. key == 'TOLE' .or. len_trim(t) == 0) exit
      ! param and config
      read(t(5:), *, iostat=ios) par, cfg
      if (ios /= 0 .or. cfg < 1 .or. cfg > nc) cycle
      ! the row this belongs to
      k = 0
      do j = 1, nrow
        if (rkey(j) == key .and. rpar(j) == par) k = j
      end do
      if (k == 0) then
        if (nrow == MXROW) cycle
        nrow = nrow + 1; k = nrow
        rkey(k) = key; rpar(k) = par
        rval(:, k) = 0; sval(:, k) = ''; isStr(k) = .false.; varFlag(k) = .false.
      end if
      ! the value: a quoted string or a number, then the solve type
      iq1 = index(t, '"')
      if (iq1 > 0) then
        iq2 = index(t(iq1+1:), '"') + iq1
        sval(cfg, k) = t(iq1+1:iq2-1)
        isStr(k) = .true.
      else if (key == 'GLSS' .or. key == 'MCOM') then
        ! older files: the name unquoted (GLSS 2 1 BK7; none = air)
        block
          character(len=64) :: wtok(4)
          wtok = ''
          read(t, *, iostat=ios) wtok
          sval(cfg, k) = wtok(4)
          isStr(k) = .true.
        end block
      else
        call readReals(t(5:), r, m)
        if (m >= 3) rval(cfg, k) = r(3)
        if (m >= 4) then
          if (nint(r(4)) == 1) varFlag(k) = .true.
        end if
      end if
    end do
    if (nc <= 1 .or. nrow == 0) return

    call PROCESKDP('ZOO '//itoa(nc))
    do k = 1, nrow
      select case (rkey(k))
      case ('THIC', 'CRVT', 'CONN')
        select case (rkey(k))
        case ('THIC'); w = 'THI'
        case ('CRVT'); w = 'CUY'
        case default;  w = 'K'
        end select
        call PROCESKDP('ZOO '//w//' S'//itoa(rpar(k))//numList(rval(:, k), nc))
        if (varFlag(k)) then
          if (len(varNotes) > 0) varNotes = varNotes//', '
          varNotes = varNotes//rkey(k)//' S'//itoa(rpar(k))
        end if
      case ('GLSS')
        cmd = 'ZOO GLA S'//itoa(rpar(k))
        do j = 1, nc
          v = 0
          if (len_trim(sval(j, k)) == 0) then
            cmd = cmd//' AIR'
          else if (trim(sval(j, k)) == 'MIRROR') then
            cmd = cmd//' REFL'      ! as the translator maps GLAS MIRROR
          else
            cmd = cmd//' '//trim(sval(j, k))
          end if
        end do
        call PROCESKDP(cmd)
      case ('MOFF', 'MCOM')
      case ('TEMP')
        if (any(abs(rval(1:nc, k) - 20.0_real64) > 1.0e-9_real64)) call note('TEMP (temperature per configuration)')
      case ('PRES')
        if (any(abs(rval(1:nc, k) - 1.0_real64) > 1.0e-9_real64)) call note('PRES (pressure per configuration)')
      case ('CWGT')
        if (any(rval(1:nc, k) /= rval(1, k))) call note('CWGT (configuration weights)')
      case default
        call countOther(rkey(k))
      end select
    end do
    do j = 1, nOther
      if (otherCnt(j) > 1) then
        call note(otherKey(j)//' ('//itoa(otherCnt(j))//' rows)')
      else
        call note(otherKey(j))
      end if
    end do
    if (len(notDone) > 0) notDone = 'multi-configuration rows '//notDone
    if (len(varNotes) > 0) then
      if (len(notDone) > 0) notDone = notDone//'; '
      notDone = notDone//'per-configuration variables '//varNotes
    end if
    if (active > 1 .and. active <= nc) call PROCESKDP('POS '//itoa(active))

  contains

    subroutine note(s)
      character(len=*), intent(in) :: s
      if (len(notDone) > 0) then
        notDone = notDone//', '//s
      else
        notDone = s
      end if
    end subroutine

    subroutine countOther(kk)
      character(len=*), intent(in) :: kk
      integer :: jj
      do jj = 1, nOther
        if (otherKey(jj) == kk) then
          otherCnt(jj) = otherCnt(jj) + 1
          return
        end if
      end do
      nOther = nOther + 1
      otherKey(nOther) = kk
      otherCnt(nOther) = 1
    end subroutine

  end subroutine zmx_import_configs

  ! The merit function: the rows after the last SURF block, before MNUM /
  ! TOL / CSUM, each  NAME i1 i2 d1 d2 d3 d4 target weight [d5 d6] (older
  ! files stop after the weight, or carry d5 only).  Translated into a TAR
  ! block of Zoa (CODE V) merit commands:
  !   roles (D2)  weight 0 -> DSP (display only); a boundary operand (..GT,
  !               ..LT, MN.., MX..) -> a hard > / < constraint; weight -1
  !               (Lagrange) -> a hard = constraint; any other row -> an
  !               objective term NAME target weight (Zemax's f is the same sum
  !               normalized, so the minimum is the same)
  !   CONF k      the rows that follow are for configuration k: imported when k
  !               is the active position (Zoa optimizes the active one only)
  !   field (D1)  Hx Hy become Fk when they are a defined field, else the
  !               relative field point Hx<v> Hy<v>, rescaled from Zemax's radial
  !               normalization (by the largest field radius) to Zoa's (by the
  !               largest X / Y field); pupil Px Py -> ENT Ek VIG px py (Zemax
  !               scales the pupil by the vignetting factors too), 0 0 -> R1
  !   DMFS        the default merit function block after it is not translated
  !               row by row (D3: it is to map to CDV / WFR / OPDGRID)
  ! nIn: rows read; nOut: rows imported; notes: what was not, grouped.
  subroutine zmx_import_merit(lines, n, nIn, nOut, notes)
    use global_widgets, only: sysConfig
    use zoom_manager, only: zoom_current_config, zoom_num_configs
    use mod_lens_data_manager, only: ldm
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    integer, intent(out) :: nIn, nOut
    character(len=:), allocatable, intent(out) :: notes
    integer, parameter :: MXK = 120, MXENT = 200
    character(len=40) :: skipKey(MXK)
    integer :: skipCnt(MXK), nSkip
    real(real64) :: entXY(2, MXENT)
    integer :: nEnt
    character(len=:), allocatable :: block_, body, kind_
    character(len=LINE_LEN) :: t
    character(len=4) :: key
    real(real64) :: r(20), tgt, wt, xf(25), yf(25), fr, fxm, fym, d(6)
    integer :: i, k, m, lastSurf, iEnd, conf, active, i1, i2, nfz, ftv(8), nft, nx, ny, nDm
    integer :: cfgCount
    logical :: inDm

    nIn = 0; nOut = 0; nSkip = 0; nEnt = 0; nDm = 0
    notes = ''
    block_ = ''
    ! where the rows are
    lastSurf = 0; iEnd = n + 1
    do i = 1, n
      if (lines(i)(1:5) == 'SURF ') lastSurf = i
      if (lines(i)(1:5) == 'MNUM ' .and. iEnd > n) iEnd = i
    end do
    if (lastSurf == 0) return
    ! the file's fields, for the normalization (as zmx_import_fields reads them)
    nx = 0; ny = 0; nft = 0; xf = 0; yf = 0
    do i = 1, n
      t = adjustl(lines(i))
      if (t(5:5) /= ' ') cycle
      select case (t(1:4))
      case ('FTYP'); call readInts(t(5:), ftv, nft)
      case ('XFLN'); call readReals(t(5:), xf, nx)
      case ('YFLN'); call readReals(t(5:), yf, ny)
      case ('XFLD'); if (nx == 0) call readReals(t(5:), xf, nx)
      case ('YFLD'); if (ny == 0) call readReals(t(5:), yf, ny)
      end select
    end do
    nfz = max(nx, ny)
    if (nft >= 3) nfz = min(ftv(3), nfz)
    nfz = min(nfz, 10)
    fr = 0; fxm = 0; fym = 0
    do k = 1, nfz
      fr = max(fr, sqrt(xf(k)**2 + yf(k)**2))
      fxm = max(fxm, abs(xf(k)))
      fym = max(fym, abs(yf(k)))
    end do
    cfgCount = max(1, zoom_num_configs())
    active = max(1, zoom_current_config())
    conf = 1
    inDm = .false.

    do i = lastSurf + 1, min(iEnd - 1, n)
      t = lines(i)
      if (t(1:1) == ' ' .or. len_trim(t) == 0) cycle
      key = t(1:4)
      if (t(5:5) /= ' ' .and. len_trim(t) > 4) cycle
      if (key == 'TOL ' .or. key == 'TOLE' .or. key == 'CSUM') cycle
      if (key == 'BLNK') cycle
      if (key == 'DMFS') then
        inDm = .true.; cycle
      end if
      call readReals(t(5:), r, m)
      if (m < 8) cycle                     ! not a merit row
      i1 = nint(r(1)); i2 = nint(r(2))
      d(1:4) = r(3:6)
      tgt = r(7); wt = r(8)
      d(5:6) = 0
      if (m >= 9) d(5) = r(9)
      if (m >= 10) d(6) = r(10)
      if (key == 'CONF') then
        conf = max(1, i1); cycle
      end if
      nIn = nIn + 1
      if (inDm) then
        nDm = nDm + 1; cycle
      end if
      if (cfgCount > 1 .and. conf /= active) then
        call skip('configuration '//itoa(conf)//' rows (Zoa optimizes the active position only)')
        cycle
      end if
      call translate(key, body, kind_)
      if (len(body) == 0) then
        call skip(kind_)
        cycle
      end if
      ! the role (D2)
      if (wt == 0.0_real64) then
        block_ = block_//';DSP '//body
      else if (kind_ == '>' .or. kind_ == '<') then
        block_ = block_//';'//body//' '//kind_//' '//num(tgt)
      else if (wt < 0.0_real64) then
        block_ = block_//';'//body//' = '//num(tgt)
      else
        block_ = block_//';'//body//' '//num(tgt)//' '//num(wt)
      end if
      nOut = nOut + 1
    end do

    if (len(block_) > 0) call runBlock()
    if (nDm > 0) call addNote('default merit function ('//itoa(nDm)//' rows; its translation comes next)')
    do k = 1, nSkip
      if (skipCnt(k) > 1) then
        call addNote(trim(skipKey(k))//' ('//itoa(skipCnt(k))//')')
      else
        call addNote(trim(skipKey(k)))
      end if
    end do

  contains

    ! The Zoa operand with its qualifiers for one row, or body = '' and the
    ! reason (the operand name, or why) in kind_.  kind_ '>' / '<' for a
    ! boundary operand, '=' for a value operand.
    subroutine translate(op, body, kind_)
      character(len=*), intent(in) :: op
      character(len=:), allocatable, intent(out) :: body, kind_
      character(len=:), allocatable :: fq, pq
      logical :: okF
      body = ''
      kind_ = '='
      select case (op)
      case ('EFFL')
        ! (Zoa's EFL is at the reference wavelength)
        if (i2 > 0 .and. i2 /= sysConfig%refWavelengthIndex) then
          kind_ = 'EFFL at a wavelength other than the primary'; return
        end if
        body = 'EFL'
      case ('EFLY', 'EFLX')
        ! EFL of surfaces i1..i2 at the primary wavelength
        body = merge('EFY', 'EFX', op == 'EFLY')//' S'//itoa(i1)//'..'//itoa(i2)
      case ('TTHI')
        ! sum of the thicknesses i1..i2 = OAL Si1..S(i2+1)
        body = 'OAL S'//itoa(i1)//'..'//itoa(i2 + 1)
      case ('TOTR')
        body = 'OAL S1..'//itoa(ldm%getLastSurf())
      case ('CTGT', 'CTLT', 'CTVA')
        body = 'CT S'//itoa(i1)
        if (op == 'CTGT') kind_ = '>'
        if (op == 'CTLT') kind_ = '<'
      case ('REAX', 'REAY', 'REAZ', 'RAID')
        call fieldQual(d(1), d(2), fq, okF)
        if (.not. okF) then
          kind_ = op//' at a field point Hx with no X field'; return
        end if
        call pupilQual(d(3), d(4), pq)
        select case (op)
        case ('REAX'); body = 'X'
        case ('REAY'); body = 'Y'
        case ('REAZ'); body = 'Z'
        case ('RAID'); body = 'AOI'
        end select
        body = body//' S'//itoa(i1)//pq//fq
        if (op /= 'RAID') then
          if (i2 > 0) body = body//' W'//itoa(i2)
        else if (i2 > 0 .and. i2 /= sysConfig%refWavelengthIndex) then
          body = ''
          kind_ = 'RAID at a wavelength other than the primary'; return
        end if
      case ('OPDC')
        call fieldQual(d(1), d(2), fq, okF)
        if (.not. okF) then
          kind_ = op//' at a field point Hx with no X field'; return
        end if
        call pupilQual(d(3), d(4), pq)
        body = 'OPD'//pq//fq
        if (i2 > 0) body = body//' W'//itoa(i2)
      case default
        kind_ = op
      end select
    end subroutine

    ! Zemax Hx Hy -> ' Fk' (a defined field) or ' Hx<v> Hy<v>'
    subroutine fieldQual(hx, hy, q, ok)
      real(real64), intent(in) :: hx, hy
      character(len=:), allocatable, intent(out) :: q
      logical, intent(out) :: ok
      real(real64) :: zx, zy, scaleX, scaleY
      integer :: k
      ok = .true.
      ! radial normalization (Zemax's default): field = H * largest radius;
      ! Zoa's relative field = field / largest X (Y) field
      scaleX = 0; scaleY = 0
      if (fxm > 0) scaleX = fr/fxm
      if (fym > 0) scaleY = fr/fym
      if (nft >= 5) then
        if (ftv(5) == 1) then               ! rectangular: as Zoa
          scaleX = merge(1.0_real64, 0.0_real64, fxm > 0)
          scaleY = merge(1.0_real64, 0.0_real64, fym > 0)
        end if
      end if
      if (hx /= 0 .and. fxm == 0) then
        ok = .false.; q = ''; return
      end if
      zx = hx*scaleX; zy = hy*scaleY
      do k = 1, nfz
        if (abs(zx - merge(xf(k)/fxm, 0.0_real64, fxm > 0)) < 1.0e-9_real64 .and. &
            abs(zy - merge(yf(k)/fym, 0.0_real64, fym > 0)) < 1.0e-9_real64) then
          q = ' F'//itoa(k)
          return
        end if
      end do
      q = ' Hx'//num(zx)//' Hy'//num(zy)
    end subroutine

    ! Zemax Px Py -> '' (the chief ray) or ' Ek' (ENT Ek VIG px py, defined
    ! once per point in the block)
    subroutine pupilQual(px, py, q)
      real(real64), intent(in) :: px, py
      character(len=:), allocatable, intent(out) :: q
      integer :: k
      q = ''
      if (px == 0 .and. py == 0) return
      do k = 1, nEnt
        if (entXY(1, k) == px .and. entXY(2, k) == py) then
          q = ' E'//itoa(k)
          return
        end if
      end do
      if (nEnt == MXENT) return
      nEnt = nEnt + 1
      entXY(:, nEnt) = [px, py]
      block_ = block_//';ENT E'//itoa(nEnt)//' VIG '//num(px)//' '//num(py)
      q = ' E'//itoa(nEnt)
    end subroutine

    ! the TAR block, one command at a time (rows can be long)
    subroutine runBlock()
      integer :: a, b
      call PROCESKDP('TAR')
      a = 2
      do while (a <= len(block_))
        b = index(block_(a:), ';')
        if (b == 0) then
          b = len(block_) + 1
        else
          b = a + b - 1
        end if
        if (b > a) call PROCESKDP(block_(a:b-1))
        a = b + 1
      end do
      call PROCESKDP('GO')
    end subroutine

    subroutine skip(kk)
      character(len=*), intent(in) :: kk
      integer :: j
      do j = 1, nSkip
        if (skipKey(j) == kk) then
          skipCnt(j) = skipCnt(j) + 1
          return
        end if
      end do
      if (nSkip == MXK) return
      nSkip = nSkip + 1
      skipKey(nSkip) = kk
      skipCnt(nSkip) = 1
    end subroutine

    subroutine addNote(s)
      character(len=*), intent(in) :: s
      if (len(notes) > 0) then
        notes = notes//', '//s
      else
        notes = s
      end if
    end subroutine

    function num(v) result(sv)
      real(real64), intent(in) :: v
      character(len=:), allocatable :: sv
      character(len=32) :: b
      write(b, '(G0.15)') v
      sv = trim(adjustl(b))
      ! G0 writes 1.0000000 as "1.00000000000000": trim the zeros
      if (index(sv, '.') > 0 .and. scan(sv, 'Ee') == 0) then
        do while (sv(len(sv):len(sv)) == '0')
          sv = sv(1:len(sv)-1)
        end do
        if (sv(len(sv):len(sv)) == '.') sv = sv(1:len(sv)-1)
      end if
    end function

  end subroutine zmx_import_merit

  ! One console summary of what the import left out: the translator's
  ! CONVERT.ERR (keyword counts, minus display-only settings and the lines
  ! this module imports after the build), the merit function (counted, its
  ! import comes later), and the notes the other routines collected.
  subroutine zmx_report_skipped(errPath, lines, n, notes)
    use zoa_output, only: zoa_emit
    character(len=*), intent(in) :: errPath
    character(len=LINE_LEN), intent(in) :: lines(:)
    integer, intent(in) :: n
    character(len=*), intent(in) :: notes
    ! settings that only affect the Zemax display, file bookkeeping, or
    ! non-sequential/POP features with no Zoa counterpart in a lens import
    character(len=4), parameter :: QUIET(*) = [character(len=4) :: &
      'MODE', 'HIDE', 'SLAB', 'POPS', 'NSCD', 'GSTD', 'COFN', 'GCAT', 'PFIL', &
      'NOTE', 'MIRR', 'GLRS', 'CSUM', 'MAZH', 'PICB', 'POLS', 'SDMA', 'LANG', &
      'GTEF', 'FLAP', 'MNUM', 'MOFF', 'BLNK', 'DMFS', 'OOFF', 'TOL ', &
      'PUSH', 'XFLD', 'YFLD', 'COMM', 'TCED', 'GFAC', 'FIMP', 'PUPD', 'HYPR', &
      'OMMA', 'MEMA']
    ! read and imported after the build by this module
    character(len=4), parameter :: DONE(*) = [character(len=4) :: &
      'FTYP', 'XFLN', 'YFLN', 'FWGN', 'FWGT', 'VDXN', 'VDYN', 'VCXN', 'VCYN', &
      'VANN', 'ZVDX', 'ZVDY', 'ZVCX', 'ZVCY', 'ZVAN', 'VDSZ', 'VCON', 'VPAR', &
      'WAVM', 'WAVN', 'WWGN', 'FNUM']
    integer, parameter :: MXK = 200
    character(len=16) :: keys(MXK)
    integer :: cnt(MXK), nk, u, ios, i, k, lastSurf, nMerit, iMnum
    character(len=LINE_LEN) :: t
    character(len=16) :: key
    character(len=:), allocatable :: msg
    logical :: hasTol, inMce

    nk = 0; cnt = 0
    ! the merit function: unindented operand rows after the last SURF block
    ! and before MNUM (newer files put TOL rows there too)
    lastSurf = 0; iMnum = n + 1
    do i = 1, n
      if (lines(i)(1:5) == 'SURF ') lastSurf = i
      if (lines(i)(1:5) == 'MNUM ' .and. iMnum > n) iMnum = i
    end do
    nMerit = 0
    hasTol = .false.
    if (lastSurf > 0) then
      do i = lastSurf + 1, min(iMnum - 1, n)
        t = lines(i)
        if (t(1:1) == ' ' .or. len_trim(t) == 0) cycle
        if (t(1:4) == 'TOL ' .or. t(1:4) == 'TOLE') then
          hasTol = .true.; cycle
        end if
        if (t(1:4) == 'CSUM' .or. t(1:4) == 'MNUM') cycle
        if (t(1:4) == 'BLNK' .or. t(1:4) == 'DMFS') cycle
        nMerit = nMerit + 1
        call countKey(t(1:4), 0)      ! remember: merit, not reported per key
      end do
    end if
    ! keys counted so far are merit keys: mark them
    k = nk
    cnt(1:k) = -1

    inMce = .false.
    open(newunit=u, file=errPath, status='old', action='read', iostat=ios)
    if (ios == 0) then
      do
        read(u, '(A)', iostat=ios) t
        if (ios /= 0) exit
        t = adjustl(t)
        if (len_trim(t) == 0) cycle
        if (index(t, 'DID NOT TRANSLATE') > 0) cycle
        key = t(1:4)
        ! from MNUM on the lines are the configuration editor, which
        ! zmx_import_configs imports and reports itself
        if (key(1:4) == 'MNUM') inMce = .true.
        if (inMce) cycle
        if (any(QUIET == key(1:4)) .or. any(DONE == key(1:4))) cycle
        ! ROPD 2 (OPD referenced to the exit pupil) is Zoa's own reference
        if (key(1:4) == 'ROPD' .and. len_trim(adjustl(t(5:))) > 0) then
          if (adjustl(t(5:)) == '2') cycle
        end if
        ! a keyword is 4 capitals/digits (continuation lines of notes are not)
        if (verify(key(1:4), 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789') /= 0 .or. &
            scan(key(1:1), 'ABCDEFGHIJKLMNOPQRSTUVWXYZ') == 0) cycle
        if (key(1:4) == 'TYPE') key = t(1:min(13, len_trim(t)))
        if (key(1:2) == 'NS' .or. key(1:13) == 'TYPE NONSEQCO') key = 'non-sequential'
        if (key(1:4) == 'ENVD') then
          if (isDefaultEnv(t)) cycle
        end if
        call countKey(key, 1)
      end do
      close(u)
    end if

    msg = ''
    ! (the merit rows themselves are reported by zmx_import_merit, in notes)
    if (hasTol) call add('tolerance data')
    do i = 1, nk
      if (cnt(i) <= 0) cycle
      if (trim(keys(i)) == 'non-sequential') then
        call add('non-sequential objects')
      else if (cnt(i) > 1) then
        call add(trim(keys(i))//' ('//itoa(cnt(i))//')')
      else
        call add(trim(keys(i)))
      end if
    end do
    if (len_trim(notes) > 0) call add(notes)
    if (len(msg) > 0) call zoa_emit('ZMX2PRG: not imported: '//msg, 'red')

  contains

    subroutine countKey(kk, inc)
      character(len=*), intent(in) :: kk
      integer, intent(in) :: inc
      integer :: j
      do j = 1, nk
        if (keys(j) == kk) then
          if (cnt(j) >= 0) cnt(j) = cnt(j) + inc
          return
        end if
      end do
      if (nk == MXK) return
      nk = nk + 1
      keys(nk) = kk
      cnt(nk) = inc
    end subroutine

    subroutine add(s)
      character(len=*), intent(in) :: s
      if (len(msg) > 0) then
        msg = msg//'; '//s
      else
        msg = s
      end if
    end subroutine

    logical function isDefaultEnv(line)
      ! ENVD temperature pressure ...: 20 C and 1 atm are the defaults
      character(len=*), intent(in) :: line
      real(real64) :: e(2)
      integer :: me
      call readReals(line(5:), e, me)
      isDefaultEnv = me >= 2 .and. abs(e(1) - 20.0_real64) < 1.0e-9_real64 .and. &
                     abs(e(2) - 1.0_real64) < 1.0e-9_real64
    end function

  end subroutine zmx_report_skipped

  ! " v1 v2 ... vm" in full precision
  function numList(v, m) result(s)
    real(real64), intent(in) :: v(:)
    integer, intent(in) :: m
    character(len=:), allocatable :: s
    character(len=32) :: b
    integer :: k
    s = ''
    do k = 1, m
      write(b, '(G0.17)') v(k)
      s = s//' '//trim(adjustl(b))
    end do
  end function

  ! Up to size(v) numbers from a line (stops at the first word that is not one)
  subroutine readReals(s, v, m)
    character(len=*), intent(in) :: s
    real(real64), intent(inout) :: v(:)
    integer, intent(out) :: m
    character(len=64) :: w
    integer :: p, q, ios
    real(real64) :: x
    m = 0
    p = 1
    do while (m < size(v))
      do while (p <= len_trim(s))
        if (s(p:p) /= ' ') exit
        p = p + 1
      end do
      if (p > len_trim(s)) exit
      q = index(s(p:), ' ')
      if (q == 0) then
        q = len_trim(s) + 1
      else
        q = p + q - 1
      end if
      w = s(p:q-1)
      read(w, *, iostat=ios) x
      if (ios /= 0) exit
      m = m + 1
      v(m) = x
      p = q
    end do
  end subroutine

  subroutine readInts(s, v, m)
    character(len=*), intent(in) :: s
    integer, intent(out) :: v(:)
    integer, intent(out) :: m
    real(real64) :: r(size(v))
    r = 0
    call readReals(s, r, m)
    v = nint(r)
  end subroutine

  function itoa(i) result(s)
    integer, intent(in) :: i
    character(len=:), allocatable :: s
    character(len=16) :: b
    write(b, '(I0)') i
    s = trim(b)
  end function

end module zmx_import
