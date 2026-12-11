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
  public :: zmx_decode_file, zmx_read_lines, zmx_import_variables, zmx_import_fields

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
