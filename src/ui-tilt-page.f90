! Lens editor > Tilts & Decenters page: one row per surface with its
! decenter type and the nine values XDE YDE ZDE ADE BDE CDE XOD YOD ZOD, each
! with a Vary box (XDC .. ZOC).  Every change is the CODE V command:
!   value + Enter  -> XDE Sk v            Vary box   -> XDC Sk 0 | 100
!   type Basic     -> DEL DAR|BEN|REV Sk (DEL DDA Sk after RET)
!   type DAR/BEN/REV -> DAR|BEN|REV Sk    type RET -> RET Sk Sj (asks for Sj)
!   Clear          -> DEL DDA Sk
module ui_tilt_page
  use iso_c_binding
  use gtk
  use iso_fortran_env, only: real64
  implicit none
  private
  public :: tilt_page_create, tilt_page_refresh, tilt_page_reset

  integer, parameter :: NV = 9
  character(len=3), parameter :: VAL_CMDS(NV) = &
    ['XDE', 'YDE', 'ZDE', 'ADE', 'BDE', 'CDE', 'XOD', 'YOD', 'ZOD']
  character(len=3), parameter :: VAR_CMDS(NV) = &
    ['XDC', 'YDC', 'ZDC', 'ADC', 'BDC', 'CDC', 'XOC', 'YOC', 'ZOC']
  integer, parameter :: TYPE_BASIC = 0, TYPE_DAR = 1, TYPE_BEN = 2, TYPE_REV = 3, TYPE_RET = 4
  character(len=8), parameter :: TYPE_NAMES(0:4) = &
    [character(len=8) :: 'Basic', 'DAR', 'BEN', 'REV', 'RET']

  type(c_ptr) :: holder = c_null_ptr     ! the scrolled window; the grid is its child
  type(c_ptr) :: parentWin = c_null_ptr
  logical :: refreshing = .false.
  logical :: refreshPending = .false.
  character(len=2000) :: pendingCmd = ''
  ! widget data: surface*100 + column (1..9 values, 11..19 vary boxes)
  integer, parameter :: MAXS = 500
  integer, target :: cellIds(0:MAXS*100+20)

contains

  function tilt_page_create(parent) result(page)
    type(c_ptr), intent(in) :: parent
    type(c_ptr) :: page, note, box
    integer :: i
    parentWin = parent
    do i = 0, size(cellIds) - 1
      cellIds(i) = i
    end do
    box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 6_c_int)
    note = gtk_label_new("Decenters (lens units) and tilts (degrees) of each surface.  "// &
    & "Press Enter in a cell to apply it; Vary makes it an optimization variable."//c_null_char)
    call gtk_label_set_wrap(note, 1_c_int)
    call gtk_label_set_xalign(note, 0.0_c_float)
    call gtk_widget_set_margin_start(note, 6_c_int)
    call gtk_box_append(box, note)
    holder = gtk_scrolled_window_new()
    call gtk_widget_set_vexpand(holder, 1_c_int)
    call gtk_widget_set_hexpand(holder, 1_c_int)
    call gtk_box_append(box, holder)
    call tilt_page_build()
    page = box
  end function

  subroutine tilt_page_reset()
    holder = c_null_ptr
    parentWin = c_null_ptr
  end subroutine

  ! Rebuild the grid from the lens -- after the signal being handled.
  subroutine tilt_page_refresh()
    call tilt_page_refresh_later()
  end subroutine

  subroutine tilt_page_build()
    use mod_system, only: sys_last_surf
    use mod_lens_data_manager, only: ldm
    use mod_surface, only: surf_tilt_flag, surf_tilt_return_flag, surf_ret_surf_num, &
    &   surf_pivot_flag, surf_pivot_x, surf_pivot_y, surf_pivot_z, &
    &   surf_focus_dx, surf_focus_dy, surf_focus_dz, &
    &   surf_decenter_x, surf_decenter_y, surf_decenter_z, surf_alpha, surf_beta, surf_gamma
    use zoa_ui, only: VAR_XDE
    use type_utils, only: int2str, compactReal
    type(c_ptr) :: grid, w, l, hb
    integer :: s, j, last, typ, tf
    integer(c_int) :: r
    real(real64) :: v(NV)
    logical :: isRet
    character(len=8), target, save :: tnames(5)
    type(c_ptr), target, save :: tptrs(6)

    if (.not. c_associated(holder)) return
    refreshing = .true.
    do j = 0, 4
      tnames(j+1) = trim(TYPE_NAMES(j))//c_null_char
      tptrs(j+1) = c_loc(tnames(j+1))
    end do
    tptrs(6) = c_null_ptr

    grid = gtk_grid_new()
    call gtk_grid_set_column_spacing(grid, 4_c_int)
    call gtk_grid_set_row_spacing(grid, 2_c_int)
    call gtk_widget_set_margin_start(grid, 6_c_int)
    call header(0, 'Surface'); call header(1, 'Type')
    do j = 1, NV
      call header(j+1, VAL_CMDS(j))
    end do
    last = min(MAXS-1, max(1, nint(sys_last_surf())))
    r = 1
    do s = 1, last
      tf = surf_tilt_flag(s)
      isRet = (tf == 6 .or. (tf == 1 .and. surf_tilt_return_flag(s) == 1))
      select case (tf)
      case (4); typ = TYPE_BEN
      case (5); typ = TYPE_DAR
      case (7); typ = TYPE_REV
      case default; typ = TYPE_BASIC
      end select
      if (isRet) typ = TYPE_RET
      if (surf_pivot_flag(s) == 1) then
        v(1:3) = [surf_focus_dx(s), surf_focus_dy(s), surf_focus_dz(s)]
      else
        v(1:3) = [surf_decenter_x(s), surf_decenter_y(s), surf_decenter_z(s)]
      end if
      v(4:6) = [surf_alpha(s), surf_beta(s), surf_gamma(s)]
      v(7:9) = [surf_pivot_x(s), surf_pivot_y(s), surf_pivot_z(s)]

      l = gtk_label_new(trim(int2str(s))//c_null_char)
      call gtk_grid_attach(grid, l, 0_c_int, r, 1_c_int, 1_c_int)

      hb = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 2_c_int)
      w = gtk_drop_down_new_from_strings(tptrs)
      call gtk_drop_down_set_selected(w, int(typ, c_int))
      call g_signal_connect(w, "notify::selected"//c_null_char, c_funloc(type_changed), &
      &                     c_loc(cellIds(s*100)))
      call gtk_box_append(hb, w)
      if (isRet) then
        l = gtk_label_new(("S"//trim(int2str(surf_ret_surf_num(s))))//c_null_char)
        call gtk_box_append(hb, l)
      end if
      w = gtk_button_new_with_label("Clear"//c_null_char)
      call gtk_widget_set_tooltip_text(w, "Remove the surface's tilts and decenters (DEL DDA)"//c_null_char)
      call g_signal_connect(w, "clicked"//c_null_char, c_funloc(clear_clicked), c_loc(cellIds(s*100)))
      call gtk_box_append(hb, w)
      call gtk_grid_attach(grid, hb, 1_c_int, r, 1_c_int, 1_c_int)

      do j = 1, NV
        hb = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0_c_int)
        w = gtk_entry_new()
        call gtk_editable_set_width_chars(w, 8_c_int)
        call gtk_editable_set_text(w, trim(compactReal(v(j), 8))//c_null_char)
        call g_signal_connect(w, "activate"//c_null_char, c_funloc(value_entered), &
        &                     c_loc(cellIds(s*100 + j)))
        ! a RET surface's values are derived from the surface it returns to
        if (isRet) call gtk_widget_set_sensitive(w, 0_c_int)
        call gtk_box_append(hb, w)
        w = gtk_check_button_new_with_label("V"//c_null_char)
        call gtk_widget_set_tooltip_text(w, "Vary in optimization ("//VAR_CMDS(j)//")"//c_null_char)
        if (ldm%isVarOnSurf(s, VAR_XDE + j - 1)) call gtk_check_button_set_active(w, 1_c_int)
        call g_signal_connect(w, "toggled"//c_null_char, c_funloc(vary_toggled), &
        &                     c_loc(cellIds(s*100 + 10 + j)))
        if (isRet) call gtk_widget_set_sensitive(w, 0_c_int)
        call gtk_box_append(hb, w)
        call gtk_grid_attach(grid, hb, int(j+1, c_int), r, 1_c_int, 1_c_int)
      end do
      r = r + 1
    end do
    call gtk_scrolled_window_set_child(holder, grid)
    refreshing = .false.

  contains
    subroutine header(col, text)
      integer, intent(in) :: col
      character(len=*), intent(in) :: text
      type(c_ptr) :: h
      h = gtk_label_new('<b>'//text//'</b>'//c_null_char)
      call gtk_label_set_use_markup(h, 1_c_int)
      call gtk_grid_attach(grid, h, int(col, c_int), 0_c_int, 1_c_int, 1_c_int)
    end subroutine
  end subroutine

  ! Commands run from an idle callback, after the signal being handled:
  ! the command's EOS rebuilds the lens editor (and this page) and runs the
  ! main loop (pending_events), which must not destroy the dropdown or entry
  ! whose signal is still being emitted (that crashed).  Then the page is
  ! rebuilt from the lens.
  subroutine send(cmd)
    use g, only: g_idle_add
    character(len=*), intent(in) :: cmd
    integer(c_int) :: id
    if (len_trim(pendingCmd) > 0) then
      pendingCmd = trim(pendingCmd)//' ; '//trim(cmd)
    else
      pendingCmd = trim(cmd)
    end if
    if (refreshPending) return
    refreshPending = .true.
    id = g_idle_add(c_funloc(refresh_idle), c_null_ptr)
  end subroutine

  subroutine tilt_page_refresh_later()
    use g, only: g_idle_add
    integer(c_int) :: id
    if (refreshPending) return
    refreshPending = .true.
    id = g_idle_add(c_funloc(refresh_idle), c_null_ptr)
  end subroutine

  function refresh_idle(gdata) result(ret) bind(c)
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: gdata
    integer(c_int) :: ret
    character(len=2000) :: cmd
    ret = 0_c_int
    cmd = pendingCmd
    pendingCmd = ''
    if (len_trim(cmd) > 0) then
      call PROCESKDP(trim(cmd))
      call notify_replot_flush()
    end if
    refreshPending = .false.
    call tilt_page_build()
  end function

  subroutine value_entered(widget, gdata) bind(c)
    use gtk_sup, only: c_f_string_copy_alloc
    use type_utils, only: int2str, compactReal
    use zoa_output, only: zoa_emit
    type(c_ptr), value :: widget, gdata
    integer, pointer :: id
    character(len=:), allocatable :: t
    real(real64) :: v
    integer :: ios, s, j
    call c_f_pointer(gdata, id)
    s = id / 100; j = mod(id, 100)
    call c_f_string_copy_alloc(gtk_editable_get_text(widget), t)
    read(t, *, iostat=ios) v
    if (ios /= 0 .or. len_trim(t) == 0) then
      call zoa_emit(VAL_CMDS(j)//': "'//trim(t)//'" is not a number', "red")
      return
    end if
    call send(VAL_CMDS(j)//' S'//trim(int2str(s))//' '//trim(compactReal(v, 15)))
  end subroutine

  subroutine vary_toggled(widget, gdata) bind(c)
    use type_utils, only: int2str
    type(c_ptr), value :: widget, gdata
    integer, pointer :: id
    integer :: s, j
    if (refreshing) return
    call c_f_pointer(gdata, id)
    s = id / 100; j = mod(id, 100) - 10
    if (gtk_check_button_get_active(widget) /= 0_c_int) then
      call send(VAR_CMDS(j)//' S'//trim(int2str(s))//' 0')
    else
      call send(VAR_CMDS(j)//' S'//trim(int2str(s))//' 100')
    end if
  end subroutine

  subroutine type_changed(widget, pspec, gdata) bind(c)
    use type_utils, only: int2str
    use ui_command_prompt, only: command_prompt_open
    use mod_surface, only: surf_tilt_flag, surf_tilt_return_flag
    use mod_system, only: sys_last_surf
    type(c_ptr), value :: widget, pspec, gdata
    integer, pointer :: id
    integer :: s, sel, tf
    character(len=8) :: sk
    if (refreshing) return
    call c_f_pointer(gdata, id)
    s = id / 100
    sk = 'S'//trim(int2str(s))
    sel = int(gtk_drop_down_get_selected(widget))
    tf = surf_tilt_flag(s)
    select case (sel)
    case (TYPE_BASIC)
      if (tf == 6 .or. (tf == 1 .and. surf_tilt_return_flag(s) == 1)) then
        call send('DEL DDA '//trim(sk))
      else if (tf == 4) then
        call send('DEL BEN '//trim(sk))
      else if (tf == 5) then
        call send('DEL DAR '//trim(sk))
      else if (tf == 7) then
        call send('DEL REV '//trim(sk))
      end if
    case (TYPE_DAR); call send('DAR '//trim(sk))
    case (TYPE_BEN); call send('BEN '//trim(sk))
    case (TYPE_REV); call send('REV '//trim(sk))
    case (TYPE_RET)
      call command_prompt_open(parentWin, "Return Coordinates (RET)", 'RET '//trim(sk)//' S%1', &
      & [character(len=24) :: "Return to surface"], [0], [max(0, s-1)], [max(0, s-1)], &
      & note="Surface "//trim(int2str(s))//" goes back to the coordinates of the surface given.")
      ! the page is refreshed (back to the current type) until RET is sent
      call tilt_page_refresh()
    end select
  end subroutine

  subroutine clear_clicked(widget, gdata) bind(c)
    use type_utils, only: int2str
    type(c_ptr), value :: widget, gdata
    integer, pointer :: id
    call c_f_pointer(gdata, id)
    call send('DEL DDA S'//trim(int2str(id / 100)))
  end subroutine

end module ui_tilt_page
