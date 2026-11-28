! Lens editor > right-click > Lens Module Data...: the module's wavelengths
! (MWL) and aberration coefficients (MCO Cj); MRD is shown (only 0, an
! object at infinity, is supported).  Apply sends MWL Sk w1 w2 w3 and an
! MCO Sk Cj v for each coefficient that changed.  MFL, MFF, MBF, MEN, MED
! and MFD are in the Par columns.
module ui_lensmodule_dialog
  use iso_c_binding
  use gtk
  use iso_fortran_env, only: real64
  implicit none
  private
  public :: lensmodule_dialog_open

  integer, parameter :: NC = 11
  integer, parameter :: CIDX(NC) = [1, 2, 3, 6, 7, 8, 11, 12, 13, 14, 15]
  character(len=40), parameter :: CNAMES(NC) = [character(len=40) :: &
    'C1 axial colour', 'C2 axial colour', 'C3 axial colour', &
    'C6 lateral colour', 'C7 lateral colour', 'C8 lateral colour', &
    'C11 spherical', 'C12 coma', 'C13 astigmatism', 'C14 distortion', 'C15 field curvature']

  type(c_ptr) :: dlg = c_null_ptr
  type(c_ptr) :: eW(3), eC(NC)
  integer :: surf = 0

contains

  subroutine lensmodule_dialog_open(parent, k)
    use lens_module, only: lm_is_front
    use type_utils, only: int2str
    use zoa_output, only: zoa_emit
    type(c_ptr), intent(in) :: parent
    integer, intent(in) :: k
    type(c_ptr) :: box, grid, l, btnBox, b
    integer :: i
    integer(c_int) :: r

    if (.not. lm_is_front(k)) then
      call zoa_emit("Surface "//trim(int2str(k))//" is not a lens module (Surface Type: Lens Module)", "red")
      return
    end if
    if (c_associated(dlg)) call gtk_window_destroy(dlg)
    surf = k

    dlg = gtk_window_new()
    call gtk_window_set_title(dlg, "Lens Module S"//trim(int2str(k))//c_null_char)
    if (c_associated(parent)) call gtk_window_set_transient_for(dlg, parent)
    call gtk_window_set_resizable(dlg, 0_c_int)
    box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8_c_int)
    call gtk_widget_set_margin_start(box, 12_c_int)
    call gtk_widget_set_margin_end(box, 12_c_int)
    call gtk_widget_set_margin_top(box, 12_c_int)
    call gtk_widget_set_margin_bottom(box, 12_c_int)

    grid = gtk_grid_new()
    call gtk_grid_set_row_spacing(grid, 4_c_int)
    call gtk_grid_set_column_spacing(grid, 12_c_int)
    r = 0
    call lbl("MRD (reduction ratio)", 0, r)
    call lbl("0 (object at infinity; the only one supported)", 1, r)
    r = r + 1
    do i = 1, 3
      call lbl("MWL wavelength "//trim(int2str(i))//" (nm)", 0, r)
      eW(i) = gtk_entry_new()
      call gtk_grid_attach(grid, eW(i), 1_c_int, r, 1_c_int, 1_c_int)
      r = r + 1
    end do
    call lbl("MCO coefficients (waves, reference wavelength):", 0, r)
    r = r + 1
    do i = 1, NC
      call lbl(trim(CNAMES(i)), 0, r)
      eC(i) = gtk_entry_new()
      call gtk_grid_attach(grid, eC(i), 1_c_int, r, 1_c_int, 1_c_int)
      r = r + 1
    end do
    call gtk_box_append(box, grid)

    btnBox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
    call gtk_widget_set_halign(btnBox, GTK_ALIGN_END)
    b = gtk_button_new_with_label("Close"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(lm_close), c_null_ptr)
    call gtk_box_append(btnBox, b)
    b = gtk_button_new_with_label("Apply"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(lm_apply), c_null_ptr)
    call gtk_box_append(btnBox, b)
    call gtk_box_append(box, btnBox)

    call fill()
    call g_signal_connect(dlg, "destroy"//c_null_char, c_funloc(lm_destroyed), c_null_ptr)
    call gtk_window_set_child(dlg, box)
    call gtk_window_present(dlg)
  contains
    subroutine lbl(text, col, row)
      character(len=*), intent(in) :: text
      integer, intent(in) :: col
      integer(c_int), intent(in) :: row
      l = gtk_label_new(text//c_null_char)
      call gtk_label_set_xalign(l, 0.0_c_float)
      call gtk_grid_attach(grid, l, int(col, c_int), row, 1_c_int, 1_c_int)
    end subroutine
  end subroutine

  subroutine fill()
    use lens_module, only: lm_store
    use type_utils, only: compactReal
    integer :: i
    do i = 1, 3
      call gtk_editable_set_text(eW(i), trim(compactReal(lm_store(surf)%mwl(i), 10))//c_null_char)
    end do
    do i = 1, NC
      call gtk_editable_set_text(eC(i), trim(compactReal(lm_store(surf)%c(CIDX(i)), 10))//c_null_char)
    end do
  end subroutine

  logical function num(e, v)
    use gtk_sup, only: c_f_string_copy_alloc
    type(c_ptr), intent(in) :: e
    real(real64), intent(out) :: v
    character(len=:), allocatable :: t
    integer :: ios
    call c_f_string_copy_alloc(gtk_editable_get_text(e), t)
    v = 0.0_real64
    num = .false.
    if (len_trim(t) == 0) return
    read(t, *, iostat=ios) v
    num = (ios == 0)
  end function

  subroutine lm_apply(widget, gdata) bind(c)
    use lens_module, only: lm_store
    use type_utils, only: int2str, compactReal
    use zoa_output, only: zoa_emit
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: widget, gdata
    real(real64) :: w(3), c(NC)
    character(len=2000) :: cmd
    character(len=8) :: sk
    integer :: i
    do i = 1, 3
      if (.not. num(eW(i), w(i))) then
        call zoa_emit("Lens module: MWL needs three numbers", "red"); return
      end if
    end do
    do i = 1, NC
      if (.not. num(eC(i), c(i))) then
        call zoa_emit("Lens module: "//trim(CNAMES(i))//" is not a number", "red"); return
      end if
    end do
    sk = 'S'//trim(int2str(surf))
    cmd = ''
    if (any(w /= lm_store(surf)%mwl)) cmd = 'MWL '//trim(sk)//' '//trim(compactReal(w(1), 15))// &
      & ' '//trim(compactReal(w(2), 15))//' '//trim(compactReal(w(3), 15))
    do i = 1, NC
      if (c(i) == lm_store(surf)%c(CIDX(i))) cycle
      if (len_trim(cmd) > 0) cmd = trim(cmd)//' ; '
      cmd = trim(cmd)//'MCO '//trim(sk)//' C'//trim(int2str(CIDX(i)))//' '//trim(compactReal(c(i), 15))
    end do
    if (len_trim(cmd) == 0) return
    call PROCESKDP(trim(cmd))
    call notify_replot_flush()
    call fill()
  end subroutine

  subroutine lm_close(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    if (c_associated(dlg)) call gtk_window_destroy(dlg)
  end subroutine

  subroutine lm_destroyed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    dlg = c_null_ptr
  end subroutine

end module ui_lensmodule_dialog
