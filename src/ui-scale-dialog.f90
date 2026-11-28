! Lens > Scale Lens...: builds and sends a CODE V SCA command.
!   SCA FAC|OAL|TT|EFL|EFY|EFX [Si..j] [SPC] value      SCA DIM I|C|M
module ui_scale_dialog
  use iso_c_binding
  use gtk
  use iso_fortran_env, only: real64
  implicit none
  private
  public :: scale_dialog_open

  integer, parameter :: NMODES = 7
  character(len=3), parameter :: modeWord(NMODES) = &
    [character(len=3) :: 'FAC', 'OAL', 'TT', 'EFL', 'EFY', 'EFX', 'DIM']

  type(c_ptr) :: dlg = c_null_ptr, modeCombo = c_null_ptr, valueEntry = c_null_ptr
  type(c_ptr) :: unitsCombo = c_null_ptr, rangeCheck = c_null_ptr
  type(c_ptr) :: firstSpin = c_null_ptr, lastSpin = c_null_ptr, spcCheck = c_null_ptr
  type(c_ptr) :: valueLabel = c_null_ptr

contains

  subroutine scale_dialog_open(parent)
    use mod_system, only: sys_last_surf
    type(c_ptr), intent(in) :: parent
    type(c_ptr) :: box, grid, lbl, btnBox, okBtn, cancelBtn
    integer :: lastS
    integer(c_int) :: row

    if (c_associated(dlg)) then
      call gtk_window_present(dlg)
      return
    end if
    lastS = max(1, nint(sys_last_surf()))

    dlg = gtk_window_new()
    call gtk_window_set_title(dlg, "Scale Lens (SCA)"//c_null_char)
    if (c_associated(parent)) call gtk_window_set_transient_for(dlg, parent)
    call gtk_window_set_resizable(dlg, 0_c_int)

    box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8_c_int)
    call gtk_widget_set_margin_start(box, 12_c_int)
    call gtk_widget_set_margin_end(box, 12_c_int)
    call gtk_widget_set_margin_top(box, 12_c_int)
    call gtk_widget_set_margin_bottom(box, 12_c_int)

    grid = gtk_grid_new()
    call gtk_grid_set_row_spacing(grid, 6_c_int)
    call gtk_grid_set_column_spacing(grid, 12_c_int)
    row = 0

    call addRow("Scale")
    modeCombo = gtk_combo_box_text_new()
    call gtk_combo_box_text_append_text(modeCombo, "By a factor (FAC)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "To an overall length (OAL)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "To a total track (TT)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "To a focal length (EFL)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "To a Y focal length (EFY)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "To an X focal length (EFX)"//c_null_char)
    call gtk_combo_box_text_append_text(modeCombo, "Convert units (DIM)"//c_null_char)
    call gtk_combo_box_set_active(modeCombo, 0_c_int)
    call g_signal_connect(modeCombo, "changed"//c_null_char, c_funloc(mode_changed), c_null_ptr)
    call gtk_grid_attach(grid, modeCombo, 1_c_int, row-1, 1_c_int, 1_c_int)

    valueLabel = gtk_label_new("Factor"//c_null_char)
    call gtk_label_set_xalign(valueLabel, 0.0_c_float)
    valueEntry = gtk_entry_new()
    call gtk_editable_set_text(valueEntry, "1"//c_null_char)
    call g_signal_connect(valueEntry, "activate"//c_null_char, c_funloc(scale_ok), c_null_ptr)
    call gtk_grid_attach(grid, valueLabel, 0_c_int, row, 1_c_int, 1_c_int)
    call gtk_grid_attach(grid, valueEntry, 1_c_int, row, 1_c_int, 1_c_int)
    row = row + 1

    lbl = gtk_label_new("Units"//c_null_char)
    call gtk_label_set_xalign(lbl, 0.0_c_float)
    unitsCombo = gtk_combo_box_text_new()
    call gtk_combo_box_text_append_text(unitsCombo, "Millimetres (M)"//c_null_char)
    call gtk_combo_box_text_append_text(unitsCombo, "Centimetres (C)"//c_null_char)
    call gtk_combo_box_text_append_text(unitsCombo, "Inches (I)"//c_null_char)
    call gtk_combo_box_set_active(unitsCombo, 0_c_int)
    call gtk_grid_attach(grid, lbl, 0_c_int, row, 1_c_int, 1_c_int)
    call gtk_grid_attach(grid, unitsCombo, 1_c_int, row, 1_c_int, 1_c_int)
    row = row + 1

    rangeCheck = gtk_check_button_new_with_label("Only surfaces"//c_null_char)
    call g_signal_connect(rangeCheck, "toggled"//c_null_char, c_funloc(mode_changed), c_null_ptr)
    call gtk_grid_attach(grid, rangeCheck, 0_c_int, row, 1_c_int, 1_c_int)
    block
      type(c_ptr) :: rbox, dots
      rbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 4_c_int)
      firstSpin = gtk_spin_button_new_with_range(0.0_c_double, real(lastS, c_double), 1.0_c_double)
      lastSpin = gtk_spin_button_new_with_range(0.0_c_double, real(lastS, c_double), 1.0_c_double)
      call gtk_spin_button_set_value(firstSpin, 1.0_c_double)
      call gtk_spin_button_set_value(lastSpin, real(max(1, lastS-1), c_double))
      dots = gtk_label_new(".."//c_null_char)
      call gtk_box_append(rbox, firstSpin)
      call gtk_box_append(rbox, dots)
      call gtk_box_append(rbox, lastSpin)
      call gtk_grid_attach(grid, rbox, 1_c_int, row, 1_c_int, 1_c_int)
    end block
    row = row + 1

    spcCheck = gtk_check_button_new_with_label( &
    & "Also scale the specification data (SPC: EPD, object heights)"//c_null_char)
    call gtk_grid_attach(grid, spcCheck, 0_c_int, row, 2_c_int, 1_c_int)
    row = row + 1

    call gtk_box_append(box, grid)

    btnBox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
    call gtk_widget_set_halign(btnBox, GTK_ALIGN_END)
    cancelBtn = gtk_button_new_with_label("Close"//c_null_char)
    okBtn = gtk_button_new_with_label("Scale"//c_null_char)
    call g_signal_connect(cancelBtn, "clicked"//c_null_char, c_funloc(scale_close), c_null_ptr)
    call g_signal_connect(okBtn, "clicked"//c_null_char, c_funloc(scale_ok), c_null_ptr)
    call gtk_box_append(btnBox, cancelBtn)
    call gtk_box_append(btnBox, okBtn)
    call gtk_box_append(box, btnBox)

    call g_signal_connect(dlg, "destroy"//c_null_char, c_funloc(scale_destroyed), c_null_ptr)
    call gtk_window_set_child(dlg, box)
    call gtk_window_set_default_widget(dlg, okBtn)
    call updateSensitivity()
    call gtk_window_present(dlg)

  contains

    subroutine addRow(text)
      character(len=*), intent(in) :: text
      type(c_ptr) :: l
      l = gtk_label_new(text//c_null_char)
      call gtk_label_set_xalign(l, 0.0_c_float)
      call gtk_grid_attach(grid, l, 0_c_int, row, 1_c_int, 1_c_int)
      row = row + 1
    end subroutine
  end subroutine

  integer function currentMode()
    currentMode = int(gtk_combo_box_get_active(modeCombo)) + 1
    if (currentMode < 1 .or. currentMode > NMODES) currentMode = 1
  end function

  ! Which controls apply to the chosen mode
  subroutine updateSensitivity()
    integer :: m
    logical :: isDim, ranged
    m = currentMode()
    isDim = (modeWord(m) == 'DIM')
    ranged = gtk_check_button_get_active(rangeCheck) /= 0_c_int
    call gtk_widget_set_sensitive(valueEntry, merge(0_c_int, 1_c_int, isDim))
    call gtk_widget_set_sensitive(unitsCombo, merge(1_c_int, 0_c_int, isDim))
    ! TT is the whole-lens track; DIM converts the whole lens
    call gtk_widget_set_sensitive(rangeCheck, merge(0_c_int, 1_c_int, isDim .or. modeWord(m) == 'TT'))
    call gtk_widget_set_sensitive(firstSpin, merge(1_c_int, 0_c_int, ranged .and. .not. isDim &
    &                                              .and. modeWord(m) /= 'TT'))
    call gtk_widget_set_sensitive(lastSpin, merge(1_c_int, 0_c_int, ranged .and. .not. isDim &
    &                                             .and. modeWord(m) /= 'TT'))
    call gtk_widget_set_sensitive(spcCheck, merge(0_c_int, 1_c_int, isDim))
  end subroutine

  subroutine mode_changed(widget, gdata) bind(c)
    use type_utils, only: compactReal
    use mod_lens_data_manager, only: ldm
    type(c_ptr), value :: widget, gdata
    integer :: m
    if (.not. c_associated(dlg)) return
    m = currentMode()
    if (c_associated(widget, modeCombo)) then
      select case (modeWord(m))
      case ('FAC')
        call gtk_label_set_text(valueLabel, "Factor"//c_null_char)
        call gtk_editable_set_text(valueEntry, "1"//c_null_char)
      case ('EFL', 'EFY', 'EFX')
        call gtk_label_set_text(valueLabel, "Focal length"//c_null_char)
        call gtk_editable_set_text(valueEntry, trim(compactReal(ldm%getEFL(), 8))//c_null_char)
      case ('OAL', 'TT')
        call gtk_label_set_text(valueLabel, "Length"//c_null_char)
      case default
        call gtk_label_set_text(valueLabel, "Value"//c_null_char)
      end select
    end if
    call updateSensitivity()
  end subroutine

  subroutine scale_ok(widget, gdata) bind(c)
    use zoa_ui_callbacks, only: notify_replot_flush
    use zoa_output, only: zoa_emit
    use gtk_sup, only: c_f_string_copy_alloc
    use type_utils, only: int2str, compactReal
    type(c_ptr), value :: widget, gdata
    character(len=:), allocatable :: txt
    character(len=200) :: cmd
    real(real64) :: v
    integer :: ios, m
    character(len=1), parameter :: unitLetter(3) = ['M', 'C', 'I']

    if (.not. c_associated(dlg)) return
    m = currentMode()
    if (modeWord(m) == 'DIM') then
      cmd = 'SCA DIM '//unitLetter(max(1, min(3, int(gtk_combo_box_get_active(unitsCombo)) + 1)))
    else
      call c_f_string_copy_alloc(gtk_editable_get_text(valueEntry), txt)
      read(txt, *, iostat=ios) v
      if (ios /= 0 .or. len_trim(txt) == 0) then
        call zoa_emit("Scale Lens: the value '"//trim(txt)//"' is not a number", "red")
        return
      end if
      cmd = 'SCA '//trim(modeWord(m))
      if (gtk_check_button_get_active(rangeCheck) /= 0_c_int .and. modeWord(m) /= 'TT') &
        cmd = trim(cmd)//' S'//trim(int2str(gtk_spin_button_get_value_as_int(firstSpin)))// &
        &     '..'//trim(int2str(gtk_spin_button_get_value_as_int(lastSpin)))
      if (gtk_check_button_get_active(spcCheck) /= 0_c_int) cmd = trim(cmd)//' SPC'
      cmd = trim(cmd)//' '//trim(compactReal(v, 15))
    end if
    call PROCESKDP(trim(cmd))
    call notify_replot_flush()
  end subroutine

  subroutine scale_close(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    if (c_associated(dlg)) call gtk_window_destroy(dlg)
  end subroutine

  subroutine scale_destroyed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    dlg = c_null_ptr
  end subroutine

end module ui_scale_dialog
