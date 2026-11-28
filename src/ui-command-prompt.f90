! A small dialog that asks for up to three whole numbers and then runs a
! command built from a template: "%1", "%2", "%3" are replaced by the values
! (e.g. "VAR S%1..%2", "POS %1", "COP S%1..%2 S%3").  Menu items and context
! menus use it for commands that take surface numbers or a configuration, so
! the action is still the user-level command (it is echoed and recorded like
! one typed in the terminal).  One prompt is open at a time.
module ui_command_prompt
  use iso_c_binding
  use gtk
  implicit none
  private
  public :: command_prompt_open

  integer, parameter :: MAXF = 3
  type(c_ptr) :: promptWin = c_null_ptr
  type(c_ptr) :: spins(MAXF) = c_null_ptr
  integer :: nFields = 0
  character(len=200) :: cmdTemplate = ''

contains

  subroutine command_prompt_open(parent, title, template, labels, lo, hi, init, note)
    type(c_ptr), intent(in) :: parent
    character(len=*), intent(in) :: title, template
    character(len=*), intent(in) :: labels(:)
    integer, intent(in) :: lo(:), hi(:), init(:)
    character(len=*), intent(in), optional :: note
    type(c_ptr) :: grid, box, lbl, btnBox, okBtn, cancelBtn
    integer :: i

    if (c_associated(promptWin)) call gtk_window_destroy(promptWin)

    nFields = min(size(labels), MAXF)
    cmdTemplate = template

    promptWin = gtk_window_new()
    call gtk_window_set_title(promptWin, trim(title)//c_null_char)
    if (c_associated(parent)) call gtk_window_set_transient_for(promptWin, parent)
    call gtk_window_set_modal(promptWin, 1_c_int)
    call gtk_window_set_resizable(promptWin, 0_c_int)

    box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8_c_int)
    call gtk_widget_set_margin_start(box, 12_c_int)
    call gtk_widget_set_margin_end(box, 12_c_int)
    call gtk_widget_set_margin_top(box, 12_c_int)
    call gtk_widget_set_margin_bottom(box, 12_c_int)

    if (present(note)) then
      lbl = gtk_label_new(trim(note)//c_null_char)
      call gtk_label_set_wrap(lbl, 1_c_int)
      call gtk_label_set_xalign(lbl, 0.0_c_float)
      call gtk_box_append(box, lbl)
    end if

    grid = gtk_grid_new()
    call gtk_grid_set_row_spacing(grid, 6_c_int)
    call gtk_grid_set_column_spacing(grid, 12_c_int)
    do i = 1, nFields
      lbl = gtk_label_new(trim(labels(i))//c_null_char)
      call gtk_label_set_xalign(lbl, 0.0_c_float)
      spins(i) = gtk_spin_button_new_with_range(real(lo(i), c_double), &
      &          real(max(hi(i), lo(i)), c_double), 1.0_c_double)
      call gtk_spin_button_set_value(spins(i), real(min(max(init(i), lo(i)), max(hi(i), lo(i))), c_double))
      call g_signal_connect(spins(i), "activate"//c_null_char, c_funloc(prompt_ok), c_null_ptr)
      call gtk_grid_attach(grid, lbl, 0_c_int, int(i-1, c_int), 1_c_int, 1_c_int)
      call gtk_grid_attach(grid, spins(i), 1_c_int, int(i-1, c_int), 1_c_int, 1_c_int)
    end do
    call gtk_box_append(box, grid)

    btnBox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
    call gtk_widget_set_halign(btnBox, GTK_ALIGN_END)
    cancelBtn = gtk_button_new_with_label("Cancel"//c_null_char)
    okBtn = gtk_button_new_with_label("OK"//c_null_char)
    call g_signal_connect(cancelBtn, "clicked"//c_null_char, c_funloc(prompt_cancel), c_null_ptr)
    call g_signal_connect(okBtn, "clicked"//c_null_char, c_funloc(prompt_ok), c_null_ptr)
    call gtk_box_append(btnBox, cancelBtn)
    call gtk_box_append(btnBox, okBtn)
    call gtk_box_append(box, btnBox)

    call g_signal_connect(promptWin, "destroy"//c_null_char, c_funloc(prompt_destroyed), c_null_ptr)
    call gtk_window_set_child(promptWin, box)
    call gtk_window_set_default_widget(promptWin, okBtn)
    call gtk_window_present(promptWin)
  end subroutine

  ! The template with %1..%3 replaced by the field values.
  function prompt_command() result(cmd)
    use type_utils, only: int2str
    character(len=200) :: cmd
    integer :: i, p
    character(len=2) :: key
    cmd = cmdTemplate
    do i = 1, nFields
      write(key, '(A1,I1)') '%', i
      do
        p = index(cmd, key)
        if (p == 0) exit
        cmd = cmd(1:p-1)//trim(int2str(gtk_spin_button_get_value_as_int(spins(i))))// &
        &     cmd(p+2:)
      end do
    end do
  end function

  subroutine prompt_ok(widget, gdata) bind(c)
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: widget, gdata
    character(len=200) :: cmd
    integer :: i
    if (.not. c_associated(promptWin)) return
    ! commit a value typed but not yet entered
    do i = 1, nFields
      call gtk_spin_button_update(spins(i))
    end do
    cmd = prompt_command()
    call gtk_window_destroy(promptWin)
    call PROCESKDP(trim(cmd))
    call notify_replot_flush()
  end subroutine

  subroutine prompt_cancel(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    if (c_associated(promptWin)) call gtk_window_destroy(promptWin)
  end subroutine

  subroutine prompt_destroyed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    promptWin = c_null_ptr
    spins = c_null_ptr
  end subroutine

end module ui_command_prompt
