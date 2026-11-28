! Lens editor > Aperture cell "..." button: one surface's apertures.
! A clear aperture or an obscuration (circle, rectangle or ellipse, with
! decenter and rotation) or an edge (circle).  Apply sends the CODE V
! commands (CIR / REX REY / ELX ELY / ADX ADY ARO, with OBS or EDG);
! Remove sends DEL APE Sk; Set All Clear Apertures sends SET CAP.
module ui_aperture_dialog
  use iso_c_binding
  use gtk
  use iso_fortran_env, only: real64
  implicit none
  private
  public :: aperture_dialog_open

  integer, parameter :: KIND_CLR = 0, KIND_OBS = 1, KIND_EDG = 2
  integer, parameter :: SHP_CIR = 0, SHP_REC = 1, SHP_ELL = 2

  type(c_ptr) :: dlg = c_null_ptr
  type(c_ptr) :: kindCombo, shapeCombo, eYs, eXs, eYd, eXd, eRot
  integer :: surf = 0

contains

  subroutine aperture_dialog_open(parent, k)
    use type_utils, only: int2str
    type(c_ptr), intent(in) :: parent
    integer, intent(in) :: k
    type(c_ptr) :: box, grid, btnBox, b
    integer(c_int) :: r

    if (c_associated(dlg)) call gtk_window_destroy(dlg)
    surf = k

    dlg = gtk_window_new()
    call gtk_window_set_title(dlg, "Aperture: Surface "//trim(int2str(k))//c_null_char)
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
    r = 0

    kindCombo = gtk_combo_box_text_new()
    call gtk_combo_box_text_append_text(kindCombo, "Clear aperture"//c_null_char)
    call gtk_combo_box_text_append_text(kindCombo, "Obscuration (OBS)"//c_null_char)
    call gtk_combo_box_text_append_text(kindCombo, "Edge (EDG)"//c_null_char)
    call addRow("Aperture", kindCombo)

    shapeCombo = gtk_combo_box_text_new()
    call gtk_combo_box_text_append_text(shapeCombo, "Circle (CIR)"//c_null_char)
    call gtk_combo_box_text_append_text(shapeCombo, "Rectangle (REX / REY)"//c_null_char)
    call gtk_combo_box_text_append_text(shapeCombo, "Ellipse (ELX / ELY)"//c_null_char)
    call addRow("Shape", shapeCombo)

    eYs = gtk_entry_new(); call addRow("Y semi-width (radius)", eYs)
    eXs = gtk_entry_new(); call addRow("X semi-width", eXs)
    eYd = gtk_entry_new(); call addRow("Y decenter (ADY)", eYd)
    eXd = gtk_entry_new(); call addRow("X decenter (ADX)", eXd)
    eRot = gtk_entry_new(); call addRow("Rotation, deg (ARO)", eRot)
    call gtk_box_append(box, grid)

    btnBox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
    b = gtk_button_new_with_label("Remove Apertures (DEL APE)"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(ape_remove), c_null_ptr)
    call gtk_box_append(btnBox, b)
    b = gtk_button_new_with_label("Set All Clear Apertures (SET CAP)"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(ape_setcap), c_null_ptr)
    call gtk_box_append(btnBox, b)
    call gtk_box_append(box, btnBox)

    btnBox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
    call gtk_widget_set_halign(btnBox, GTK_ALIGN_END)
    b = gtk_button_new_with_label("Close"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(ape_close), c_null_ptr)
    call gtk_box_append(btnBox, b)
    b = gtk_button_new_with_label("Apply"//c_null_char)
    call g_signal_connect(b, "clicked"//c_null_char, c_funloc(ape_apply), c_null_ptr)
    call gtk_box_append(btnBox, b)
    call gtk_box_append(box, btnBox)

    call gtk_combo_box_set_active(kindCombo, 0_c_int)
    call fillFromSurface()
    call g_signal_connect(kindCombo, "changed"//c_null_char, c_funloc(kind_changed), c_null_ptr)
    call g_signal_connect(shapeCombo, "changed"//c_null_char, c_funloc(shape_changed), c_null_ptr)

    call g_signal_connect(dlg, "destroy"//c_null_char, c_funloc(ape_destroyed), c_null_ptr)
    call gtk_window_set_child(dlg, box)
    call gtk_window_present(dlg)

  contains
    subroutine addRow(text, w)
      character(len=*), intent(in) :: text
      type(c_ptr), intent(in) :: w
      type(c_ptr) :: l
      l = gtk_label_new(text//c_null_char)
      call gtk_label_set_xalign(l, 0.0_c_float)
      call gtk_grid_attach(grid, l, 0_c_int, r, 1_c_int, 1_c_int)
      call gtk_grid_attach(grid, w, 1_c_int, r, 1_c_int, 1_c_int)
      r = r + 1
    end subroutine
  end subroutine

  integer function currentKind()
    currentKind = max(0, int(gtk_combo_box_get_active(kindCombo)))
  end function

  ! Put the surface's current aperture of the chosen kind into the fields
  ! (a circle of the auto clear-aperture size when there is none).
  subroutine fillFromSurface()
    use mod_lens_data_manager, only: ldm, get_aperture_spec
    integer :: shape
    real(real64) :: ys, xs, yd, xd, tilt
    select case (currentKind())
    case (KIND_EDG)
      ys = ldm%getEdgeSemiAperture(surf)
      if (ys == 0.0_real64) ys = ldm%getEvalSemiDia(surf)
      shape = 1; xs = ys; yd = 0; xd = 0; tilt = 0
    case default
      call get_aperture_spec(surf, currentKind() == KIND_OBS, shape, ys, xs, yd, xd, tilt)
      if (shape < 1 .or. shape > 3) then
        shape = 1
        ys = 0.0_real64
        if (currentKind() == KIND_CLR) ys = ldm%getEvalSemiDia(surf)
        xs = ys; yd = 0; xd = 0; tilt = 0
      end if
    end select
    call gtk_combo_box_set_active(shapeCombo, int(shape - 1, c_int))
    call setNum(eYs, ys); call setNum(eXs, xs)
    call setNum(eYd, yd); call setNum(eXd, xd); call setNum(eRot, tilt)
    call updateSensitivity()
  end subroutine

  subroutine setNum(e, v)
    use type_utils, only: compactReal
    type(c_ptr), intent(in) :: e
    real(real64), intent(in) :: v
    call gtk_editable_set_text(e, trim(compactReal(v, 10))//c_null_char)
  end subroutine

  logical function getNum(e, v)
    use gtk_sup, only: c_f_string_copy_alloc
    type(c_ptr), intent(in) :: e
    real(real64), intent(out) :: v
    character(len=:), allocatable :: t
    integer :: ios
    call c_f_string_copy_alloc(gtk_editable_get_text(e), t)
    v = 0.0_real64
    getNum = .false.
    if (len_trim(t) == 0) return
    read(t, *, iostat=ios) v
    getNum = (ios == 0)
  end function

  subroutine updateSensitivity()
    logical :: edg, circ
    edg = currentKind() == KIND_EDG
    if (edg) call gtk_combo_box_set_active(shapeCombo, 0_c_int)
    circ = gtk_combo_box_get_active(shapeCombo) == SHP_CIR
    call gtk_widget_set_sensitive(shapeCombo, merge(0_c_int, 1_c_int, edg))
    call gtk_widget_set_sensitive(eXs, merge(0_c_int, 1_c_int, circ))
    call gtk_widget_set_sensitive(eYd, merge(0_c_int, 1_c_int, edg))
    call gtk_widget_set_sensitive(eXd, merge(0_c_int, 1_c_int, edg))
    call gtk_widget_set_sensitive(eRot, merge(0_c_int, 1_c_int, edg))
  end subroutine

  subroutine kind_changed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    call fillFromSurface()
  end subroutine

  subroutine shape_changed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    call updateSensitivity()
  end subroutine

  subroutine ape_apply(widget, gdata) bind(c)
    use type_utils, only: int2str, compactReal
    use zoa_output, only: zoa_emit
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: widget, gdata
    character(len=600) :: cmd
    character(len=8) :: q, sk
    real(real64) :: ys, xs, yd, xd, rot
    logical :: ok

    ok = getNum(eYs, ys) .and. getNum(eXs, xs) .and. getNum(eYd, yd) .and. &
       & getNum(eXd, xd) .and. getNum(eRot, rot)
    if (.not. ok) then
      call zoa_emit("Aperture: every field needs a number", "red")
      return
    end if
    sk = 'S'//trim(int2str(surf))
    select case (currentKind())
    case (KIND_EDG)
      cmd = 'CIR EDG '//trim(sk)//' '//trim(compactReal(ys, 15))
    case default
      q = ''
      if (currentKind() == KIND_OBS) q = 'OBS '
      select case (int(gtk_combo_box_get_active(shapeCombo)))
      case (SHP_REC)
        cmd = 'REX '//trim(q)//' '//trim(sk)//' '//trim(compactReal(xs, 15))//' ; '// &
        &     'REY '//trim(q)//' '//trim(sk)//' '//trim(compactReal(ys, 15))
      case (SHP_ELL)
        cmd = 'ELX '//trim(q)//' '//trim(sk)//' '//trim(compactReal(xs, 15))//' ; '// &
        &     'ELY '//trim(q)//' '//trim(sk)//' '//trim(compactReal(ys, 15))
      case default
        cmd = 'CIR '//trim(q)//' '//trim(sk)//' '//trim(compactReal(ys, 15))
      end select
      cmd = trim(cmd)//' ; ADY '//trim(q)//' '//trim(sk)//' '//trim(compactReal(yd, 15))// &
      &     ' ; ADX '//trim(q)//' '//trim(sk)//' '//trim(compactReal(xd, 15))// &
      &     ' ; ARO '//trim(q)//' '//trim(sk)//' '//trim(compactReal(rot, 15))
    end select
    call PROCESKDP(trim(cmd))
    call notify_replot_flush()
    call fillFromSurface()
  end subroutine

  subroutine ape_remove(widget, gdata) bind(c)
    use type_utils, only: int2str
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: widget, gdata
    call PROCESKDP('DEL APE S'//trim(int2str(surf)))
    call notify_replot_flush()
    call fillFromSurface()
  end subroutine

  subroutine ape_setcap(widget, gdata) bind(c)
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: widget, gdata
    call PROCESKDP('SET CAP')
    call notify_replot_flush()
    call fillFromSurface()
  end subroutine

  subroutine ape_close(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    if (c_associated(dlg)) call gtk_window_destroy(dlg)
  end subroutine

  subroutine ape_destroyed(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    dlg = c_null_ptr
  end subroutine

end module ui_aperture_dialog
