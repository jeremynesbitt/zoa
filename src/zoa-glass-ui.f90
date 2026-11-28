module zoa_glass_ui
      use, intrinsic :: iso_c_binding, only: c_ptr, c_funloc, c_null_char, c_null_ptr, c_loc, &
                                             c_associated, c_int, c_f_pointer
      use gtk
      use gtk_hl_tree
      use gtk_hl_button
      use gtk_hl_entry
      use gtk_hl_dialog
      use global_widgets

      type(c_ptr) :: ihlist
      type(c_ptr) :: macrorun, macroedit, macrogroup, macrolist
      type(c_ptr) :: macrorename, macrocopy, macrodelete
      type(c_ptr) :: macroentry, ihwin
      ! Catalog search order list (CSO)
      type(c_ptr) :: csoList = c_null_ptr
      integer, target :: glassListIds(4) = [1, 2, 3, 4]
      integer, target :: csoMoveIds(3) = [-1, 1, 0]
  contains

  ! The catalog and glass of the selected row ("CATALOG GLASS"); blank if
  ! nothing is selected
  subroutine selectedGlass(cat, glass)
    character(len=*), intent(out) :: cat, glass
    character(len=64) :: row
    integer(kind=c_int) :: nsel
    integer(kind=c_int), dimension(:), allocatable :: selections
    integer :: k
    cat = ''; glass = ''
    nsel = hl_gtk_list1_get_selections(C_NULL_PTR, selections, &
         & gtk_tree_view_get_selection(ihlist))
    if (nsel == 0) return
    call hl_gtk_list1_get_cell(ihlist, selections(1), row)
    row = adjustl(row)
    k = index(row, ' ')
    if (k == 0) then
      cat = row
    else
      cat = row(1:k-1)
      glass = adjustl(row(k+1:))
    end if
  end subroutine

  ! Run a listing command with its output in the window's text view
  subroutine runInGlassView(cmd)
    character(len=*), intent(in) :: cmd
    type(c_ptr) :: savedView
    savedView = ioConfig%currentTextView()
    call ioConfig%setTextView(ID_TERMINAL_GLASS)
    buffer = gtk_text_view_get_buffer(ioConfig%textView)
    call hl_gtk_text_view_delete(c_null_ptr, buffer=buffer)
    call PROCESKDP(trim(cmd))
    call ioConfig%returnToTextView(savedView)
  end subroutine

  ! GLI / MLI / TLI for the selected glass's catalog (every catalog when
  ! nothing is selected); GPR for the selected glass.
  subroutine glass_list_click(widget, gdata) bind(c)
    use zoa_output, only: zoa_emit
    type(c_ptr), value, intent(in) :: widget, gdata
    integer, pointer :: which
    character(len=32) :: cat, glass
    character(len=3), parameter :: words(4) = ['GLI', 'MLI', 'TLI', 'GPR']
    call c_f_pointer(gdata, which)
    call selectedGlass(cat, glass)
    if (which == 4) then
      if (len_trim(glass) == 0) then
        call zoa_emit('Select a glass for GPR', 'red')
        return
      end if
      call runInGlassView('GPR '//trim(cat)//' '//trim(glass))
      return
    end if
    call runInGlassView(words(which)//' '//trim(cat))
  end subroutine

  subroutine populateCsoList()
    use glass_catalog, only: gc_num_catalogs, gc_catalog_name, gc_ensure_loaded
    integer :: ic
    if (.not. c_associated(csoList)) return
    call gc_ensure_loaded()
    call hl_gtk_list1_rem(csoList)
    do ic = 1, gc_num_catalogs()
      call hl_gtk_list1_ins(csoList, trim(gc_catalog_name(ic))//c_null_char)
    end do
  end subroutine

  ! Up / Down: move the selected catalog and send the whole order as CSO;
  ! Default: bare CSO (LIBGLA/catalog-order.txt).
  subroutine cso_move_click(widget, gdata) bind(c)
    use glass_catalog, only: gc_num_catalogs, gc_catalog_name
    type(c_ptr), value, intent(in) :: widget, gdata
    integer, pointer :: dir
    integer(kind=c_int) :: nsel
    integer(kind=c_int), dimension(:), allocatable :: selections
    character(len=32) :: names(200), t
    character(len=4000) :: cmd
    integer :: n, i, k, j
    call c_f_pointer(gdata, dir)
    if (dir == 0) then
      call PROCESKDP('CSO')
      call populateCsoList()
      return
    end if
    nsel = hl_gtk_list1_get_selections(C_NULL_PTR, selections, &
         & gtk_tree_view_get_selection(csoList))
    if (nsel == 0) return
    k = selections(1) + 1
    n = min(gc_num_catalogs(), size(names))
    j = k + dir
    if (j < 1 .or. j > n) return
    do i = 1, n
      names(i) = gc_catalog_name(i)
    end do
    t = names(k); names(k) = names(j); names(j) = t
    cmd = 'CSO'
    do i = 1, n
      cmd = trim(cmd)//' '//trim(names(i))
    end do
    call PROCESKDP(trim(cmd))
    call populateCsoList()
    call hl_gtk_list1_set_selection(csoList, int(j-1, c_int))
  end subroutine

 recursive subroutine glass_select(list, gdata) bind(c)
    type(c_ptr), value, intent(in) :: list, gdata

    integer, pointer :: fdata
    integer(kind=c_int) :: nsel
    integer(kind=c_int), dimension(:), allocatable :: selections
    character(len=32) :: svalue
    type(c_ptr) :: savedView

    if (c_associated(gdata)) then
       call c_f_pointer(gdata, fdata)
       nsel = hl_gtk_list1_get_selections(C_NULL_PTR, selections, list)
       if (nsel == 0) return

       if (fdata == 0) then
          call hl_gtk_list1_get_cell(ihlist, selections(1), svalue)
          deallocate(selections)

          ! Get text to display in secend window
          ! (restore, not force the console: see macrolist_select)
          savedView = ioConfig%currentTextView()
          call ioConfig%setTextView(ID_TERMINAL_GLASS)
          buffer = gtk_text_view_get_buffer(ioConfig%textView)
          call hl_gtk_text_view_delete(c_null_ptr, buffer=buffer)
          CALL PROCESKDP('GLASSP '//svalue)
          call ioConfig%returnToTextView(savedView)


          ! Get index at wavelengths of interest
          ! GLSWV

       else    ! Delete the selected row
          !call gtk_check_button_set_active(dbut, FALSE)
          fdata = 0
          !print *, "Delete row:", selections(1)
          !call hl_gtk_list1_rem(ihlist, selections(1))
       end if
    end if

  end subroutine

  subroutine populateglasslist()

    character(len=32) :: line
    integer :: i, ltr, NUMINLIST
    CHARACTER(len=8), dimension(1024) :: CATLIST
    CHARACTER(len=50), dimension(9999) :: CATARRAY
    call hl_gtk_list1_rem(ihlist)
    ! Now put 10 rows into it
    CALL GCATLOAD(NUMINLIST, CATARRAY)
    !CALL MACARRAY_LOAD(NUMINLIST, MACARRAY)
    do i=1,NUMINLIST-1

       line = CATARRAY(i)
       call hl_gtk_list1_ins(ihlist, line//c_null_char)

    end do


  end subroutine

  subroutine glassui_destroyed(widget, gdata) bind(c)
    type(c_ptr), value, intent(in) :: widget, gdata
    csoList = c_null_ptr
  end subroutine

  subroutine glassui_destroy(widget, gdata) bind(c)
    type(c_ptr), value, intent(in) :: widget, gdata

    call gtk_window_destroy(gdata)
  end subroutine

    subroutine glassmanagerUI(act, param, win) bind(c)
      use hl_gtk_zoa, only: hl_zoa_text_view_new
      implicit none
      type(c_ptr), value, intent(in) :: act, param, win
      type(c_ptr) :: base, ihscrollcontain, jbox, jbox2, abut, qbut
      type(c_ptr) :: macroentrylabel, textView, buffer

      integer, target :: iappend=0, idel=0
      integer :: ltr


      ! Create the window:
      ihwin = gtk_window_new()
      call gtk_window_set_title(ihwin, "Glass Manager"//c_null_char)

      call gtk_window_set_default_size(ihwin, 300_c_int, 600_c_int)

      ! Now make a column box & put it into the window
      base = hl_gtk_box_new()
      call gtk_window_set_child(ihwin, base)

    ! Now make a single column list with multiple selections enabled

    ihlist = hl_gtk_list1_new(ihscrollcontain, changed=c_funloc(glass_select),&
         & data=c_loc(idel), multiple=FALSE, height=400_c_int, &
         & title="List of Available Glasses"//c_null_char)

    call populateglasslist()

    textView = hl_zoa_text_view_new()
    call gtk_text_view_set_editable(textView, FALSE)
        !
    buffer = gtk_text_view_get_buffer (textView)
    call ioConfig%registerTextView(textView, ID_TERMINAL_GLASS)

    ! It is the scrollcontainer that is placed into the box.
    call hl_gtk_box_pack(base, ihscrollcontain)

    ! Listings of the selected catalog (all catalogs when none is selected)
    jbox = hl_gtk_box_new(horizontal=TRUE)
    call hl_gtk_box_pack(jbox, hl_gtk_button_new("Indices (GLI)"//c_null_char, &
         & clicked=c_funloc(glass_list_click), data=c_loc(glassListIds(1))))
    call hl_gtk_box_pack(jbox, hl_gtk_button_new("Other Data (MLI)"//c_null_char, &
         & clicked=c_funloc(glass_list_click), data=c_loc(glassListIds(2))))
    call hl_gtk_box_pack(jbox, hl_gtk_button_new("Transmittance (TLI)"//c_null_char, &
         & clicked=c_funloc(glass_list_click), data=c_loc(glassListIds(3))))
    call hl_gtk_box_pack(jbox, hl_gtk_button_new("All Data (GPR)"//c_null_char, &
         & clicked=c_funloc(glass_list_click), data=c_loc(glassListIds(4))))
    call gtk_widget_set_tooltip_text(jbox, &
         & "GLI / MLI / TLI list the selected glass's catalog; GPR the selected glass"//c_null_char)
    call hl_gtk_box_pack(base, jbox, expand=FALSE)

    ! Catalog search order (CSO)
    block
      type(c_ptr) :: csoScroll, csoBox, csoBtns
      csoBox = hl_gtk_box_new(horizontal=TRUE)
      csoList = hl_gtk_list1_new(csoScroll, multiple=FALSE, height=110_c_int, &
           & title="Catalog Search Order (CSO)"//c_null_char)
      call hl_gtk_box_pack(csoBox, csoScroll)
      csoBtns = hl_gtk_box_new()
      call hl_gtk_box_pack(csoBtns, hl_gtk_button_new("Up"//c_null_char, &
           & clicked=c_funloc(cso_move_click), data=c_loc(csoMoveIds(1))), expand=FALSE)
      call hl_gtk_box_pack(csoBtns, hl_gtk_button_new("Down"//c_null_char, &
           & clicked=c_funloc(cso_move_click), data=c_loc(csoMoveIds(2))), expand=FALSE)
      call hl_gtk_box_pack(csoBtns, hl_gtk_button_new("Default"//c_null_char, &
           & clicked=c_funloc(cso_move_click), data=c_loc(csoMoveIds(3))), expand=FALSE)
      call hl_gtk_box_pack(csoBox, csoBtns, expand=FALSE)
      call hl_gtk_box_pack(base, csoBox, expand=FALSE)
      call populateCsoList()
    end block

    call gtk_box_append(base, textView)
    ! macrorun = gtk_check_button_new_with_label("Run"//c_null_char)
    ! macroedit = gtk_check_button_new_with_label("Edit"//c_null_char)
    ! macrolist = gtk_check_button_new_with_label("List"//c_null_char)
    ! macrorename = gtk_check_button_new_with_label("Rename"//c_null_char)
    ! macrocopy = gtk_check_button_new_with_label("Copy"//c_null_char)
    ! macrodelete = gtk_check_button_new_with_label("Delete"//c_null_char)

    ! macrogroup = gtk_window_group_new()
    ! call gtk_check_button_set_group(macrorun, macroedit)
    ! call gtk_check_button_set_group(macrolist, macrorun)
    ! call gtk_check_button_set_group(macrorename, macrorun)
    ! call gtk_check_button_set_group(macrocopy, macrorun)
    ! call gtk_check_button_set_group(macrodelete, macrorun)
    !
    ! call gtk_check_button_set_active(macrorun, 1_c_int)
    !
    !
    ! !call gtk_check_button_set_group(macroedit, macrogroup)
    !
    ! call hl_gtk_box_pack(base, macrorun)
    ! call hl_gtk_box_pack(base, macroedit)
    ! call hl_gtk_box_pack(base, macrolist)
    ! call hl_gtk_box_pack(base, macrorename)
    ! call hl_gtk_box_pack(base, macrocopy)
    ! call hl_gtk_box_pack(base, macrodelete)

     !macroentrylabel = gtk_label_new("Target Name for Macro rename or copy"//c_null_char)

    ! macroentry = hl_gtk_entry_new(editable=TRUE)
     !call hl_gtk_box_pack(base, macroentrylabel)
     !call hl_gtk_box_pack(base, macroentry)






    ! Make row box put it in the column box and put an editable
    ! 1-line text widget and a button in it
    !jbox = hl_gtk_box_new(horizontal=TRUE)
    !call hl_gtk_box_pack(base, jbox)

    ! abut = hl_gtk_button_new("Run Macro"//c_null_char, clicked=c_funloc(macrorun_click),&
    !      & data=c_loc(iappend))
    ! call hl_gtk_box_pack(jbox, abut)


    ! Also a quit button
    ! qbut = hl_gtk_button_new("Quit"//c_null_char, clicked=c_funloc(macroui_destroy), &
    ! & data=ihwin)
    ! call hl_gtk_box_pack(base,qbut)

    call g_signal_connect(ihwin, "destroy"//c_null_char, c_funloc(glassui_destroyed), c_null_ptr)
    ! realize the window
    call gtk_widget_show(ihwin)

    end subroutine

end module
