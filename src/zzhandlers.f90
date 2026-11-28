module handlers
  use global_widgets
  use GLOBALS
  !use lens_analysis
  use gtk

  use g

  use, intrinsic :: iso_c_binding
  use cairo, only: cairo_get_target, cairo_image_surface_get_height, &
       & cairo_image_surface_get_width

  use plplot, PI => PL_PI
  use plplot_extra
  use gtk_draw_hl
  use gtk_hl_container
  use gtk_hl_button
  use zoa_ui

  use gtk_hl_chooser
  use zoa_tab
  use zoa_tab_manager

  implicit none
  type(c_ptr)    :: entry, provider
  ! For updating UI during long computations
  integer(c_int) :: run_status = TRUE
  integer(c_int) :: boolresult
  ! Command history vars
  integer, parameter :: cmdHistorySize = 500
  character(len=256), dimension(cmdHistorySize) ::  command_history
  integer :: command_index = 1
  integer :: command_search = 1
  integer :: terminalOutput = ID_TERMINAL_DEFAULT


  type(zoatabManager) :: zoatabMgr
  ! pending plot re-render after a resize (0: none) -- see gui_plot_canvas_resized
  integer(c_int) :: plot_resize_timer = 0

  ! Top-level command queue — prevents re-entrant execution via pending_events()
  logical :: cmd_in_progress = .false.
  integer, parameter :: CMD_QUEUE_SIZE = 50
  character(len=1024) :: cmd_queue(CMD_QUEUE_SIZE)
  integer :: cmd_queue_count = 0
  ! Deferred replot: set by gui_notify_replot() during command processing,
  ! consumed by name_enter after each top-level command finishes.
  logical :: replot_deferred = .false.

contains

  subroutine dispHelpScreen(widget, event, gdata) bind(c)
    use zoa_file_handler, only: openHelpFile
    use type_utils, only: int2str
    !use type_utils, only: int2str
    !use zoa_file_handler, only: getFileSep
    !use hl_gtk_zoa, only : hl_zoa_text_view_new
   
    type(c_ptr), value, intent(in) :: widget, event, gdata
    !type(c_ptr) :: helpwin, linkbutton, helpbox, helpbuff, helpview
    !type(c_ptr) :: short1, shortControl
    !character(len=1024) :: manPath
    
    ! Temp vars
    ! type(c_ptr) :: ptr_macbundledir
    ! character(len=1024) :: str_bundle_dir
    ! character(len=1024) :: helpfilePath
    ! integer(kind=c_int) :: browserResult

    
    call openHelpFile('index.html')



    ! helpwin = gtk_window_new()
    ! call gtk_window_set_default_size(helpwin, 300,200)
    ! helpbox = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int);
    ! !helpview = gtk_text_view_new ();
    ! helpview = hl_zoa_text_view_new ();

    ! helpbuff = gtk_text_view_get_buffer (helpview);

    ! call gtk_text_buffer_set_text(helpbuff, "Zoa has no integrated help system." &
    ! & //c_new_line//"The KDP-2 manual is the best resource to learn "&
    ! & //c_new_line //"commands.  In addition, the macro examples are a " &
    ! & //c_new_line// "good way to understand how the program works." &
    ! & //c_new_line//"Online link below.  local copy should have been installed here:" &
    ! & //c_new_line//trim(basePath)//"Manuals"//getFileSep() &
    ! & //c_new_line,-1)


    ! linkButton = gtk_link_button_new( &
    ! &"https://github.com/jeremynesbitt/zoa/blob/main/Library/Manuals/Manual.pdf" &
    ! & //c_null_char)
    ! call g_signal_connect(linkButton, 'activate-link', c_funloc(open_url), linkButton)

    ! call LogTermFOR("Testing123!")
    ! ptr_macbundledir = get_macos_bundle_dir()
    ! print *, "Ptr Loc is ", LOC(ptr_macbundledir)
    ! call convert_c_string(ptr_macbundledir, str_bundle_dir)
    ! helpfilePath = 'file:'//getFileSep()//getFileSep()//getFileSep()// &
    ! & trim(str_bundle_dir)//getFileSep()//'Resources'//getFileSep()// &
    ! & 'help'//getFileSep()//'html'//getFileSep()//'index.html'
    
    ! call LogTermFOR("Loc is "//trim(helpfilePath))   
    ! browserResult =  browser_open_url(trim(helpfilePath))
    ! call LogTermFOR("Browser Result is "//int2str(browserResult))


    ! call gtk_box_append(helpbox, helpview)
    ! call gtk_box_append(helpbox, linkbutton)

    ! call gtk_window_set_child(helpwin, helpbox)
    ! call gtk_window_present(helpwin)


  end subroutine
  ! Our callback function before destroying the window:
  subroutine destroy_signal(widget, event, gdata) bind(c)
    use zoa_file_handler, only: saveCommandHistoryToFile
    type(c_ptr), value, intent(in) :: widget, event, gdata

    ! Some functions and subroutines need to know that it's finished:
    run_status = FALSE
    call saveCommandHistoryToFile(command_history, command_index)
    call PROCESKDP('EXIT')
    call gtk_window_destroy(my_window)
  end subroutine destroy_signal

  ! This function is needed to update the GUI during long computations.
  ! https://developer.gnome.org/glib/stable/glib-The-Main-Event-Loop.html
  recursive subroutine pending_events ()
    do while(IAND(g_main_context_pending(c_null_ptr), run_status) /= FALSE)
      ! FALSE for non-blocking:
      boolresult = g_main_context_iteration(c_null_ptr, FALSE)
      !PRINT *, "BOOLRESULT IS ", boolresult
    end do

  end subroutine pending_events

  ! Pango markup escape of plain text (& < >; the span's quotes are ')
  function markupEscape(t) result(r)
    character(len=*), intent(in) :: t
    character(len=:), allocatable :: r
    integer :: i
    r = ''
    do i = 1, len(t)
      select case (t(i:i))
      case ('&'); r = r//'&amp;'
      case ('<'); r = r//'&lt;'
      case ('>'); r = r//'&gt;'
      case default; r = r//t(i:i)
      end select
    end do
  end function

  subroutine updateTerminalLog(ftext, txtColor)
      USE GLOBALS
      use global_widgets

      IMPLICIT NONE

      character(len=*), intent(in) :: ftext
      character(len=*), intent(in)  :: txtColor

      type(gtktextiter), target :: endIter
      type(c_ptr) ::  scroll_win, vAdj
      type(c_ptr) ::  txtBuffer
      character(len=28000) :: markup
      integer(kind=c_int) :: iotst

      ! If we are supposed to be dumping text, exit this routine immediately
      !if (ioConfig%dumpText) return

      ! This routine is to update the terminal log, and is
      ! abstracted in case the method (font color, bold) needs to be changed

      ! The way implemented is to use the pango / markup interface
      ! See for some examples
      ! https://basic-converter.proboards.com/thread/314/pango-markup-text-examples

     

      ! If we are dumping text then just end
      if (.not.c_associated(ioConfig%textView)) then 
        return
      end if
      txtBuffer = gtk_text_view_get_buffer(ioConfig%textView)
      if (c_associated(txtBuffer)) then
      call gtk_text_buffer_get_end_iter(txtBuffer, c_loc(endIter))

    if (ftext.ne."  ") THEN

      ! The text is plain: escape & < > so a message such as "POS <config
      ! number>" or "NAME = value (or > <)" is shown, not rejected as markup.
      markup ="<span foreground='"//trim(txtColor)// &
      & "'>"//markupEscape(trim(ftext))//"</span>"//C_NEW_LINE//c_null_char//c_null_char
      ! Added this because for some strings, gtk would throw a parsing error
      ! Could not fiure out the pattern but found that if I don't let gtk calc the
      ! size of the buffer it seems to work every time
      inquire(iolength=iotst) trim(markup)
       call gtk_text_buffer_insert_markup(txtBuffer, c_loc(endIter), trim(markup), iotst)      
     
    END IF

      ! After some trial and error, here is how to make sure after the user enter a
      ! command that it shows the output at the bottom of the screen.

      ! Make sure the window has been updated from the insert command above
      ! note: this is necessary based on testing
      call pending_events ()

      if (TEST_MODE) call dumpToFile(trim(ftext))

      ! Get scroll window and v adjustment.  Only for standard log 

      ! (the scrolled window around the view, if there is one: not every
      ! output view is in one -- the macro window's is not, which gave four
      ! Gtk-CRITICALs per line)
      ! Only the registered output views (the terminal ...) follow the
      ! newest line; an analysis tab's text keeps the reader's place (a
      ! refresh puts back where it was -- zoatabMgr%restoreDataTabScroll).
      scroll_win = c_null_ptr
      if (isRegisteredView(ioConfig%textView)) &
      &  scroll_win = gtk_widget_get_ancestor(ioConfig%textView, gtk_scrolled_window_get_type())
      if (c_associated(scroll_win)) then
        vAdj = gtk_scrolled_window_get_vadjustment(scroll_win)

        ! Set value to be upper limit - page size
        call gtk_adjustment_set_value(vAdj, gtk_adjustment_get_upper(vAdj) - &
        & gtk_adjustment_get_page_size(vAdj))
      end if
     end if ! if text buffer is pointing to something real


      
      !call pending_events()
      !PRINT *, "End of updateterminallog"

  end subroutine

  ! True for the views registered with ioConfig (terminal, macro window ...)
  ! -- not an analysis tab's text view.
  logical function isRegisteredView(tv)
      use global_widgets, only: ioConfig
      type(c_ptr), intent(in) :: tv
      integer :: k
      isRegisteredView = .false.
      if (.not. allocated(ioConfig%allBuffers)) return
      do k = 1, size(ioConfig%allBuffers)
        if (c_associated(tv, ioConfig%allBuffers(k))) then
          isRegisteredView = .true.
          return
        end if
      end do
  end function

  subroutine name_enter(widget, data) bind(c)


         USE GLOBALS
         use global_widgets
         use zoa_output, only: zoa_emit
        IMPLICIT NONE

    type(c_ptr), value :: widget, data
    type(c_ptr) :: buff2, tag, tagTable, gBool
    type(c_ptr) :: page, enter
    type(gtktextiter), target :: iter, startIter, endIter
    character(len=1024) :: ftext
    character(len=20)  :: txtColor

    if (c_associated(data)) then
       entry = data
    else
       entry = widget
    end if

    buff2 = gtk_entry_get_buffer(entry)
    call c_f_string_copy(gtk_entry_buffer_get_text(buff2), ftext)
    !print *, "Entered name as:",trim(ftext)


    
    ! Log results
    txtColor = "blue"
    call zoa_emit(ftext, txtColor)

    ! Update command history for a simple way for the user to get previous commands
    if (txtColor.eq."blue") then
      if (command_index.LT.cmdHistorySize+1) THEN

       command_history(command_index) = ftext(1:len(command_history))
       command_index = command_index + 1
       command_search = command_index
     else ! array full
       command_history(1:cmdHistorySize-1) = command_history(2:cmdHistorySize)
       command_history(cmdHistorySize) = ftext(1:len(command_history))

     END IF
   END IF

    ! Clear Input
    call gtk_entry_buffer_set_text(buff2, c_null_char,-1_c_int)

    !call pending_events()

    ! Finally actually process the command.
    ! Guard against re-entrant execution: pending_events() inside updateTerminalLog
    ! can fire name_enter again while a command is still on the call stack.
    ! Queue any command that arrives during execution and drain after each completes.
    if (cmd_in_progress) then
        if (cmd_queue_count < CMD_QUEUE_SIZE) then
            cmd_queue_count = cmd_queue_count + 1
            cmd_queue(cmd_queue_count) = trim(ftext)
        else
            call zoa_emit("Command queue full — command discarded", "red")
        end if
    else
        cmd_in_progress = .true.
        call PROCESKDP(trim(ftext))
        do while (cmd_queue_count > 0)
            ftext = cmd_queue(1)
            if (cmd_queue_count > 1) then
                cmd_queue(1:cmd_queue_count-1) = cmd_queue(2:cmd_queue_count)
            end if
            cmd_queue_count = cmd_queue_count - 1
            call PROCESKDP(trim(ftext))
        end do
        ! Execute any replot that was requested during command processing, and
        ! record an undo snapshot if the lens changed. Done here (top level), not
        ! reentrantly inside a macro/lens update where plot commands are rejected.
        ! Shared with the editor path via gui_replot_flush so snapshotting is unified.
        call gui_replot_flush()
        ! an open Optimizer window shows merit/settings typed here
        block
          use zoa_ui_callbacks, only: notify_refresh_optimizer
          call notify_refresh_optimizer()
        end block
        cmd_in_progress = .false.
    end if

  end subroutine name_enter

  subroutine load_css()
    use gdk, only: gdk_display_get_default
    type(c_ptr) :: provider

    provider = gtk_css_provider_new()
    call gtk_css_provider_load_from_resource(provider, "/zoa/optical-analysis/zoa.css"//c_null_char)

    
    call gtk_style_context_add_provider_for_display(gdk_display_get_default(), provider, 600_c_int)

  end subroutine

  subroutine activate(app2, gdata) bind(c)
    use, intrinsic :: iso_c_binding, only: c_ptr, c_funloc, c_f_pointer, c_null_funptr
    use zoa_file_handler
    use hl_gtk_zoa, only : hl_zoa_text_view_new, createNullTerminatedCString
    use GLOBALS
    use zoamenubar
    use hl_gtk_zoa
    use zoa_status_bar
    use gdk
    use zoa_output, only: zoa_set_output_handler
    use zoa_ui_callbacks, only: zoa_set_replot_callback, &
        zoa_set_refresh_status_callback, zoa_set_close_all_tabs_callback, &
        zoa_set_show_macro_ui_callback, &
        zoa_set_query_confirm_callback, zoa_set_query_yes_no_callback, &
        zoa_set_write_tab_state_callback, &
        zoa_set_query_existing_plot_callback, &
        zoa_set_query_save_file_callback, &
        zoa_set_save_zin_callback, zoa_set_load_zin_callback, &
        zoa_set_export_png_callback, zoa_set_plot_size_callback, &
        zoa_set_replot_flush_callback
    use zoa_tab, only: plot_canvas_hook

    implicit none
    type(c_ptr), value, intent(in)  :: gdata, app2
    ! Pointers toward our GTK widgets:
    type(c_ptr)    :: scroll_win_detach, pane
    type(c_ptr)    :: table, button2, button3, box1, scroll_ptr
    type(c_ptr)    :: keyevent, controller_k
    type(c_ptr)    :: toggle1, notebookLabel1, notebookLabel2
    type(c_ptr)    :: linkButton, notebookLabel3
    integer(c_int) :: message_id, thirdTab
    type(c_ptr) :: act_fullscreen, act_color, act_quit, display
    type(c_ptr) :: menubar
    type(c_ptr) :: quit_action, theme



    ! Create the window:
    my_window = gtk_application_window_new(app)

    call load_css()

  !/* quit */
    quit_action = g_simple_action_new("quit"//c_null_char, c_null_ptr);
    call g_signal_connect(quit_action, "activate"//c_null_char, &
		 &  c_funloc(destroy_signal), app)
    call g_action_map_add_action(app,quit_action)

    !call gtk_application_set_accels_for_action(app, "app.quit"//c_null_char, c_ptr_array)
    if (ID_SYSTEM.EQ.ID_OS_MAC) then
    call gtk_application_set_accels_for_action(app, "app.quit"//c_null_char, &
    & createNullTerminatedCString("<meta>q"//c_null_char))
    call gtk_application_set_accels_for_action(app, "win.Undo"//c_null_char, &
    & createNullTerminatedCString("<meta>z"//c_null_char))
    call gtk_application_set_accels_for_action(app, "win.Redo"//c_null_char, &
    & createNullTerminatedCString("<meta><shift>z"//c_null_char))
  elseif (ID_SYSTEM == ID_OS_WINDOWS ) then
    call gtk_application_set_accels_for_action(app, "app.quit"//c_null_char, &
    & createNullTerminatedCString("<ctrl>q"//c_null_char))
    call gtk_application_set_accels_for_action(app, "win.Undo"//c_null_char, &
    & createNullTerminatedCString("<ctrl>z"//c_null_char))
    call gtk_application_set_accels_for_action(app, "win.Redo"//c_null_char, &
    & createNullTerminatedCString("<ctrl><shift>z"//c_null_char))
  end if



    call g_signal_connect(my_window, "destroy"//c_null_char, &
                        & c_funloc(destroy_signal))

    call gtk_window_set_title(my_window, "Zoa Optical Analysis"//c_null_char)

    width  = 1000
    height = 700
    call gtk_window_set_default_size(my_window, width, height)

    !******************************************************************
    ! Adding widgets in the window:
    !******************************************************************
    ! The four buttons:

    button2 = gtk_button_new_with_mnemonic ("_Help"//c_null_char)
    call g_signal_connect (button2, "clicked"//c_null_char, c_funloc(dispHelpScreen))
    button3 = gtk_button_new_with_mnemonic ("_Exit"//c_null_char)
    call g_signal_connect (button3, "clicked"//c_null_char, c_funloc(destroy_signal))

    ! A clickable URL link:
    !linkButton = gtk_link_button_new_with_label ( &
    !                      &"http://www.ecalculations.com"//c_null_char,&
    !                      &"More on KDP2"//c_null_char)

    ! A table container will contain buttons and labels:
    table = gtk_grid_new ()
    call gtk_grid_set_column_homogeneous(table, TRUE)
    call gtk_grid_set_row_homogeneous(table, TRUE)

    call gtk_grid_attach(table, button2, 1_c_int, 0_c_int, 1_c_int, 1_c_int)
    call gtk_grid_attach(table, button3, 3_c_int, 0_c_int, 1_c_int, 1_c_int)



    ! We create a vertical box container:
    box1 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 5_c_int)
    call gtk_box_append(box1, table)
    call gtk_box_append(box1, createMenuIconBar(my_window))


    notebook = gtk_notebook_new ()
    call gtk_widget_set_vexpand (notebook, TRUE)


    ! Theorecticzlly needed for detaching (detaching not working at present).
    call gtk_notebook_set_group_name(notebook,"0"//c_null_char)


   
     textView = hl_zoa_text_view_new()
     call gtk_text_view_set_editable(textView, FALSE)

     ! Set a monospaced font so table output looks reasonable
     call gtk_text_view_set_monospace(textView, 1_c_int) 
    !
     buffer = gtk_text_view_get_buffer (textView)
     ! This is done for some of the ui options, so we can funnel the output of a KDP
     ! command to a different textView when convienent.
     call ioConfig%registerTextView(textView, ID_TERMINAL_DEFAULT)
     call ioConfig%setTextView(ID_TERMINAL_DEFAULT)

     scroll_win_detach = gtk_scrolled_window_new()
     notebookLabel2 = gtk_label_new_with_mnemonic("_Messages"//c_null_char)

    ! TODO:  Width of the two windows should be abstracted somewhere
     call gtk_scrolled_window_set_child(scroll_win_detach, textView)
     call gtk_widget_set_size_request(scroll_win_detach, 200_c_int, -1_c_int)
     call gtk_widget_set_size_request(notebook, 500_c_int, -1_c_int)


    call zoatabMgr%addMsgTab(notebook, "Messages")
    !zoatabMgr%buffer = buffer

    notebookLabel3 = gtk_label_new_with_mnemonic("_Intro"//c_null_char)
    scroll_ptr = gtk_scrolled_window_new()

    call populateSplashWindow(scroll_ptr)


    thirdTab  = gtk_notebook_append_page (notebook, scroll_ptr, notebookLabel3)

    ! Having an issue where every time I try to detach a tab the main window
    ! freezes, so disabling this for now.  Believe it is related to this bug:
    call gtk_notebook_set_tab_detachable(notebook, scroll_ptr, TRUE)

    call g_signal_connect(notebook, 'create-window'//c_null_char, c_funloc(detachTabTst), c_null_ptr)

    !call g_signal_connect(notebook, 'page-removed'//c_null_char, c_funloc(removeTabTst), c_null_ptr)


    pane = gtk_paned_new(GTK_ORIENTATION_HORIZONTAL)
    call gtk_paned_set_start_child(pane, scroll_win_detach)
    call gtk_paned_set_end_child(pane, notebook)

    call attachTabTst(notebook)



    call gtk_scrolled_window_set_min_content_width(scroll_win_detach, 200_c_int)


    call gtk_box_append(box1,pane)
    !call gtk_scrolled_window_set_min_content_width(notebook, 700_c_int)

    call gtk_widget_set_hexpand(notebook, TRUE)

    call gtk_widget_set_vexpand (box1, TRUE)

    ! CMD Entry TextBox

    ! the maximum length matches the buffer name_enter reads it into
    entry = hl_gtk_entry_new(1024_c_int, editable=TRUE, tooltip = &
         & "Enter text here for command interpreter"//c_null_char, &
         & activate=c_funloc(name_enter))
    
    ! This does not work and I am not sure why.       
    !call addMacOSClipboardShortcuts(entry)
         
    call readCommandHistoryFromFile(command_history, command_index)
    command_search = command_index
    !PRINT *, "command_index is ", command_index
    !PRINT *, "command history at command index is ", command_history(command_index)
    !IF(command_index.GT.1) PRINT *, "prior command is ",command_history(command_index-1)

    !tmp code to test key pressed event
    controller_k = gtk_event_controller_key_new()



    call gtk_widget_add_controller(entry, controller_k)
    call g_signal_connect(controller_k, "key-pressed"//c_null_char, &
               & c_funloc(key_event_h), c_null_ptr)

    !call gtk_widget_set_focusable(entry2, TRUE)
    !call gtk_widget_set_can_focus(entry2, FALSE)
    !call gtk_widget_set_focus_on_click(entry2, FALSE)
    !call gtk_widget_grab_focus(entry2)

    call gtk_box_append(box1, entry)
    call gtk_box_append(box1, createStatusBar())
    !all gtk_box_append(box1, entry2)
    call gtk_widget_set_vexpand (box1, TRUE)


    if (.not. RELEASE_MODE) call gtk_window_set_interactive_debugging(TRUE)
    call populatezoamenubar(my_window)


    ! Let's finalize the GUI:
    call gtk_window_set_child(my_window, box1)
    call gtk_window_set_mnemonics_visible (my_window, TRUE)
    call gtk_widget_show(my_window)

    call gtk_window_present (my_window)

    ! Register GTK output handler so zoa_emit routes to the GUI text view
    call zoa_set_output_handler(updateTerminalLog)

    ! Register GUI callbacks so core code can trigger GUI actions without GTK deps
    call zoa_set_replot_callback(gui_notify_replot)
    call zoa_set_replot_flush_callback(gui_replot_flush)
    call zoa_set_refresh_status_callback(gui_notify_refresh_status)
    call zoa_set_close_all_tabs_callback(gui_notify_close_all_tabs)
    call zoa_set_show_macro_ui_callback(gui_show_macro_ui)
    call zoa_set_query_confirm_callback(gui_query_confirm)
    call zoa_set_query_yes_no_callback(gui_query_yes_no)
    call zoa_set_write_tab_state_callback(gui_write_tab_state)
    call zoa_set_query_existing_plot_callback(gui_query_existing_plot)
    call zoa_set_query_save_file_callback(gui_query_save_file)
    call zoa_set_save_zin_callback(gui_save_zin)
    call zoa_set_export_png_callback(gui_export_png)
    call zoa_set_plot_size_callback(gui_plot_size)
    plot_canvas_hook => gui_plot_canvas_hook
    call zoa_set_load_zin_callback(gui_load_zin)

    ! INIT KDP
    CALL INITKDP
    call applyGlassCatalogDirFromPrefs()
    call refreshLensDataStruct()
    ! no auto-saved lens (first launch, Temp cleared): the new-lens template
    block
      use zoa_headless, only: ensure_startup_lens
      call ensure_startup_lens()
    end block
    ! INITKDP just reloaded the auto-saved lens; bring back the plots that were
    ! saved alongside it (the window is presented and the tab manager is live).
    call gui_restore_startup_plots()


    theme = gtk_icon_theme_get_for_display(gdk_display_get_default())
    call gtk_icon_theme_add_resource_path(theme, "/zoa/optical-analysisicons"//c_null_char)


  end subroutine activate

subroutine populateSplashWindow(splashWin)
  use GLOBALS, only: zoaVersion
  implicit none
  type(c_ptr), intent(inout) :: splashWin
  type(c_ptr) :: view, splashBuff, box3, linkbutton
  integer :: uriResult

    type(gtktextiter), target :: endIter
    integer :: i

    box3 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int);
    view = gtk_text_view_new ();
    call gtk_text_view_set_justification(view, GTK_JUSTIFY_CENTER)

    splashBuff = gtk_text_view_get_buffer (view);

    call gtk_text_buffer_get_end_iter(splashBuff, c_loc(endIter))


    call gtk_text_buffer_get_end_iter(splashBuff, c_loc(endIter))

    call gtk_text_buffer_insert_markup(splashBuff, c_loc(endIter), &
       & c_new_line//'<span foreground="blue" size="x-large"> &
       &  Zoa Optical Analysis</span>'//C_NEW_LINE// &
       &  c_new_line//'<span foreground="blue" size="large"> &
       &  Version '//zoaVersion// ' (beta)</span>' &
       &  //c_null_char, -1_c_int)

    call gtk_text_buffer_get_end_iter(splashBuff, c_loc(endIter))

    !call gtk_text_buffer_set_text(splashBuff, "Zoa Optical Analysis" &
    !& //c_new_line//c_new_line//c_new_line//"https://github.com/jeremynesbitt/zoa" &
    !& //c_new_line//c_null_char,-1)

    !call gtk_about_dialog_set_website(dialog, &
    !              & "https://github.com/vmagnin/gtk-fortran/wiki"//c_null_char)
    !call gtk_text_buffer_get_end_iter(splashBuff, c_loc(endIter))

    !call gtk_text_buffer_insert_at_cursor(splashBuff, c_new_line//"Hello, this is some text",-1)

    ! A clickable URL link:
    linkButton = gtk_link_button_new( &
                          &"https://github.com/jeremynesbitt/zoa"//c_null_char)
    call g_signal_connect(linkButton, 'activate-link', c_funloc(open_url), linkButton)
    !uriResult = g_app_info_launch_default_for_uri("https://github.com/jeremynesbitt/zoa"//c_null_char, c_null_ptr, c_null_ptr)
    call gtk_box_append(box3, view)
    call gtk_box_append(box3, linkbutton)

    !call gtk_scrolled_window_set_child(splashWin, view)
    call gtk_scrolled_window_set_child(splashWin, box3)




end subroutine

  subroutine on_drop (widget, val, x, y, gdata)
    type(c_ptr) :: widget, gdata
    type(c_ptr), value :: val
    real :: x, y

    call LogTermDebug("drop signal activated!")

  end subroutine

  subroutine on_motion (widget, x, y, gdata)
    type(c_ptr) :: widget, gdata
    real :: x, y

    call LogTermDebug("drop motion detected!")

  end subroutine  

  subroutine attachTabTst(notebook)
    type(c_ptr) :: notebook

    ! An event controller belongs to exactly one widget -- add_controller takes
    ! ownership of it.  Sharing a single drop target between the notebook and
    ! the window made the second call fail its
    ! 'gtk_event_controller_get_widget (controller) == NULL' assertion, so the
    ! window ended up with no drop target at all.  Give each its own.
    call addTabDropTarget(notebook)
    call addTabDropTarget(my_window)

  end subroutine

  subroutine addTabDropTarget(widget)
    use gtk_sup
    type(c_ptr) :: widget
    type(c_ptr) :: dropTarget

    dropTarget = gtk_drop_target_new(gtk_widget_get_type(), GDK_ACTION_COPY)
    call g_signal_connect(dropTarget, "drop", c_funloc(on_drop), dropTarget)
    call g_signal_connect(dropTarget, "motion", c_funloc(on_motion), dropTarget)
    call g_signal_connect(dropTarget, "enter", c_funloc(on_motion), dropTarget)

    call gtk_widget_add_controller(widget, dropTarget)

  end subroutine

  subroutine click_done(widget, event, ntab) bind(c)
    implicit none
    type(c_ptr), value :: widget, event, ntab

    call LogTermDebug("Click event detected!")
   

end subroutine

function drag_prepare(source, x, y, gdata) result(widget) bind(c)
  use gdk, only: gdk_content_provider_new_for_value
  type(c_ptr), value :: source
  type(c_ptr), value :: gdata
  type(c_ptr) :: widget, canvas
  real :: x, y

  call LogTermDebug("Drag Prepare initiated!")

  
  !canvas = gtk_event_controller_get_widget(source)
  !widget = gdata

  !call g_object_set_data(canvas, 'dragged-item'//c_null_char, widget)

  !widget = g_object_newv(gtk_widget_get_type(), 0, c_null_ptr)
  canvas = c_null_ptr
  !widget = gdk_content_provider_new_for_bytes("application/xml", g_bytes_new(canvas, INT(0,8)));
  !widget = g_object_new (gtk_widget_get_type(), c_null_char);
  !widget = g_object_new_valist(gtk_widget_get_type(), c_null_char, c_null_ptr)
  widget = gdk_content_provider_new_for_value(gdata)

end function

subroutine drag_end(source, drag)
  type(c_ptr) :: source, drag, canvast

  call LogTermDebug("Drag end event detected! from drag_end")

  !gtk_widget_pick  

end subroutine

subroutine moveTabMain(parent_notebook, child, pageNum, gdata) bind(c)
  use type_utils
  implicit none
  type(c_ptr), value :: child, parent_notebook, gdata
  integer(kind=c_int), value :: pageNum

  type(c_ptr) :: newwin, box2
  type(c_ptr) :: newlabel, gesture, source, dropTarget
  integer :: newtab, tabNum
  type(c_ptr) :: cptr
  character(len=80) :: fstring

  cptr = g_object_get_data(child, 'tab-id'//c_null_char)
  fstring = ''
  if (c_associated(cptr)) call c_f_string(cptr, fstring)

  tabNum = zoatabMgr%getTabIdxByID(trim(fstring))

  newtab = gtk_notebook_append_page(zoatabMgr%notebook, child, zoatabMgr%tabInfo(tabNum)%tabObj%tab_label)
  call gtk_notebook_set_current_page(zoatabMgr%notebook, newtab)
  zoatabMgr%tabInfo(tabNum)%tabObj%isDocked = .TRUE.
  zoatabMgr%tabInfo(tabNum)%tabObj%notebook = zoatabMgr%notebook
  

  call gtk_notebook_set_tab_detachable(zoatabMgr%notebook, child, TRUE)

  call gtk_window_close(gtk_widget_get_ancestor(parent_notebook, gtk_window_get_type()))  
  call updateMenuBar()


end subroutine

subroutine removeTabTst(parent_notebook, child, pageNum, gdata) bind(c)
  use type_utils
  implicit none
  type(c_ptr), value :: child, parent_notebook, gdata
  integer(kind=c_int), value :: pageNum

  type(c_ptr) :: newwin, newnotebook, box2, scrolled_win
  type(c_ptr) :: newlabel, gesture, source, dropTarget
  integer :: newtab, i  


  newwin = gtk_window_new()

  call gtk_window_set_default_size(newwin, 1300, 700)

  !call gtk_window_set_transient_for(newwin, my_window)
  call gtk_window_set_destroy_with_parent(newwin, TRUE)
  box2 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int);
  newnotebook = gtk_notebook_new()
  call gtk_widget_set_vexpand (newnotebook, TRUE)
  !# handler for dropping outside of current window
  !call hl_gtk_scrolled_window_add(newwin, newnotebook)

  call gtk_notebook_set_group_name(newnotebook,"0"//c_null_char)

  !newlabel = gtk_notebook_get_tab_label(parent_notebook, child)

  scrolled_win = gtk_scrolled_window_new()
  !call gtk_scrolled_window_set_child(scrolled_win, child)


  do i=1,zoatabMgr%tabNum
    call LogTermDebug("ABout to check "//int2str(i))
 
    if(allocated(zoatabMgr%tabInfo(i)%tabObj)) then 
      call LogTermDebug("Before checking tabNum")   
      call LogTermDebug("Tab Num is "//int2str(zoatabMgr%tabInfo(i)%tabObj%tabNum))
      if(zoatabMgr%tabInfo(i)%tabObj%tabNum == pageNum) then
        newlabel = zoatabMgr%tabInfo(i)%tabObj%tab_label
        zoatabMgr%tabInfo(i)%tabObj%isDocked = .FALSE.
        ! Need this to send to the dock window callback so it knows to remove the page
        zoatabMgr%tabInfo(i)%tabObj%notebook = newnotebook
      end if
    end if

  end do


  !newtab = gtk_notebook_append_page(newnotebook, widget, newlabel)
  newtab = gtk_notebook_append_page(newnotebook, child, newlabel)
  call g_signal_connect(newnotebook, 'page-removed'//c_null_char, c_funloc(moveTabMain), c_null_ptr)
  call gtk_notebook_set_tab_detachable(newnotebook, scrolled_win, TRUE)
  call gtk_box_append(box2, newnotebook)

  call gtk_window_set_child(newwin, box2)  
  call gtk_window_present(newwin)
  call updateMenuBar()
end subroutine

  subroutine detachTabTst(parent_notebook, widget) bind(c)
        implicit none
        type(c_ptr), value :: widget, parent_notebook
        type(c_ptr) :: newwin, newnotebook, box2, scrolled_win
        type(c_ptr) :: child, newlabel, gesture, source, dropTarget
        integer :: newtab
        !PRINT *, "Detach Event Called!"

        !PRINT *, "widget is ", widget
        !PRINT *, "Parent Window is ", parent_notebook

        newwin = gtk_window_new()

        call gtk_window_set_default_size(newwin, 1300, 700)

        !call gtk_window_set_transient_for(newwin, my_window)
        call gtk_window_set_destroy_with_parent(newwin, TRUE)
        box2 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int);
        newnotebook = gtk_notebook_new()
        call gtk_widget_set_vexpand (newnotebook, TRUE)
        !# handler for dropping outside of current window
        !call hl_gtk_scrolled_window_add(newwin, newnotebook)

        call gtk_notebook_set_group_name(newnotebook,"0"//c_null_char)
        child = gtk_notebook_get_nth_page(parent_notebook, -1_c_int)
        
        newlabel = gtk_notebook_get_tab_label(parent_notebook, child)
        call gtk_notebook_detach_tab(parent_notebook, child)
        scrolled_win = gtk_scrolled_window_new()
        call gtk_scrolled_window_set_child(scrolled_win, child)

        !newtab = gtk_notebook_append_page(newnotebook, widget, newlabel)
        newtab = gtk_notebook_append_page(newnotebook, scrolled_win, newlabel)
        call gtk_notebook_set_tab_detachable(newnotebook, scrolled_win, TRUE)
        call gtk_box_append(box2, newnotebook)

        call gtk_window_set_child(newwin, box2)

        !call gtk_window_set_child(my_window, newwin)


        !call gtk_window_set_child(newwin, widget)

        call gtk_widget_set_vexpand (box2, TRUE)


        !call gtk_widget_show(newwin)
        !call gtk_widget_show(parent_notebook)
        !call pending_events()
        call gtk_window_present(newwin)

        source = gtk_drag_source_new ()
        call gtk_drag_source_set_actions (source, GDK_ACTION_MOVE);
        call g_signal_connect (source, "prepare"//c_null_char, c_funloc(drag_prepare), scrolled_win);
        !call g_signal_connect (source, "drag-begin"//c_null_char, c_funloc(drag_end), child);        
        call g_signal_connect (source, "drag-end"//c_null_char, c_funloc(drag_end), child)
        call gtk_widget_add_controller (newnotebook, source);

        dropTarget = gtk_drop_target_new(gtk_widget_get_type(), GDK_ACTION_MOVE)
        call g_signal_connect(dropTarget, "drop", c_funloc(on_drop), c_null_ptr)
        call g_signal_connect(dropTarget, "motion", c_funloc(on_motion), c_null_ptr)
    
        call gtk_widget_add_controller(newnotebook, dropTarget)
        call gtk_widget_add_controller(gtk_widget_get_parent(newnotebook), dropTarget)




        gesture = gtk_gesture_click_new ()
        call g_signal_connect (gesture, "released", c_funloc(click_done), child);
        
        call gtk_widget_add_controller (child, gesture);       


        !call gtk_notebook_set_current_page(parent_notebook, 0_c_int)
        !call gtk_notebook_set_tab_pos(parent_notebook, 0_c_int)
        !call g_object_unref(widget)
        !call gtk_window_set_transient_for(my_window)
        !call pending_events()

        !window = Gtk.Window()
        !new_notebook = Gtk.Notebook()
        !window.add(new_notebook)
        ! new_notebook.set_group_name('0') # very important for DND
        ! new_notebook.connect('page-removed', self.notebook_page_removed, window)
        ! window.connect('destroy', self.sub_window_destroyed, new_notebook, notebook)
        ! window.set_transient_for(self.window)
        ! window.set_destroy_with_parent(True)
        ! window.set_size_request(400, 400)
        ! window.move(x, y)
        ! window.show_all()
        ! return new_notebook

  end subroutine


! Adapted from https://stackoverflow.com/questions/56377755/given-a-gtk-notebook-how-does-one-drag-and-drop-a-page-to-a-new-window

  subroutine detachTab(parent_notebook, widget) bind(c)
        type(c_ptr), value :: widget, parent_notebook
        type(c_ptr) :: newwin, newnotebook, newlabel, box2, scrolled_win
        integer :: newtab
        !PRINT *, "Detach Event Called!"

        !PRINT *, "widget is ", widget
        !PRINT *, "Parent Window is ", parent_notebook

        newwin = gtk_window_new()

        call gtk_window_set_default_size(newwin, 1300, 700)

        !call gtk_window_set_transient_for(newwin, my_window)
        call gtk_window_set_destroy_with_parent(newwin, TRUE)
        box2 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int);
        newnotebook = gtk_notebook_new()
        call gtk_widget_set_vexpand (newnotebook, TRUE)
        !# handler for dropping outside of current window
        !call hl_gtk_scrolled_window_add(newwin, newnotebook)

        call gtk_notebook_set_group_name(newnotebook,"0"//c_null_char)
        newlabel = gtk_notebook_get_tab_label(parent_notebook, widget)
        call gtk_notebook_detach_tab(parent_notebook, widget)
        scrolled_win = gtk_scrolled_window_new()
        call gtk_scrolled_window_set_child(scrolled_win, widget)

        !newtab = gtk_notebook_append_page(newnotebook, widget, newlabel)
        newtab = gtk_notebook_append_page(newnotebook, scrolled_win, newlabel)
        call gtk_notebook_set_tab_detachable(newnotebook, scrolled_win, TRUE)
        call gtk_box_append(box2, newnotebook)

        call gtk_window_set_child(newwin, box2)

        !call gtk_window_set_child(my_window, newwin)


        !call gtk_window_set_child(newwin, widget)

        call gtk_widget_set_vexpand (box2, TRUE)


        !call gtk_widget_show(newwin)
        !call gtk_widget_show(parent_notebook)
        !call pending_events()
        call gtk_window_present(newwin)


        !call gtk_notebook_set_current_page(parent_notebook, 0_c_int)
        !call gtk_notebook_set_tab_pos(parent_notebook, 0_c_int)
        !call g_object_unref(widget)
        !call gtk_window_set_transient_for(my_window)
        !call pending_events()

        !window = Gtk.Window()
        !new_notebook = Gtk.Notebook()
        !window.add(new_notebook)
        ! new_notebook.set_group_name('0') # very important for DND
        ! new_notebook.connect('page-removed', self.notebook_page_removed, window)
        ! window.connect('destroy', self.sub_window_destroyed, new_notebook, notebook)
        ! window.set_transient_for(self.window)
        ! window.set_destroy_with_parent(True)
        ! window.set_size_request(400, 400)
        ! window.move(x, y)
        ! window.show_all()
        ! return new_notebook

  end subroutine

  function open_url(widget, linkButton) result(boolGood) bind(c)
    type(c_ptr) :: widget
    type(c_ptr), value, intent(in) :: linkButton
    integer :: boolGood
    character(len=1024) :: strURI

    call convert_c_string(gtk_link_button_get_uri(linkButton), strURI)
    !call execute_command_line("open "//trim(strURI))
    !call execute_command_line("open http://www.google.com")

    boolGood = g_app_info_launch_default_for_uri(trim(strURI)//c_null_char, c_null_ptr, c_null_ptr)

  end function

  function open_pdf(widget, linkButton) result(boolGood) bind(c)
    type(c_ptr) :: widget
    type(c_ptr), value, intent(in) :: linkButton
    integer :: boolGood
    character(len=1024) :: strURI

    call convert_c_string(gtk_link_button_get_uri(linkButton), strURI)

    boolGood= g_app_info_launch(g_app_info_get_default_for_type(".pdf"//c_null_char,FALSE), &
    & g_file_new_for_uri(strURI), c_null_ptr, c_null_ptr)

    !boolGood = g_app_info_launch_default_for_uri(trim(strURI)//c_null_char, c_null_ptr, c_null_ptr)

  end function

  function key_event_h(controller, keyval, keycode, state, gdata) result(ret) bind(c)

    use gdk, only: gdk_device_get_name, gdk_keyval_from_name, gdk_keyval_name
  use gtk, only: gtk_window_set_child, gtk_window_destroy, &
       & gtk_widget_queue_draw, gtk_widget_show, gtk_init, TRUE, FALSE, &
       & GDK_CONTROL_MASK, &
       & CAIRO_FONT_SLANT_NORMAL, CAIRO_FONT_WEIGHT_NORMAL, &
       & gtk_event_controller_get_current_event_device, &
       & gtk_gesture_single_get_current_button
    type(c_ptr), value, intent(in) :: controller, gdata
    integer(c_int), value, intent(in) :: keyval, keycode, state
    logical(c_bool) :: ret
    character(len=20) :: keyname
    integer(kind=c_int) :: key_up, key_down

    call convert_c_string(gdk_keyval_name(keyval), keyname)
    !print *, "Keyval: ",keyval," Name: ", trim(keyname), "      Keycode: ", &
    !         & keycode, " Modifier: ", state

    key_up = gdk_keyval_from_name("Up"//c_null_char)
    key_down = gdk_keyval_from_name("Down"//c_null_char)

    if (keyval == key_up) then
      !PRINT *, "Capturing Up!"
      if (command_search.GT.1) THEN
        command_search = command_search - 1
        call updateTerminalFromCommandHistory(entry, command_search)
      end if
    end if

    if (keyval == key_down) then
      !PRINT *, "Capturing Down!"
      if (command_search.LT.command_index) THEN
          command_search = command_search + 1
          call updateTerminalFromCommandHistory(entry, command_search)
      end if
    end if

    ret = .true.
  end function key_event_h

  subroutine updateTerminalFromCommandHistory(entry, idx)
    use type_utils, only: blankStr
    implicit none
    type(c_ptr) :: entry, buffer
    integer :: idx

        buffer = gtk_entry_get_buffer(entry)
        if(idx.GT.cmdHistorySize.OR.idx.LT.1) THEN
          call gtk_entry_buffer_set_text(buffer, ' '//c_null_char, -1)
        else

          call gtk_entry_buffer_set_text(buffer, trim(command_history(idx))//c_null_char, -1_c_int)
          call gtk_editable_set_position(entry, len(trim(command_history(idx))))
        end if

  end subroutine

  subroutine refreshStatusBar()
    use mod_lens_data_manager
    use zoa_status_bar
    use type_utils, only: real2str

    ! Box 1 - effective focal length
    call updateStatusBar(1, "EFL = "//real2str(ldm%getEFL(),4))

    ! Box 2 - dimensions
    call updateStatusBar(2, "DIM = "//sysConfig%getDimensions())

    ! Box 3 - Track Length
    call updateStatusBar(3, "Total Track: "//trim(real2str(ldm%getTrackLength(),4)))


  end subroutine

  ! Thin wrappers registered as zoa_ui_callbacks at GUI startup
  subroutine gui_notify_replot()
    ! Defer the actual replot until name_enter finishes the current top-level
    ! command. Calling rePlotIfNeeded() here would dispatch plot commands via
    ! PROCESKDP while nested inside a macro or lens update, causing
    ! "INVALID CMD LEVEL COMMAND" errors for VIE, ORIENT, etc.
    replot_deferred = .true.
  end subroutine

  ! Drain a deferred replot now. Called by GUI callbacks (e.g. the lens editor)
  ! that change the lens but do not pass through name_enter (the only other
  ! drain). Must run at top level — after the modifying command has returned to
  ! CMD level — so the plot commands it dispatches are not rejected as nested.
  subroutine gui_replot_flush()
    use undo_manager, only: undo_snapshot
    use mod_reference_rays, only: refRays
    use zoa_file_handler, only: zoa_file_depth
    use macro_recorder, only: rec_suppress_begin, rec_suppress_end
    use cmd_loop_state, only: cmd_loop
    ! Not while a command loop (AUT, TAR, UPD CON, a plot's settings) is
    ! open: redrawing a plot runs its own "VIE ...; GO" loop, which replaced
    ! the open loop and closed it -- after typing AUT the next line was
    ! rejected as outside the AUT loop.  The replot stays deferred and runs
    ! after the GO that closes the loop.
    if (cmd_loop /= 0) return
    if (replot_deferred) then
      replot_deferred = .false.
      ! Redraws, the undo snapshot and the reference-ray refresh are Zoa's own
      ! work, not commands for a recorded macro.
      call rec_suppress_begin()
      call zoatabMgr%rePlotIfNeeded()
      ! replot_deferred set => the lens changed at top level; record an undo
      ! snapshot (no-op while restoring or for a suppressed snapshot).
      call undo_snapshot()
      ! Retrace the per-field reference rays for the new lens (CODE V behaviour),
      ! but only for settled top-level edits -- not for the transient intermediate
      ! states while a lens is being built/loaded line-by-line (zoa_file_depth>0).
      ! populate's inner FOB/RAY do not modify the lens, so re-clear the deferred
      ! flag afterwards to absorb any spurious re-arming.
      if (zoa_file_depth == 0) then
        call refRays%populate()
        replot_deferred = .false.
      end if
      call rec_suppress_end()
    end if
  end subroutine

  subroutine gui_notify_refresh_status()
    use zoa_ui_callbacks, only: notify_refresh_sysconfig
    call refreshStatusBar()
    ! Also refresh the System Config panel (no-op if it is not open) so an
    ! EPD/aperture change from the CLI shows up there too.
    call notify_refresh_sysconfig()
  end subroutine

  subroutine gui_notify_close_all_tabs(msg)
    character(len=*), intent(in) :: msg
    call zoatabMgr%closeAllTabs(msg)
  end subroutine

  subroutine gui_query_confirm(message, title, confirmed)
    use gtk_hl_dialog
    use iso_c_binding, only: c_null_char
    character(len=*), intent(in) :: message, title
    logical, intent(out) :: confirmed
    character(len=80), dimension(1) :: msg
    integer :: resp
    msg(1) = message
    resp = hl_gtk_message_dialog_show(msg, GTK_BUTTONS_OK_CANCEL, &
           trim(title)//c_null_char)
    confirmed = (resp == GTK_RESPONSE_OK)
  end subroutine

  subroutine gui_query_yes_no(message, title, yes)
    use gtk_hl_dialog
    use iso_c_binding, only: c_null_char
    character(len=*), intent(in) :: message, title
    logical, intent(out) :: yes
    character(len=80), dimension(1) :: msg
    integer :: resp
    msg(1) = message
    resp = hl_gtk_message_dialog_show(msg, GTK_BUTTONS_YES_NO, &
           trim(title)//c_null_char)
    yes = (resp == GTK_RESPONSE_YES)
  end subroutine

  subroutine gui_write_tab_state(fID)
    integer, intent(in) :: fID
    call zoatabMgr%genSaveOutputText(fID)
  end subroutine

  ! ---- .zin companion plot file (registered in activate) --------------------
  ! Core code reaches these only through zoa_ui_callbacks, so it never needs GTK.

  ! ---- Plot sizing (see zoa_tab PLOT_MIN_W) -------------------------------
  ! Each plot canvas reports size changes through GtkDrawingArea "resize";
  ! the re-render waits until the size has stopped changing for 150 ms, so
  ! dragging a window edge does not redraw every plot continuously.

  subroutine gui_plot_canvas_hook(canvas)
    use g, only: g_object_get_data, g_object_set_data
    type(c_ptr), intent(in) :: canvas
    if (.not. c_associated(canvas)) return
    if (c_associated(g_object_get_data(canvas, "zoa-size-hooked"//c_null_char))) return
    call g_signal_connect(canvas, "resize"//c_null_char, c_funloc(gui_plot_canvas_resized), c_null_ptr)
    call g_object_set_data(canvas, "zoa-size-hooked"//c_null_char, canvas)
  end subroutine

  subroutine gui_plot_canvas_resized(area, width, height, gdata) bind(c)
    use g, only: g_timeout_add, g_source_remove
    type(c_ptr), value, intent(in) :: area, gdata
    integer(c_int), value, intent(in) :: width, height
    integer :: i
    integer(c_int) :: rc

    do i = 1, size(zoatabMgr%tabInfo)
      if (.not. allocated(zoatabMgr%tabInfo(i)%tabObj)) cycle
      select type (t => zoatabMgr%tabInfo(i)%tabObj)
      class is (zoaplottab)
        if (c_associated(t%canvas, area)) t%resizePending = .true.
      end select
    end do
    ! restart the quiet period
    if (plot_resize_timer /= 0) rc = g_source_remove(plot_resize_timer)
    plot_resize_timer = g_timeout_add(150_c_int, c_funloc(gui_apply_plot_resizes), c_null_ptr)
  end subroutine

  function gui_apply_plot_resizes(gdata) result(ret) bind(c)
    type(c_ptr), value, intent(in) :: gdata
    integer(c_int) :: ret
    integer :: i

    plot_resize_timer = 0
    do i = 1, size(zoatabMgr%tabInfo)
      if (.not. allocated(zoatabMgr%tabInfo(i)%tabObj)) cycle
      select type (t => zoatabMgr%tabInfo(i)%tabObj)
      class is (zoaplottab)
        if (t%resizePending) then
          t%resizePending = .false.
          if (t%autoSize .and. c_associated(t%canvas)) &
            call t%renderAtSize(gtk_widget_get_width(t%canvas), gtk_widget_get_height(t%canvas))
        end if
      end select
    end do
    ret = 0_c_int   ! G_SOURCE_REMOVE: one shot
  end function

  subroutine gui_plot_size(mode, w, h)
    character(len=*), intent(in) :: mode
    integer, intent(in) :: w, h
    call zoatabMgr%sizeActivePlot(mode, w, h)
  end subroutine

  subroutine gui_export_png(path)
    character(len=*), intent(in) :: path
    logical :: ok
    call zoatabMgr%exportActivePlotPng(trim(path), ok)
  end subroutine

  ! The separate windows open right now, each as the command that opens it.
  ! The glass manager and lens library have neither a command nor a tracked
  ! window, so they are not included.
  subroutine collect_open_windows(cmds, n)
    use global_widgets, only: lens_editor_window, sys_config_window, &
                              optimizer_window, macro_ui_window, preferences_window
    character(len=*), intent(out) :: cmds(:)
    integer, intent(out) :: n
    n = 0
    if (c_associated(lens_editor_window)) call add('EDIT')
    if (c_associated(sys_config_window))  call add('SYSCON')
    if (c_associated(optimizer_window))   call add('AUTUI')
    if (c_associated(macro_ui_window))    call add('MACROUI')
    if (c_associated(preferences_window)) call add('EDI PREF')
  contains
    subroutine add(c)
      character(len=*), intent(in) :: c
      if (n >= size(cmds)) return
      n = n + 1
      cmds(n) = c
    end subroutine
  end subroutine

  subroutine gui_save_zin(path)
    use zoa_file_handler, only: doesFileExist, delete_file, getFileNameFromPath
    use zoa_output, only: zoa_emit
    use mod_zin_io, only: zin_write_windows, zin_write_undocked
    character(len=*), intent(in) :: path
    integer :: u, ios, nWin
    character(len=16) :: winCmds(8)
    call collect_open_windows(winCmds, nWin)
    ! With no plots or windows open, a stale .zin beside the lens would
    ! resurrect old ones on the next load: remove it rather than write an
    ! empty file.
    if (zoatabMgr%tabNum == 0 .and. nWin == 0) then
      if (doesFileExist(trim(path))) call delete_file(trim(path))
      return
    end if
    open(newunit=u, file=trim(path), access='stream', form='unformatted', &
         status='replace', action='write', iostat=ios)
    if (ios /= 0) then
      call zoa_emit("Could not write plot file "//trim(getFileNameFromPath(path)), "red")
      return
    end if
    call zoatabMgr%saveTabsToZin(u)
    call zin_write_windows(u, winCmds, nWin)
    call save_undocked_plots(u)
    close(u)
  end subroutine

  subroutine gui_load_zin(path)
    use zoa_file_handler, only: getFileNameFromPath
    use zoa_output, only: zoa_emit
    use mod_zin_io, only: zin_read_windows, zin_read_undocked
    use macro_recorder, only: rec_suppress_begin, rec_suppress_end
    character(len=*), intent(in) :: path
    integer :: u, ios, i, nWin, nUnd
    character(len=16) :: winCmds(8)
    character(len=100) :: undTitles(50)
    integer :: undW(50), undH(50)
    open(newunit=u, file=trim(path), access='stream', form='unformatted', &
         status='old', action='read', iostat=ios)
    if (ios /= 0) then
      call zoa_emit("Could not read plot file "//trim(getFileNameFromPath(path)), "red")
      return
    end if
    ! The .zin is authoritative for this lens: start from an empty notebook.
    ! Replaying its plots and windows is Zoa's work, not a recorded command.
    call rec_suppress_begin()
    call zoatabMgr%closeAllTabsSilent()
    call zoatabMgr%restoreTabsFromZin(u)
    ! Reopen the windows that were open when it was saved. Windows already
    ! open stay open (their command just brings them forward).
    call zin_read_windows(u, winCmds, nWin)
    call zin_read_undocked(u, undTitles, undW, undH, nUnd)
    close(u)
    do i = 1, nWin
      call PROCESKDP(trim(winCmds(i)))
    end do
    ! Put the plots that were undocked back in their own windows.
    do i = 1, nUnd
      call undock_plot_by_title(trim(undTitles(i)), undW(i), undH(i))
    end do
    call rec_suppress_end()
  end subroutine

  ! Undocked plots, for the .zin: a plot is undocked when its notebook is not
  ! the main one.  Recorded by tab title with its window's current size.
  subroutine save_undocked_plots(u)
    use mod_zin_io, only: zin_write_undocked
    integer, intent(in) :: u
    character(len=100) :: titles(50)
    integer :: widths(50), heights(50), n, i
    type(c_ptr) :: win
    n = 0
    do i = 1, zoatabMgr%tabNum
      if (.not. allocated(zoatabMgr%tabInfo(i)%tabObj)) cycle
      if (c_associated(zoatabMgr%tabInfo(i)%tabObj%notebook, zoatabMgr%notebook)) cycle
      if (n >= size(titles)) exit
      n = n + 1
      titles(n) = zoatabMgr%getTabTitle(i)
      win = gtk_widget_get_ancestor(zoatabMgr%tabInfo(i)%tabObj%notebook, gtk_window_get_type())
      widths(n) = 0; heights(n) = 0
      if (c_associated(win)) then
        widths(n) = gtk_widget_get_width(win)
        heights(n) = gtk_widget_get_height(win)
      end if
    end do
    call zin_write_undocked(u, titles, widths, heights, n)
  end subroutine

  ! Undock the plot titled `title` (the Window > UnDock menu action) and size
  ! its window.  A title no longer present is skipped.
  subroutine undock_plot_by_title(title, w, h)
    character(len=*), intent(in) :: title
    integer, intent(in) :: w, h
    character(len=100), target, save :: tabName
    integer :: i
    type(c_ptr) :: win
    interface
      subroutine undock_Window(act, param, gdata) bind(c)
        import :: c_ptr
        type(c_ptr), value, intent(in) :: act, param, gdata
      end subroutine
    end interface

    do i = 1, zoatabMgr%tabNum
      if (.not. allocated(zoatabMgr%tabInfo(i)%tabObj)) cycle
      if (trim(zoatabMgr%getTabTitle(i)) /= trim(title)) cycle
      if (.not. c_associated(zoatabMgr%tabInfo(i)%tabObj%notebook, zoatabMgr%notebook)) return
      tabName = title
      call undock_Window(c_null_ptr, c_null_ptr, c_loc(tabName))
      if (w > 0 .and. h > 0) then
        win = gtk_widget_get_ancestor(zoatabMgr%tabInfo(i)%tabObj%notebook, gtk_window_get_type())
        if (c_associated(win)) call gtk_window_set_default_size(win, int(w, c_int), int(h, c_int))
      end if
      return
    end do
  end subroutine

  ! Startup: restore the plots saved with the auto-saved lens INITKDP reloads
  ! (Temp/currlens.zoa -> Temp/currlens.zin).  Nothing to do if none exists.
  subroutine gui_restore_startup_plots()
    use zoa_file_handler, only: getTempDirectory, getCurrentLensFileName, &
                                zinPathFromZoa, doesFileExist
    character(len=2048) :: zinPath
    zinPath = zinPathFromZoa(trim(getTempDirectory())//getCurrentLensFileName())
    if (doesFileExist(trim(zinPath))) call gui_load_zin(trim(zinPath))
  end subroutine

  subroutine gui_query_existing_plot(plot_code, plot_num, psm, found)
    use plot_setting_manager, only: zoaplot_setting_manager
    integer, intent(in) :: plot_code, plot_num
    type(zoaplot_setting_manager), intent(out) :: psm
    logical, intent(out) :: found
    integer :: objIdx
    found = zoatabMgr%doesPlotExist_new(plot_code, objIdx, plot_num)
    if (found) psm = zoatabMgr%tabInfo(objIdx)%tabObj%psm
  end subroutine

  subroutine gui_query_save_file(filename, dir, default_dir, filter, title, selected)
    use ui_dialogs, only: ui_new_file
    character(len=*), intent(inout) :: filename
    character(len=*), intent(out)   :: dir
    character(len=*), intent(in)    :: default_dir, filter, title
    logical, intent(out) :: selected
    selected = ui_new_file(my_window, filename, dir, default_dir, filter, title)
  end subroutine

  subroutine gui_show_macro_ui()
    use zoa_macro_ui, only: zoa_macrooperationsUI
    use global_widgets, only: macro_ui_window
    use gtk, only: gtk_window_present
    if (.not. c_associated(macro_ui_window)) then
      call zoa_macrooperationsUI(my_window)
    else
      call gtk_window_present(macro_ui_window)
    end if
  end subroutine


end module handlers
