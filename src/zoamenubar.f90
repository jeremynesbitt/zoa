
module zoamenubar

  use global_widgets
  use GLOBALS

  use gtk

  use g, only: g_usleep, g_main_context_iteration, g_main_context_pending, &
  & g_object_set_property, g_value_set_interned_string, g_variant_new_boolean, &
  & g_menu_new, g_menu_item_new, g_action_map_add_action, g_menu_append_item, &
  & g_object_unref, g_menu_append_section, g_menu_append_submenu, &
  & g_simple_action_new_stateful, g_variant_type_new, g_simple_action_new, &
  & g_variant_get_boolean, g_variant_get_string, g_variant_new_string, &
  & g_action_change_state, g_application_quit, g_simple_action_set_state, &
  & g_menu_item_set_attribute_value, g_variant_new_string, g_strdup


  !use, intrinsic :: iso_c_binding, only: c_int, c_ptr, c_null_ptr, c_null_char, C_NEW_LINE
  use, intrinsic :: iso_fortran_env, only: int64
  ! Pl Plot based inputs
  use, intrinsic :: iso_c_binding
  use cairo, only: cairo_get_target, cairo_image_surface_get_height, &
       & cairo_image_surface_get_width

  use plplot, PI => PL_PI
  use plplot_extra
  use gtk_draw_hl
  use gtk_hl_container
  use gtk_hl_button

  use gtk_hl_chooser


    implicit NONE
    !addNewMenuItemThatExecutesCommand(topLevelMenu, menuitemText, menuItemEvenName, arrayOfCommands)


! type zoamenubar
!
!   !integer, allocatable :: surface(:)
!   type(c_ptr) :: app, win
!
! end type zoamenubar
!
! interface zoamenubar
!     module procedure :: zoamenubar_constructor
! end interface zoamenubar
    character(len=100), target :: newLensCmd = "LEN NEW"
    character(len=100), target :: resAutoCmd = "RESAUTO"
    character(len=100), target :: seidelTableCmd = "SEIDEL; GO"
    character(len=100), target :: sinRayTraCmd = "SINRAYTRA; GO"
    character(len=100), target :: traCmd = "TRA; GO"
    character(len=100), target :: zrnCmd = "ZRN WAV"
    character(len=100), target :: besCmd = "BES"
    character(len=100), target :: zliCmd = "ZLI"
    character(len=100), target :: frzCmd = "FRZ"
    character(len=100), target :: vliCmd = "VLI"
    character(len=100), target :: repSysdata = "SYSDATA"
    character(len=100), target :: repSur = "SUR SA"
    character(len=100), target :: repInd = "IND"
    character(len=100), target :: repApe = "APE"
    character(len=100), target :: repEth = "ETH"
    character(len=100), target :: repGsc = "GSC"
    character(len=100), target :: repSol = "SOL"
    character(len=100), target :: repPkl = "PKL"
    character(len=100), target :: repTho = "THO"
    character(len=100), target :: helpIndxCmd = "HELP INDX"
    character(len=100), target :: helpTopCmd = "HELP"
    character(len=100), target :: pltSizeAutoCmd = "PLTSIZE AUTO"
    ! Help > Commands by Category: "HELP <category>", read from help/commands.txt
    integer, parameter :: MAX_HELP_CATS = 40
    character(len=100), target :: helpCatCmds(MAX_HELP_CATS)
    type(c_ptr) :: menu_Window



    interface
    function getNumberOfTabs()
      integer :: getNumberOfTabs
    end function
    function getTabName(tabNum)
      integer :: tabNum
      character(len=100) :: getTabName
    end function
    function isDocked(tabNum)
      integer :: tabNum
      logical :: isDocked
    end function
    function isTabOpen(tabNum)
      integer :: tabNum
      logical :: isTabOpen
    end function
    subroutine undock_Window(act, param, gdata) bind(c)
      import:: c_ptr
       type(c_ptr), value, intent(in) :: act, param, gdata
    end subroutine
  subroutine dock_Window(act, param, gdata) bind(c)
     import :: c_ptr
    type(c_ptr), value, intent(in) :: act, param, gdata
  end subroutine  
  function getTabParentNotebook(tabIdx)
    import :: c_ptr
    integer, intent(in) :: tabIdx
    type(c_ptr) :: getTabParentNotebook
  end function

    end interface




contains

  subroutine populatezoamenubar(win)

    use zoa_macro_ui
    use zoa_glass_ui


    type(c_ptr), intent(in) :: win

    type(c_ptr) :: act_quit
    type(c_ptr) :: menubar, menu, section1, section2, section3, &
      & menu_item_quit

    type(c_ptr) :: menu_lens, section1_lens
    type(c_ptr) :: menu_paraxial, act_firstorder, menu_item_firstorder
    type(c_ptr) :: menu_imagEval, menu_wavefront, menu_optimization

    type(c_ptr) :: menu_macro
    type(c_ptr) :: menu_edit, menu_diff

    type(c_ptr) :: act_editlensrad, menu_item_editlensrad

    type(c_ptr) :: act_glassDisplay, menu_item_glass
 

    type(c_ptr) :: menu_import, menu_export


    character(len=100), target :: pltAst = "FIE; GO"
    character(len=100), target :: pltSpd = "SPO FLD; GO"
    character(len=100), target :: pltSpdThf = "SPO THF; GO"
    character(len=100), target :: pltRMS = "PLTRMS; GO"
    !character(len=100), target :: pltSPR = "SPR"
    character(len=100), target :: pltSPR = "PLTRMS; RMSDATA SPOT; GO"
    character(len=100), target :: pltRAD = "RAD; GO"
    character(len=100), target :: anaWAV = "WAV; NOM Y; GO"
    character(len=100), target :: pltFMA = "FMA; GO"
    character(len=100), target :: pltFOO = "FOO; DAP Y; GO"

    character(len=100), target :: syscon = "SYSCON"
    character(len=100), target :: undoCmd = "UNDO"
    character(len=100), target :: redoCmd = "REDO"
    character(len=100), target :: drawCmd = "VIE; GO"
    character(len=100), target :: seidelCmd = "PLOTTHO; GO"
    character(len=100), target :: macroCmd = "MACROUI"
    ! Macro recording: Stop uses a bare RECMACRO 0 so a save dialog asks for
    ! the file (default: the macro folder).
    character(len=100), target :: recMacroStartCmd = "RECMACRO 1"
    character(len=100), target :: recMacroStopCmd = "RECMACRO 0"
    character(len=100), target :: zernFldCmd = "ZRNFLD; GO"
    character(len=100), target :: opdPltCmd = "PMA; GO"    
    
    character(len=100), target :: fanCmd = "RIM;GO"    
    character(len=100), target :: psfCmd = "PSF;GO"    
    character(len=100), target :: mtfCmd = "MTF;GO"
    character(len=100), target :: mtfThfCmd = "MTF THF; GO"

    character(len=100), target :: fioCmd = "FIO"

    character(len=100), target :: autuiCmd = "AUTUI"



    act_quit = g_simple_action_new ("quit"//c_null_char, c_null_ptr)


    menubar = g_menu_new ()
    menu = g_menu_new ()
    menu_edit = g_menu_new()
    menu_import = g_menu_new()
    menu_export = g_menu_new()

    menu_lens = g_menu_new()
    menu_macro = g_menu_new()
    menu_imagEval = g_menu_new()
    menu_diff = g_menu_new()
    menu_wavefront = g_menu_new()
    menu_optimization = g_menu_new()
    menu_Window = g_menu_new()

    call g_menu_append_submenu (menubar, "File"//c_null_char, menu)
    call addCommandMenuItem(menu, "New Lens", &
    & "NewLens", newLensCmd, win)    
    call addFuncMenuItem(menu, "Open .zoa File", "OpenZoa", c_funloc(open_zoa), win)
    call addCommandMenuItem(menu, "Restore Autosave (RESAUTO)", &
    & "RestoreAutosave", resAutoCmd, win)
    call addFuncMenuItem(menu, "Save .zoa File", "SaveZoa", c_funloc(save_zoa), win)
    call addFuncMenuItem(menu, "Export Current Plot to PNG", "ExportPlotPng", &
    & c_funloc(export_plot_png), win)

    call g_menu_append_submenu (menu, "Import"//c_null_char, menu_import)
    call g_menu_append_submenu (menu, "Export"//c_null_char, menu_export)
    call addFuncMenuItem(menu, "Preferences", "Preferences", c_funloc(zoa_preferencesUI), win)

    call g_menu_append_submenu (menubar, "Edit"//c_null_char, menu_edit)
    call g_menu_append_submenu (menubar, "Macro"//c_null_char, menu_macro)

    !act_macrooperations = g_simple_action_new("MacroOperations"//c_null_char, c_null_ptr)
    !call g_action_map_add_action (win, act_macrooperations)
    !call g_signal_connect (act_macrooperations, "activate"//c_null_char, c_funloc(zoa_macrooperationsUI), win)

    !menu_item_macrooperations = g_menu_item_new ("Macro Operations"//c_null_char, "win.MacroOperations"//c_null_char)



    call addCommandMenuItem(menu_macro, "Macro Operations", &
    & "MacroOperations", macroCmd, win)
    call addCommandMenuItem(menu_macro, "Record Macro", &
    & "RecordMacro", recMacroStartCmd, win)
    call addCommandMenuItem(menu_macro, "Stop Recording...", &
    & "StopRecordingMacro", recMacroStopCmd, win)

    !call g_menu_append_item (menu_macro, menu_item_macrooperations)

    ! Save Macro
    !act_macrosave = g_simple_action_new("MacroSave"//c_null_char, c_null_ptr)
    !call g_action_map_add_action (win, act_macrosave)
    !call g_signal_connect (act_macrosave, "activate"//c_null_char, c_funloc(zoa_macrosaveUI), win)
    !menu_item_macrosave = g_menu_item_new ("Save Macro Directory"//c_null_char, "win.MacroSave"//c_null_char)
    !call g_menu_append_item (menu_macro, menu_item_macrosave)



    !Pseudocode for new type
    !addNewMenuItemThatExecutesCommand(topLevelMenu, menuitemText, menuItemEvenName, arrayOfCommands)


    ! Restore Macro
    !act_macrorestore = g_simple_action_new("MacroRestore"//c_null_char, c_null_ptr)
    !call g_action_map_add_action (win, act_macrorestore)
    !call g_signal_connect (act_macrorestore, "activate"//c_null_char, c_funloc(zoa_macrorestoreUI), win)
    !menu_item_macrorestore = g_menu_item_new ("Restore Macro Directory"//c_null_char, "win.MacroRestore"//c_null_char)
    !call g_menu_append_item (menu_macro, menu_item_macrorestore)

    ! Macro Manual
    !act_macromanual = g_simple_action_new("MacroManual"//c_null_char, c_null_ptr)
    !call g_action_map_add_action (win, act_macromanual)
    !call g_signal_connect (act_macromanual, "activate"//c_null_char, c_funloc(zoa_macromanualUI), win)
    !menu_item_macromanual = g_menu_item_new ("Open Macro Manual"//c_null_char, "win.MacroManual"//c_null_char)
    !call g_menu_append_item (menu_macro, menu_item_macromanual)

    !call addCommandMenuItem(menu_macro, "TestText", "TestEvent", tstTarget, win)
    !call addCommandMenuItem(menu_macro, "TestSecond", "TestSecondEvent", tstTarget2, win)

    !call tstMenuType%addCommandMenuItem(menu_macro, "TestText", "TestEvent", "TestCommand", win)
    call addCommandMenuItem(menu_imagEval, "Plot Astigmatism, Distortion, and Field Curvature", &
    & "PltAst", pltAst, win)

    ! Spot Diagram submenu: per field, or one field through focus (the
    ! focus positions are the system's FFO/IFO/NFO)
    block
      type(c_ptr) :: menu_spot
      menu_spot = g_menu_new()
      call addCommandMenuItem(menu_spot, "Spot Diagram through Field", &
      & "PltSPD", pltSpd, win)
      call addCommandMenuItem(menu_spot, "Spot Diagram through Focus", &
      & "PltSPDTHF", pltSpdThf, win)
      call g_menu_append_submenu(menu_imagEval, "Spot Diagram"//c_null_char, menu_spot)
    end block

    call addCommandMenuItem(menu_imagEval, "RMS Wavefront Error vs Field", &
    & "RMSFIELD", pltRms, win)

    call addCommandMenuItem(menu_imagEval, "Spot Size vs Field", &
    & "PltSPR", pltSPR, win)

    call addCommandMenuItem(menu_imagEval, "Radial Energy (RAD)", &
    & "PltRAD", pltRAD, win)

    call addCommandMenuItem(menu_imagEval, "Wavefront Analysis (WAV)", &
    & "AnaWAV", anaWAV, win)

    call addCommandMenuItem(menu_imagEval, "Field Map (FMA)", &
    & "PltFMA", pltFMA, win)

    call addCommandMenuItem(menu_imagEval, "Footprint (FOO)", &
    & "PltFOO", pltFOO, win)

    call addCommandMenuItem(menu_imagEval, "Transmission (TRA)", &
    & "AnaTRA", traCmd, win)

    ! Lens Menu
    call g_menu_append_submenu (menubar, "Lens"//c_null_char, menu_lens)

    !Edit Lens
    call addCommandMenuItem(menu_edit, "System Configuration", &
    & "SYSCON", syscon, win)
    ! Undo/Redo (also bound to Cmd+Z / Cmd+Shift+Z via win.Undo/win.Redo accels)
    call addCommandMenuItem(menu_edit, "Undo", "Undo", undoCmd, win)
    call addCommandMenuItem(menu_edit, "Redo", "Redo", redoCmd, win)
    !act_sysconfig   = g_simple_action_new("EditSysConfig"//c_null_char, c_null_ptr)
    !call g_action_map_add_action (win, act_sysconfig)
    !call g_signal_connect (act_sysconfig, "activate"//c_null_char, c_funloc(editSysConfigUI), win)
    !menu_item_editsysconfig = g_menu_item_new ("System Configuration"//c_null_char, "win.EditSysConfig"//c_null_char)
    !call g_menu_append_item (menu_lens, menu_item_editsysconfig)

    act_editlensrad = g_simple_action_new("EditLensRad"//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, act_editlensrad)
    call g_signal_connect (act_editlensrad, "activate"//c_null_char, c_funloc(zoa_editLensRadUI), win)
    menu_item_editlensrad = g_menu_item_new ("Edit Lens (Radius Mode)"//c_null_char, "win.EditLensRad"//c_null_char)
    call g_menu_append_item (menu_lens, menu_item_editlensrad)


    ! Lens Sub Menus
    !call addFuncMenuItem(menu_lens, "Tst Draw Lens", "TstDrawLens", c_funloc(drawLens_activated), win)
    call addCommandMenuItem(menu_lens, "Draw Lens", &
    & "DrawLens", drawCmd, win)

    act_glassDisplay = g_simple_action_new("GlassDisplay"//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, act_glassdisplay)
    call g_signal_connect (act_glassDisplay, "activate"//c_null_char, c_funloc (glassmanagerUI), win)
    menu_item_glass = g_menu_item_new ("Display Glass"//c_null_char, "win.GlassDisplay"//c_null_char)
    call g_menu_append_item (menu_lens, menu_item_glass)

    call addFuncMenuItem(menu_lens, "Scale Lens... (SCA)", "ScaleLens", c_funloc(open_scale_dialog), win)
    call addCommandMenuItem(menu_lens, "Find Best Focus (BES)", "BestFocus", besCmd, win)

    ! Surface operations (also on the lens editor's right-click menu)
    block
      type(c_ptr) :: menu_surfops
      menu_surfops = g_menu_new()
      call addFuncMenuItem(menu_surfops, "Break Cemented Surface... (BRE)", "SurfBRE", &
      & c_funloc(prompt_bre), win)
      call addFuncMenuItem(menu_surfops, "Copy Surfaces... (COP)", "SurfCOP", &
      & c_funloc(prompt_cop), win)
      call addFuncMenuItem(menu_surfops, "Flip Surfaces... (FLY)", "SurfFLY", &
      & c_funloc(prompt_fly), win)
      call g_menu_append_submenu(menu_lens, "Surface Operations"//c_null_char, menu_surfops)
    end block

    ! Zoom / multi-configuration
    block
      type(c_ptr) :: menu_config
      menu_config = g_menu_new()
      call addFuncMenuItem(menu_config, "Switch Configuration... (POS)", "ConfigPOS", &
      & c_funloc(prompt_pos), win)
      call addFuncMenuItem(menu_config, "Keep One Configuration... (DEZ)", "ConfigDEZ", &
      & c_funloc(prompt_dez), win)
      call addCommandMenuItem(menu_config, "List Configurations (ZLI)", "ConfigZLI", zliCmd, win)
      call g_menu_append_submenu(menu_lens, "Configurations"//c_null_char, menu_config)
    end block


    menu_paraxial = g_menu_new()

    call g_menu_append_submenu (menubar, "Paraxial"//c_null_char, menu_paraxial)
    act_firstorder = g_simple_action_new("ParaFirstOrder"//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, act_firstorder)

    call g_signal_connect (act_firstorder, "activate"//c_null_char, c_funloc(paraxfirstorder_activated), win)

    menu_item_firstorder = g_menu_item_new ("First Order Parameters"//c_null_char, "win.ParaFirstOrder"//c_null_char)
    call g_menu_append_item (menu_paraxial, menu_item_firstorder)

    call addCommandMenuItem(menu_paraxial, "Paraxial Ray Trace", &
    & "FIO", fioCmd, win)    

    call addCommandMenuItem(menu_paraxial, "Seidel Aberrations Plot", &
    & "Seidel", seidelCmd, win)
    call addCommandMenuItem(menu_paraxial, "Seidel Coefficients Table (SEIDEL)", &
    & "SeidelTable", seidelTableCmd, win)
    call addCommandMenuItem(menu_paraxial, "Single Ray Trace (SINRAYTRA)", &
    & "SingleRayTrace", sinRayTraCmd, win)

    call g_menu_append_submenu (menubar, "Wavefront Analysis"//c_null_char, menu_wavefront)

    call addCommandMenuItem(menu_wavefront, "Zernike Coefficients vs Field", &
    & "ZernikeVsField", zernFldCmd, win)

    call addCommandMenuItem(menu_wavefront, "Optical Path Difference Plot", &
    & "OPDPlot", opdPltCmd, win)

    call addCommandMenuItem(menu_wavefront, "Transverse Aberration Ray Fans", &
    & "FANPlot", fanCmd, win)

    call addCommandMenuItem(menu_wavefront, "Zernike Coefficients (ZRN)", &
    & "ZernikeTable", zrnCmd, win)

    ! Diffraction Plots
    call g_menu_append_submenu (menubar, "Diffraction Analysis"//c_null_char, menu_diff)    
    call addCommandMenuItem(menu_diff, "Point Spread Function", &
    & "PSFPlot", psfCmd, win)    
    ! MTF submenu: vs frequency, or one frequency through focus (the focus
    ! positions are the system's FFO/IFO/NFO)
    block
      type(c_ptr) :: menu_mtf
      menu_mtf = g_menu_new()
      call addCommandMenuItem(menu_mtf, "MTF vs Frequency", &
      & "MTFPlot", mtfCmd, win)
      call addCommandMenuItem(menu_mtf, "MTF through Focus", &
      & "MTFPlotTHF", mtfThfCmd, win)
      call g_menu_append_submenu(menu_diff, "Modulation Transfer Function"//c_null_char, menu_mtf)
    end block

    call g_menu_append_submenu (menubar, "Image Evaluation"//c_null_char, menu_imagEval)

    ! Optimization
    call g_menu_append_submenu (menubar, "Optimization"//c_null_char, menu_optimization)
    call addCommandMenuItem(menu_optimization, "Optimization UI", &
    & "OptimizationUI", autuiCmd, win)
    call addFuncMenuItem(menu_optimization, "Vary Surfaces... (VAR)", "OptVAR", &
    & c_funloc(prompt_var), win)
    call addCommandMenuItem(menu_optimization, "Freeze All Variables (FRZ)", &
    & "OptFRZ", frzCmd, win)
    call addCommandMenuItem(menu_optimization, "List Variables (VLI)", &
    & "OptVLI", vliCmd, win)

    ! Reports: the listing commands, output to the terminal
    block
      type(c_ptr) :: menu_reports
      menu_reports = g_menu_new()
      call g_menu_append_submenu(menubar, "Reports"//c_null_char, menu_reports)
      call addCommandMenuItem(menu_reports, "System Data (SYSDATA)", "RepSYSDATA", repSysdata, win)
      call addCommandMenuItem(menu_reports, "Surface Data (SUR)", "RepSUR", repSur, win)
      call addCommandMenuItem(menu_reports, "Refractive Indices (IND)", "RepIND", repInd, win)
      call addCommandMenuItem(menu_reports, "Apertures (APE)", "RepAPE", repApe, win)
      call addCommandMenuItem(menu_reports, "Edge Thickness (ETH)", "RepETH", repEth, win)
      call addCommandMenuItem(menu_reports, "Global Coordinates (GSC)", "RepGSC", repGsc, win)
      call addCommandMenuItem(menu_reports, "Solves (SOL)", "RepSOL", repSol, win)
      call addCommandMenuItem(menu_reports, "Pickups (PKL)", "RepPKL", repPkl, win)
      call addCommandMenuItem(menu_reports, "Variables (VLI)", "RepVLI", vliCmd, win)
      call addCommandMenuItem(menu_reports, "Third-Order Aberrations (THO)", "RepTHO", repTho, win)
    end block

    call g_menu_append_submenu(menubar, "Window"//c_null_char, menu_Window)

    call populateWindowMenu(win)
    call addFuncMenuItem(menu_Window, "Plot Size... (PLTSIZE)", "PlotSize", &
    & c_funloc(prompt_pltsize), win)
    call addCommandMenuItem(menu_Window, "Plot Size: Follow Window (PLTSIZE AUTO)", &
    & "PlotSizeAuto", pltSizeAutoCmd, win)

    call populateHelpMenu(menubar, win)


    section1 = g_menu_new ()
    section2 = g_menu_new ()
    section3 = g_menu_new ()
    section1_lens = g_menu_new()
    menu_item_quit = g_menu_item_new ("Quit"//c_null_char, "app.quit"//c_null_char)

    !call g_menu_item_set_attribute_value(menu_item_quit, "accel"//c_null_char, &
    !& g_variant_new_string("<Meta>q"//c_null_char))

    call g_signal_connect (act_quit, "activate"//c_null_char, c_funloc (quit_activated), app)


    call g_action_map_add_action (app, act_quit)
    call g_menu_append_item (section3, menu_item_quit)

    !call g_menu_append_item (section1_lens, menu_item_drawLens)

    call g_object_unref (menu_item_quit)

    call g_menu_append_section (menu, c_null_char, section1)
    call g_menu_append_section (menu, c_null_char, section3)

    !call g_menu_append_section (menu_lens, "Draw Lens"//c_null_char, section1_lens)

    !call addFuncMenuItem(menu_import, "CodeV .seq File", &
    !& "CV2PRG", c_funloc(ui_open_file), win)

    call addFuncMenuItem(menu_import, "CodeV .seq file", "ImpCodeV", c_funloc(import_codeV), win)
    call addFuncMenuItem(menu_import, "Zemax .zmx file", "ImpZemax", c_funloc(import_zemax), win)

    call addFuncMenuItem(menu_export, "CodeV .seq file", "ExpCodeV", c_funloc(export_codeV), win)
    call addFuncMenuItem(menu_export, "Zemax .zmx file", "ExpZemax", c_funloc(export_zemax), win)


    !call addCommandMenuItem(menu_import, "CodeV .seq File", &
    !& "CV2PRG", cv2prg, win)

    !PRINT *, "APP In Activate is ", app

    !call gtk_application_set_accels_for_action(app, &
    !& "app.quit"//c_null_char, "<Meta>q"//c_null_char//c_null_char)


    call gtk_application_set_menubar (app, menubar)


    call gtk_application_window_set_show_menubar (win, TRUE)

    !g_listenv


  end subroutine


  subroutine populateWindowMenu(win)
    use strings
    use zoa_ui
    ! This menu will handle docking/undocking of windows and assoicated options
    type(c_ptr) :: menu_dock, menu_undock, win
    integer :: i
    character(len=100) :: tabName


    menu_dock   = g_menu_new()
    menu_undock = g_menu_new()

    i = 0
    do i=1,getNumberOfTabs()
      ! a closed tab's slot stays empty until reused (crashed here)
      if (.not. isTabOpen(i)) cycle
      tabName = trim(getTabName(i))
      call removesp(tabName)
      if (isDocked(i)) then
        call addFuncMenuItem(menu_undock, trim(getTabName(i)), "UnDock"//trim(tabName)//c_null_char, c_funloc(undock_Window), win, &
        & g_strdup(getTabName(i)))
      else
        call addFuncMenuItem(menu_dock, trim(getTabName(i)), "Dock"//trim(tabName)//c_null_char, c_funloc(dock_Window), win, getTabParentNotebook(i))
      end if
    end do

    call g_menu_append_submenu (menu_Window, "UnDock"//c_null_char, menu_undock)
    call g_menu_append_submenu (menu_Window, "Dock"//c_null_char, menu_dock)

    
    



  end subroutine

  ! Help: the command reference, and each category's commands (the category
  ! names come from help/commands.txt, in alphabetical order as HELP lists them)
  subroutine populateHelpMenu(menubar, win)
    use zoa_file_handler, only: findHelpDataFile
    use type_utils, only: int2str
    type(c_ptr), intent(in) :: menubar, win
    type(c_ptr) :: menu_help, menu_cats
    character(len=1024) :: path
    character(len=300) :: line
    character(len=60) :: cats(MAX_HELP_CATS), tc
    integer :: u, ios, n, i, j

    menu_help = g_menu_new()
    call g_menu_append_submenu(menubar, "Help"//c_null_char, menu_help)
    call addCommandMenuItem(menu_help, "Command Reference (HELP INDX)", "HelpIndx", helpIndxCmd, win)
    call addCommandMenuItem(menu_help, "Help Topics (HELP)", "HelpTop", helpTopCmd, win)

    n = 0
    path = findHelpDataFile()
    if (len_trim(path) == 0) return
    open(newunit=u, file=trim(path), status='old', action='read', iostat=ios)
    if (ios /= 0) return
    do
      read(u, '(A)', iostat=ios) line
      if (ios /= 0) exit
      if (line(1:5) /= '#CAT ') cycle
      tc = adjustl(line(6:))
      if (len_trim(tc) == 0) cycle
      if (any(cats(1:n) == tc)) cycle
      if (n >= MAX_HELP_CATS) cycle
      n = n + 1
      cats(n) = tc
    end do
    close(u)
    do i = 1, n - 1
      do j = i + 1, n
        if (cats(j) < cats(i)) then
          tc = cats(i); cats(i) = cats(j); cats(j) = tc
        end if
      end do
    end do

    menu_cats = g_menu_new()
    do i = 1, n
      helpCatCmds(i) = 'HELP '//trim(cats(i))
      call addCommandMenuItem(menu_cats, trim(cats(i)), "HelpCat"//trim(int2str(i)), &
      & helpCatCmds(i), win)
    end do
    if (n > 0) call g_menu_append_submenu(menu_help, "Commands by Category"//c_null_char, menu_cats)
  end subroutine

  ! ---- menu items that ask for surface numbers / a configuration ----

  integer function lastSurf()
    use mod_system, only: sys_last_surf
    lastSurf = max(1, nint(sys_last_surf()))
  end function

  integer function numConfigs()
    use zoom_manager, only: zoom_num_configs
    numConfigs = max(1, zoom_num_configs())
  end function

  integer function currConfig()
    use zoom_manager, only: zoom_current_config
    currConfig = max(1, zoom_current_config())
  end function

  subroutine prompt_pltsize(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Plot Size (PLTSIZE)", "PLTSIZE %1 %2", &
    & [character(len=20) :: "Width (pixels)", "Height (pixels)"], [50, 50], [10000, 10000], &
    & [800, 600], note="Fix the active plot's size; Window > Plot Size: Follow Window undoes it.")
  end subroutine

  subroutine open_scale_dialog(act, param, gdata) bind(c)
    use ui_scale_dialog, only: scale_dialog_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call scale_dialog_open(my_window)
  end subroutine

  subroutine prompt_bre(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Break Cemented Surface (BRE)", "BRE S%1", &
    & [character(len=20) :: "Surface"], [1], [lastSurf()-1], [1], &
    & note="Insert an air-spaced copy of the cemented surface ahead of it.")
  end subroutine

  subroutine prompt_cop(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Copy Surfaces (COP)", "COP S%1..%2 S%3", &
    & [character(len=20) :: "First surface", "Last surface", "Insert ahead of"], &
    & [1, 1, 1], [lastSurf()-1, lastSurf()-1, lastSurf()], [1, 2, lastSurf()], &
    & note="Copy surfaces and insert the copies ahead of a surface.")
  end subroutine

  subroutine prompt_fly(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Flip Surfaces (FLY)", "FLY S%1..%2", &
    & [character(len=20) :: "First surface", "Last surface"], &
    & [1, 1], [lastSurf()-1, lastSurf()-1], [1, 2], &
    & note="Reverse the order of a range of surfaces.")
  end subroutine

  subroutine prompt_var(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Vary Surfaces (VAR)", "VAR S%1..%2", &
    & [character(len=20) :: "First surface", "Last surface"], &
    & [1, 1], [lastSurf(), lastSurf()], [1, lastSurf()-1], &
    & note="Make every free curvature, thickness and aspheric term of the surfaces a variable.")
  end subroutine

  subroutine prompt_pos(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Switch Configuration (POS)", "POS %1", &
    & [character(len=20) :: "Configuration"], [1], [numConfigs()], [currConfig()])
  end subroutine

  subroutine prompt_dez(act, param, gdata) bind(c)
    use ui_command_prompt, only: command_prompt_open
    type(c_ptr), value, intent(in) :: act, param, gdata
    call command_prompt_open(my_window, "Keep One Configuration (DEZ)", "DEZ %1", &
    & [character(len=20) :: "Configuration"], [1], [numConfigs()], [currConfig()], &
    & note="Keep this configuration as the lens and remove the zoom data.")
  end subroutine

  subroutine paraxfirstorder_activated(act, avalue, data) bind(c)
      type(c_ptr), value, intent(in) :: act, avalue, data

      character(len=100) :: ftext

      ftext = "OCDY"
      CALL PROCESKDP(ftext)


  end subroutine

  subroutine editSysConfigUI(act, avalue, win) bind(c)

     type(c_ptr), value, intent(in) :: act, avalue, win
     call PROCESKDP('SYSCON')

  end subroutine

  subroutine zoa_editLensRadUI(act, avalue, win) bind(c)
    type(c_ptr), value, intent(in) :: act, avalue, win

    call PROCESKDP('EDIT')

  end subroutine

  subroutine import_zemax(act, avalue, win) bind(c)
    use zoa_file_handler, only: getFileNameFromPath, getZemaxDir, getCodeVDir, setCodeVDir
    use ui_dialogs
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    character(len=1024) :: existingCodeVDir
    logical :: fileSelected


    fileSelected = ui_open_file(win, fileName, cdir, trim(getZemaxDir()), "*.zmx", "Zemax .zmx File")

    if (fileSelected) then


     ! Set CodeV Dir
     existingCodeVDir = getCodeVDir()
     call setCodeVDir(trim(cdir))
     CALL PROCESKDP('ZMX2PRG '//trim(getFileNameFromPath(trim(fileName))))
     call setCodeVDir(trim(existingCodeVDir))
    end if
    ! Restore CodeVDir

  end subroutine

  subroutine import_codev(act, avalue, win) bind(c)
    use zoa_file_handler, only: getFileNameFromPath, getCodeVDir, setCodeVDir
    use ui_dialogs
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    character(len=1024) :: existingCodeVDir
    logical :: fileSelected


    fileSelected = ui_open_file(win, fileName, cdir, trim(getCodeVDir()), "*.seq", "CodeV .seq File")

    if (fileSelected) then


     ! Set CodeV Dir
     existingCodeVDir = getCodeVDir()
     call setCodeVDir(trim(cdir))
     CALL PROCESKDP('CV2PRG '//trim(getFileNameFromPath(trim(fileName))))
     call setCodeVDir(trim(existingCodeVDir))
    end if
    ! Restore CodeVDir

  end subroutine

  ! File > Export: a save dialog, then the export command (ZOA2CV / ZOA2ZMX),
  ! which writes into the CODE V folder -- pointed at the chosen folder for
  ! the call, as File > Import does for CV2PRG / ZMX2PRG.
  subroutine export_codev(act, avalue, win) bind(c)
    use zoa_file_handler, only: getFileNameFromPath, getCodeVDir, setCodeVDir
    use zoa_ui_callbacks, only: query_save_file
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    character(len=1024) :: existingCodeVDir
    logical :: fileSelected

    fileName = ''
    call query_save_file(fileName, cdir, trim(getCodeVDir()), "*.seq", "CodeV .seq File", fileSelected)
    if (fileSelected) then
     existingCodeVDir = getCodeVDir()
     call setCodeVDir(trim(cdir))
     CALL PROCESKDP('ZOA2CV '//trim(getFileNameFromPath(trim(fileName))))
     call setCodeVDir(trim(existingCodeVDir))
    end if
  end subroutine

  subroutine export_zemax(act, avalue, win) bind(c)
    use zoa_file_handler, only: getFileNameFromPath, getZemaxDir, getCodeVDir, setCodeVDir
    use zoa_ui_callbacks, only: query_save_file
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    character(len=1024) :: existingCodeVDir
    logical :: fileSelected

    fileName = ''
    call query_save_file(fileName, cdir, trim(getZemaxDir()), "*.zmx", "Zemax .zmx File", fileSelected)
    if (fileSelected) then
     existingCodeVDir = getCodeVDir()
     call setCodeVDir(trim(cdir))
     CALL PROCESKDP('ZOA2ZMX '//trim(getFileNameFromPath(trim(fileName))))
     call setCodeVDir(trim(existingCodeVDir))
    end if
  end subroutine

  subroutine open_zoa(act, avalue, win) bind(c)
    use zoa_file_handler, only: getFileNameFromPath, getFileSep, getProjectDir
    use ui_dialogs
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    logical :: fileSelected

    fileSelected = ui_open_file(win, fileName, cdir, trim(getProjectDir()), "*.zoa", "Zoa File")

    if (fileSelected) then


     ! Shared lens-restore sequence (reset-if-needed + load + typed-store
     ! rebuild + undo baseline) -- same path RES/RESAUTO use. Called via the
     ! external LOAD_ZOA_FILE shim (implicit interface, no `use codeV_commands`)
     ! to avoid a module dependency cycle: codev_commands -> lens_editor ->
     ! handlers -> zoamenubar.
     call LOAD_ZOA_FILE(trim(fileName))

    end if


  end subroutine


  subroutine save_zoa(act, avalue, win) bind(c)
    use zoa_file_handler
    use ui_dialogs
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    character(len=1024) :: currDir
    logical :: fileSelected

    integer :: n, ios
    character(len=256) :: line


    fileSelected = ui_new_file(win, fileName, cdir, trim(getProjectDir()), "*.zoa", "Zoa File")

    if (fileSelected) then


     currDir = getSaveDirectory()
     call setSaveDirectory(trim(cdir))

     call PROCESKDP('SAV '//trim(getFileNameFromPath(fileName)))

     call setSaveDirectory(trim(currDir))
    end if

  end subroutine 

  ! File > Export Current Plot to PNG.  Picks a destination, then hands the
  ! work to the EXPORTPNG command so the menu and the CLI take the same path
  ! (and the command shows up in the terminal log like any other).
  subroutine export_plot_png(act, avalue, win) bind(c)
    use zoa_file_handler, only: getProjectDir
    use ui_dialogs
    use zoa_output, only: zoa_emit
    use strings, only: lowercase
    type(c_ptr), value, intent(in) :: act, avalue, win
    character(len=500) :: fileName
    character(len=500) :: cdir
    logical :: fileSelected
    integer :: n

    fileSelected = ui_new_file(win, fileName, cdir, trim(getProjectDir()), &
    & "*.png", "PNG Image")
    if (.not. fileSelected) return

    ! The chooser's filter does not force the suffix, and a name typed without
    ! one would otherwise write a PNG that nothing recognises as an image.
    n = len_trim(fileName)
    if (n < 4) then
      fileName = trim(fileName)//".png"
    else if (lowercase(fileName(n-3:n)) /= ".png") then
      fileName = trim(fileName)//".png"
    end if

    call PROCESKDP('EXPORTPNG '//trim(fileName))

  end subroutine

  subroutine zoa_preferencesUI(act, param, gdata) bind(c)
    use ui_preferences
    use global_widgets, only: preferences_window, my_window
    type(c_ptr), value, intent(in) :: act, param, gdata
    if (.not. c_associated(preferences_window)) then
      call preferences_new(my_window)
    end if
  end subroutine

  subroutine quit_activated (act, param, win) bind(c)
    type(c_ptr), value, intent(in) :: act, param, win

    call g_application_quit (app)
  end subroutine

  !addNewMenuItemThatExecutesCommand(topLevelMenu, menuitemText, menuItemEvenName, arrayOfCommands)
  subroutine genericMenuCommandCallback(act, param, gdata) bind(c)
    use gtk_sup
    use zoa_ui_callbacks, only: notify_replot_flush
    implicit none
    type(c_ptr), value, intent(in) :: act, param, gdata
    character(len=80) :: fstring

    call C_F_string_ptr(gdata, fstring)

    CALL PROCESKDP(fstring)
    ! Menu/accelerator commands bypass name_enter; flush at this top level so a
    ! lens-changing command (incl. UNDO/REDO) refreshes plots and records its snapshot.
    call notify_replot_flush()

  end subroutine

  subroutine addFuncMenuItem(topLevelMenu, menuItemText, menuItemEventName, funcPointer, win, data)
    integer :: numCommands
    type(c_ptr) :: topLevelMenu, win
    character(len=*) :: menuItemText, menuItemEventName
    type(c_funptr) :: funcPointer
    type(c_ptr), optional :: data

    character(len=100), pointer :: ptr
    type(c_ptr) ::menuAction, menuItem



    menuAction = g_simple_action_new(menuItemEventName//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, menuAction)
    if (present(data)) then 
      call g_signal_connect (menuAction, "activate"//c_null_char, funcPointer, data)
    else
    call g_signal_connect (menuAction, "activate"//c_null_char, funcPointer, c_null_ptr)
    end if
    !PRINT *, "menuItemEventName is ", menuItemEventName
    menuItem = g_menu_item_new (menuItemText//c_null_char, "win."//menuItemEventName//c_null_char)
    call g_menu_append_item (topLevelMenu, menuItem)

  end subroutine

  subroutine addCommandIconMenuItem(widget, singleCommand)
    implicit none
    type(c_ptr) :: widget
    character(len=*), target, intent(in) :: singleCommand
    character(len=len(singleCommand)), pointer :: ptr

    ptr =>singleCommand


    call g_signal_connect(widget, 'clicked'//c_null_char, &
    & c_funloc(genericMenuCommandCallback), c_loc(ptr))

  end subroutine

  subroutine addWindowMenuItem(topLevelMenu, menuItemText, menuItemEventName, funcPointer, win, tabNum)
    use type_utils
    use zoa_ui
    integer :: numCommands
    type(c_ptr) :: topLevelMenu, win
    character(len=*) :: menuItemText, menuItemEventName
    type(c_funptr) :: funcPointer
    integer, target, intent(in) :: tabNum

    integer, pointer :: ptr
    type(c_ptr) ::menuAction, menuItem

    ptr=>tabNum

    menuAction = g_simple_action_new(menuItemEventName//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, menuAction)
    call g_signal_connect (menuAction, "activate"//c_null_char, funcPointer, c_loc(ptr))
    
    !call g_signal_connect (menuAction, "activate"//c_null_char, funcPointer, c_loc(ptr))
    !PRINT *, "menuItemEventName is ", menuItemEventName
    menuItem = g_menu_item_new (menuItemText//c_null_char, "win."//menuItemEventName//c_null_char)
    call g_menu_append_item (topLevelMenu, menuItem)

  end subroutine



  subroutine addCommandMenuItem(topLevelMenu, menuItemText, menuItemEventName, singleCommand, win)
    use g

    integer :: numCommands
    type(c_ptr) :: topLevelMenu, win
    character(len=*) :: menuItemText, menuItemEventName
    character(len=*), target, intent(in) :: singleCommand
    character(len=len(singleCommand)), pointer :: ptr
    type(c_ptr) ::menuAction, menuItem

    ptr =>singleCommand


    menuAction = g_simple_action_new(menuItemEventName//c_null_char, c_null_ptr)
    call g_action_map_add_action (win, menuAction)
    call g_signal_connect (menuAction, "activate"//c_null_char, c_funloc(genericMenuCommandCallback), c_loc(ptr))
    !PRINT *, "menuItemEventName is ", menuItemEventName
    menuItem = g_menu_item_new (menuItemText//c_null_char, "win."//menuItemEventName//c_null_char)
    call g_menu_append_item (topLevelMenu, menuItem)

  end subroutine

subroutine iconMenu_callback(widget, event, cairo_drawing_area) bind(c)
  implicit none
  type(c_ptr), value :: widget, event, cairo_drawing_area
  type(c_ptr) :: cstr
  character(len=1084) :: cmdToUpdate

  cstr = gtk_widget_get_name(widget)
  call convert_c_string(cstr, cmdToUpdate)
  call PROCESKDP(trim(cmdToUpdate))
 

end subroutine

function createMenuIconBar(parentWin) result(boxIcon)
  use gdk

  implicit none
  type(c_ptr), intent(in) :: parentWin
  type(c_ptr) :: controller_c
  type(c_ptr) :: boxIcon ! Output
  type(c_ptr), dimension(5) :: btns
  integer :: i
  character(len=100), target :: tstCmd = "LEN NEW" 
  character(len=len(newLensCmd)), pointer :: ptr

  ptr =>tstCmd


  boxIcon = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 0_c_int);
 


  ! Adding icons
  ! I used iconoir.com to find icons and download svg files
  ! converted them using magick from command line (eg magick zoom-out.svg zoom-out.png)
  ! Copy to /data folder
  ! add file to gresource.xml 


  ! Buttons
  ! Reset
  ! Refresh
  ! Zoom In
  ! Zoom Out
  ! Move

 ! btns(1) = gtk_button_new_from_icon_name ("window-restore-symbolic"//c_null_char)
  btns(1) = gtk_button_new_from_icon_name ("new-document"//c_null_char)
  btns(2) = gtk_button_new_from_icon_name ("open-document"//c_null_char)
  btns(3) = gtk_button_new_from_icon_name ("file-save"//c_null_char)
  btns(4) = gtk_button_new_from_icon_name ("open-ldm"//c_null_char)
  btns(5) = gtk_button_new_from_icon_name ("letter-s"//c_null_char)

  call gtk_widget_set_tooltip_text(btns(1), "New Lens"//c_null_char)
  call gtk_widget_set_tooltip_text(btns(2), "Open Zoa File"//c_null_char)
  call gtk_widget_set_tooltip_text(btns(3), "Save"//c_null_char)
  call gtk_widget_set_tooltip_text(btns(4), "Lens Editor"//c_null_char)
  call gtk_widget_set_tooltip_text(btns(5), "System Configuration"//c_null_char)

  do i=1,size(btns)
      call gtk_widget_set_valign(btns(i), GTK_ALIGN_START)
      call gtk_button_set_has_frame (btns(i), FALSE)
      call gtk_widget_set_focus_on_click (btns(i), FALSE)
      call hl_gtk_box_pack (boxIcon, btns(i))
      call gtk_widget_set_has_tooltip(btns(i), 1_c_int)

  end do
  call gtk_widget_set_vexpand(boxIcon, 0_c_int)
  ! table = gtk_grid_new ()
  ! call gtk_grid_set_column_homogeneous(table, TRUE)
  ! call gtk_grid_set_row_homogeneous(table, TRUE)

  ! do i=1,size(btns)
  !   call gtk_grid_attach(table, btns(i), 0_c_int, (i-1)*1_c_int, 1_c_int, 1_c_int)
  ! end do

  ! call gtk_box_append(boxIcon, table)

  !For reasons I don't understand, I could not pass a string to the callback for the clicked action
  !I eventually gave up and decided to just use the widget name to pass the info.
  call gtk_widget_set_name(btns(1), newLensCmd//c_null_char)
  call gtk_widget_set_name(btns(4), "EDIT"//c_null_char)
  call gtk_widget_set_name(btns(5), "SYSCON"//c_null_char)

  call g_signal_connect(btns(1), 'clicked'//c_null_char,  &
  & c_funloc(iconMenu_callback), c_null_ptr)
  call g_signal_connect(btns(2), 'clicked'//c_null_char,  &
  & c_funloc(open_zoa), parentWin)
  call g_signal_connect(btns(3), 'clicked'//c_null_char,  &
  & c_funloc(save_zoa), parentWin)
  call g_signal_connect(btns(4), 'clicked'//c_null_char,  &
  & c_funloc(iconMenu_callback), c_null_ptr)
  call g_signal_connect(btns(5), 'clicked'//c_null_char,  &
  & c_funloc(iconMenu_callback), c_null_ptr)
  
end function



end module zoamenubar
