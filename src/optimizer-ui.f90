! This module is a bit of a mess.  I had greater ambitions for this when I first made it.
! For now it just includes a table of operands and a button to run.  All of this can be done via 
! the CLI but this UI is nice to see operands and delete them if needed 
module optimizer_ui
    use gtk
    use g
    !use hl_gtk_zoa
    use gtk_hl_button
    use gtk_hl_entry
    use gtk_hl_container
    use iso_c_binding
    use global_widgets
    use optim_types
    use zoa_ui
    use ui_table_funcs

    implicit none

    interface

! Merit entries (historically "constraints"; the table now holds both
! objective terms and constraints, distinguished by role)
      function append_constraint_model(store, constraintName, conValue, role, contype,  &
        & targ, weight, par1, par2, par3, par4, par5) bind(c)
        import c_ptr, c_char, c_int, c_double
        implicit none
        type(c_ptr), value    :: store
        character(kind=c_char), dimension(*) :: constraintName
        character(kind=c_char), dimension(*) :: par1, par2, par3, par4, par5
        type(c_ptr)    :: append_constraint_model
        integer(c_int), value :: role, contype
        real(c_double), value :: conValue, targ, weight
      end function

      function append_blank_constraint(store) bind(c)
          import c_ptr
          implicit none
          type(c_ptr), value :: store
          type(c_ptr)    :: append_blank_constraint
      end function
      function constraint_item_get_name(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_name
      end function
      function constraint_item_get_par1(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_par1
      end function
      function constraint_item_get_par2(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_par2
      end function
      function constraint_item_get_par3(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_par3
      end function
      function constraint_item_get_par4(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_par4
      end function
      function constraint_item_get_par5(item) bind(c)
        import :: c_ptr
        type(c_ptr), value :: item
        type(c_ptr) :: constraint_item_get_par5
      end function
       function constraint_item_get_value(item) bind(c)
        import :: c_ptr, c_double
        type(c_ptr), value :: item
        real(c_double) :: constraint_item_get_value
      end function
       function constraint_item_get_contribution(item) bind(c)
        import :: c_ptr, c_double
        type(c_ptr), value :: item
        real(c_double) :: constraint_item_get_contribution
      end function
       subroutine set_contribution_total(t) bind(c)
        import :: c_double
        real(c_double), value :: t
      end subroutine
      function constraint_item_get_target(item) bind(c)
        import :: c_ptr, c_double
        type(c_ptr), value :: item
        real(c_double) :: constraint_item_get_target
      end function
      function constraint_item_get_contype(item) bind(c)
        import :: c_ptr, c_int
        type(c_ptr), value :: item
        integer(c_int) :: constraint_item_get_conType
      end function
      function constraint_item_get_role(item) bind(c)
        import :: c_ptr, c_int
        type(c_ptr), value :: item
        integer(c_int) :: constraint_item_get_role
      end function
      function constraint_item_get_weight(item) bind(c)
        import :: c_ptr, c_double
        type(c_ptr), value :: item
        real(c_double) :: constraint_item_get_weight
      end function

    end interface

    

    type uiTableColumnInfo
        character(len=20) :: colName
        integer :: colType ! combo, exit, etc
        integer :: dataType ! real, str, double
        procedure(getItemValue_int), pointer, nopass:: getFunc_int
        procedure(getItemValue_str), pointer, nopass:: getFunc_str
        procedure(getItemValue_dbl), pointer, nopass:: getFunc_dbl

        contains

    end type

    abstract interface
    function getItemValue_int(item) bind(c)
      import :: uiTableColumnInfo, c_ptr, c_int
     type(c_ptr), value :: item
     integer(c_int) :: getItemValue_int
    end function 
    function getItemValue_str(item) bind(c)
      import :: uiTableColumnInfo, c_ptr
     type(c_ptr), value :: item
     type(c_ptr) :: getItemValue_str
    end function    
    function getItemValue_dbl(item) bind(c)
      import :: uiTableColumnInfo, c_ptr, c_double
     type(c_ptr), value :: item
     real(c_double) :: getItemValue_dbl
    end function         
  end interface



    ! For now add some vars for column names and types.  WOuld like a more elegant solution


    integer, parameter :: ID_DATATYPE_STR = 1
    integer, parameter :: ID_DATATYPE_INT = 2
    integer, parameter :: ID_DATATYPE_DBL = 3

    integer, parameter :: ID_WIDGET_TYPE_LABEL = 4001
    integer, parameter :: ID_WIDGET_TYPE_DROPDOWN = 4002
    integer, parameter :: ID_WIDGET_TYPE_ENTRY = 4003


    ! Unified merit table columns
    integer, parameter :: ID_CONSTRAINT_NAME_COL = 1
    integer, parameter :: ID_CONSTRAINT_ROLE_COL = 2
    integer, parameter :: ID_CONSTRAINT_TYPE_COL = 3
    ! Par 1..5: operand parameters (e.g. UCY's surface); headers follow the
    ! selected row's operand (meritParamNames).
    integer, parameter :: ID_CONSTRAINT_PAR1_COL = 4
    integer, parameter :: ID_CONSTRAINT_TARGET_COL = 9
    integer, parameter :: ID_CONSTRAINT_WEIGHT_COL = 10
    integer, parameter :: ID_CONSTRAINT_VALUE_COL = 11
    integer, parameter :: ID_CONSTRAINT_CONTRIB_COL = 12

    type(uiTableColumnInfo) :: constraintColInfo(12)
    ! The Merit column view (its headers are retitled on row selection).
    type(c_ptr) :: meritCV = c_null_ptr

    ! Guard: .TRUE. while bind_constraint_cb programmatically sets dropdown
    ! selections.  gtk fires 'notify::selected' on programmatic changes too,
    ! and the recycled-widget handlers would build phantom UPD CON edit
    ! commands from rows that were merely being (re)displayed.
    logical :: binding_merit_row = .FALSE.

    ! General Constraints tab: the GENCON checkbox and one value entry per
    ! constraint (MXT, MNT, MNE, MNA, MAE in that order).  genRefreshing
    ! blocks the toggled handler while the tab is being refreshed from optim.
    type(c_ptr) :: genCheck = c_null_ptr
    type(c_ptr) :: genEntries(5) = c_null_ptr
    type(c_ptr) :: impEntry = c_null_ptr     ! IMP (improvement goal)
    logical :: genRefreshing = .FALSE.
    integer(c_int), target :: genIdx(5) = [1, 2, 3, 4, 5]
    character(len=3), parameter :: GEN_NAMES(5) = ['MXT', 'MNT', 'MNE', 'MNA', 'MAE']
    ! Optimizer settings: ERR, MXC, MNC, INT, DEL, WTA, OBS, SAP/MER/SAG
    type(c_ptr) :: optErr = c_null_ptr, optMxc = c_null_ptr, optMnc = c_null_ptr
    type(c_ptr) :: optInt = c_null_ptr, optDel = c_null_ptr, optWta = c_null_ptr
    type(c_ptr) :: optObs = c_null_ptr, optPat = c_null_ptr, optWfr = c_null_ptr
    ! Wavefront wizard dialog (OPDGRID)
    type(c_ptr) :: wizDlg = c_null_ptr, wizRings = c_null_ptr, wizArms = c_null_ptr, &
    &              wizSym = c_null_ptr, wizWt = c_null_ptr, wizInfo = c_null_ptr
    integer(c_int), target :: optNumIdx(3) = [1, 2, 3]

    contains

    subroutine optimizer_ui_new(parent_window)

        type(c_ptr) :: parent_window
        !type(c_ptr), value :: lens_editor_window
    
        type(c_ptr) :: content, junk, gfilter
        integer(kind=c_int) :: icreate, idir, action, lval
        integer(kind=c_int) :: i, idx0, idx1, pageIdx
        !integer(c_int)  :: width, height
    
        type(c_ptr)  :: table, expander, nbk, basicLabel, boxAperture, boxAsphere
        type(c_ptr)  :: box1, box2, box3
        type(c_ptr)  :: boxSolve, SolveLabel, conLabel
        type(c_ptr)  :: lblAperture, AsphLabel
    
    

        call initConstraintColInfo()
        block
          use zoa_ui_callbacks, only: zoa_set_refresh_optimizer_callback
          call zoa_set_refresh_optimizer_callback(optimizer_ui_refresh)
        end block
        ! Create a modal dialogue
        optimizer_window = gtk_window_new()
    
            !PRINT *, "LENS EDITOR WINDOW PTR IS ", lens_editor_window
    
        !call gtk_window_set_modal(di, TRUE)
        !title = "Lens Draw Window"
        !if (present(title)) call gtk_window_set_title(dialog, title)
        call gtk_window_set_title(optimizer_window, "Optimizer Setup"//c_null_char)

    
        width = 700
        height = 400
           call gtk_window_set_default_size(optimizer_window, width, height)
        !end if
    
        !if (present(parent)) then
           call gtk_window_set_transient_for(optimizer_window, parent_window)
           call gtk_window_set_destroy_with_parent(optimizer_window, TRUE)
        !end if
    
        ! Temp
        box1 = hl_gtk_box_new()
        box2 = hl_gtk_box_new()
        box3 = hl_gtk_box_new()

    
        nbk = gtk_notebook_new()

        ! I had ambitions to make this more comprehensive but I give up on this for now

        !basicLabel = gtk_label_new_with_mnemonic("_General"//c_null_char)
        !pageIdx = gtk_notebook_append_page(nbk, box1, basicLabel)
    
        ! Unified merit table: objective terms (operands) and constraints in
        ! one table, distinguished by the Role column.
        conLabel = gtk_label_new_with_mnemonic("_Merit"//c_null_char)
        pageIdx = gtk_notebook_append_page(nbk, constraints_create_table(), conLabel)
    
        SolveLabel = gtk_label_new_with_mnemonic("_Optimize"//c_null_char)
        pageIdx = gtk_notebook_append_page(nbk, optimize_create_objects(), SolveLabel)

        conLabel = gtk_label_new_with_mnemonic("_General Settings"//c_null_char)
        pageIdx = gtk_notebook_append_page(nbk, general_constraints_create(), conLabel)
        ! A GENCON/MXT/... typed at the command line while the window is open
        ! shows up the next time the tab is selected.
        call g_signal_connect(nbk, "switch-page"//c_null_char, c_funloc(gen_switch_page_cb))
    
        !call gtk_box_append(box1, rf_cairo_drawing_area)
        !call gtk_window_set_child(lens_editor_window, rf_cairo_drawing_area)
        call gtk_window_set_child(optimizer_window, nbk)
    
    
        call gtk_window_set_mnemonics_visible (optimizer_window, TRUE)
        call g_signal_connect(optimizer_window, "destroy"//c_null_char, &
             & c_funloc(optimizer_ui_on_destroy), optimizer_window)
        call gtk_widget_show(optimizer_window)

    end subroutine optimizer_ui_new

    function optimize_create_objects() result(boxOptimize)
    ! For now have this contain a run button and an info table.
    ! Eventually some settings would be nice (eg optimization goal)
        type(c_ptr) :: boxOptimize,entry_widget, rbut
        character(len=1024) :: boxText


        boxOptimize = hl_gtk_box_new()

        boxText = "Use this button to run optimizer.  Results will show up in command window"
      
        ! Create an entry widget (text box)
        entry_widget =  hl_gtk_entry_new(editable=FALSE, value=trim(boxText))

        call gtk_box_append(boxOptimize, entry_widget)
      

          rbut = hl_gtk_button_new("Run Optimizer"//c_null_char, &
          & clicked=c_funloc(run_optimizer_cmd))

          call gtk_box_append(boxOptimize, rbut)


    end function

    ! General Constraints tab.  Every change goes through a command (GENCON,
    ! MXT, ...) in an UPD CON loop, which sets it without running the
    ! optimizer; the tab then re-reads optim so it always shows what is set.
    function general_constraints_create() result(boxGen)
        type(c_ptr) :: boxGen, grid, lbl, note
        integer :: i
        character(len=40) :: desc(5), units(5)
        real(long) :: defaults(5)

        desc = [character(len=40) :: 'Maximum element center thickness', &
            &   'Minimum element center thickness', 'Minimum element edge thickness', &
            &   'Minimum axial air spacing', 'Minimum air spacing at edge']
        defaults = [GEN_MXT_DEFAULT, GEN_MNT_DEFAULT, GEN_MNE_DEFAULT, &
            &       GEN_MNA_DEFAULT, GEN_MAE_DEFAULT]

        boxGen = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8_c_int)
        call gtk_widget_set_margin_start(boxGen,  12_c_int)
        call gtk_widget_set_margin_end(boxGen,    12_c_int)
        call gtk_widget_set_margin_top(boxGen,    12_c_int)
        call gtk_widget_set_margin_bottom(boxGen, 12_c_int)

        genCheck = gtk_check_button_new_with_label( &
            & 'Use general constraints (GENCON)'//c_null_char)
        call gtk_widget_set_tooltip_text(genCheck, &
            & 'On: GENCON YES.  Off: GENCON NO (none of the limits below are applied).'//c_null_char)
        call g_signal_connect(genCheck, "toggled"//c_null_char, c_funloc(gen_toggled_cb))
        call gtk_box_append(boxGen, genCheck)

        grid = gtk_grid_new()
        call gtk_grid_set_column_spacing(grid, 12_c_int)
        call gtk_grid_set_row_spacing(grid, 6_c_int)

        call gen_header(grid, 'Command', 0)
        call gen_header(grid, 'Limit', 1)
        call gen_header(grid, 'Value', 2)
        call gen_header(grid, 'Default', 3)

        do i = 1, 5
            lbl = gtk_label_new(GEN_NAMES(i)//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 0_c_int, int(i, c_int), 1_c_int, 1_c_int)

            lbl = gtk_label_new(trim(desc(i))//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 1_c_int, int(i, c_int), 1_c_int, 1_c_int)

            genEntries(i) = hl_gtk_entry_new(editable=TRUE, &
                & activate=c_funloc(gen_value_entered_cb), data=c_loc(genIdx(i)))
            call gtk_widget_set_tooltip_text(genEntries(i), &
                & 'Press Enter to apply ('//GEN_NAMES(i)//' value)'//c_null_char)
            call gtk_grid_attach(grid, genEntries(i), 2_c_int, int(i, c_int), 1_c_int, 1_c_int)

            lbl = gtk_label_new(trim(gen_fmt(defaults(i)))//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 3_c_int, int(i, c_int), 1_c_int, 1_c_int)
        end do

        ! Optimizer setting: the improvement goal (IMP), the solver's
        ! accuracy.  Independent of GENCON.
        lbl = gtk_label_new('IMP'//c_null_char)
        call gtk_label_set_xalign(lbl, 0.0_c_float)
        call gtk_grid_attach(grid, lbl, 0_c_int, 7_c_int, 1_c_int, 1_c_int)
        lbl = gtk_label_new('Improvement goal (solver accuracy)'//c_null_char)
        call gtk_label_set_xalign(lbl, 0.0_c_float)
        call gtk_grid_attach(grid, lbl, 1_c_int, 7_c_int, 1_c_int, 1_c_int)
        impEntry = hl_gtk_entry_new(editable=TRUE, activate=c_funloc(imp_entered_cb))
        call gtk_widget_set_tooltip_text(impEntry, &
            & 'Press Enter to apply (IMP value).  A constraint closer than this to its target counts as met.'//c_null_char)
        call gtk_grid_attach(grid, impEntry, 2_c_int, 7_c_int, 1_c_int, 1_c_int)
        lbl = gtk_label_new(trim(gen_fmt(IMP_DEFAULT))//c_null_char)
        call gtk_label_set_xalign(lbl, 0.0_c_float)
        call gtk_grid_attach(grid, lbl, 3_c_int, 7_c_int, 1_c_int, 1_c_int)
        call gtk_box_append(boxGen, grid)

        note = gtk_label_new('General constraints apply at AUT; GO to variable thicknesses only (lens units).'// &
            & '  If MNE and MXT conflict, MNE wins.'//c_null_char)
        call gtk_label_set_wrap(note, TRUE)
        call gtk_label_set_xalign(note, 0.0_c_float)
        call gtk_box_append(boxGen, note)

        call gtk_box_append(boxGen, gtk_separator_new(GTK_ORIENTATION_HORIZONTAL))
        call gtk_box_append(boxGen, optim_settings_create())

        call gen_refresh()
    end function

    ! Error function, cycle limits and the CDV ray grid.  Each control sends
    ! its AUT command in an UPD CON loop (set without running the optimizer).
    function optim_settings_create() result(grid)
        type(c_ptr) :: grid, lbl
        character(len=60), target, save :: errItems(5) = [character(len=60) :: &
            & 'CDV: CODE V error function', 'USR: your objective terms', &
            & 'BTH: both', 'CON: constraints only (least change)', '']
        character(len=40), target, save :: patItems(5) = [character(len=40) :: &
            & 'Circular grid (default)', 'Square grid (SAP)', &
            & 'Meridional fan (MER)', 'Sagittal fan (SAG)', '']
        type(c_ptr), target, save :: errPtrs(5), patPtrs(5)
        integer :: i
        integer(c_int) :: r

        grid = gtk_grid_new()
        call gtk_grid_set_column_spacing(grid, 12_c_int)
        call gtk_grid_set_row_spacing(grid, 6_c_int)
        call gen_header(grid, 'Command', 0)
        call gen_header(grid, 'Optimizer setting', 1)
        call gen_header(grid, 'Value', 2)
        call gen_header(grid, 'Default', 3)
        r = 1

        do i = 1, 4
            errItems(i) = trim(errItems(i))//c_null_char
            errPtrs(i) = c_loc(errItems(i))
            patItems(i) = trim(patItems(i))//c_null_char
            patPtrs(i) = c_loc(patItems(i))
        end do
        errPtrs(5) = c_null_ptr
        patPtrs(5) = c_null_ptr

        call optRow('ERR', 'Error function', '(your terms, else CDV)')
        optErr = gtk_drop_down_new_from_strings(errPtrs)
        call g_signal_connect(optErr, "notify::selected"//c_null_char, c_funloc(opt_err_cb))
        call gtk_grid_attach(grid, optErr, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('MXC', 'Maximum cycles', '25')
        optMxc = gtk_spin_button_new_with_range(1.0_c_double, 10000.0_c_double, 1.0_c_double)
        call g_signal_connect(optMxc, "value-changed"//c_null_char, c_funloc(opt_cycles_cb))
        call gtk_grid_attach(grid, optMxc, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('MNC', 'Minimum cycles', '2')
        optMnc = gtk_spin_button_new_with_range(0.0_c_double, 10000.0_c_double, 1.0_c_double)
        call g_signal_connect(optMnc, "value-changed"//c_null_char, c_funloc(opt_cycles_cb))
        call gtk_grid_attach(grid, optMnc, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('INT', 'Ask to continue after each cycle', 'No')
        optInt = gtk_check_button_new()
        call g_signal_connect(optInt, "toggled"//c_null_char, c_funloc(opt_int_cb))
        call gtk_grid_attach(grid, optInt, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('DEL', 'CDV grid spacing (pupil fraction; 0 = default)', '0.385 (0.22 aspheric)')
        optDel = hl_gtk_entry_new(editable=TRUE, activate=c_funloc(opt_num_cb), data=c_loc(optNumIdx(1)))
        call gtk_grid_attach(grid, optDel, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('WTA', 'CDV aperture weighting (1 - WTA*rho^2)', '0.5')
        optWta = hl_gtk_entry_new(editable=TRUE, activate=c_funloc(opt_num_cb), data=c_loc(optNumIdx(2)))
        call gtk_grid_attach(grid, optWta, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('OBS', 'CDV central obscuration (pupil fraction)', '0')
        optObs = hl_gtk_entry_new(editable=TRUE, activate=c_funloc(opt_num_cb), data=c_loc(optNumIdx(3)))
        call gtk_grid_attach(grid, optObs, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('SAP', 'CDV ray pattern (SAP / MER / SAG)', 'Circular grid')
        optPat = gtk_drop_down_new_from_strings(patPtrs)
        call g_signal_connect(optPat, "notify::selected"//c_null_char, c_funloc(opt_pat_cb))
        call gtk_grid_attach(grid, optPat, 2_c_int, r-1, 1_c_int, 1_c_int)

        call optRow('WFR', 'CDV: minimize wavefront variance instead of ray aberrations', 'No')
        optWfr = gtk_check_button_new()
        call g_signal_connect(optWfr, "toggled"//c_null_char, c_funloc(opt_wfr_cb))
        call gtk_grid_attach(grid, optWfr, 2_c_int, r-1, 1_c_int, 1_c_int)
        call gtk_widget_set_tooltip_text(optWfr, &
            & 'WFR Y: CDV is the RMS wavefront (waves, piston removed per field and wavelength) '// &
            & 'over the same grid; WTA then defaults to 0.'//c_null_char)

        call gtk_widget_set_tooltip_text(optDel, 'Press Enter to apply (DEL value)'//c_null_char)
        call gtk_widget_set_tooltip_text(optWta, 'Press Enter to apply (WTA value)'//c_null_char)
        call gtk_widget_set_tooltip_text(optObs, 'Press Enter to apply (OBS value)'//c_null_char)
        call gtk_widget_set_tooltip_text(optErr, &
            & 'Not set: your objective terms if there are any, otherwise CDV.'//c_null_char)
    contains
        subroutine optRow(cmd, desc, dflt)
            character(len=*), intent(in) :: cmd, desc, dflt
            lbl = gtk_label_new(cmd//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 0_c_int, r, 1_c_int, 1_c_int)
            lbl = gtk_label_new(desc//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 1_c_int, r, 1_c_int, 1_c_int)
            lbl = gtk_label_new(dflt//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 3_c_int, r, 1_c_int, 1_c_int)
            r = r + 1
        end subroutine
    end function

    ! Show optim's error-function settings in the controls.
    subroutine opt_refresh()
        if (.not. c_associated(optErr)) return
        genRefreshing = .TRUE.
        select case (optim%errMode)
        case (ERR_CDV); call gtk_drop_down_set_selected(optErr, 0_c_int)
        case (ERR_USR); call gtk_drop_down_set_selected(optErr, 1_c_int)
        case (ERR_BTH); call gtk_drop_down_set_selected(optErr, 2_c_int)
        case (ERR_CON); call gtk_drop_down_set_selected(optErr, 3_c_int)
        case default;   call gtk_drop_down_set_selected(optErr, -1_c_int)  ! GTK_INVALID_LIST_POSITION
        end select
        call gtk_spin_button_set_value(optMxc, real(optim%mxc, c_double))
        call gtk_spin_button_set_value(optMnc, real(optim%mnc, c_double))
        call gtk_check_button_set_active(optInt, merge(TRUE, FALSE, optim%interactive))
        call setEntry(optDel, optim%cdvDel)
        call setEntry(optWta, optim%cdvWta)
        call setEntry(optObs, optim%cdvObs)
        select case (optim%cdvPattern)
        case (CDV_SAP); call gtk_drop_down_set_selected(optPat, 1_c_int)
        case (CDV_MER); call gtk_drop_down_set_selected(optPat, 2_c_int)
        case (CDV_SAG); call gtk_drop_down_set_selected(optPat, 3_c_int)
        case default;   call gtk_drop_down_set_selected(optPat, 0_c_int)
        end select
        call gtk_check_button_set_active(optWfr, merge(TRUE, FALSE, optim%cdvWfr))
        genRefreshing = .FALSE.
    contains
        subroutine setEntry(e, v)
            type(c_ptr), intent(in) :: e
            real(long), intent(in) :: v
            call gtk_entry_buffer_set_text(gtk_entry_get_buffer(e), &
                & trim(adjustl(imp_fmt(v)))//c_null_char, -1_c_int)
        end subroutine
    end subroutine

    subroutine opt_send(cmd)
        character(len=*), intent(in) :: cmd
        call PROCESKDP('UPD CON; '//cmd//'; GO')
        call opt_refresh()
    end subroutine

    subroutine opt_err_cb(widget, pspec, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, pspec, gdata
        character(len=3), parameter :: words(4) = ['CDV', 'USR', 'BTH', 'CON']
        integer :: k
        if (genRefreshing) return
        k = int(gtk_drop_down_get_selected(widget)) + 1
        if (k < 1 .or. k > 4) return
        call opt_send('ERR '//words(k))
    end subroutine

    subroutine opt_pat_cb(widget, pspec, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, pspec, gdata
        if (genRefreshing) return
        select case (int(gtk_drop_down_get_selected(widget)))
        case (1); call opt_send('SAP Y')
        case (2); call opt_send('MER Y')
        case (3); call opt_send('SAG Y')
        case (0); call opt_send('SAP N')
        end select
    end subroutine

    subroutine opt_cycles_cb(widget, gdata) bind(c)
        use type_utils, only: int2str
        type(c_ptr), value, intent(in) :: widget, gdata
        if (genRefreshing) return
        if (c_associated(widget, optMxc)) then
            call PROCESKDP('MXC '//trim(int2str(gtk_spin_button_get_value_as_int(widget))))
        else
            call PROCESKDP('MNC '//trim(int2str(gtk_spin_button_get_value_as_int(widget))))
        end if
        call opt_refresh()
    end subroutine

    subroutine opt_int_cb(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        if (genRefreshing) return
        if (gtk_check_button_get_active(widget) /= 0) then
            call opt_send('INT Y')
        else
            call opt_send('INT N')
        end if
    end subroutine

    subroutine opt_wfr_cb(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        if (genRefreshing) return
        if (gtk_check_button_get_active(widget) /= 0) then
            call opt_send('WFR Y')
        else
            call opt_send('WFR N')
        end if
    end subroutine

    ! ---- Wavefront wizard (Merit tab): OPD terms on a polar pupil grid ----
    ! Rings (Gaussian quadrature), arms, symmetry and the total weight; Apply
    ! sends OPDGRID in an UPD CON loop, which replaces an earlier grid.
    subroutine wiz_open(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        type(c_ptr) :: box, grid, lbl, bbox, b
        character(len=40), target, save :: symItems(4) = [character(len=40) :: &
            & 'Auto (no X field, tilt or decenter)', 'Yes: +X half pupil', 'No: full pupil', '']
        type(c_ptr), target, save :: symPtrs(4)
        integer :: i

        if (c_associated(wizDlg)) then
            call gtk_window_present(wizDlg)
            return
        end if
        do i = 1, 3
            symItems(i) = trim(symItems(i))//c_null_char
            symPtrs(i) = c_loc(symItems(i))
        end do
        symPtrs(4) = c_null_ptr

        wizDlg = gtk_window_new()
        call gtk_window_set_title(wizDlg, "Wavefront Wizard (OPDGRID)"//c_null_char)
        if (c_associated(optimizer_window)) call gtk_window_set_transient_for(wizDlg, optimizer_window)
        call gtk_window_set_resizable(wizDlg, FALSE)
        box = gtk_box_new(GTK_ORIENTATION_VERTICAL, 8_c_int)
        call gtk_widget_set_margin_start(box, 12_c_int)
        call gtk_widget_set_margin_end(box, 12_c_int)
        call gtk_widget_set_margin_top(box, 12_c_int)
        call gtk_widget_set_margin_bottom(box, 12_c_int)

        lbl = gtk_label_new('Fill the merit function with OPD terms (waves, from the chief ray) '// &
            & 'on a polar pupil grid, for every field and wavelength with a weight.'//c_null_char)
        call gtk_label_set_wrap(lbl, TRUE)
        call gtk_label_set_max_width_chars(lbl, 50_c_int)
        call gtk_label_set_xalign(lbl, 0.0_c_float)
        call gtk_box_append(box, lbl)

        grid = gtk_grid_new()
        call gtk_grid_set_column_spacing(grid, 12_c_int)
        call gtk_grid_set_row_spacing(grid, 6_c_int)
        call wizRow('Rings (Gaussian quadrature)', 0)
        wizRings = gtk_spin_button_new_with_range(1.0_c_double, 20.0_c_double, 1.0_c_double)
        call gtk_spin_button_set_value(wizRings, 3.0_c_double)
        call gtk_grid_attach(grid, wizRings, 1_c_int, 0_c_int, 1_c_int, 1_c_int)
        call wizRow('Arms (over 360 degrees)', 1)
        wizArms = gtk_spin_button_new_with_range(1.0_c_double, 72.0_c_double, 1.0_c_double)
        call gtk_spin_button_set_value(wizArms, 6.0_c_double)
        call gtk_grid_attach(grid, wizArms, 1_c_int, 1_c_int, 1_c_int, 1_c_int)
        call wizRow('Symmetry', 2)
        wizSym = gtk_drop_down_new_from_strings(symPtrs)
        call gtk_grid_attach(grid, wizSym, 1_c_int, 2_c_int, 1_c_int, 1_c_int)
        call wizRow('Total weight', 3)
        wizWt = gtk_entry_new()
        call gtk_entry_buffer_set_text(gtk_entry_get_buffer(wizWt), '1'//c_null_char, -1_c_int)
        call gtk_grid_attach(grid, wizWt, 1_c_int, 3_c_int, 1_c_int, 1_c_int)
        call gtk_box_append(box, grid)

        wizInfo = gtk_label_new('Replaces the pupil points and OPD terms of an earlier grid.  '// &
            & 'With ERR not set, AUT uses these terms instead of CDV.'//c_null_char)
        call gtk_label_set_wrap(wizInfo, TRUE)
        call gtk_label_set_max_width_chars(wizInfo, 50_c_int)
        call gtk_label_set_xalign(wizInfo, 0.0_c_float)
        call gtk_box_append(box, wizInfo)

        bbox = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
        call gtk_widget_set_halign(bbox, GTK_ALIGN_END)
        b = gtk_button_new_with_label("Close"//c_null_char)
        call g_signal_connect(b, "clicked"//c_null_char, c_funloc(wiz_close))
        call gtk_box_append(bbox, b)
        b = gtk_button_new_with_label("Fill Merit Function"//c_null_char)
        call g_signal_connect(b, "clicked"//c_null_char, c_funloc(wiz_apply))
        call gtk_box_append(bbox, b)
        call gtk_box_append(box, bbox)

        call g_signal_connect(wizDlg, "destroy"//c_null_char, c_funloc(wiz_destroyed))
        call gtk_window_set_child(wizDlg, box)
        call gtk_window_present(wizDlg)
    contains
        subroutine wizRow(text, row)
            character(len=*), intent(in) :: text
            integer, intent(in) :: row
            lbl = gtk_label_new(text//c_null_char)
            call gtk_label_set_xalign(lbl, 0.0_c_float)
            call gtk_grid_attach(grid, lbl, 0_c_int, int(row, c_int), 1_c_int, 1_c_int)
        end subroutine
    end subroutine

    subroutine wiz_apply(widget, gdata) bind(c)
        use gtk_sup, only: c_f_string_copy
        use command_utils, only: isInputNumber
        use type_utils, only: int2str
        use zoa_output, only: zoa_emit
        type(c_ptr), value, intent(in) :: widget, gdata
        character(len=80) :: wt
        character(len=200) :: cmd
        call c_f_string_copy(gtk_entry_buffer_get_text(gtk_entry_get_buffer(wizWt)), wt)
        wt = adjustl(wt)
        if (.not. isInputNumber(trim(wt))) then
            call zoa_emit('Wavefront wizard: the total weight "'//trim(wt)//'" is not a number', "red")
            return
        end if
        cmd = 'OPDGRID '//trim(int2str(gtk_spin_button_get_value_as_int(wizRings)))//' '// &
            & trim(int2str(gtk_spin_button_get_value_as_int(wizArms)))
        select case (int(gtk_drop_down_get_selected(wizSym)))
        case (1); cmd = trim(cmd)//' SYM Y'
        case (2); cmd = trim(cmd)//' SYM N'
        end select
        cmd = trim(cmd)//' WT '//trim(wt)
        call PROCESKDP('UPD CON; '//trim(cmd)//'; GO')
        if (c_associated(meritCV)) call rebuildMeritTable(meritCV)
        call opt_refresh()
    end subroutine

    subroutine wiz_close(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        if (c_associated(wizDlg)) call gtk_window_destroy(wizDlg)
    end subroutine

    subroutine wiz_destroyed(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        wizDlg = c_null_ptr
    end subroutine


    subroutine opt_num_cb(widget, gdata) bind(c)
        use gtk_sup, only: c_f_string_copy
        use command_utils, only: isInputNumber
        use zoa_output, only: zoa_emit
        type(c_ptr), value, intent(in) :: widget, gdata
        integer(c_int), pointer :: idx
        character(len=3), parameter :: words(3) = ['DEL', 'WTA', 'OBS']
        character(len=80) :: text
        call c_f_pointer(gdata, idx)
        call c_f_string_copy(gtk_entry_buffer_get_text(gtk_entry_get_buffer(widget)), text)
        if (isInputNumber(trim(adjustl(text)))) then
            call opt_send(words(idx)//' '//trim(adjustl(text)))
        else
            call zoa_emit(words(idx)//': "'//trim(adjustl(text))//'" is not a number', "red")
            call opt_refresh()
        end if
    end subroutine

    subroutine gen_header(grid, text, col)
        type(c_ptr), intent(in) :: grid
        character(len=*), intent(in) :: text
        integer, intent(in) :: col
        type(c_ptr) :: lbl
        lbl = gtk_label_new('<b>'//text//'</b>'//c_null_char)
        call gtk_label_set_use_markup(lbl, TRUE)
        call gtk_label_set_xalign(lbl, 0.0_c_float)
        call gtk_grid_attach(grid, lbl, int(col, c_int), 0_c_int, 1_c_int, 1_c_int)
    end subroutine

    function gen_fmt(v) result(s)
        use type_utils, only: real2str
        real(long), intent(in) :: v
        character(len=40) :: s
        s = adjustl(real2str(v))
    end function

    ! Show the current settings (optim) in the tab.
    subroutine gen_refresh()
        real(long) :: vals(5)
        integer :: i
        if (.not. c_associated(genCheck)) return
        genRefreshing = .TRUE.
        if (optim%genConOn) then
            call gtk_check_button_set_active(genCheck, TRUE)
        else
            call gtk_check_button_set_active(genCheck, FALSE)
        end if
        vals = [optim%mxt, optim%mnt, optim%mne, optim%mna, optim%mae]
        if (c_associated(impEntry)) call gtk_entry_buffer_set_text(gtk_entry_get_buffer(impEntry), &
            & trim(adjustl(imp_fmt(optim%imp)))//c_null_char, -1_c_int)
        do i = 1, 5
            call gtk_entry_buffer_set_text(gtk_entry_get_buffer(genEntries(i)), &
                & trim(gen_fmt(vals(i)))//c_null_char, -1_c_int)
            if (optim%genConOn) then
                call gtk_widget_set_sensitive(genEntries(i), TRUE)
            else
                call gtk_widget_set_sensitive(genEntries(i), FALSE)
            end if
        end do
        genRefreshing = .FALSE.
        call opt_refresh()
    end subroutine

    subroutine gen_toggled_cb(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        if (genRefreshing) return
        if (gtk_check_button_get_active(widget) /= 0) then
            call PROCESKDP('UPD CON; GENCON YES; GO')
        else
            call PROCESKDP('UPD CON; GENCON NO; GO')
        end if
        call gen_refresh()
    end subroutine

    subroutine gen_value_entered_cb(widget, gdata) bind(c)
        use gtk_sup, only: c_f_string_copy
        use command_utils, only: isInputNumber
        use zoa_output, only: zoa_emit
        type(c_ptr), value, intent(in) :: widget, gdata
        integer(c_int), pointer :: idx
        character(len=80) :: text
        call c_f_pointer(gdata, idx)
        call c_f_string_copy(gtk_entry_buffer_get_text(gtk_entry_get_buffer(widget)), text)
        if (isInputNumber(trim(adjustl(text)))) then
            call PROCESKDP('UPD CON; '//GEN_NAMES(idx)//' '//trim(adjustl(text))//'; GO')
        else
            call zoa_emit(GEN_NAMES(idx)//': "'//trim(adjustl(text))//'" is not a number', "red")
        end if
        call gen_refresh()
    end subroutine

    ! IMP can be well below the 5 decimals real2str shows (e.g. 1e-6).
    function imp_fmt(v) result(s)
        real(long), intent(in) :: v
        character(len=40) :: s
        write(s, '(G0.6)') v
    end function

    subroutine imp_entered_cb(widget, gdata) bind(c)
        use gtk_sup, only: c_f_string_copy
        use command_utils, only: isInputNumber
        use zoa_output, only: zoa_emit
        type(c_ptr), value, intent(in) :: widget, gdata
        character(len=80) :: text
        call c_f_string_copy(gtk_entry_buffer_get_text(gtk_entry_get_buffer(widget)), text)
        if (isInputNumber(trim(adjustl(text)))) then
            call PROCESKDP('IMP '//trim(adjustl(text)))
        else
            call zoa_emit('IMP: "'//trim(adjustl(text))//'" is not a number', "red")
        end if
        call gen_refresh()
    end subroutine

    subroutine gen_switch_page_cb(notebook, page, pageNum, gdata) bind(c)
        type(c_ptr), value, intent(in) :: notebook, page, gdata
        integer(c_int), value, intent(in) :: pageNum
        call gen_refresh()
    end subroutine

    subroutine run_optimizer_cmd(but, gdata) bind(c)
        type(c_ptr), value, intent(in) :: but, gdata
        call PROCESKDP('AUT;GO')
        call optimizer_ui_refresh()   ! the new values
    end subroutine

    subroutine del_optimizer_row(but, gdata) bind(c)
        use type_utils, only: int2str
        type(c_ptr), value, intent(in) :: but, gdata
        integer(kind=c_int) :: currRow
    end subroutine
 
    subroutine ins_optimizer_row(but, gdata) bind(c)
        use type_utils, only: int2str
          type(c_ptr), value, intent(in) :: but, gdata
          integer(kind=c_int) :: currRow
    end subroutine

    subroutine optimizer_ui_destroy(widget, gdata) bind(c)

        type(c_ptr), value :: widget, gdata
        type(c_ptr) :: isurface
    
    
        !call cairo_destroy(rf_cairo_drawing_area)
        !call gtk_widget_unparent(gdata)
        !call g_object_unref(rf_cairo_drawing_area)
        call gtk_window_destroy(gdata)
    
        optimizer_window = c_null_ptr
    
      end subroutine

    ! Show the current merit list and settings (no-op when the window is
    ! closed): after a command typed at the command line (UCY S8 0, MXT 30,
    ! AUT;GO ...), which used to show only after the window was reopened.
    subroutine optimizer_ui_refresh()
        if (.not. c_associated(optimizer_window)) return
        if (c_associated(meritCV)) call rebuildMeritTable(meritCV)
        call gen_refresh()
    end subroutine

    subroutine optimizer_ui_on_destroy(widget, gdata) bind(c)
        type(c_ptr), value, intent(in) :: widget, gdata
        optimizer_window = c_null_ptr
        genCheck = c_null_ptr
        genEntries = c_null_ptr
        impEntry = c_null_ptr
        meritCV = c_null_ptr
        optErr = c_null_ptr; optMxc = c_null_ptr; optMnc = c_null_ptr; optInt = c_null_ptr
        optDel = c_null_ptr; optWta = c_null_ptr; optObs = c_null_ptr; optPat = c_null_ptr
        optWfr = c_null_ptr
        if (c_associated(wizDlg)) call gtk_window_destroy(wizDlg)
    end subroutine

    subroutine initConstraintColInfo()
        integer :: ii

        ! Build merit-table info: Name | Role | Type | Target | Weight | Value.
        ! Type applies to constraints; Weight applies to objective terms
        ! (each is ignored for the other role when the edit command is built).
        constraintColInfo(ID_CONSTRAINT_NAME_COL)%colName = "Name"
        constraintColInfo(ID_CONSTRAINT_NAME_COL)%colType = ID_WIDGET_TYPE_DROPDOWN
        constraintColInfo(ID_CONSTRAINT_NAME_COL)%dataType = ID_DATATYPE_STR
        constraintColInfo(ID_CONSTRAINT_NAME_COL)%getFunc_str => constraint_item_get_name

        constraintColInfo(ID_CONSTRAINT_ROLE_COL)%colName = "Role"
        constraintColInfo(ID_CONSTRAINT_ROLE_COL)%colType = ID_WIDGET_TYPE_DROPDOWN
        constraintColInfo(ID_CONSTRAINT_ROLE_COL)%dataType = ID_DATATYPE_INT
        constraintColInfo(ID_CONSTRAINT_ROLE_COL)%getFunc_int => constraint_item_get_role

        constraintColInfo(ID_CONSTRAINT_TYPE_COL)%colName = "Type"
        constraintColInfo(ID_CONSTRAINT_TYPE_COL)%colType = ID_WIDGET_TYPE_DROPDOWN
        constraintColInfo(ID_CONSTRAINT_TYPE_COL)%dataType = ID_DATATYPE_INT
        constraintColInfo(ID_CONSTRAINT_TYPE_COL)%getFunc_int => constraint_item_get_contype

        do ii = 0, MERIT_NPAR-1
            constraintColInfo(ID_CONSTRAINT_PAR1_COL+ii)%colName = "Par "//achar(iachar('1')+ii)
            constraintColInfo(ID_CONSTRAINT_PAR1_COL+ii)%colType = ID_WIDGET_TYPE_ENTRY
            constraintColInfo(ID_CONSTRAINT_PAR1_COL+ii)%dataType = ID_DATATYPE_STR
        end do
        constraintColInfo(ID_CONSTRAINT_PAR1_COL)%getFunc_str   => constraint_item_get_par1
        constraintColInfo(ID_CONSTRAINT_PAR1_COL+1)%getFunc_str => constraint_item_get_par2
        constraintColInfo(ID_CONSTRAINT_PAR1_COL+2)%getFunc_str => constraint_item_get_par3
        constraintColInfo(ID_CONSTRAINT_PAR1_COL+3)%getFunc_str => constraint_item_get_par4
        constraintColInfo(ID_CONSTRAINT_PAR1_COL+4)%getFunc_str => constraint_item_get_par5

        constraintColInfo(ID_CONSTRAINT_TARGET_COL)%colName = "Target"
        constraintColInfo(ID_CONSTRAINT_TARGET_COL)%colType = ID_WIDGET_TYPE_ENTRY
        constraintColInfo(ID_CONSTRAINT_TARGET_COL)%dataType = ID_DATATYPE_DBL
        constraintColInfo(ID_CONSTRAINT_TARGET_COL)%getFunc_dbl => constraint_item_get_target

        constraintColInfo(ID_CONSTRAINT_WEIGHT_COL)%colName = "Weight"
        constraintColInfo(ID_CONSTRAINT_WEIGHT_COL)%colType = ID_WIDGET_TYPE_ENTRY
        constraintColInfo(ID_CONSTRAINT_WEIGHT_COL)%dataType = ID_DATATYPE_DBL
        constraintColInfo(ID_CONSTRAINT_WEIGHT_COL)%getFunc_dbl => constraint_item_get_weight

        constraintColInfo(ID_CONSTRAINT_VALUE_COL)%colName = "Value"
        constraintColInfo(ID_CONSTRAINT_VALUE_COL)%colType = ID_WIDGET_TYPE_LABEL
        constraintColInfo(ID_CONSTRAINT_VALUE_COL)%dataType = ID_DATATYPE_DBL
        constraintColInfo(ID_CONSTRAINT_VALUE_COL)%getFunc_dbl => constraint_item_get_value

        ! Contribution = weight*(value-target)^2, this operand's share of the
        ! objective f = sum weight*(value-target)^2 (0 for constraint rows).
        constraintColInfo(ID_CONSTRAINT_CONTRIB_COL)%colName = "Contribution %"
        constraintColInfo(ID_CONSTRAINT_CONTRIB_COL)%colType = ID_WIDGET_TYPE_LABEL
        constraintColInfo(ID_CONSTRAINT_CONTRIB_COL)%dataType = ID_DATATYPE_DBL
        constraintColInfo(ID_CONSTRAINT_CONTRIB_COL)%getFunc_dbl => constraint_item_get_contribution

    end subroutine

    ! Role names indexed by ID_ROLE_OBJECTIVE / ID_ROLE_CONSTRAINT /
    ! ID_ROLE_DISPLAY (CODE V DSP: shown, never optimized)
    function gatherRoleNames() result(strNameList)
        character(len=10), dimension(3) :: strNameList

        strNameList(ID_ROLE_OBJECTIVE)  = 'Operand'
        strNameList(ID_ROLE_CONSTRAINT) = 'Constraint'
        strNameList(ID_ROLE_DISPLAY)    = 'Display'

    end function



    function constraints_create_table() result(boxNew)
        ! Columns:
        ! Constraint Name [dropdown]
        ! Constraint -dropdown for > < = 
        ! Constraint target 


        use, intrinsic :: iso_c_binding, only: c_ptr, c_funloc, c_null_char
    
        type(integer) :: ID_TAB
        type(c_ptr) :: boxNew, toolBox
    
        !Debug
        integer :: ii
        integer, target :: colIDs(10) = [(ii,ii=1,10)]
    
        type(c_ptr) :: store, cStrB, listitem, selection, factory, column, swin
        character(len=1024) :: debugName
    
        type(c_ptr) :: cv, dbut, ibut, qbut
    
    
        boxNew = hl_gtk_box_new()

        !Create toolbar

  

        store = buildConstraintTable()
        selection = gtk_multi_selection_new(store)
        ! (was: gtk_single_selection_set_autoselect on a multi-selection -- a type
        !  mismatch that only logged a GTK assertion.  The delete button is now
        !  always enabled and guards against no selection, so it isn't needed.)
        cv = gtk_column_view_new(selection)

        call gtk_widget_set_name(cv, "Constraint"//c_null_char)
        meritCV = cv
        call createConstraintToolbar(toolBox, cv)
        call gtk_widget_set_vexpand(toolBox, FALSE)   ! the table takes the height
        call gtk_box_append(boxNew, toolBox)      

        call setColumnViewDefault(cv, setConstraintColumns)
    
          swin = gtk_scrolled_window_new()
          call gtk_scrolled_window_set_child(swin, cv)
          call gtk_scrolled_window_set_min_content_height(swin, 300_c_int)
          ! the table takes the extra room when the window grows (the
          ! buttons below used to spread apart instead)
          call gtk_widget_set_vexpand(swin, TRUE)
          call gtk_widget_set_hexpand(swin, TRUE)
          call gtk_box_append(boxNew, swin)
    
        ! Insert row a possible future feature
        !   ibut = hl_gtk_button_new("Insert row"//c_null_char, &
        !   & clicked=c_funloc(ins_constraint_row), &
        !   & tooltip="Insert new row above"//c_null_char, sensitive=FALSE)
    
        !   call hl_gtk_box_pack(boxNew, ibut)
    
          ! Delete selected row
          dbut = hl_gtk_button_new("Delete selected row"//c_null_char, &
                & clicked=c_funloc(del_constraint_row), &
                & data=cv, &
                & tooltip="Delete the selected row"//c_null_char, sensitive=TRUE)

          call g_signal_connect(selection, 'selection-changed'//c_null_char, c_funloc(constraint_row_selected), dbut)                
    
          call hl_gtk_box_pack(boxNew, dbut, expand=FALSE)
    
              ! Also a quit button
          qbut = hl_gtk_button_new("Quit"//c_null_char, clicked=c_funloc(optimizer_ui_destroy), data=optimizer_window)
          call hl_gtk_box_pack(boxNew, qbut, expand=FALSE)
    
      end function   


! This func interfaces with the c struct that stores the data
! At some point I may migrate this to fortran but for now the
! main cost of this is a bunch of interfaces for each get which
! I can live with
      ! Build the unified merit table: EVERY merit entry (objective terms and
      ! constraints), in definition order -- the row number matches the # that
      ! UPD CON; CHA n and LCON use.
      function buildConstraintTable() result(store)
        use mod_lens_data_manager

        integer :: i

        type(c_ptr) :: store
        integer :: numRows
        real(c_double) :: contribTotal, v


        ! Total objective f = sum weight*(value-target)^2 over the operand rows,
        ! so the Contribution column can be shown as each operand's % of f (the
        ! per-row percentages then sum to 100).  Constraints don't contribute.
        contribTotal = 0.0_c_double
        do i=1,nM
          if (meritInUse(i)%role == ID_ROLE_OBJECTIVE) then
            v = meritInUse(i)%func()
            contribTotal = contribTotal + meritInUse(i)%weight * (v - meritInUse(i)%targ)**2
          end if
        end do
        call set_contribution_total(contribTotal)

        ! Set some minimum amount
        if (nM < 20) then
            numRows = 20
        else
            numRows = nM
        end if

          store = g_list_store_new(G_TYPE_OBJECT)
          do i=1,nM
            ! Name must be trimmed + null-terminated: C reads to the NUL, and a
            ! bare derived-type component has neither (the padding/overrun was
            ! the AUTUI name-dropdown crash).
            ! This did not work without () on the %func but did not throw and error.  Annoying
            store = append_constraint_model(store, trim(meritInUse(i)%name)//c_null_char, meritInUse(i)%func(),  &
            & meritInUse(i)%role, meritInUse(i)%conType, meritInUse(i)%targ, meritInUse(i)%weight, &
            & trim(meritParamText(meritInUse(i),1))//c_null_char, trim(meritParamText(meritInUse(i),2))//c_null_char, &
            & trim(meritParamText(meritInUse(i),3))//c_null_char, trim(meritParamText(meritInUse(i),4))//c_null_char, &
            & trim(meritParamText(meritInUse(i),5))//c_null_char)
          end do
          do i=nM+1,numRows
            store = append_blank_constraint(store)
          end do

        end function


        subroutine setConstraintColumns(colView)
            use type_utils, only: int2str
            type(c_ptr), value :: colView
          
            integer :: ii
            integer, target :: colIDs(25) = [(ii,ii=1,25)]
            type(c_ptr) :: factory, column


            do ii=1,size(constraintColInfo)
              factory = gtk_signal_list_item_factory_new()
              !call g_signal_connect(factory, "setup"//c_null_char, c_funloc(setup_constraint_cb),c_loc(colIDs(ii)))
              call g_signal_connect(factory, "setup"//c_null_char, c_funloc(setup_constraint_cb),g_strdup("R"//trim(int2str(ii))//"C"//trim(int2str(colIDs(ii)))//c_null_char))
              call g_signal_connect(factory, "bind"//c_null_char, c_funloc(bind_constraint_cb),c_loc(colIDs(ii)))
              !call g_signal_connect(factory, "bind"//c_null_char, c_funloc(bind_constraint_cb),g_strdup("R"//trim(int2str(ii))//"C"//trim(int2str(colIDs(ii)))))
              column = gtk_column_view_column_new(trim(constraintColInfo(ii)%colName)//c_null_char, factory)
              call gtk_column_view_column_set_id(column, trim(int2str(colIDs(ii))))
              call gtk_column_view_column_set_resizable(column, 1_c_int)
              call gtk_column_view_append_column (colView, column)
              call g_object_unref (column)      
            end do
          
          end subroutine

          function convertListtoCStringArray(iptStrList) result(c_ptr_array)
            integer :: ii
            character(len=*), dimension(:) :: iptStrList 
            type(c_ptr), dimension(size(iptStrList)+1) :: c_ptr_array
            character(kind=c_char), dimension(:), allocatable :: strTmp
            character(kind=c_char), pointer, dimension(:) :: ptrTmp

            
            do ii = 1, size(iptStrList)
              call convert_f_string(iptStrList(ii), strTmp)
              allocate(ptrTmp(size(strTmp)))
              ! A Fortran pointer toward the Fortran string:
              ptrTmp(:) = strTmp(:)
              ! Store the C address in the array:
              c_ptr_array(ii) = c_loc(ptrTmp(1))
              nullify(ptrTmp)
            end do
            ! The array must be null terminated:
            c_ptr_array(size(iptStrList)+1) = c_null_ptr
        
          end function
        

          subroutine setup_constraint_cb(factory,listitem, gdata) bind(c)
            use hl_gtk_zoa, only: get_widget_name_f
            use gtk_hl_entry
            use gtk_hl_container
            use ui_table_funcs
            
            type(c_ptr), value :: factory
            type(c_ptr), value :: listitem, gdata
            type(c_ptr) :: label, entryCB, menuB, boxS, dropDown
            !integer(kind=c_int), pointer :: ID_COL
            integer :: ii
            integer, target :: colIDs(25) = [(ii,ii=1,25)]
            character(len=3) :: cmd
            character(len=200) :: widgetName
            integer :: row, ID_COL
            type(c_ptr) :: cStr 
            character(len=200) :: fStr
            
          
            label =gtk_label_new(c_null_char)
            call gtk_list_item_set_child(listitem,label)
          
            call getRowAndColumnFromStrPtr(gdata, row, ID_COL)
            !call c_f_pointer(gdata, ID_COL)

            select case (constraintColInfo(ID_COL)%colType)
            case (ID_WIDGET_TYPE_LABEL)
                label =gtk_label_new(c_null_char)
                call gtk_list_item_set_child(listitem,label)    
            case (ID_WIDGET_TYPE_DROPDOWN)
                ! Data is column dependent
                select case (ID_COL)
                case(ID_CONSTRAINT_NAME_COL)
                 dropDown = gtk_drop_down_new_from_strings(convertListtoCStringArray(gatherEvaluatorNames()))
                case(ID_CONSTRAINT_ROLE_COL)
                 dropDown = gtk_drop_down_new_from_strings(convertListtoCStringArray(gatherRoleNames()))
                case(ID_CONSTRAINT_TYPE_COL)
                 dropDown = gtk_drop_down_new_from_strings(convertListtoCStringArray(gatherConstraintTypeNames()))
                end select

                call gtk_list_item_set_child(listitem,dropDown)     
            case (ID_WIDGET_TYPE_ENTRY)
                boxS = hl_gtk_box_new(horizontal=TRUE, spacing=0_c_int)
                ! Max length 20 (was 4, too short for e.g. a 5-digit EFL target).
                entryCB = hl_gtk_entry_new(20_c_int, editable=TRUE, activate=c_funloc(constraint_cell_changed), data=c_null_ptr)
                !entryCB = hl_gtk_entry_new(10_c_int, editable=TRUE, activate=c_funloc(cell_changed), data=g_strdup('CIR'))                                           
                call gtk_box_append(boxS, entryCB)
                call gtk_list_item_set_child(listitem, boxS)  
                
            end select       
        end subroutine   


        ! Select the dropdown entry matching strCand.  Leaves the selection
        ! unchanged when no entry matches -- must never crash on a miss.
        ! (Historically the loop ran one past the end, where GTK returns NULL
        ! and convert_c_string segfaulted in strlen; the AUTUI crash.)
        subroutine setDropDownByString(dropDown, strCand)
            type(c_ptr) :: dropDown
            character(len=*) :: strCand

            type(c_ptr) :: model, cstr
            character(len=140) :: strDD
            integer :: n_items, ii

            model = gtk_drop_down_get_model(dropDown)
            if (.not. c_associated(model)) return
            n_items = g_list_model_get_n_items(model)

            do ii=0,n_items-1
                cstr = gtk_string_list_get_string(model, ii)
                if (.not. c_associated(cstr)) cycle
                call convert_c_string(cStr, strDD)
                if (strDD == strCand) then
                    call gtk_drop_down_set_selected(dropDown, ii)
                    exit
                end if
            end do


        end subroutine

        subroutine bind_constraint_cb(factory,listitem, gdata) bind(c)
            use type_utils
            type(c_ptr), value :: factory
            type(c_ptr), value :: listitem, gdata
            type(c_ptr) :: widget, item, label, buffer, entryCB, menuCB
            type(c_ptr) :: cStr
            real(kind=c_double) :: tmpDbl
            integer(kind=c_int) :: tmpInt
            character(len=140) :: colName
            character(len=1), dimension(:), allocatable :: conTypeNames
            class(*), pointer :: tmpPtr
            character(len=100) :: rcCode
            integer(kind=c_int), pointer :: ID_COL
            integer :: row

            call c_f_pointer(gdata, ID_COL)
            !call getRowAndColumnFromStrPtr(gdata, row, ID_COL)
            label = gtk_list_item_get_child(listitem)
            item = gtk_list_item_get_item(listitem);

            binding_merit_row = .TRUE.
            select case (constraintColInfo(ID_COL)%colType)
            case (ID_WIDGET_TYPE_LABEL)

                select case (constraintColInfo(ID_COL)%dataType)
                    case (ID_DATATYPE_INT)
                    colName = trim(int2str(constraintColInfo(ID_COL)%getFunc_int(item)))
                       
                    case (ID_DATATYPE_STR)
                        cStr = constraintColInfo(ID_COL)%getFunc_str(item)
                        call convert_c_string(cStr, colName)      

                    case (ID_DATATYPE_DBL)
                        tmpDbl = constraintColInfo(ID_COL)%getFunc_dbl(item)
                        ! ~6 significant figures (was list-directed full precision).
                        write(colName, '(G0.6)') tmpDbl
                        
                        !colName = real2str(constraintColInfo(ID_COL)%getFunc_dbl(item))
                end select

                call gtk_label_set_text(label, trim(colName)//c_null_char)   
                ! colName = trim(int2str(operandColInfo(ID_COL)%getFunc(item)))//c_null_char
                ! print *, "colName is ", trim(colName)
                ! call gtk_label_set_text(label, trim(colName)//c_null_char)       

            case (ID_WIDGET_TYPE_DROPDOWN)
                select case (ID_COL)
                    case(ID_CONSTRAINT_NAME_COL)
                        cStr = constraintColInfo(ID_COL)%getFunc_str(item)
                        call convert_c_string(cStr, colName)
                        call setDropDownByString(label, colName)
                    case (ID_CONSTRAINT_ROLE_COL)
                        block
                            character(len=10), dimension(3) :: roleNames
                            tmpInt = constraintColInfo(ID_COL)%getFunc_int(item)
                            roleNames = gatherRoleNames()
                            if (tmpInt == ID_ROLE_OBJECTIVE .OR. tmpInt == ID_ROLE_CONSTRAINT .OR. &
                            &   tmpInt == ID_ROLE_DISPLAY) then
                                call setDropDownByString(label, trim(roleNames(tmpInt)))
                            else
                                ! Blank row: default new entries to Constraint
                                ! (the table's historical content).
                                call setDropDownByString(label, trim(roleNames(ID_ROLE_CONSTRAINT)))
                            end if
                        end block
                    case (ID_CONSTRAINT_TYPE_COL)
                        tmpInt = constraintColInfo(ID_COL)%getFunc_int(item)
                        ! There is a bug where the getFunc is not returning a value ine
                        ! range.  I could not figure out why so for now just restrict values
                        if (tmpInt > 0 .AND. tmpInt < 5) then
                        conTypeNames = gatherConstraintTypeNames()
                        call setDropDownByString(label, conTypeNames(tmpInt))
                        else
                            conTypeNames = gatherConstraintTypeNames()
                            call setDropDownByString(label, conTypeNames(1))
                        end if
                    end select

                case (ID_WIDGET_TYPE_ENTRY)
                    select case (constraintColInfo(ID_COL)%dataType)
                    case (ID_DATATYPE_INT)
                    colName = trim(int2str(constraintColInfo(ID_COL)%getFunc_int(item)))
                       
                    case (ID_DATATYPE_STR)
                        cStr = constraintColInfo(ID_COL)%getFunc_str(item)
                        call convert_c_string(cStr, colName)      

                    case (ID_DATATYPE_DBL)
                        tmpDbl = constraintColInfo(ID_COL)%getFunc_dbl(item)
                        !write(colName, *) tmpDbl
                        colName = real2str(tmpDbl)
                        !if (tmpDbl == 0) colName = "0"
                        !colName = real2str(constraintColInfo(ID_COL)%getFunc_dbl(item))
                    end select
                    entryCB = gtk_widget_get_first_child(label)  
                    buffer = gtk_entry_get_buffer(entryCB)    
                    call gtk_entry_buffer_set_text(buffer, trim(colName)//c_null_char,-1_c_int)                    
                    

                
                
                !call gtk_drop_down_set_selected(label, 0_c_int)
                ! Encode row and column for later use    

                !call gtk_widget_set_name(label,trim(rcCode)//c_null_char)

            end select   
            row = gtk_list_item_get_position(listitem)   
            call gtk_widget_set_name(label,"R"//trim(int2str(row))//"C"//trim(int2str(ID_COL))//c_null_char)
            binding_merit_row = .FALSE.

            ! Connect ONCE per widget: list items are recycled and bind runs
            ! repeatedly -- connecting every bind accumulated handlers, so a
            ! single user dropdown change fired N edit commands.
            if (constraintColInfo(ID_COL)%colType == ID_WIDGET_TYPE_DROPDOWN) then
                if (.not. c_associated(g_object_get_data(label, "zoa-dd-connected"//c_null_char))) then
                    call g_signal_connect(label, "notify::selected"//c_null_char, c_funloc(constraintDropDownChanged), c_null_ptr)
                    call g_object_set_data(label, "zoa-dd-connected"//c_null_char, label)
                end if
            end if

        end subroutine

        function getRowFromColumnView(cv) result(currPos)
            type(c_ptr), value :: cv
            integer(c_int) :: currPos, numRows, isSelected, ii
            type(c_ptr) :: selection
          
          
            selection = gtk_column_view_get_model(cv)
            ! Seems there is no simple way to get selected row so brute force it
            numRows = g_list_model_get_n_items(selection)
            currPos=-1
            do ii=0,numRows-1
              isSelected = gtk_selection_model_is_selected(selection, ii)
              if (isSelected==1) then
                   currPos = ii
                   exit
              end if
            end do
          
          end function

        subroutine del_constraint_row(but, gdata) bind(c)
            use type_utils, only: int2str
            use zoa_output, only: zoa_emit
            type(c_ptr), value, intent(in) :: but, gdata
            integer(kind=c_int) :: currRow

            currRow = getRowFromColumnView(gdata)

            ! getRowFromColumnView returns -1 when nothing is selected; do not
            ! issue "DEL CON 0" (invalid) in that case.
            if (currRow < 0) then
                call zoa_emit("Select a constraint row first, then Delete selected row", "black")
                return
            end if
            call PROCESKDP('DEL CON '//trim(int2str(currRow+1)))
            call rebuildMeritTable(gdata)

        end subroutine
     
        subroutine ins_constraint_row(but, gdata) bind(c)
            use type_utils, only: int2str
              type(c_ptr), value, intent(in) :: but, gdata
              integer(kind=c_int) :: currRow
        end subroutine

        ! Row selection: retitle the Par 1..5 headers for the selected row's
        ! operand (lens-editor / Zemax MFE style).
        subroutine constraint_row_selected(widget, position, n_items, userdata) bind(c)
            type(c_ptr), value ::  widget, userdata
            integer(c_int) :: position, n_items
            call updateMeritParamHeaders()
          end subroutine

        ! Headers Par 1..5 become the selected row's parameter names (blank
        ! names keep the generic "Par n").
        subroutine updateMeritParamHeaders()
            type(c_ptr) :: cols, col
            integer :: row, jp
            character(len=16) :: names(MERIT_NPAR)
            character(len=16) :: title

            if (.not. c_associated(meritCV)) return
            names = ''
            row = getCurrentTableRow(meritCV)
            if (row >= 0 .and. row+1 <= nM) names = meritParamNames(trim(meritInUse(row+1)%name))

            cols = gtk_column_view_get_columns(meritCV)
            do jp = 1, MERIT_NPAR
                ! Columns are appended in ID order, so Par j sits at index ID-1.
                col = g_list_model_get_object(cols, int(ID_CONSTRAINT_PAR1_COL+jp-2, c_int))
                if (.not. c_associated(col)) cycle
                title = names(jp)
                if (len_trim(title) == 0) title = "Par "//achar(iachar('0')+jp)
                call gtk_column_view_column_set_title(col, trim(title)//c_null_char)
                call g_object_unref(col)
            end do
        end subroutine

        ! Rebuild the Merit table from meritInUse.  rebuildTable recreates the
        ! columns and the selection model, so reconnect row selection and
        ! re-title the Par headers for the (restored) selected row.
        subroutine rebuildMeritTable(cv)
            type(c_ptr) :: cv
            call rebuildTable(cv, buildConstraintTable(), setConstraintColumns)
            meritCV = cv
            call g_signal_connect(gtk_column_view_get_model(cv), 'selection-changed'//c_null_char, &
                & c_funloc(constraint_row_selected), c_null_ptr)
            call updateMeritParamHeaders()
        end subroutine
          
        !   subroutine rebuildConstraintTable(cv)
        !     type(c_ptr), value :: cv ! column view
        !     type(c_ptr) :: store, selection, model, column, vadj, hadj, swin
        !     integer(c_int) :: oldPos 
        !     real(c_double) :: vPos, hPos
        !     logical :: boolResult
         
                   
        !     ! Get current position
        !     oldPos = getCurrentTableRow(cv)
        !     print *, "Old Position is ", oldPos
          
        !     ! Get location of horizontal and vertical scrollbars so we can recreate.  This seems crazy
        !     swin = gtk_widget_get_parent(cv) 
        !     vadj = gtk_scrolled_window_get_vadjustment(swin)
        !     vPos = gtk_adjustment_get_value(vadj)
        !     hadj = gtk_scrolled_window_get_hadjustment(swin)
        !     hPos = gtk_adjustment_get_value(hadj)
          
        !     print *, "Value is ", gtk_adjustment_get_value(vadj)
          
        !     call clearColumnView_opt(cv)

        !     store = buildConstraintTable()
        !     !selection = gtk_multi_selection_new(store)
        !     selection = gtk_single_selection_new(store)

        !     call gtk_column_view_set_model(cv, selection)
   
        !     call setColumnViewDefault(cv, setConstraintColumns)
          
        !     ! Set selection to previous
        !     !model = gtk_column_view_get_model(cv)
        !     boolResult = gtk_selection_model_select_item(selection, oldPos, 1_c_int)
        !     print *, "boolResult is ", boolResult
          
        !     call pending_events() ! Critical for following to work!
        !     vadj = gtk_scrolled_window_get_vadjustment(swin)
        !     hadj = gtk_scrolled_window_get_hadjustment(swin)
        !     call gtk_adjustment_set_value(vadj, vPos)
        !     call gtk_adjustment_set_value(hadj, hPos)
          
        !   end subroutine          

        !   function getCurrentTableRow(cv) result(currPos)
        !     integer(c_int) :: currPos, numRows, isSelected, ii
        !     type(c_ptr) :: cv
        !     type(c_ptr) :: selection
        
          
          
        !     selection = gtk_column_view_get_model(cv)
        !     ! Seems there is no simple way to get selected row so brute force it
        !     numRows = g_list_model_get_n_items(selection)
        !     currPos=-1
        !     do ii=0,numRows-1
        !       isSelected = gtk_selection_model_is_selected(selection, ii)
        !       if (isSelected==1) then
        !            currPos = ii
        !            exit
        !       end if
        !     end do
          
        !   end function          

        !   subroutine clearColumnView_opt(cv)
        !     type(c_ptr) :: listModel, currCol
        !     type(c_ptr), intent(inout) :: cv
        !     integer(c_int) :: ii, numItems
          
        !     listmodel = gtk_column_view_get_columns(cv)
        !     numItems = g_list_model_get_n_items(listmodel) -1
        !     do ii=numItems,0,-1
        !       currCol = g_list_model_get_object(listmodel,ii)
        !       call gtk_column_view_remove_column(cv,currCol)
        !       call g_object_unref(currCol)
          
        !     end do
          
        !   end subroutine          


          subroutine createConstraintToolbar(toolBox, cv)
            use gdk
            type(c_ptr), value :: cv

            type(c_ptr) :: toolBox ! Output
            type(c_ptr), dimension(2) :: btns
            type(c_ptr) :: theme, wizBtn
            integer :: i
    

      
            toolBox = gtk_box_new (GTK_ORIENTATION_HORIZONTAL, 0_c_int);
    
            ! Adding icons
            ! I used iconoir.com to find icons and download svg files
            ! converted them using magick from command line (eg magick zoom-out.svg zoom-out.png)
            ! Copy to /data folder
            ! add file to gresource.xml 
    
            btns(1) = gtk_button_new_from_icon_name ("view-refresh-symbolic"//c_null_char)
            btns(2) = gtk_button_new_from_icon_name ("dialog-question-symbolic"//c_null_char)
            
            call gtk_widget_set_tooltip_text(btns(1), "Update Database"//c_null_char)
            call gtk_widget_set_tooltip_text(btns(2), "Help on this Window"//c_null_char)
 
            do i=1,size(btns)
                call gtk_widget_set_valign(btns(i), GTK_ALIGN_START)
                call gtk_button_set_has_frame (btns(i), FALSE)
                call gtk_widget_set_focus_on_click (btns(i), FALSE)
                call hl_gtk_box_pack (toolBox, btns(i))
                call gtk_widget_set_has_tooltip(btns(i), 1_c_int)
            end do          
            call g_signal_connect(btns(1), 'clicked'//c_null_char, c_funloc(updateConstraints), cv)
            call g_signal_connect(btns(2), 'clicked'//c_null_char, c_funloc(helpWindow), c_null_ptr)
            ! OPD terms on a polar pupil grid (OPDGRID)
            wizBtn = gtk_button_new_with_label("Wavefront Wizard..."//c_null_char)
            call gtk_widget_set_tooltip_text(wizBtn, &
                & "Fill the merit function with OPD terms on a polar pupil grid (OPDGRID)"//c_null_char)
            call gtk_widget_set_valign(wizBtn, GTK_ALIGN_START)
            call hl_gtk_box_pack(toolBox, wizBtn)
            call g_signal_connect(wizBtn, 'clicked'//c_null_char, c_funloc(wiz_open), c_null_ptr)

        end subroutine

        ! "clicked" handlers get (button, user_data): with an extra dummy
        ! argument the column view was read from a garbage register (GTK
        ! criticals on every Refresh).
        subroutine updateConstraints(widget, gdata) bind(c)
            implicit none
            type(c_ptr), value :: widget, gdata

            if (c_associated(meritCV)) then
                call rebuildMeritTable(meritCV)
            else if (c_associated(gdata)) then
                call rebuildMeritTable(gdata)
            end if
        end subroutine
        
        subroutine helpWindow(widget, gdata) bind(c)
            use zoa_file_handler, only: openHelpFile
            implicit none
            type(c_ptr), value :: widget, gdata

            call openHelpFile('constraints_table.html')
           
            !toolbarState = ID_NONE
            !call gtk_widget_set_cursor_from_name(plotArea, "default"//c_null_char)
        end subroutine              

        function getColumnViewFromWidget(widget, strName) result(cv)
            type(c_ptr), value :: widget 
            type(c_ptr) :: cv
            character(len=*) :: strName 
            character(len=100) :: ftext
            type(c_ptr) :: tmpPtr, cStr
            integer :: ii 

            cv = c_null_ptr
            tmpPtr = widget
            do ii=1,10
                tmpPtr = gtk_widget_get_parent(tmpPtr)
                if (c_associated(tmpPtr)) then 
                    cStr = gtk_widget_get_name(tmpPtr)
                    if (c_associated(cStr)) then 
                        call convert_c_string(cStr, ftext)
                        if (ftext == strName) then 
                            cv= tmpPtr
                            return 
                        end if
                    end if
                end if
            end do

        end function

        function getModelFromWidget(widget, strName) result(model)
            type(c_ptr), value :: widget 
            type(c_ptr) :: model
            character(len=*) :: strName 
            character(len=100) :: ftext
            type(c_ptr) :: tmpPtr, cStr
            integer :: ii 

            model = c_null_ptr
            tmpPtr = widget
            do ii=1,10
                tmpPtr = gtk_widget_get_parent(tmpPtr)
                if (c_associated(tmpPtr)) then 
                    cStr = gtk_widget_get_name(tmpPtr)
                    if (c_associated(cStr)) then 
                        call convert_c_string(cStr, ftext)
                        if (ftext == strName) then 
                            model = gtk_column_view_get_model(tmpPtr)
                            return 
                        end if
                    end if
                end if
            end do

        end function

        subroutine constraint_cell_changed(widget, data) bind(c)
            use type_utils
            use strings
            use ui_table_funcs
          
          type(c_ptr), value :: widget, data
          type(c_ptr) :: buff2, cStr, item, model
          character(len=100) :: rcCode, cmd, valTxt
          character(len=140) :: ftext
          character(len=1) :: conStr
          integer :: row,col
          integer(kind=c_int) :: conType
          
          model = getModelFromWidget(widget, "Constraint")

          buff2 = gtk_entry_get_buffer(widget)
          call c_f_string_copy(gtk_entry_buffer_get_text(buff2), valTxt)

          call getRowAndColumnFromStrPtr(gtk_widget_get_name(gtk_widget_get_parent(widget)),row,col)

          cmd = getConstraintChangeCommand(model, row, col, trim(valTxt))

          call PROCESKDP("UPD CON ; CHA "//trim(int2str(row+1))//" ; "//trim(cmd)//'; GO')
          call rebuildMeritTable(getColumnViewFromWidget(widget, "Constraint"))
        end subroutine       
          
          subroutine constraintDropDownChanged(widget, gdata) bind(c)
            use type_utils
            type(c_ptr), value :: widget, gdata
            type(c_ptr) :: buff2, cStr, item, model, currItem
            character(len=100) :: rcCode, cmd, valTxt
            character(len=140) :: ftext
            character(len=1) :: conStr
            integer :: row,col
            integer(kind=c_int) :: conType

            ! Programmatic selection changes during (re)binding are not edits.
            if (binding_merit_row) return

            model = getModelFromWidget(widget, "Constraint")

            ! cStr = gtk_widget_get_name(widget)
            ! call convert_c_string(cStr, ftext)
            ! print *, "Dropdown widget name is ", trim(ftext)
  
            !call getRowAndColumnFromStrPtr(gtk_widget_get_name(gtk_widget_get_parent(widget)),row,col)


            call getRowAndColumnFromStrPtr(gtk_widget_get_name(widget),row,col)
            currItem = gtk_drop_down_get_selected_item(widget)
            cStr = gtk_string_object_get_string(currItem)
            !cStr = g_value_get_string(cStr)
            call convert_c_string(cStr, ftext)            

            cmd = getConstraintChangeCommand(model, row, col, trim(ftext))
            call PROCESKDP("UPD CON ; CHA "//trim(int2str(row+1))//" ; "//trim(cmd)//'; GO')
            call rebuildMeritTable(getColumnViewFromWidget(widget, "Constraint"))
    
        end subroutine


        function getColValueAsStr(item, uiColInfo) result (outStr)
            use type_utils
            type(uiTableColumnInfo) :: uiColInfo 
            type(c_ptr), value :: item
            character(len=240) :: outStr 
            type(c_ptr) :: cStr
            real(kind=c_double) :: tmpDbl


            select case (uiColInfo%dataType)
                case (ID_DATATYPE_INT)
                    outStr= trim(int2str(uiColInfo%getFunc_int(item)))
                   
                case (ID_DATATYPE_STR)
                    cStr = uiColInfo%getFunc_str(item)
                    call convert_c_string(cStr, outStr)      

                case (ID_DATATYPE_DBL)
                    tmpDbl = uiColInfo%getFunc_dbl(item)
                    
                    outStr = real2str(tmpDbl)
                  !outStr = real2str(uiColInfo%getFunc_dbl(item))
            end select

        end function

        ! Build the merit-entry line for UPD CON; CHA n from the row's current
        ! item, substituting colText for the edited column.  Role decides the
        ! form the unified parser expects:
        !   Constraint:  NAME <=|<|>> target
        !   Operand:     NAME target weight
        ! Editing the Role dropdown therefore converts the entry in place.
        function getConstraintChangeCommand(model, row, col, colText) result(outStr)
            use type_utils, only: str2int
            type(c_ptr), value :: model
            integer :: row, col
            character(len=*) :: colText
            character(len=200) :: outStr
            character(len=240) :: nameStr, targStr, weightStr
            character(len=240) :: parStr(MERIT_NPAR)
            integer :: jp
            character(len=10), dimension(3) :: roleNames
            character(len=1) :: conStr
            type(c_ptr) :: item
            integer :: conType, role

            item = g_list_model_get_item(model, row) ! row 0 indexed

            ! Gather every field, taking the edited column's new value from
            ! colText (dropdown edits arrive as display text).
            do jp = 1, MERIT_NPAR
                parStr(jp) = getColValueAsStr(item, constraintColInfo(ID_CONSTRAINT_PAR1_COL+jp-1))
            end do
            nameStr   = getColValueAsStr(item, constraintColInfo(ID_CONSTRAINT_NAME_COL))
            targStr   = getColValueAsStr(item, constraintColInfo(ID_CONSTRAINT_TARGET_COL))
            weightStr = getColValueAsStr(item, constraintColInfo(ID_CONSTRAINT_WEIGHT_COL))
            role      = constraint_item_get_role(item)
            conType   = constraint_item_get_contype(item)
            if (role /= ID_ROLE_OBJECTIVE .AND. role /= ID_ROLE_CONSTRAINT .AND. &
            &   role /= ID_ROLE_DISPLAY) role = ID_ROLE_CONSTRAINT

            select case (col)
            case (ID_CONSTRAINT_NAME_COL)
                nameStr = colText
            case (ID_CONSTRAINT_ROLE_COL)
                roleNames = gatherRoleNames()
                if (colText == trim(roleNames(ID_ROLE_OBJECTIVE))) then
                    role = ID_ROLE_OBJECTIVE
                else if (colText == trim(roleNames(ID_ROLE_DISPLAY))) then
                    role = ID_ROLE_DISPLAY
                else
                    role = ID_ROLE_CONSTRAINT
                end if
            case (ID_CONSTRAINT_TYPE_COL)
                select case (colText)
                case('='); conType = ID_CON_EXACT
                case('>'); conType = ID_CON_GREATER_THAN
                case('<'); conType = ID_CON_LESS_THAN
                end select
            case (ID_CONSTRAINT_TARGET_COL)
                targStr = colText
            case (ID_CONSTRAINT_WEIGHT_COL)
                weightStr = colText
            case (ID_CONSTRAINT_PAR1_COL:ID_CONSTRAINT_PAR1_COL+MERIT_NPAR-1)
                parStr(col-ID_CONSTRAINT_PAR1_COL+1) = colText
            end select

            ! The Par columns become the command's qualifiers (" S5 W2").
            nameStr = trim(nameStr)//trim(meritQualFromParams(trim(nameStr), parStr))

            if (role == ID_ROLE_CONSTRAINT) then
                select case (conType)
                case(ID_CON_EXACT)
                    conStr = '='
                case(ID_CON_GREATER_THAN)
                    conStr = '>'
                case(ID_CON_LESS_THAN)
                    conStr = '<'
                case default
                    conStr = '='
                end select
                outStr = trim(nameStr)//' '//conStr//' '//trim(targStr)
            else if (role == ID_ROLE_DISPLAY) then
                outStr = 'DSP '//trim(nameStr)
            else
                outStr = trim(nameStr)//' '//trim(targStr)//' '//trim(weightStr)
            end if

        end function

end module
