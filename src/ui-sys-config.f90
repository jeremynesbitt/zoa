! Desired behavior:
! for each section
! add ui elements with options
! set options based on KDP / sysconfig type call setValues(ID_SECTION))
! make subtype of ui settings that keeps track of widgets and has a function
! that can update

module ui_sys_config
  use GLOBALS
  use global_widgets
  use iso_c_binding, only: c_ptr
  use zoa_tab
  use cairo
  use iso_fortran_env, only: real64
!  use gth_hl
  use gtk_hl_container
  use gtk_hl_progress
  use gtk_hl_button
  use gtk_hl_tree
  !use hl_zoa_tree_tmp
  use gtk

  use gtk_hl_chooser

  use g
  use zoa_ui
  use settings_obj
  use ref_sphere_settings, only: rsl_mode, rsl_value, RSL_MODE_DEF, RSL_MODE_INF, RSL_MODE_VALUE
  use kdp_data_types, only: idText, FIELD_OBJECT_HEIGHT, FIELD_PARAX_IMAGE_HEIGHT, FIELD_REAL_IMAGE_HEIGHT, RAYAIM_PARAX, RAYAIM_REAL, RAYAIM_APLANATIC, RAYAIM_TELE

  implicit none

type, extends(zoa_settings_obj) :: ui_aperture_settings

  type(c_ptr) :: apertureType

contains
  procedure, public, pass(self) :: createUI => createApertureSettingsUI
  procedure, public, pass(self) :: updateSettings => updateApertureSettingsUI

end type

type, extends(zoa_settings_obj) :: ui_field_settings

  type(c_ptr) :: fieldType
  type(c_ptr) :: ihlist

contains
  procedure, public, pass(self) :: createUI => createFieldSettingsUI
  procedure, public, pass(self) :: updateSettings => updateFieldSettingsUI
  procedure, public, pass(self) :: createFieldPointSelectionTable

end type

type, extends(zoa_settings_obj) :: ui_wavelength_settings

 type(c_ptr) :: ihlist

contains
  procedure, public, pass(self) :: createUI => createWavelengthSettingsUI
  procedure, public, pass(self) :: updateSettings => updateWavelengthSettingsUI
  procedure, public, pass(self) :: createWavelengthSelectionTable

end type

type, extends(zoa_settings_obj) :: ui_rayaim_settings

  type(c_ptr) :: rayAimType
  type(c_ptr) :: rslType      ! OPD reference sphere (RSL) dropdown

contains
  procedure, public, pass(self) :: createUI => createRayAimSettingsUI
  procedure, public, pass(self) :: updateSettings => updateRayAimSettingsUI

end type
! General: lens title (TIT), units (DIM), afocal mode (AFC)
type, extends(zoa_settings_obj) :: ui_general_settings

  type(c_ptr) :: titleEntry = c_null_ptr
  type(c_ptr) :: unitsType = c_null_ptr
  type(c_ptr) :: afocalCheck = c_null_ptr

contains
  procedure, public, pass(self) :: createUI => createGeneralSettingsUI
  procedure, public, pass(self) :: updateSettings => updateGeneralSettingsUI

end type
! Through-focus range (CODE V FFO / IFO / NFO)
type, extends(zoa_settings_obj) :: ui_focus_settings

contains
  procedure, public, pass(self) :: createUI => createFocusSettingsUI
  procedure, public, pass(self) :: updateSettings => updateFocusSettingsUI

end type
! interface ui_field_settings
!   module procedure :: ui_field_settings_constructor
! end interface

type, extends(zoatab) :: sysconfigtab


contains
  procedure :: newPlot => sys_config_new_plot

end type

! Variables
  type(sysconfigtab) :: sysconfigwindow
  type(ui_aperture_settings) :: uiApertureSettings
  type(ui_field_settings) :: uiFieldSettings
  type(ui_wavelength_settings) :: uiWavelengthSettings
  type(ui_rayaim_settings) :: uiRayAimSettings
  type(ui_focus_settings) :: uiFocusSettings
  type(ui_general_settings) :: uiGeneralSettings

  real(kind=real64) :: absFields(2,10)


  integer, parameter :: ID_SYSCON_APERTURE = 7040
  integer, parameter :: ID_SYSCON_FIELDTYPE = 7041
  integer, parameter :: ID_SYSCON_FIELD_NUM = 7043
  integer, parameter :: ID_SYSCON_WAVELENGTH_NUM = 8001
  integer, parameter :: ID_SYSCON_WAVELENGTH_REF = 8002
  integer, parameter :: ID_SYSCON_Y_APERTURE = 7050
  integer, parameter :: ID_SYSCON_RAYAIM = 7052
  integer, parameter :: ID_SYSCON_EDGE_FACTOR = 7053
  integer, parameter :: ID_SYSCON_RSL = 7054
  integer, parameter :: ID_SYSCON_RSL_RADIUS = 7055
  integer, parameter :: ID_SYSCON_FFO = 7056
  integer, parameter :: ID_SYSCON_IFO = 7057
  integer, parameter :: ID_SYSCON_NFO = 7058
  integer, parameter :: ID_SYSCON_TITLE = 7059
  integer, parameter :: ID_SYSCON_UNITS = 7060
  integer, parameter :: ID_SYSCON_AFOCAL = 7061
  integer, parameter :: ID_SYSCON_CA = 7062

  ! CA YES / NO / APE (mod_system sys_ca_mode 1 / 0 / -1)
  integer, parameter :: CA_OPT_YES = 1, CA_OPT_NO = 2, CA_OPT_APE = 3
  type(c_ptr) :: caType = c_null_ptr

  type(c_ptr) :: spinButton_ffo, spinButton_ifo, spinButton_nfo


  type(c_ptr) :: spinButton_yAperture, spinButton_edgeFactor, spinButton_rslRadius

  type(c_ptr) :: spinButton_numFields, spinButton_numWavelengths, spinButton_refWavelength

  ! Set .TRUE. while refreshSysConfigUI() pushes current values into the controls,
  ! so the widget "changed" callbacks don't fire back and re-apply them.
  logical :: sysconfig_updating = .false.



contains

  subroutine createApertureSettingsUI(self)
    class(ui_aperture_settings) :: self
    integer, parameter :: ID_SYS_APERTURE = 7037
    integer, parameter :: ID_TST1 = 7038
    integer, parameter :: ID_TST2 = 7039
    integer, target :: TARGET_APERTURE = ID_SYSCON_APERTURE
    integer, target :: TARGET_Y_APERTURE = ID_SYSCON_Y_APERTURE
    integer, target :: TARGET_EDGE_FACTOR = ID_SYSCON_EDGE_FACTOR


    call self%addListBoxTextID("Aperture ",  &
    & sysConfig%aperOptions, c_funloc(callback_sys_config_settings), &
    & c_loc(TARGET_APERTURE))

    ! TODO:  Find a better way of doing this (too risky if parent changes)
    self%apertureType = self%getWidget(self%numSettings)


    spinButton_yAperture = gtk_spin_button_new (gtk_adjustment_new(&
                                                     & value=sysConfig%refApertureValue(2)*1d0, &
                                                               & lower=0d0, &
                                                               & upper=10000000d0, &
                                                               & step_increment=0.05d0, &
                                                               & page_increment=.1d0, &
                                                               & page_size=0d0),climb_rate=2d0, &
                                                               & digits=3_c_int)

    ! One value: the pupil is circular (separate X/Y apertures are no longer
    ! offered -- the X spin box and the "XY Symmetric" check box are gone).
    call self%addSpinBox("Aperture Value", spinButton_yAperture, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_Y_APERTURE), ID_SYSCON_Y_APERTURE)

    !call sysconfigwindow%addSpinBoxSetting("Y Aperture Value", spinButton_yAperture, &
    !& c_funloc(callback_sys_config_settings), c_loc(TARGET_Y_APERTURE))

    ! call self%addListBoxTextID("Field ",  &
    ! & sysConfig%refFieldOptions, c_funloc(callback_sys_config_settings), &
    ! & c_loc(TARGET_FIELD))


    ! Default clear-aperture margin (%) for lens drawing.  Shown as a percentage;
    ! stored internally as a scale factor (factor = 1 + margin/100).
    spinButton_edgeFactor = gtk_spin_button_new (gtk_adjustment_new( &
                                                     & value=(sysConfig%defaultEdgeScaleFactor-1d0)*100d0, &
                                                               & lower=0d0, &
                                                               & upper=100d0, &
                                                               & step_increment=1d0, &
                                                               & page_increment=5d0, &
                                                               & page_size=0d0),climb_rate=2d0, &
                                                               & digits=1_c_int)
    call self%addSpinBox("Default Clear Aperture Margin [%]", spinButton_edgeFactor, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_EDGE_FACTOR), ID_SYSCON_EDGE_FACTOR)

    ! Whether the entered apertures block rays (CODE V CA YES|NO|APE)
    block
      integer, target, save :: TARGET_CA = ID_SYSCON_CA
      type(idText) :: caOptions(3)
      caOptions(1) = idText(CA_OPT_YES, "Yes")
      caOptions(2) = idText(CA_OPT_NO,  "No (ignored by the ray trace)")
      caOptions(3) = idText(CA_OPT_APE, "Entered apertures only (APE)")
      call self%addListBoxTextID("Apertures Used (CA) ", caOptions, &
      & c_funloc(callback_sys_config_settings), c_loc(TARGET_CA))
      caType = self%getWidget(self%numSettings)
      call self%setLastLabelTooltip("CA: whether the surface apertures block rays. "// &
      & "The lens drawing always shows them.")
    end block

  end subroutine

  ! General: TIT / DIM / AFC.  The title is sent when Enter is pressed.
  subroutine createGeneralSettingsUI(self)
    use kdp_data_types, only: LENS_UNITS_MM, LENS_UNITS_CM, LENS_UNITS_INCHES
    class(ui_general_settings) :: self
    integer, target, save :: TARGET_TITLE = ID_SYSCON_TITLE
    integer, target, save :: TARGET_UNITS = ID_SYSCON_UNITS
    integer, target, save :: TARGET_AFOCAL = ID_SYSCON_AFOCAL
    type(idText) :: unitOptions(3)
    type(c_ptr) :: lbl

    self%titleEntry = gtk_entry_new()
    call gtk_entry_set_max_length(self%titleEntry, 70_c_int)
    call g_signal_connect(self%titleEntry, "activate"//c_null_char, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_TITLE))
    lbl = gtk_label_new("Title (TIT)"//c_null_char)
    call self%addLabelandWidget_new(lbl, self%titleEntry, ID_SYSCON_TITLE)
    call self%setLastLabelTooltip("The lens title.  Press Enter to apply.")

    unitOptions(1) = idText(LENS_UNITS_MM, "mm")
    unitOptions(2) = idText(LENS_UNITS_CM, "cm")
    unitOptions(3) = idText(LENS_UNITS_INCHES, "inches")
    call self%addListBoxTextID("Lens Units (DIM) ", unitOptions, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_UNITS))
    self%unitsType = self%getWidget(self%numSettings)
    call self%setLastLabelTooltip("DIM changes the unit label only; "// &
    & "use Lens > Scale Lens to convert the dimensions.")

    call self%addCheckBox("Afocal (AFC)", c_funloc(callback_sys_config_settings), &
    & c_loc(TARGET_AFOCAL), ID_SYSCON_AFOCAL, initial_state=0_c_int)
    self%afocalCheck = self%getWidget(self%numSettings)
    call self%setLastLabelTooltip("Afocal evaluation: image-space quantities in angles.")
  end subroutine

  subroutine updateGeneralSettingsUI(self)
    use hl_gtk_zoa
    use mod_system, only: sys_mode, sys_units
    class(ui_general_settings) :: self
    integer(c_int) :: afoc
    if (c_associated(self%titleEntry)) &
      call gtk_editable_set_text(self%titleEntry, trim(sysConfig%lensTitle)//c_null_char)
    if (c_associated(self%unitsType)) &
      call hl_zoa_combo_set_selected_by_list2_id(self%unitsType, nint(sys_units()))
    if (c_associated(self%afocalCheck)) then
      afoc = 0_c_int
      if (nint(sys_mode()) == 3 .or. nint(sys_mode()) == 4) afoc = 1_c_int
      call gtk_check_button_set_active(self%afocalCheck, afoc)
    end if
  end subroutine

  integer function caOptionNow()
    use mod_system, only: sys_ca_mode
    select case (sys_ca_mode)
    case (0);  caOptionNow = CA_OPT_NO
    case (-1); caOptionNow = CA_OPT_APE
    case default; caOptionNow = CA_OPT_YES
    end select
  end function

  subroutine createRayAimSettingsUI(self)
    class(ui_rayaim_settings) :: self

    integer, target :: TARGET_RAYAIM = ID_SYSCON_RAYAIM
    integer, target :: TARGET_RSL = ID_SYSCON_RSL
    integer, target :: TARGET_RSL_RADIUS = ID_SYSCON_RSL_RADIUS
    type(idText) :: rslOptions(3)

    call self%addListBoxTextID("Ray Aiming Method ",  &
    & sysConfig%rayAimOptions, c_funloc(callback_sys_config_settings), &
    & c_loc(TARGET_RAYAIM))

    ! TODO:  Find a better way of doing this (too risky if parent changes)
    self%rayAimType = self%getWidget(self%numSettings)

    ! OPD reference sphere (CODE V RSL): from the exit pupil, at infinity, or
    ! a given radius.  Both controls send RSL commands.
    rslOptions(1) = idText(RSL_MODE_DEF,   "From Exit Pupil (Default)")
    rslOptions(2) = idText(RSL_MODE_INF,   "Infinite")
    rslOptions(3) = idText(RSL_MODE_VALUE, "Radius")
    call self%addListBoxTextID("OPD Reference Sphere ", rslOptions, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_RSL))
    self%rslType = self%getWidget(self%numSettings)
    spinButton_rslRadius = gtk_spin_button_new (gtk_adjustment_new( &
                                    & value=rslRadiusShown(), lower=-1d9, upper=1d9, &
                                    & step_increment=1d0, page_increment=10d0, &
                                    & page_size=0d0), climb_rate=2d0, digits=4_c_int)
    call self%addSpinBox("Reference Sphere Radius", spinButton_rslRadius, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_RSL_RADIUS), ID_SYSCON_RSL_RADIUS)

  end subroutine

  ! Through-focus range: each spin box sends its CODE V command.
  subroutine createFocusSettingsUI(self)
    use focus_settings, only: focus_first, focus_increment, focus_count, FOCUS_MAX_POSITIONS
    class(ui_focus_settings) :: self
    integer, target :: TARGET_FFO = ID_SYSCON_FFO
    integer, target :: TARGET_IFO = ID_SYSCON_IFO
    integer, target :: TARGET_NFO = ID_SYSCON_NFO

    spinButton_ffo = gtk_spin_button_new(gtk_adjustment_new(value=focus_first(), &
                       & lower=-1d6, upper=1d6, step_increment=0.01d0, page_increment=0.1d0, &
                       & page_size=0d0), climb_rate=2d0, digits=4_c_int)
    call self%addSpinBox("First Focus Position (FFO)", spinButton_ffo, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_FFO), ID_SYSCON_FFO)

    spinButton_ifo = gtk_spin_button_new(gtk_adjustment_new(value=focus_increment(), &
                       & lower=-1d6, upper=1d6, step_increment=0.01d0, page_increment=0.1d0, &
                       & page_size=0d0), climb_rate=2d0, digits=4_c_int)
    call self%addSpinBox("Focus Increment (IFO)", spinButton_ifo, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_IFO), ID_SYSCON_IFO)

    spinButton_nfo = gtk_spin_button_new(gtk_adjustment_new(value=real(focus_count(), real64), &
                       & lower=1d0, upper=real(FOCUS_MAX_POSITIONS, real64), step_increment=1d0, &
                       & page_increment=1d0, page_size=0d0), climb_rate=1d0, digits=0_c_int)
    call self%addSpinBox("Number of Focus Positions (NFO)", spinButton_nfo, &
    & c_funloc(callback_sys_config_settings), c_loc(TARGET_NFO), ID_SYSCON_NFO)
  end subroutine

  ! (the values are pushed by refreshSysConfigUI)
  subroutine updateFocusSettingsUI(self)
    class(ui_focus_settings) :: self
  end subroutine

  subroutine updateApertureSettingsUI(self)
    use hl_gtk_zoa
    class(ui_aperture_settings) :: self

    !call hl_zoa_combo_set_selected_by_list2_id(self%apertureType, sysConfig%currApertureID)
    call hl_zoa_combo_set_selected_by_list2_id(self%getWidget(1), sysConfig%currApertureID)
    if (c_associated(caType)) call hl_zoa_combo_set_selected_by_list2_id(caType, caOptionNow())


  end subroutine

  subroutine updateRayAimSettingsUI(self)
    use hl_gtk_zoa
    class(ui_rayaim_settings) :: self

    !call hl_zoa_combo_set_selected_by_list2_id(self%apertureType, sysConfig%currApertureID)
    call hl_zoa_combo_set_selected_by_list2_id(self%getWidget(1), sysConfig%currRayAimID)
    call hl_zoa_combo_set_selected_by_list2_id(self%rslType, rsl_mode())

  end subroutine

  ! Radius shown in the RSL spin box: the set radius, else a starting value.
  real(real64) function rslRadiusShown()
    rslRadiusShown = 100.0_real64
    if (rsl_mode() == RSL_MODE_VALUE) rslRadiusShown = rsl_value()
  end function

  ! Push current sysConfig values back into the open System Config panel, so it
  ! reflects changes made elsewhere (e.g. an EPD/aperture change from the CLI).
  ! No-op if the panel is not open.  sysconfig_updating guards the widget
  ! callbacks so this does not re-apply the values it writes.
  subroutine refreshSysConfigUI()
    use hl_gtk_zoa
    use iso_c_binding, only: c_associated
    use global_widgets, only: sys_config_window
    if (.not. c_associated(sys_config_window)) return
    ! Re-read current system data (aperture, fields, wavelengths) into sysConfig
    ! before pushing it into the controls.
    call sysConfig%updateParameters()
    sysconfig_updating = .true.

    ! General (title, units, afocal)
    call uiGeneralSettings%updateSettings()

    ! Aperture (value + type, edge margin, CA)
    call gtk_spin_button_set_value(spinButton_yAperture, sysConfig%refApertureValue(2)*1d0)
    call gtk_spin_button_set_value(spinButton_edgeFactor, &
      & (sysConfig%defaultEdgeScaleFactor - 1d0)*100d0)
    call uiApertureSettings%updateSettings()

    ! Fields
    call gtk_spin_button_set_value(spinButton_numFields, sysConfig%numFields*1d0)
    call uiFieldSettings%updateSettings()

    ! Wavelengths
    call gtk_spin_button_set_value(spinButton_refWavelength, sysConfig%refWavelengthIndex*1d0)
    call gtk_spin_button_set_value(spinButton_numWavelengths, sysConfig%numWavelengths*1d0)

    ! Ray aiming, OPD reference sphere
    call uiRayAimSettings%updateSettings()
    call gtk_spin_button_set_value(spinButton_rslRadius, rslRadiusShown())

    ! Through-focus range
    block
      use focus_settings, only: focus_first, focus_increment, focus_count
      call gtk_spin_button_set_value(spinButton_ffo, focus_first())
      call gtk_spin_button_set_value(spinButton_ifo, focus_increment())
      call gtk_spin_button_set_value(spinButton_nfo, real(focus_count(), real64))
    end block

    sysconfig_updating = .false.
  end subroutine

!type(ui_field_settings)  function ui_field_settings_constructor() result(self)

!end function

subroutine createFieldSettingsUI(self)
  class(ui_field_settings) :: self

  integer, target :: TARGET_FIELD = ID_SYSCON_FIELDTYPE
  integer, target :: TARGET_FIELD_NUM = ID_SYSCON_FIELD_NUM



  call self%addListBoxTextID("Field Type ",  &
  & sysConfig%refFieldOptions, c_funloc(callback_sys_config_settings), &
  & c_loc(TARGET_FIELD))

  ! TODO:  Find a better way of doing this (too risky if parent changes)
  self%fieldType = self%getWidget(self%numSettings)

  spinButton_numFields =   gtk_spin_button_new (gtk_adjustment_new( &
                                                     & value=sysConfig%numFields*1d0, &
                                                               & lower=1d0, &
                                                               & upper=10d0, &
                                                               & step_increment=1d0, &
                                                               & page_increment=1d0, &
                                                               & page_size=0d0),climb_rate=2d0, &
                                                               & digits=0_c_int)

  call self%addSpinBox("Number of Fields", spinButton_numFields, &
   & c_funloc(callback_sys_config_settings), c_loc(TARGET_FIELD_NUM), ID_SYSCON_FIELD_NUM)

  call self%addListTable(self%createFieldPointSelectionTable())

end subroutine

  ! ---- System Configuration edits as CODE V commands ----------------------

  ! CODE V field command for the field type and axis (1 = X, 2 = Y).
  function fieldCmdName(fieldID, axis) result(nm)
    integer, intent(in) :: fieldID, axis
    character(len=3) :: nm
    select case (fieldID)
    case (FIELD_OBJECT_HEIGHT);      nm = 'YOB'
    case (FIELD_PARAX_IMAGE_HEIGHT); nm = 'YIM'
    case (FIELD_REAL_IMAGE_HEIGHT);  nm = 'YRI'
    case default;                    nm = 'YAN'
    end select
    if (axis == 1) nm(1:1) = 'X'
  end function

  function vigCmdName(r) result(nm)
    integer, intent(in) :: r
    character(len=3) :: nm
    character(len=3), parameter :: names(4) = ['VUY', 'VLY', 'VUX', 'VLX']
    nm = names(max(1, min(4, r)))
  end function

  ! "v1 v2 ... vn" in compact form.
  function valueListText(vals, n) result(txt)
    use type_utils, only: compactReal
    real(real64), intent(in) :: vals(:)
    integer, intent(in) :: n
    character(len=900) :: txt
    integer :: i
    txt = ''
    do i = 1, n
      txt = trim(txt)//' '//trim(compactReal(vals(i)))
    end do
  end function

  ! Send the X and Y field lists for n fields of type fieldID ("XAN ..; YAN
  ! .."), optionally with field editIdx on axis editAxis set to editVal
  ! (editAxis 0 = no edit).  Values not yet defined default to 0.
  subroutine sendFieldLists(n, fieldID, editAxis, editIdx, editVal)
    integer, intent(in) :: n, fieldID, editAxis, editIdx
    real(real64), intent(in) :: editVal
    real(real64) :: v(10, 2)
    integer :: ax, i
    do ax = 1, 2
      do i = 1, 10
        v(i, ax) = sysConfig%refFieldValue(ax)*sysConfig%relativeFields(ax, i)
      end do
    end do
    if (editAxis >= 1 .and. editAxis <= 2 .and. editIdx >= 1 .and. editIdx <= 10) &
    &  v(editIdx, editAxis) = editVal
    call PROCESKDP(fieldCmdName(fieldID, 1)//trim(valueListText(v(:,1), n))//' ; '// &
    &              fieldCmdName(fieldID, 2)//trim(valueListText(v(:,2), n)))
  end subroutine

  ! Send "<cmd> v1 .. vn" from a per-field array with field editIdx set to
  ! editVal (WTF, VUY/VLY/VUX/VLX).
  subroutine sendFieldValueList(cmd, vals, n, editIdx, editVal)
    character(len=*), intent(in) :: cmd
    real(real64), intent(in) :: vals(:)
    integer, intent(in) :: n, editIdx
    real(real64), intent(in) :: editVal
    real(real64) :: v(10)
    v = 0.0_real64
    v(1:min(10,size(vals))) = vals(1:min(10,size(vals)))
    if (editIdx >= 1 .and. editIdx <= 10) v(editIdx) = editVal
    call PROCESKDP(cmd//trim(valueListText(v, n)))
  end subroutine

  ! "WL .. ; WTW .." for n wavelengths (table in micrometres, WL in nm),
  ! optionally with wavelength / weight editIdx changed.  WTW is always sent
  ! because WL resets the weights.
  subroutine sendWavelengthLists(n, editCol, editIdx, editVal)
    integer, intent(in) :: n, editCol, editIdx
    real(real64), intent(in) :: editVal
    real(real64) :: wl(10), wt(10)
    integer :: i
    do i = 1, 10
      wl(i) = 1000.0_real64*sysConfig%getWavelength(i)
      wt(i) = sysConfig%spectralWeights(i)
      if (i <= n .and. wt(i) == 0.0_real64) wt(i) = 1.0_real64
      ! A newly added wavelength starts as a copy of the one before it.
      if (i <= n .and. wl(i) <= 0.0_real64) then
        if (i > 1) then
          wl(i) = wl(i-1)
        else
          wl(i) = 587.56_real64
        end if
      end if
    end do
    if (editIdx >= 1 .and. editIdx <= 10) then
      if (editCol == 1) wl(editIdx) = 1000.0_real64*editVal
      if (editCol == 2) wt(editIdx) = editVal
    end if
    call PROCESKDP('WL'//trim(valueListText(wl, n))//' ; WTW'//trim(valueListText(wt, n)))
  end subroutine

  subroutine fields_edited(renderer, path, text, gdata) bind(c)
    use hl_gtk_zoa
    use iso_fortran_env, only: real64
    use type_utils, only: int2str
    use zoa_output, only: zoa_emit
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: renderer, path, text, gdata
    real(kind=real64) :: cellData, vig(4)

    character(len=200) :: fpath, ftext
    integer :: row, col
    type(c_ptr) :: locallist

    call getRowAndColFromCallback(renderer, path, row, col)

   ! Column dispatch: 1/2 = field X/Y, 4-7 = vignetting +Y/-Y/+X/-X,
   ! 8 = weight, 3 = color combo.  Each edit sends the CODE V command for the
   ! whole list (XAN/YAN.., VUY/VLY/VUX/VLX, WTF) with the edited value, so it
   ! is recorded and behaves exactly as if typed.
   if ((col >= 1 .and. col <= 2) .or. (col >= 4 .and. col <= 8)) then
    call convertCellData(text, ftext, realData=cellData)
    locallist = g_object_get_data(renderer, "view"//c_null_char)
    call hl_gtk_listn_set_cell(locallist, row, col, svalue=trim(ftext))
    if (row+1 > sysConfig%numFields) then
      call zoa_emit("Field "//trim(int2str(row+1))//" is not defined (set the number of fields first)", "red")
      return
    end if
    select case (col)
    case (1, 2)
      call sendFieldLists(sysConfig%numFields, sysConfig%currFieldID, col, row+1, cellData)
    case (4:7)
      call sendFieldValueList(vigCmdName(col-3), sysConfig%vignetting(col-3,:), &
      &                       sysConfig%numFields, row+1, cellData)
    case (8)
      call sendFieldValueList('WTF', sysConfig%fieldWeights, sysConfig%numFields, row+1, cellData)
    end select
    call notify_replot_flush()
   else
    call hl_gtk_listn_combo_set_by_list_id(uiFieldSettings%ihlist, row, 3_c_int, &
    & targetValue=sysConfig%fieldColorCodes(row+1))

  end if

  end subroutine


  ! "Clear All Vignetting" button: clear all factors via the DEL VIG command,
  ! then refresh the displayed +Y/-Y/+X/-X cells to zero.
  subroutine callback_clear_vignetting(widget, gdata) bind(c)
    use hl_gtk_zoa
    type(c_ptr), value :: widget, gdata
    integer(c_int) :: i, c
    call PROCESKDP("DEL VIG")
    do i = 1, 10
      do c = 4, 7
        call hl_gtk_listn_set_cell(uiFieldSettings%ihlist, i-1_c_int, &
             & int(c, c_int), fvalue=REAL(0.0,4))
      end do
    end do
  end subroutine

  ! "Set Vignetting..." button: CODE V SET VIG -- the factors that make each
  ! field's bundle consistent with the user apertures.
  subroutine callback_set_vignetting(widget, gdata) bind(c)
    type(c_ptr), value :: widget, gdata
    call PROCESKDP('SET VIG')
  end subroutine

  function getComboBoxSelection(renderer, iter) result(ivalue)
    type(c_ptr), value, intent(in) :: renderer
    type(c_ptr), target :: iter
    integer :: ivalue
    type(gvalue), target :: modelv
    type(c_ptr) :: pmodel, model    
    type(c_ptr)  :: val, cstr, ival, view
    type(gvalue), target :: result, iresult
    character(len=50)  :: choice

        ! Find the model for the combobox
    call clear_gvalue(modelv)
    pmodel = c_loc(modelv)
    pmodel = g_value_init(pmodel, gtk_tree_model_get_type())
    call g_object_get_property(renderer, "model"//c_null_char, pmodel)
    model = g_value_get_object(pmodel)

     !valid = gtk_tree_model_iter_nth_child(store, c_loc(iter), C_NULL_PTR, row)

    ! gtk_tree_model_get_value initializes the GValue itself: it must arrive
    ! zeroed and be unset after use, or the next call finds it already typed
    ! ("cannot initialize GValue ... already been initialized as ...").
    call clear_gvalue(result)
    val = c_loc(result)
    call gtk_tree_model_get_value(model, c_loc(iter), 1_c_int, val)

  
  cstr = g_value_get_string(val)
  call convert_c_string(cstr, choice)
  call g_value_unset(val)

 
  ! Get ING
  call clear_gvalue(iresult)
  ival = c_loc(iresult)
  call gtk_tree_model_get_value(model, c_loc(iter), 0_c_int, ival)
  ivalue = g_value_get_int(ival)
  call g_value_unset(ival)

  end function

  ! subroutine wavelengthColorCodes_changed(renderer, path, iter, gdata) bind(c)
  !   type(c_ptr), value, intent(in) :: renderer, path, iter, gdata
  !   integer :: iVal, rowSelection
  !   character(len=200) :: fpath

  !   iVal = getComboBoxSelection(renderer, iter)
  !   call c_f_string(path, fpath)
  !   read(fpath(1:2),'(i5)') rowSelection
  !   print *, "Row selection is ", rowSelection    
  !   sysConfig%wavelengthColorCodes(rowSelection+1) = iVal



  ! end subroutine

  subroutine wavelengthColorCodes_changed(renderer, path, iter, gdata) bind(c)
    !use hl_gtk_zoa
    type(c_ptr), value, intent(in) :: renderer, path, gdata
    type(c_ptr), target :: iter
    type(gvalue), target :: modelv
    type(c_ptr) :: pmodel, model
    integer :: ID_SETTING, ivalue
    type(c_ptr)  :: val, cstr, ival, view
     type(gvalue), target :: result, iresult
     
     type(gtktreeiter), target :: tree_iter
    integer(c_int), dimension(:), allocatable :: selections
    integer :: nsel
    integer :: rowSelection
    character(len=50)  :: choice

    ! Basic callback to report what's called
    character(len=200) :: fpath

   view = g_object_get_data(renderer, "view"//c_null_char)

    nsel = hl_gtk_listn_get_selections(C_NULL_PTR, selections, view)
    if (nsel == 0) then
       !return
    end if







    ! Find the model for the combobox
    call clear_gvalue(modelv)
    pmodel = c_loc(modelv)
    pmodel = g_value_init(pmodel, gtk_tree_model_get_type())
    call g_object_get_property(renderer, "model"//c_null_char, pmodel)
    model = g_value_get_object(pmodel)

     !valid = gtk_tree_model_iter_nth_child(store, c_loc(iter), C_NULL_PTR, row)

    ! gtk_tree_model_get_value initializes the GValue itself: it must arrive
    ! zeroed and be unset after use, or the next call finds it already typed
    ! ("cannot initialize GValue ... already been initialized as ...").
    call clear_gvalue(result)
    val = c_loc(result)
    call gtk_tree_model_get_value(model, c_loc(iter), 1_c_int, val)


  cstr = g_value_get_string(val)
  call convert_c_string(cstr, choice)
  call g_value_unset(val)


  ! Get ING
  call clear_gvalue(iresult)
  ival = c_loc(iresult)
  call gtk_tree_model_get_value(model, c_loc(iter), 0_c_int, ival)
  ivalue = g_value_get_int(ival)
  call g_value_unset(ival)




    !ID_SETTING = hl_zoa_combo_get_selected_list2_id(renderer)
    !PRINT *, "ID_SETTING is ", ID_SETTING

    call c_f_string(path, fpath)

    read(fpath(1:2),'(i5)') rowSelection

    sysConfig%wavelengthColorCodes(rowSelection+1) = ivalue

  end subroutine

  subroutine fieldColorCodes_changed(renderer, path, iter, gdata) bind(c)
    !use hl_gtk_zoa
    type(c_ptr), value, intent(in) :: renderer, path, gdata
    type(c_ptr), target :: iter
    type(gvalue), target :: modelv
    type(c_ptr) :: pmodel, model
    integer :: ID_SETTING, ivalue
    type(c_ptr)  :: val, cstr, ival, view
     type(gvalue), target :: result, iresult
     
     type(gtktreeiter), target :: tree_iter
    integer(c_int), dimension(:), allocatable :: selections
    integer :: nsel
    integer :: rowSelection
    character(len=50)  :: choice

    ! Basic callback to report what's called
    character(len=200) :: fpath

   view = g_object_get_data(renderer, "view"//c_null_char)

    nsel = hl_gtk_listn_get_selections(C_NULL_PTR, selections, view)
    if (nsel == 0) then
       !return
    end if







    ! Find the model for the combobox
    call clear_gvalue(modelv)
    pmodel = c_loc(modelv)
    pmodel = g_value_init(pmodel, gtk_tree_model_get_type())
    call g_object_get_property(renderer, "model"//c_null_char, pmodel)
    model = g_value_get_object(pmodel)

     !valid = gtk_tree_model_iter_nth_child(store, c_loc(iter), C_NULL_PTR, row)

    ! gtk_tree_model_get_value initializes the GValue itself: it must arrive
    ! zeroed and be unset after use, or the next call finds it already typed
    ! ("cannot initialize GValue ... already been initialized as ...").
    call clear_gvalue(result)
    val = c_loc(result)
    call gtk_tree_model_get_value(model, c_loc(iter), 1_c_int, val)


  cstr = g_value_get_string(val)
  call convert_c_string(cstr, choice)
  call g_value_unset(val)


  ! Get ING
  call clear_gvalue(iresult)
  ival = c_loc(iresult)
  call gtk_tree_model_get_value(model, c_loc(iter), 0_c_int, ival)
  ivalue = g_value_get_int(ival)
  call g_value_unset(ival)




    !ID_SETTING = hl_zoa_combo_get_selected_list2_id(renderer)
    !PRINT *, "ID_SETTING is ", ID_SETTING

    call c_f_string(path, fpath)

    read(fpath(1:2),'(i5)') rowSelection

    sysConfig%fieldColorCodes(rowSelection+1) = ivalue


  end subroutine fieldColorCodes_changed


function createFieldPointSelectionTable(self) result(base)
  use hl_gtk_zoa

  implicit none
  class(ui_field_settings) :: self

  type(c_ptr) :: base, ihscrollcontain, btn_box, btn_set, btn_clear
  character(len=35) :: line
  integer(c_int) :: i, ltr
  integer(c_int), target :: fmt_col = 2
    integer, parameter :: ncols = 9, nrows=10
    integer(type_kind), dimension(ncols) :: ctypes
    character(len=20), dimension(ncols) :: titles, renderers
    integer(c_int), dimension(ncols) :: sortable, editable
    integer(c_int), dimension(ncols) :: widths
  character(kind=c_char), dimension(10) :: codes
    character(kind=c_char, len=8),dimension(9) :: valsArray
    integer(c_int), dimension(9) :: refsArray




    valsArray = [character(len=8) :: "White", "Yellow", "Magenta", "Red", "Cyan", &
    & "Green", "Blue", "Grey", "Black"]
    !valsArray(2) = "Tst2"
    refsArray = [ID_COLOR_WHITE, ID_COLOR_YELLOW, &
    & ID_COLOR_MAGENTA, ID_COLOR_RED, ID_COLOR_CYAN, &
    & ID_COLOR_GREEN, ID_COLOR_BLUE, ID_COLOR_GREY, &
    & ID_COLOR_BLACK ]

  ! Create the window:

  ! Now make a column box & put it into the window
  base = hl_gtk_box_new()

  ! Now make a multi column list with multiple selections enabled.
  ! Columns 5-8 are the per-field CODE V vignetting factors:
  !   +Y = VUY (upper-y), -Y = VLY (lower-y), +X = VUX, -X = VLX.
  ! Column 9 is the field weight (CODE V WTF).
  ctypes = [ G_TYPE_INT, G_TYPE_FLOAT, G_TYPE_FLOAT, G_TYPE_STRING, &
       & G_TYPE_FLOAT, G_TYPE_FLOAT, G_TYPE_FLOAT, G_TYPE_FLOAT, G_TYPE_FLOAT]
  sortable = [ FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE ]
  editable = [ FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE ]
  widths = [-1,-1,-1,-1,-1,-1,-1,-1,-1] !Fixed width needed when adding pixbuf

  titles(1) = "Point"
  titles(2) = "X"
  titles(3) = "Y"
  titles(4) = "Color"
  titles(5) = "+Y"
  titles(6) = "-Y"
  titles(7) = "+X"
  titles(8) = "-X"
  titles(9) = "Weight"


! Now make a multi column list with multiple selections enabled

renderers = [ hl_gtk_cell_text, hl_gtk_cell_text, hl_gtk_cell_text, &
     & hl_gtk_cell_combo, hl_gtk_cell_text, hl_gtk_cell_text, &
     & hl_gtk_cell_text, hl_gtk_cell_text, hl_gtk_cell_text]


self%ihlist = hl_gtk_listn_new(types=ctypes, &
     !& changed=c_funloc(list_select),&
     & multiple=TRUE, titles=titles, width=widths, &
     & renderers=renderers, editable=editable, &
     & edited=c_funloc(fields_edited), & !toggled=c_funloc(cell_clicked), &
     !& toggled_radio=c_funloc(rcell_clicked), &
     !& edited_combo=c_funloc(ccell_edit), &
     & changed_combo=c_funloc(fieldColorCodes_changed)) !, &
     !& valsArray=valsArray, refsArray=refsArray)

call hl_gtk_listn_attach_combo_box_model(self%ihlist, 3_c_int, valsArray, refsArray)


call hl_gtk_listn_ins(self%ihlist, count=nrows)
do i=1,nrows
   !write(line,"('List entry number ',I0)") i

   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 0_c_int, ivalue=i)

   absFields(1,i) = sysConfig%refFieldValue(1)*sysConfig%relativeFields(1,i)
   absFields(2,i) = sysConfig%refFieldValue(2)*sysConfig%relativeFields(2,i)


   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 1_c_int, &
        & fvalue=REAL(absFields(1,i),4))
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 2_c_int, &
        & fvalue=REAL(absFields(2,i),4))

   call hl_gtk_listn_combo_set_by_list_id(self%ihlist, i-1_c_int, 3_c_int, &
        & targetValue=sysConfig%fieldColorCodes(i))

   ! Vignetting factors: +Y / -Y / +X / -X  (columns 4-7)
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 4_c_int, &
        & fvalue=REAL(sysConfig%vignetting(1,i),4))
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 5_c_int, &
        & fvalue=REAL(sysConfig%vignetting(2,i),4))
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 6_c_int, &
        & fvalue=REAL(sysConfig%vignetting(3,i),4))
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 7_c_int, &
        & fvalue=REAL(sysConfig%vignetting(4,i),4))
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 8_c_int, &
        & fvalue=REAL(sysConfig%fieldWeights(i),4))
end do


  call hl_gtk_box_pack(base, self%ihlist)

  ! Button row: Set Vignetting | Clear All Vignetting  (mirrors CODE V)
  btn_box = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 6_c_int)
  btn_set = gtk_button_new_with_label('Set Vignetting...'//c_null_char)
  call g_signal_connect(btn_set, 'clicked'//c_null_char, &
       & c_funloc(callback_set_vignetting), c_null_ptr)
  call gtk_box_append(btn_box, btn_set)
  btn_clear = gtk_button_new_with_label('Clear All Vignetting'//c_null_char)
  call g_signal_connect(btn_clear, 'clicked'//c_null_char, &
       & c_funloc(callback_clear_vignetting), c_null_ptr)
  call gtk_box_append(btn_box, btn_clear)
  call hl_gtk_box_pack(base, btn_box)

end function

  subroutine updateFieldSettingsUI(self)
    use hl_gtk_zoa
    class(ui_field_settings) :: self

    !call hl_zoa_combo_set_selected_by_list2_id(self%apertureType, sysConfig%currApertureID)
    call hl_zoa_combo_set_selected_by_list2_id(self%getWidget(1), sysConfig%currFieldID)


  end subroutine

  subroutine sys_config_destroy(widget, gdata) bind(c)

    type(c_ptr), value :: widget, gdata
    type(c_ptr) :: isurface
    call gtk_window_destroy(sys_config_window)
    sys_config_window = c_null_ptr
    !call sysconfigwindow%labels%clear
    !call sysconfigwindow%widgets%clear
    !sysconfigwindow%canvas = c_null_ptr
    sysconfigwindow%box1 = c_null_ptr
    sysconfigwindow%notebook = c_null_ptr
    sysconfigwindow%tab_label = c_null_ptr
    uiGeneralSettings%titleEntry = c_null_ptr
    uiGeneralSettings%unitsType = c_null_ptr
    uiGeneralSettings%afocalCheck = c_null_ptr
    caType = c_null_ptr





  end subroutine



subroutine buildApertureSettings(boxAperture)
  type(c_ptr), intent(inout) :: boxAperture

        ! Relevant settings from LENSED.INC

        ! CASE (IDF_B1)
        ! SYSTEM(60)=1.0D0
        ! SYSTEM(61)=1.0D0
        ! SYSTEM(18)=0.0D0
        ! SYSTEM(94)=0.0D0
        ! SYSTEM(95)=0.0D0
        ! SYSTEM(98)=0.0D0
        ! SYSTEM(99)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'
        ! CASE (IDF_B2)
        ! SYSTEM(60)=1.0D0
        ! SYSTEM(61)=1.0D0
        ! SYSTEM(18)=1.0D0
        ! SYSTEM(94)=0.0D0
        ! SYSTEM(95)=0.0D0
        ! SYSTEM(98)=0.0D0
        ! SYSTEM(99)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'
        ! CASE (IDF_B3)
        ! SYSTEM(60)=0.0D0
        ! SYSTEM(61)=0.0D0
        ! SYSTEM(94)=-1.0D0
        ! SYSTEM(95)=-1.0D0
        ! SYSTEM(98)=0.0D0
        ! SYSTEM(99)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'
        ! CASE (IDF_B4)
        ! SYSTEM(60)=0.0D0
        ! SYSTEM(61)=0.0D0
        ! SYSTEM(94)=-1.0D0
        ! SYSTEM(95)=-1.0D0
        ! SYSTEM(98)=0.0D0
        ! SYSTEM(99)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'
        ! CASE (IDF_B5)
        ! SYSTEM(60)=0.0D0
        ! SYSTEM(61)=0.0D0
        ! SYSTEM(98)=-1.0D0
        ! SYSTEM(99)=-1.0D0
        ! SYSTEM(94)=0.0D0
        ! SYSTEM(95)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'
        ! CASE (IDF_B6)
        ! SYSTEM(60)=0.0D0
        ! SYSTEM(61)=0.0D0
        ! SYSTEM(98)=1.0D0
        ! SYSTEM(99)=1.0D0
        ! SYSTEM(94)=0.0D0
        ! SYSTEM(95)=0.0D0
        ! INCLUDE 'NONSURF3FRESH.INC'

      !  call sysConfig%getApertueSettings(listofNames)
      !  call setUpComboBox(listofNames, listofValues)

        !In Callback
      !  call sysConfig%setApertureByName(selectedName)


end subroutine

subroutine sys_config_new(parent_window)

  type(c_ptr) :: parent_window
  !type(c_ptr), value :: sys_config_window

  type(c_ptr) :: content, junk, gfilter
  integer(kind=c_int) :: icreate, idir, action, lval
  integer(kind=c_int) :: i, idx0, idx1, pageIdx
  !integer(c_int)  :: width, height

  type(c_ptr)  :: boxAperture, lblAperture

  type(c_ptr)  :: table, expander, box1, nbk, basicLabel, boxAsphere
  type(c_ptr)  :: AsphLabel, expanderField, expanderWavelength, expanderRayAim, expanderFocus
  type(c_ptr)  :: expanderGeneral




    !character(kind=c_char, len=20), dimension(2) :: vals_tst

    !integer(c_int), dimension(2) :: refs_tst
    character(kind=c_char, len=40), allocatable :: vals_tst(:)
    integer(c_int), allocatable :: refs_tst(:)
    integer :: nOpts, ii


  call sysConfig%updateParameters() ! Just in case any out of sync values

  ! Let core code refresh this panel when the lens/config changes elsewhere.
  block
    use zoa_ui_callbacks, only: zoa_set_refresh_sysconfig_callback
    call zoa_set_refresh_sysconfig_callback(refreshSysConfigUI)
  end block

  ! Create a modal dialogue
  sys_config_window = gtk_window_new()

  call gtk_window_set_title(sys_config_window, "Optical System Configuration"//c_null_char)

  width = 300
  height = 400
     call gtk_window_set_default_size(sys_config_window, width, height)

     call gtk_window_set_transient_for(sys_config_window, parent_window)
     call gtk_window_set_destroy_with_parent(sys_config_window, TRUE)

     call uiGeneralSettings%initialize(numListColumns=1, winWidth=width, name="_General:")
     call uiGeneralSettings%createUI()
     expanderGeneral = uiGeneralSettings%build()
     call uiGeneralSettings%updateSettings()

     call uiApertureSettings%initialize(numListColumns=1, winWidth=width, name="_Aperture:")

     call uiApertureSettings%createUI()



    ! call sysconfigwindow%addListBoxSettingTextID("Field ",  &
    ! & sysConfig%refFieldOptions, c_funloc(callback_sys_config_settings), &
    ! & c_loc(TARGET_FIELD))
    expander = uiApertureSettings%build()
    call uiApertureSettings%updateSettings()
    !uiFieldSettings = ui_field_settings()
    call uiFieldSettings%initialize(numListColumns=1, winWidth=width, name="_Field:")
    call uiFieldSettings%createUI()
    expanderField = uiFieldSettings%build()
    call uiFieldSettings%updateSettings()

    call uiWavelengthSettings%initialize(numListColumns=1, winWidth=width, name="_Wavelength:")
    call uiWavelengthSettings%createUI()
    expanderWavelength = uiWavelengthSettings%build()
    call uiWavelengthSettings%updateSettings()

    call uiRayAimSettings%initialize(numListColumns=1, winWidth=width, name="_Ray Aiming:")
    call uiRayAimSettings%createUI()
    expanderRayAim = uiRayAimSettings%build()
    call uiRayAimSettings%updateSettings()    

    call uiFocusSettings%initialize(numListColumns=1, winWidth=width, name="F_ocus:")
    call uiFocusSettings%createUI()
    expanderFocus = uiFocusSettings%build()





    !call gtk_window_set_child(sys_config_window, expander)
    !call gtk_window_set_child(sys_config_window, expanderField)
    box1 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 1_c_int)
    call gtk_box_append(box1, expanderGeneral)
    call gtk_box_append(box1, expander)
    call gtk_box_append(box1, expanderField)
    call gtk_box_append(box1, expanderWavelength)
    call gtk_box_append(box1, expanderRayAim)
    call gtk_box_append(box1, expanderFocus)
    call gtk_window_set_child(sys_config_window, box1)


  ! call sysconfigwindow%finalizeWindow()

  !lblAperture = gtk_label_new_with_mnemonic("_Aperture"//c_null_char)
  !pageIdx = gtk_notebook_append_page(nbk, boxAperture, basicLabel)

  !AsphLabel = gtk_label_new_with_mnemonic("_Fields"//c_null_char)
  !pageIdx = gtk_notebook_append_page(nbk, boxAsphere, AsphLabel)


  !call gtk_box_append(box1, rf_cairo_drawing_area)
  !call gtk_window_set_child(sys_config_window, rf_cairo_drawing_area)
!  call gtk_window_set_child(sys_config_window, nbk)


  call g_signal_connect(sys_config_window, "destroy"//c_null_char, c_funloc(sys_config_destroy), sys_config_window)


  call gtk_window_set_mnemonics_visible (sys_config_window, TRUE)

  !call hl_zoa_combo_set_selected_by_list2_id()

  call gtk_widget_show(sys_config_window)


end subroutine

subroutine sys_config_new_plot(self)

  class(sysconfigtab) :: self

  call self%finalizeWindow()
end

subroutine callback_sys_config_settings (widget, gdata ) bind(c)
   use iso_c_binding
   use hl_gtk_zoa
   use zoa_ui
   use iso_fortran_env, only: real64
   use zoa_ui_callbacks, only: notify_replot, notify_replot_flush
   use type_utils, only: int2str
   implicit none
   type(c_ptr), value, intent(in) :: widget, gdata
   integer :: int_value
   real :: apValue

  integer(kind=c_int), pointer :: ID_SETTING

  ! Ignore the "changed" signals fired while refreshSysConfigUI() writes current
  ! values into the controls (otherwise it would re-apply them / loop).
  if (sysconfig_updating) return

  call c_f_pointer(gdata, ID_SETTING)

  !PRINT *, "SYS CONFIG IS ", ID_SETTING

  select case (ID_SETTING)

  case (ID_SYSCON_APERTURE)


    int_value = hl_zoa_combo_get_selected_list2_id(widget)
    if (int_value.NE.sysConfig%currApertureID) THEN
       apValue = REAL(gtk_spin_button_get_value (spinButton_yAperture))
       call sysConfig%updateApertureSelectionByCode(int_value, apValue)
     end if

  case (ID_SYSCON_TITLE)
      ! TIT 'text': the command line splits on ';' and the title is quoted,
      ! so neither character can be sent -- ';' becomes ',', quotes are dropped.
      block
        use gtk_sup, only: c_f_string_copy_alloc
        character(len=:), allocatable :: t
        character(len=80) :: clean
        integer :: i, n
        call c_f_string_copy_alloc(gtk_editable_get_text(widget), t)
        clean = ''
        n = 0
        do i = 1, len_trim(t)
          if (t(i:i) == '''') cycle
          if (n >= len(clean)) exit
          n = n + 1
          clean(n:n) = t(i:i)
          if (clean(n:n) == ';') clean(n:n) = ','
        end do
        call PROCESKDP("TIT '"//trim(clean)//"'")
      end block

  case (ID_SYSCON_UNITS)
      block
        use kdp_data_types, only: LENS_UNITS_MM, LENS_UNITS_CM, LENS_UNITS_INCHES
        use mod_system, only: sys_units
        int_value = hl_zoa_combo_get_selected_list2_id(widget)
        if (int_value /= nint(sys_units())) then
          select case (int_value)
          case (LENS_UNITS_MM);     call PROCESKDP('DIM M')
          case (LENS_UNITS_CM);     call PROCESKDP('DIM C')
          case (LENS_UNITS_INCHES); call PROCESKDP('DIM I')
          end select
        end if
      end block

  case (ID_SYSCON_AFOCAL)
      if (gtk_check_button_get_active(widget) /= 0_c_int) then
        call PROCESKDP('AFC YES')
      else
        call PROCESKDP('AFC NO')
      end if

  case (ID_SYSCON_CA)
      int_value = hl_zoa_combo_get_selected_list2_id(widget)
      if (int_value /= caOptionNow()) then
        select case (int_value)
        case (CA_OPT_NO);  call PROCESKDP('CA NO')
        case (CA_OPT_APE); call PROCESKDP('CA APE')
        case default;      call PROCESKDP('CA YES')
        end select
      end if

  case (ID_SYSCON_RAYAIM)
      ! No CODE V commands exist for paraxial / real / aplanatic aiming: the
      ! Zoa (KDP) commands AIMRAY and AIMAPL, and CODE V's TEL.
      int_value = hl_zoa_combo_get_selected_list2_id(widget)
      if (int_value.NE.sysConfig%currRayAimID) THEN
         select case (int_value)
         case (RAYAIM_PARAX);     call PROCESKDP('TEL NO ; AIMAPL OFF ; AIMRAY OFF')
         case (RAYAIM_REAL);      call PROCESKDP('TEL NO ; AIMAPL OFF ; AIMRAY ON')
         case (RAYAIM_APLANATIC); call PROCESKDP('TEL NO ; AIMRAY OFF ; AIMAPL ON')
         case (RAYAIM_TELE);      call PROCESKDP('AIMAPL OFF ; AIMRAY OFF ; TEL YES')
         end select
       end if

  case (ID_SYSCON_RSL)
      block
        use type_utils, only: compactReal
        select case (hl_zoa_combo_get_selected_list2_id(widget))
        case (RSL_MODE_INF);   call PROCESKDP('RSL INF')
        case (RSL_MODE_VALUE)
          call PROCESKDP('RSL '//trim(compactReal(real(gtk_spin_button_get_value(spinButton_rslRadius), real64), 15)))
        case default;          call PROCESKDP('RSL DEF')
        end select
        call notify_replot_flush()
      end block

  case (ID_SYSCON_RSL_RADIUS)
      ! A radius edit selects the Radius setting.
      block
        use type_utils, only: compactReal
        real(real64) :: r
        r = real(gtk_spin_button_get_value(spinButton_rslRadius), real64)
        if (r /= 0.0_real64) then
          call PROCESKDP('RSL '//trim(compactReal(r, 15)))
          sysconfig_updating = .true.
          call hl_zoa_combo_set_selected_by_list2_id(uiRayAimSettings%rslType, RSL_MODE_VALUE)
          sysconfig_updating = .false.
          call notify_replot_flush()
        end if
      end block

  case (ID_SYSCON_EDGE_FACTOR)
      ! Spin shows a margin percentage; store the scale factor (1 + margin/100).
      ! Through DDR EDG (factor = 1 + margin/100), so it is recorded and saved
      ! with the lens; DDR marks the replot for the flush below.
      block
        character(len=40) :: fstr
        write(fstr, '(F12.6)') 1.0_real64 + real(gtk_spin_button_get_value(spinButton_edgeFactor), real64)/100.0_real64
        call PROCESKDP('DDR EDG '//trim(adjustl(fstr)))
      end block

case (ID_SYSCON_Y_APERTURE)
    ! The value applies to the aperture type the lens already has.  (This
    ! used int_value, which only the aperture-TYPE branch assigns: here it
    ! was uninitialised, matched no aperture type, and the new value was
    ! silently never applied -- the spin box kept it, the lens did not.)
    apValue = REAL(gtk_spin_button_get_value (spinButton_yAperture))
    call sysConfig%updateApertureSelectionByCode(sysConfig%currApertureID, apValue)

  case (ID_SYSCON_FIELDTYPE)
    ! Same field values under the new type's CODE V names (XAN/YAN, XOB/YOB,
    ! XIM/YIM).
    int_value = hl_zoa_combo_get_selected_list2_id(widget)
    if (int_value.NE.sysConfig%currFieldID) THEN
       call sendFieldLists(sysConfig%numFields, int_value, 0, 0, 0.0_real64)
    end if

  case (ID_SYSCON_FIELD_NUM)
       ! The field lists with the new count (CODE V sets the number of fields
       ! by the number of values), and the weights to match.
       block
         use type_utils, only: compactReal
         integer :: n
         n = INT(gtk_spin_button_get_value (spinButton_numFields))
         if (n /= sysConfig%numFields) then
           call sendFieldLists(n, sysConfig%currFieldID, 0, 0, 0.0_real64)
           call sendFieldValueList('WTF', sysConfig%fieldWeights, n, 0, 0.0_real64)
         end if
       end block

  case (ID_SYSCON_FFO, ID_SYSCON_IFO, ID_SYSCON_NFO)
      block
        use type_utils, only: compactReal
        select case (ID_SETTING)
        case (ID_SYSCON_FFO)
          call PROCESKDP('FFO '//trim(compactReal(real(gtk_spin_button_get_value(spinButton_ffo), real64), 15)))
        case (ID_SYSCON_IFO)
          call PROCESKDP('IFO '//trim(compactReal(real(gtk_spin_button_get_value(spinButton_ifo), real64), 15)))
        case default
          call PROCESKDP('NFO '//trim(int2str(nint(gtk_spin_button_get_value(spinButton_nfo)))))
        end select
      end block

  case (ID_SYSCON_WAVELENGTH_REF)
       call PROCESKDP('REF '//trim(int2str(INT(gtk_spin_button_get_value (spinButton_refWavelength)))))

  case (ID_SYSCON_WAVELENGTH_NUM)
       block
         integer :: n
         n = INT(gtk_spin_button_get_value (spinButton_numWavelengths))
         if (n /= sysConfig%numWavelengths) call sendWavelengthLists(n, 0, 0, 0.0_real64)
       end block



  case default

  end select

  ! Any System Config change (aperture/EPD, fields, wavelengths, edge margin) can
  ! alter the ray footprint and therefore the auto clear apertures.  This is a GTK
  ! callback -- it does not pass through name_enter -- so drain the deferred replot
  ! here, which refreshes open plots (they recompute clear apertures on render).
  ! Only drains what a lens-changing case actually deferred (via its EOS), so a
  ! no-op combo click does not force a spurious replot/undo snapshot.
  call notify_replot_flush()

  !PRINT *, "Value ID is ", hl_zoa_combo_get_selected_list2_id(widget)

end subroutine


subroutine createWavelengthSettingsUI(self)
  class(ui_wavelength_settings) :: self

  integer, target :: TARGET_WAVELENGTH_REF = ID_SYSCON_WAVELENGTH_REF
  integer, target :: TARGET_WAVELENGTH_NUM = ID_SYSCON_WAVELENGTH_NUM


  spinButton_refWavelength =   gtk_spin_button_new (gtk_adjustment_new( &
                                                     & value=sysConfig%refWavelengthIndex*1d0, &
                                                               & lower=1d0, &
                                                               & upper=10d0, &
                                                               & step_increment=1d0, &
                                                               & page_increment=1d0, &
                                                               & page_size=0d0),climb_rate=2d0, &
                                                               & digits=0_c_int)

  call self%addSpinBox("Reference Wavelength", spinButton_refWavelength, &
   & c_funloc(callback_sys_config_settings), c_loc(TARGET_WAVELENGTH_REF), ID_SYSCON_WAVELENGTH_REF)



  spinButton_numWavelengths =   gtk_spin_button_new (gtk_adjustment_new( &
                                                     & value=3*1d0, &
                                                               & lower=1d0, &
                                                               & upper=10d0, &
                                                               & step_increment=1d0, &
                                                               & page_increment=1d0, &
                                                               & page_size=0d0),climb_rate=2d0, &
                                                               & digits=0_c_int)

  call self%addSpinBox("Number of Wavelengths", spinButton_numWavelengths, &
   & c_funloc(callback_sys_config_settings), c_loc(TARGET_WAVELENGTH_NUM), ID_SYSCON_WAVELENGTH_NUM)

  call self%addListTable(self%createWavelengthSelectionTable())

end subroutine

  subroutine updateWavelengthSettingsUI(self)
    use hl_gtk_zoa
    class(ui_wavelength_settings) :: self

    !call hl_zoa_combo_set_selected_by_list2_id(self%apertureType, sysConfig%currApertureID)
    !call hl_zoa_combo_set_selected_by_list2_id(self%getWidget(1), sysConfig%currFieldID)


  end subroutine


function createWavelengthSelectionTable(self) result(base)
  use hl_gtk_zoa

  implicit none
  class(ui_wavelength_settings) :: self

  type(c_ptr) :: base, ihscrollcontain
  character(len=35) :: line
  integer(c_int) :: i, ltr
  integer(c_int), target :: fmt_col = 2
    integer, parameter :: ncols = 4, nrows=10
    integer(type_kind), dimension(ncols) :: ctypes
    character(len=20), dimension(ncols) :: titles, renderers
    integer(c_int), dimension(ncols) :: sortable, editable
    integer(c_int), dimension(ncols) :: widths
  character(kind=c_char), dimension(10) :: codes
  character(kind=c_char, len=8),dimension(9) :: valsArray
  integer(c_int), dimension(9) :: refsArray



  ! TODO:  Move this to it's own function since it is shared with field selection?
  valsArray = [character(len=8) :: "White", "Yellow", "Magenta", "Red", "Cyan", &
  & "Green", "Blue", "Grey", "Black"]
  refsArray = [PL_PLOT_WHITE, PL_PLOT_YELLOW, &
  & PL_PLOT_MAGENTA, PL_PLOT_RED, PL_PLOT_CYAN, &
  & PL_PLOT_GREEN, PL_PLOT_BLUE, PL_PLOT_GREY, &
  & PL_PLOT_BLACK ]


  ! Create the window:

  ! Now make a column box & put it into the window
  base = hl_gtk_box_new()
  ! Now make a multi column list with multiple selections enabled
  ctypes = [ G_TYPE_INT, G_TYPE_FLOAT, G_TYPE_FLOAT, G_TYPE_STRING]
  sortable = [ FALSE, FALSE, FALSE, FALSE]
  editable = [ FALSE, TRUE, TRUE, TRUE ]
  widths = [-1,-1,-1, -1] !Fixed width needed when adding pixbuf

  titles(1) = "No"
  titles(2) = "Lambda"
  titles(3) = "Weight"
  titles(4) = "Plot Colors"

! Now make a multi column list with multiple selections enabled

renderers = [ hl_gtk_cell_text, hl_gtk_cell_text, hl_gtk_cell_text, hl_gtk_cell_combo] !, hl_gtk_cell_pixbuf ]


self%ihlist = hl_gtk_listn_new(types=ctypes, &
     !& changed=c_funloc(list_select),&
     & multiple=TRUE, titles=titles, width=widths, &
     & renderers=renderers, editable=editable, &
     & edited=c_funloc(wavelength_edited), &
     & changed_combo=c_funloc(wavelengthColorCodes_changed))


     call hl_gtk_listn_attach_combo_box_model(self%ihlist, 3_c_int, valsArray, refsArray)


call hl_gtk_listn_ins(self%ihlist, count=nrows)
do i=1,nrows
   !write(line,"('List entry number ',I0)") i

   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 0_c_int, ivalue=i)
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 1_c_int, &
        & fvalue=REAL(sysConfig%wavelengths(i))) 
   call hl_gtk_listn_set_cell(self%ihlist, i-1_c_int, 2_c_int, &
        & fvalue=REAL(sysConfig%spectralWeights(i)))
   call hl_gtk_listn_combo_set_by_list_id(self%ihlist, i-1_c_int, 3_c_int, &
        & targetValue=sysConfig%wavelengthColorCodes(i))        
  end do


  call hl_gtk_box_pack(base, self%ihlist)

end function

  subroutine wavelength_edited(renderer, path, text, gdata) bind(c)
    use hl_gtk_zoa
    use iso_fortran_env, only: real64
    use zoa_ui_callbacks, only: notify_replot_flush
    type(c_ptr), value :: renderer, path, text, gdata
    real(kind=real64) :: cellData
    character(len=200) :: ftext
    integer :: row, col
    type(c_ptr) :: locallist

    call getRowAndColFromCallback(renderer, path, row, col) 

    if (col /= 3) then
    call convertCellData(text, ftext, realData=cellData)

    locallist = g_object_get_data(renderer, "view"//c_null_char)
    call hl_gtk_listn_set_cell(locallist, row, col, &
         & svalue=trim(ftext))
    end if


   select case (col)
   case (1, 2)
     ! WL / WTW (CODE V) for the whole list, with this wavelength (um in the
     ! table, nm in WL) or weight changed.
     call sendWavelengthLists(max(sysConfig%numWavelengths, row+1), col, row+1, real(cellData,8))
     call notify_replot_flush()
   case(3)
    call hl_gtk_listn_combo_set_by_list_id(uiWavelengthSettings%ihlist, row, 3_c_int, &
    & targetValue=sysConfig%wavelengthColorCodes(row+1)) 

   end select

  end subroutine

end module
