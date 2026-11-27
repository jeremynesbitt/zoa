
! This is a common module for both plots and for system configuration settings
!TODO:  Put in separate file
module settings_obj
  use gtk
  use collections
  use zoa_plot
  use plot_setting_manager, only: zoaplot_setting_manager, plot_setting

  ! A GTK widget pointer as stored in the generic (class(*)) label/widget
  ! lists.  Wrapped because gfortran 16 references, but never defines, the
  ! type descriptor of iso_c_binding's c_ptr when a type(c_ptr) is passed to
  ! a class(*) argument inside a module (link error: undefined
  ! ___iso_c_binding_MOD___vtab___iso_c_binding_C_ptr).
  type widget_ref
     type(c_ptr) :: ptr
  end type

  type zoa_settings_obj

     type(c_ptr) :: expander, table, list
     integer :: numSettings = 0
     type(list) :: labels
     type(list) :: widgets
     integer, dimension(16) :: settingCodes
     integer(c_int)  :: width
     integer :: columnLayout = 2
     character(len=40) :: name

contains
   procedure, public, pass(self) :: initialize => init_settingsgen
   procedure, public, pass(self) :: addListBox
   procedure, public, pass(self) :: addListBoxTextID
   procedure, public, pass(self) :: addCheckBox
   procedure, public, pass(self) :: build
   procedure, public, pass(self) :: settingobj_get
   procedure, public, pass(self) :: getWidget
   procedure, public, pass(self) :: addLabelandWidget
   procedure, public, pass(self) :: addLabelandWidget_new

   procedure, public, pass(self) :: addSpinBox
   procedure, public, pass(self) :: addListTable
   procedure, public, pass(self) :: setLastLabelTooltip



  end type

contains

subroutine init_settingsgen(self, numListColumns, winWidth, name)

   !use ROUTEMOD
   implicit none

   class(zoa_settings_obj), intent(inout) :: self
   integer, intent(in), optional :: numListColumns
   integer(c_int), optional :: winWidth
   character(len=*), optional :: name
   integer :: i

   self%numSettings = 0
   self%columnLayout = 2 ! Default

   self%list = c_null_ptr

   ! Initialize list of settings.  At present, support no more than 16 settings
   do i = 1, 16
       call self%labels%push(i)
       call self%widgets%push(i)
   end do

   if (present(numListColumns)) then
     if (numListColumns.GT.0.and.numListColumns.LT.2) Then
       self%columnLayout = numListColumns
     else
     end if
   end if

   if (present(winWidth)) then
     self%width = winWidth
   else
     self%width = -1
   end if

   if (present(name)) then
     self%name = name
   else
     self%name = "_The parameters:"

   end if


end subroutine

subroutine addCheckBox(self, labelText, callbackFunc, callbackData, SETTING_CODE, initial_state)
  implicit none

  class(zoa_settings_obj) :: self
  character(len=*), intent(in) :: labelText
  type(c_funptr), intent(in)   :: callbackFunc
  type(c_ptr), intent(in)   :: callbackData
  integer, intent(in) :: SETTING_CODE
    type(c_ptr) :: newwidget, newlabel

    integer(kind=c_int), intent(in), optional :: initial_state


    type(c_ptr) :: label_w
    logical :: markup
    logical :: is_toggle


  newlabel = gtk_label_new(labelText//c_null_char)
  newwidget = gtk_check_button_new()

    if (present(initial_state)) then
          call gtk_check_button_set_active(newwidget, initial_state)
    else
      call gtk_check_button_set_active(newwidget, 1)
    end if


  call g_signal_connect (newwidget, "toggled"//c_null_char, callbackFunc, callbackData)


    !      but = gtk_check_button_new_with_label(label)




      ! Update settings lists
      call self%addLabelandWidget_new(newlabel, newwidget, SETTING_CODE)



end subroutine


subroutine addListTable(self, inlist)
  class(zoa_settings_obj) :: self
  type(c_ptr) :: inlist

  self%list = inlist

end subroutine


! Attach a tooltip to the most recently added setting label.  Called right
! after a setting is added (see finalize_with_psm) so the label can advertise
! the CLI command that changes it, which is otherwise only discoverable by
! reading the source or the command reference.
subroutine setLastLabelTooltip(self, tipText)
  class(zoa_settings_obj) :: self
  character(len=*), intent(in) :: tipText

  if (self%numSettings < 1) return
  call gtk_widget_set_tooltip_text(self%settingobj_get(self%numSettings, 0), &
  & trim(tipText)//c_null_char)

end subroutine

subroutine addSpinBox(self, labelText, spinButton, callbackFunc, callbackData, SETTING_CODE)
  implicit none

  class(zoa_settings_obj) :: self
  character(len=*), intent(in) :: labelText
  integer :: SETTING_CODE
  type(c_funptr), intent(in)   :: callbackFunc
  type(c_ptr), intent(in)   :: callbackData
  type(c_ptr), intent(in) :: spinButton

 ! Local only
  type(c_ptr) :: newlabel

  ! Create Objects
  newlabel = gtk_label_new(labelText//c_null_char)
  call g_signal_connect (spinButton, "value-changed"//c_null_char, callbackFunc, callbackData)

  ! Update settings lists
  call self%addLabelandWidget_new(newlabel, spinButton, SETTING_CODE)

end subroutine




subroutine addLabelandWidget_new(self, newlabel, newwidget, SETTING_CODE)
  implicit none
  class(zoa_settings_obj) :: self
  type(c_ptr) :: newlabel, newwidget
  integer :: SETTING_CODE

  ! Update settings
  self%numSettings = self%numSettings + 1
  call self%labels%set(self%numSettings, widget_ref(newlabel))
  call self%widgets%set(self%numSettings, widget_ref(newwidget))
  self%settingCodes(self%numSettings) = SETTING_CODE

end subroutine

subroutine addLabelandWidget(self, newlabel, newwidget)
  implicit none
  class(zoa_settings_obj) :: self
  type(c_ptr) :: newlabel, newwidget

  ! Update settings
  self%numSettings = self%numSettings + 1
  call self%labels%set(self%numSettings, widget_ref(newlabel))
  call self%widgets%set(self%numSettings, widget_ref(newwidget))

end subroutine

! Should this go in a separate type?
subroutine addListBoxTextID(self, labelText, set, callbackFunc, &
  & callbackData, defaultSetting)

 use hl_gtk_zoa
 use kdp_data_types

  class(zoa_settings_obj) :: self
  character(len=*), intent(in) :: labelText
  type(c_funptr), intent(in)   :: callbackFunc
  type(c_ptr), optional, intent(in)   :: callbackData
  integer, optional, intent(in) :: defaultSetting

 type(idText) :: set(:)
 character(kind=c_char, len=40), allocatable :: vals_tmp(:)
 integer(c_int), allocatable :: refs_tmp(:)
 integer :: ii, nOpts


 ! Test code for entry
 nOpts = size(set)
 !PRINT *, "nOpts is ", nOpts
 allocate(vals_tmp(nOpts))
 allocate(refs_tmp(nOpts))

 do ii=1,nOpts
   vals_tmp(ii) = set(ii)%text
   refs_tmp(ii) = set(ii)%id

 end do

 ! TODO:  This is a mess.  needs cleanup
 if (present(callbackData)) then
   if (present(defaultSetting)) then
   call addListBox(self, labelText, refs_tmp, vals_tmp, &
   & callbackFunc, callbackData, defaultSetting)
 else
     call addListBox(self, labelText, refs_tmp, vals_tmp, &
     & callbackFunc, callbackData)
   end if
  else
    if (present(defaultSetting)) then
   call addListBox(self, labelText, refs_tmp, vals_tmp, &
   & callbackFunc, defaultSetting=defaultSetting)
 else
     call addListBox(self, labelText, refs_tmp, vals_tmp, &
     & callbackFunc)
   end if
 end if

end subroutine


subroutine addListBox(self, labelText, refArray, valArray, &
  & callbackFunc, callbackData, defaultSetting)

  use hl_gtk_zoa
  implicit none

  class(zoa_settings_obj) :: self
  character(len=*), intent(in) :: labelText
  type(c_funptr), intent(in)   :: callbackFunc
  type(c_ptr), optional, intent(in)   :: callbackData
  integer, optional, intent(in) :: defaultSetting
   character(kind=c_char, len=*) :: valArray(:)
   integer(c_int), dimension(:) :: refArray

 ! Local only
  type(c_ptr) :: newlabel, newwidget

  ! Create Objects
  newlabel = gtk_label_new(labelText//c_null_char)
  call hl_gtk_combo_box_list2_new(newwidget, refArray, valArray)
  call g_signal_connect (newwidget, "changed"//c_null_char, callbackFunc, callbackData)

    if (present(defaultSetting)) then
      call hl_zoa_combo_set_selected_by_list2_id(newwidget, defaultSetting)

    end if

      ! DEBUG Only
    call gtk_widget_set_name(newwidget, "12345"//c_null_char)

  ! Update settings lists
  call self%addLabelandWidget(newlabel, newwidget)


end subroutine


 function settingobj_get(self,ind,flag) result(c_object)
        ! Arguments

        class(zoa_settings_obj), intent(in) :: self
        integer, intent(in) :: ind, flag
        type(c_ptr), pointer :: c_object

        ! Local Variables
        class(*), pointer :: item


        ! Process
        if (flag.eq.0) THEN

           item => self%labels%get(ind)
         else
           item => self%widgets%get(ind)
         end if

        select type (item)
        type is (widget_ref)
            c_object => item%ptr
        class default
            nullify(c_object)
        end select

    end function

function getWidget(self, ind) result(widget)
        class(zoa_settings_obj), intent(in) :: self
        integer(kind=c_int), intent(in) :: ind
        type(c_ptr), pointer :: widget
        ! Local Variables
        class(*), pointer :: item

        !PRINT *, "Index to get widget is ", ind
        item => self%widgets%get(ind)
        select type (item)
        type is (widget_ref)
            widget => item%ptr
        class default
            nullify(widget)
        end select
        !widget = self%settingobj_get(ind, 1)

end function

function build(self) result(expander)

  implicit none
  class(zoa_settings_obj) :: self

  type(c_ptr) :: expander, boxlist
  integer(kind=c_int) :: i
  integer :: maxRow

   self%table = gtk_grid_new ()
   call gtk_grid_set_column_homogeneous(self%table, TRUE)
   call gtk_grid_set_row_homogeneous(self%table, TRUE)

   ! The table is contained in an expander, which is contained in the vertical box:
   expander = gtk_expander_new_with_mnemonic (trim(self%name)//c_null_char)

   if (self%numSettings.EQ.0) RETURN

   maxRow = self%numSettings
   !TODO :  probably a cleaner way to code this to improve readability.
   ! If column layout = 2, then split up settings
   if (self%columnLayout.EQ.2) THEN

     if (mod(self%numSettings,2).EQ.0) THEN
         maxRow = self%numSettings/2
       else
         maxRow = (self%numSettings+1)/2
     end if
   end if

   !PRINT *, "maxRow is ", maxRow

  do i=1, maxRow
    ! Label
    call gtk_widget_set_halign(self%settingobj_get(i,0), GTK_ALIGN_START)
    call gtk_grid_attach(self%table, self%settingobj_get(i,0), 0_c_int, i-1, 1_c_int, 1_c_int)
    ! Widget
    call gtk_grid_attach(self%table, self%settingobj_get(i,1), 1_c_int, i-1, 1_c_int, 1_c_int)
  end do

  ! if column layout = 2, complete list of settings
  if (maxRow.LT.self%numSettings) THEN

  do i=maxRow+1,self%numSettings
    ! Label
    call gtk_widget_set_halign(self%settingobj_get(i,0), GTK_ALIGN_START)
    call gtk_grid_attach(self%table, self%settingobj_get(i,0), 2_c_int, i-maxRow-1, 1_c_int, 1_c_int)
    ! Widget
    call gtk_grid_attach(self%table, self%settingobj_get(i,1), 3_c_int, i-maxRow-1, 1_c_int, 1_c_int)
  end do
  end if

   ! Create Settings Box
   ! The table is contained in an expander, which is contained in the vertical box:
   expander = gtk_expander_new_with_mnemonic (trim(self%name)//c_null_char)
  if (.not. c_associated(self%list)) then
    call gtk_expander_set_child(expander, self%table)
  else
   boxlist = gtk_box_new (GTK_ORIENTATION_VERTICAL, 0_c_int)
   call gtk_box_append(boxlist, self%table)
   call gtk_box_append(boxlist, self%list)
   call gtk_expander_set_child(expander, boxlist)
  end if

   call gtk_expander_set_expanded(expander, FALSE)
   ! Prevent vexpand from child widgets (e.g. GtkTreeView) propagating up to
   ! the expander and causing dead space when the section is collapsed.
   call gtk_widget_set_vexpand(expander, FALSE)
   call gtk_widget_set_vexpand_set(expander, TRUE)

end function

end module

module zoa_tab
  use gtk
  !use global_widgets
  use gtk_hl_container
  use collections
  use settings_obj
  use global_widgets, only: uiSettingCommands, uiSetCmdsIdx

  ! Plot sizing.  By default a plot follows its tab: the canvas fills the
  ! space below the settings and the plot is re-rendered (from the tab's
  ! stored multiplot) at the largest size with the plot's own aspect ratio
  ! that fits -- tall stacked plots (the multi-field spot diagram) fit the
  ! width and scroll.  PLTSIZE w h fixes a tab's size instead.
  integer(c_int), parameter :: PLOT_MIN_W = 300, PLOT_MIN_H = 200
  ! Called with each plot canvas once packed or swapped in, so the GUI layer
  ! can follow its size (it connects the canvas's "resize" signal).  Set by
  ! the GUI (zzhandlers); unset headless, where nothing resizes.
  abstract interface
    subroutine plot_canvas_hook_iface(canvas)
      import :: c_ptr
      type(c_ptr), intent(in) :: canvas
    end subroutine
  end interface
  procedure(plot_canvas_hook_iface), pointer :: plot_canvas_hook => null()



! pseudocode for zoatab

!Example 1 - PowSymPlot
! obj = new zoatabplot (child of zoatab?)
! obj.addPlots(2,1) % Multiplot support
! obj.Plot(1,z,y) % mimic PLPLOT here
! obj.addSetting(WAVELENGTH) % common WL setting
! obj.replotviacommand('POWSYM') % tell zoa how to replot in case data change
! eg lens edit

!Example 2 - Ray Fan plot
! obj = new zoatabplot
! obj. addKDPPLot (direct from NEUTARRAY)
! obj.addCustomSetting(fanarray, selections) % need to think  about this some more
! obj.replotviafunction(funcname) ! this already exists

! New Zoa tab
! All tabs are zoatabs in main window
! Tabs can be either plots or message (assume new types could be supported)
! Store all tabs in a list
! FOr each tab, need to be able to get drawing area and what type of plot
! it is (eg lens draw, ray fan)

! Eg when draw is called from KDP
! foreach tab in zoatab
! if isplot, get plottype.  If plottype = desired plot, replot.  else new tab
! When lens is edited
! For each tab in zoatab
! if (depends on lens design) then trigger replot

! Make new zoatabplot and zoatabmsg
! Force all gtk and plplot stuff into separate modules for possible replacement?
! zoatab
! zoatabplot
! zoatabsettings

! TODO
! Add abstract interface to replot function
! Put all settings inside zoaplotManager (extend zoatab?)
! in WDRAW Change to something like call zoaTabMgr%updatePlot(PlotID)
! This would hide the drawing pointers and the settings from the KDP side.
! Also means that zoatabData needs to get built after all of the setting modules
! So where to put zoaTabMgr?



! June 2024 notes
! if i want to abstract this such that a tab can be
! a plot or a window with data do I want to hard code all this stuff?
! Maybe some child types.
! For example:
! If user does lens draw ... call zoaTabMgr%newTab(ID_PLOT)
! If user wants to see table output of ray trace .. call zoaTabMgr%newTab(ID_DATA)
! then there are types of zoa tab that contain specific objects for those types
! The commonality is that zoaTab must have a CLI command to reproduce it             
! and that it must have some sort of ID to tell zoaTabMgr what type of plot it is

!zoatab keeps ID_PLOTTYPE (anme chance, plotCommand (needs to be > 140 chars) and psm)

type zoatab 
   type(zoa_settings_obj) :: settings
  integer(kind=c_int) :: ID_PLOTTYPE
  integer(kind=c_int), pointer :: DEBUG_PLOTTYPE
  integer :: tabNum
  logical :: isDocked
  character(len=1040) :: plotCommand
  type(zoaplot_setting_manager) :: psm
  type(c_ptr) :: tab_label, notebook, expander, box1  

  contains
  procedure, public, pass(self) :: initialize => init_zoatab
  procedure, public, pass(self) :: addListBoxSetting
  procedure, public, pass(self) :: addListBoxSettingTextID
  procedure, public, pass(self) :: finalizeWindow => final_zoatab
  procedure, public, pass(self) :: addSpinButtonFromPS
  procedure, public, pass(self) :: addListBox_new
  procedure, public, pass(self) :: addEntry_runCommand 
  procedure, public, pass(self) :: getTitle
  procedure :: finishTab



  end type

type, extends(zoatab) ::  zoaplottab
  type(c_ptr) :: canvas
  integer(c_int)  :: width = 1*1000 !1000
  integer(c_int)  ::  height = 1*700 !700
  type(multiplot) :: mplt
  logical :: hasMplt = .false.
  ! Set for tabs drawn imperatively by the legacy KDP routines (VIE) rather
  ! than from a multiplot.  Those never build a backing image surface, so
  ! anything that wants their pixels has to re-render them.
  logical :: useToolbar
  ! Sizing (see PLOT_MIN_W): follow the tab, or a fixed size (PLTSIZE).
  logical :: autoSize = .true.
  ! The size the plot asks for itself -- kept for its aspect ratio.
  integer(c_int) :: naturalW = 0, naturalH = 0
  ! Set by the canvas "resize" signal, cleared when re-rendered.
  logical :: resizePending = .false.

  contains
  procedure, public, pass(self) :: initialize => init_zoaplottab
  procedure, public, pass(self) :: applySizingMode
  procedure, public, pass(self) :: renderAtSize
  procedure, public, pass(self) :: setFixedSize
  procedure, public, pass(self) :: setAutoSize
  procedure, public, pass(self) :: autoTargetSize
  procedure, public, pass(self) :: finalizeWindow => final_zoaplottab
  procedure, public, pass(self) :: updateGenericMultiPlot
  procedure, public, pass(self) :: createGenericMultiPlot
  procedure, public, pass(self) :: newPlot => zoatab_newPlot

end type

type, extends(zoatab) ::  zoadatatab
  type(c_ptr) :: textView
  logical :: useToolbar

  contains
  procedure, public, pass(self) :: initialize => init_zoadatatab
  procedure, public, pass(self) :: finalizeWindow => final_zoadatatab

end type


type, extends(zoaplottab) :: zoaplotdatatab
   type(c_ptr) :: textView, dataNotebook
   contains
   procedure :: initialize => init_zoaplotdatatab
   procedure :: finalizeWindow => final_zoaplotdatatab
end type


abstract interface
  subroutine myinterface(self)
    import :: zoatab
   class(zoatab) :: self
  end subroutine
end interface


! This is in ui-utilities
! to close a tab using zoaTabMgr
interface
  subroutine close_zoaTab(widget, gdata) bind(c)
    import :: c_ptr
    type(c_ptr), value :: widget, gdata
  end subroutine
  subroutine updateMenuBar
  end subroutine
end interface


interface
  function getTabPlotCommand(objIdx)
    character(len=1040) :: getTabPlotCommand
    integer :: objIdx
  end function
end interface

interface
  function updateTabPlotCommand(tabIdx, setting_code, value)
    logical :: updateTabPlotCommand
    integer :: tabIdx
    integer :: setting_code
    class(*) :: value
    !double precision :: value
  end function
  end interface

  interface
  function isSpinButtonInput(tabIdx, setting_code)
    logical:: isSpinButtonInput
    integer :: tabIdx
    integer :: setting_code
  end function
  end interface

  interface
  function getSettingUIType(tabIdx, setting_code)
    integer :: getSettingUIType
    integer :: tabIdx
    integer :: setting_code
  end function
  end interface  

contains ! for module

subroutine init_zoaplotdatatab(self, parent_window, tabTitle, ID_PLOTTYPE, canvas)
  use hl_gtk_zoa, only: hl_zoa_text_view_new
  class(zoaplotdatatab) :: self
  type(c_ptr) :: parent_window, scroll_win
  integer(kind=c_int) :: ID_PLOTTYPE
  type(c_ptr), optional :: canvas
  character(len=*) :: tabTitle

  ! This feels dangerous as if the parent init procedure changes it could secretly break this.
  ! Shoudl probably refactor zoaplotab init routine to avoid this

  call self%zoaplottab%initialize(parent_window, tabTitle, ID_PLOTTYPE, canvas)
  self%useToolbar = .FALSE.



  self%datanotebook = gtk_notebook_new()
  call gtk_notebook_set_tab_pos(self%dataNotebook, GTK_POS_BOTTOM)


  !To be compatible with updateTerminal log, attach a scrolled window to the textview
  scroll_win = gtk_scrolled_window_new()
  self%textView = hl_zoa_text_view_new()

  call gtk_scrolled_window_set_child(scroll_win, self%textView)

  call gtk_text_view_set_editable(self%textView, FALSE)

  ! Set a monospaced font so table output looks reasonable
  call gtk_text_view_set_monospace(self%textView, 1_c_int) 

end subroutine

subroutine init_zoaplottab(self, parent_window, tabTitle, ID_PLOTTYPE, canvas)
  use g, only: g_strdup
  !use ROUTEMOD
  implicit none

  class(zoaplottab) :: self

  type(c_ptr) :: parent_window
  integer(kind=c_int) :: ID_PLOTTYPE
  type(c_ptr), optional :: canvas
  character(len=*) :: tabTitle
  type(c_ptr) :: tab_label, btn
  integer, target :: ID_TARGET


  ID_TARGET = ID_PLOTTYPE
  ! Set up button for exiting
  self%tab_label = hl_gtk_box_new(horizontal=TRUE, spacing=0_c_int)
  !self%tab_label = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0_c_int)
  tab_label = gtk_label_new(tabTitle//c_null_char)
  call hl_gtk_box_pack(self%tab_label, tab_label)
  !call gtk_box_append(head, tab_label)
  btn = gtk_button_new_from_icon_name ("window-close-symbolic")
  call gtk_button_set_has_frame (btn, FALSE)
  call gtk_widget_set_focus_on_click (btn, FALSE)
  call hl_gtk_box_pack (self%tab_label, btn);
  call g_signal_connect(btn, 'clicked'//c_null_char, c_funloc(close_zoaTab), g_strdup(tabTitle//c_null_char))
  !self%tab_label = head
  !self%tab_label = tab_label

  !PRINT *, "Created tab label ", self%tab_label
  call gtk_widget_set_halign(self%tab_label, GTK_ALIGN_START)


  self%ID_PLOTTYPE = ID_PLOTTYPE
  self%notebook = parent_window

  self%box1 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 10_c_int);

  !call self%createCairoDrawingArea()
  if (present(canvas)) then
    self%canvas = canvas
  else
   call createCairoDrawingAreaForDraw(self%canvas, self%width, self%height, ID_PLOTTYPE)
   !PRINT *, "Cairo Drawing Area is ", LOC(self%canvas)
  end if

  call self%settings%initialize()

end subroutine

 subroutine init_zoatab(self, parent_window, tabTitle, ID_PLOTTYPE, canvas)

    !use ROUTEMOD
    use g, only: g_strdup
    implicit none

    class(zoatab) :: self
    type(c_ptr), optional :: canvas
    type(c_ptr) :: parent_window
    integer(kind=c_int) :: ID_PLOTTYPE
    character(len=*) :: tabTitle
    type(c_ptr) :: tab_label, btn
    integer, target :: ID_TARGET

    ! TODO:  MOve this to separate method to support different derived types.  Unless I can call this from children? 
    ID_TARGET = ID_PLOTTYPE
    ! Set up button for exiting
    self%tab_label = hl_gtk_box_new(horizontal=TRUE, spacing=0_c_int)
    !self%tab_label = gtk_box_new(GTK_ORIENTATION_HORIZONTAL, 0_c_int)
    tab_label = gtk_label_new(tabTitle//c_null_char)
    call hl_gtk_box_pack(self%tab_label, tab_label)
    !call gtk_box_append(head, tab_label)
    btn = gtk_button_new_from_icon_name ("window-close-symbolic")
    call gtk_button_set_has_frame (btn, FALSE)
    call gtk_widget_set_focus_on_click (btn, FALSE)
    call hl_gtk_box_pack (self%tab_label, btn);
    call g_signal_connect(btn, 'clicked'//c_null_char, c_funloc(close_zoaTab), g_strdup(tabTitle//c_null_char))

    call gtk_widget_set_halign(self%tab_label, GTK_ALIGN_START)


    self%ID_PLOTTYPE = ID_PLOTTYPE
    self%notebook = parent_window

    self%box1 = gtk_box_new (GTK_ORIENTATION_VERTICAL, 10_c_int);
    call self%settings%initialize()    


 end subroutine

 subroutine init_zoadatatab(self, parent_window, tabTitle, ID_PLOTTYPE, canvas)
  use hl_gtk_zoa, only: hl_zoa_text_view_new
  implicit none

  class(zoadatatab) :: self
  type(c_ptr), optional :: canvas
  type(c_ptr) :: parent_window
  integer(kind=c_int) :: ID_PLOTTYPE
  character(len=*) :: tabTitle
  type(c_ptr) :: tab_label


  call self%zoatab%initialize(parent_window, tabTitle, ID_PLOTTYPE, canvas)

  self%textView = hl_zoa_text_view_new()
  call gtk_text_view_set_editable(self%textView, FALSE)

  ! Set a monospaced font so table output looks reasonable
  call gtk_text_view_set_monospace(self%textView, 1_c_int) 

 end subroutine

subroutine createGenericMultiPlot(self, mplt)
  use zoa_plot
  implicit none
  class(zoaplottab) :: self
  type(multiplot) :: mplt
  type(c_ptr) ::  isurface

  ! The multiplot draws on this tab's canvas.  This used to happen only inside
  ! the branch below, which fired every time because the lookup misspelled the
  ! key; now that the lookup can succeed, do it unconditionally.
  mplt%area = self%canvas

  ! Our canvases come from plain gtk_drawing_area_new, so gtk_draw_hl never
  ! attaches the backing surface it expects to find in
  ! hl_gtk_drawing_area_cairo_new -- we own that key here.
  isurface = g_object_get_data(mplt%area, "backing-surface"//c_null_char)
  if (.not. c_associated(isurface)) then
     isurface = cairo_image_surface_create(CAIRO_FORMAT_RGB24, 700, 500)
     isurface = cairo_surface_reference(isurface)   ! Prevent accidental deletion
     call g_object_set_data(self%canvas, "backing-surface"//c_null_char, isurface)
  end if

  call mplt%draw()
  
end subroutine


subroutine updateGenericMultiPlot(self, mplt)
  use g
  use cairo, only: cairo_image_surface_get_width, cairo_image_surface_get_height, &
  &                cairo_image_surface_create, cairo_surface_reference, &
  &                cairo_surface_destroy
  class(zoaplottab) :: self
  type(multiplot) :: mplt
  class(zoaplot), pointer :: p
  integer :: i, j
  type(c_ptr) :: isurface
  integer :: curW, curH

  ! Persist a deep copy of the caller's transient mplt so the tab retains its
  ! plot data (needed for .zin serialization and to avoid re-deriving plots
  ! from scratch). Free the previous copy first.
  if (self%hasMplt) call self%mplt%clear()

  call self%mplt%initialize(self%canvas, mplt%m_rows, mplt%m_cols)

  self%mplt%m_title = mplt%m_title
  self%mplt%m_hasTitle = mplt%m_hasTitle
  self%mplt%width = mplt%width
  self%mplt%height = mplt%height
  self%mplt%hasBottomPanel = mplt%hasBottomPanel
  self%mplt%bottomPanelBigLabel = mplt%bottomPanelBigLabel
  self%mplt%bottomPanelLittleLabel = mplt%bottomPanelLittleLabel
  self%mplt%bottomPanelLegend = mplt%bottomPanelLegend

  do j = 1, mplt%m_cols
    do i = 1, mplt%m_rows
      p => mplt%get(i,j)
      if (associated(p)) call self%mplt%set(i,j,p)
    end do
  end do
  ! a MULTIPLOT page: its subplots
  call self%mplt%copyChildren(mplt)

  self%hasMplt = .true.

  !Currently zoatab does not save the mplt object (seems bad) so setting the canvas here as the object
  !needs to be added to the ui window
  ! The plot's own (natural) size, for its aspect ratio: what it set in its
  ! multiplot, or -- for the plots that leave the multiplot at its defaults
  ! and size their drawing area directly (700x500, 1200x800, ...) -- the
  ! backing surface of the area it drew into.
  if (mplt%width /= MP_DEFAULT_WIDTH .or. mplt%height /= MP_DEFAULT_HEIGHT) then
    self%naturalW = mplt%width
    self%naturalH = mplt%height
  else if (c_associated(mplt%area)) then
    isurface = g_object_get_data(mplt%area, "backing-surface"//c_null_char)
    if (c_associated(isurface)) then
      self%naturalW = cairo_image_surface_get_width(isurface)
      self%naturalH = cairo_image_surface_get_height(isurface)
    end if
  end if
  if (self%naturalW <= 0 .or. self%naturalH <= 0) then
    self%naturalW = mplt%width
    self%naturalH = mplt%height
  end if

  ! The tab keeps its own drawing area across replots (it used to swap in the
  ! incoming one when the plot's size changed -- the spot diagram's Field
  ! Point setting changes its panel count; the size now follows the tab, or
  ! the fixed PLTSIZE, on the same canvas).
  if (c_associated(self%canvas)) then
    mplt%area = self%canvas
  else
    self%canvas = mplt%area
  end if
  self%mplt%area = self%canvas

  ! The size to draw at: automatic -> the largest size with the plot's
  ! aspect that fits the canvas's current allocation (its natural size
  ! before the first allocation); fixed -> the PLTSIZE size.
  if (c_associated(self%canvas)) then
    if (self%autoSize) then
      curW = gtk_widget_get_width(self%canvas)
      curH = gtk_widget_get_height(self%canvas)
      if (curW > 0 .and. curH > 0) then
        call self%autoTargetSize(curW, curH, self%mplt%width, self%mplt%height)
        if (self%naturalH > self%naturalW) &
          call gtk_drawing_area_set_content_height(self%canvas, self%mplt%height)
      else
        self%mplt%width = self%naturalW
        self%mplt%height = self%naturalH
      end if
    else
      self%mplt%width = gtk_drawing_area_get_content_width(self%canvas)
      self%mplt%height = gtk_drawing_area_get_content_height(self%canvas)
    end if
  end if

  ! A backing surface of that size (gtk-fortran's hl_gtk_drawing_area_resize
  ! cannot be used: it takes the widget's current allocation, which GTK has
  ! not updated yet at this point).
  if (c_associated(self%canvas) .and. self%mplt%width > 0 .and. self%mplt%height > 0) then
    isurface = g_object_get_data(self%canvas, "backing-surface"//c_null_char)
    if (.not. c_associated(isurface) .or. &
    &   cairo_image_surface_get_width(isurface)  /= self%mplt%width .or. &
    &   cairo_image_surface_get_height(isurface) /= self%mplt%height) then
      if (c_associated(isurface)) call cairo_surface_destroy(isurface)
      isurface = cairo_image_surface_create(CAIRO_FORMAT_RGB24, &
      &                                     self%mplt%width, self%mplt%height)
      isurface = cairo_surface_reference(isurface)   ! Prevent accidental deletion
      call g_object_set_data(self%canvas, "backing-surface"//c_null_char, isurface)
    end if
  end if

call self%mplt%draw()

end subroutine

! The toolbar's buttons are packed with expand on (hl_gtk_box_pack), which
! propagates up: once the canvas made the tab's box fill its height, the
! toolbar row took a share of it -- a big gap above the settings.  Pin the
! row (and the settings expander) to their natural height.
! Put the canvas in the current sizing mode: automatic -> it expands to fill
! the tab (with a small minimum); fixed -> exactly the stored size.  Records
! the plot's natural size first, from its own backing surface, if not known.
subroutine applySizingMode(self)
  use g, only: g_object_get_data
  use cairo, only: cairo_image_surface_get_width, cairo_image_surface_get_height
  class(zoaplottab) :: self
  type(c_ptr) :: isurface

  if (.not. c_associated(self%canvas)) return
  if (self%naturalW <= 0 .or. self%naturalH <= 0) then
    isurface = g_object_get_data(self%canvas, "backing-surface"//c_null_char)
    if (c_associated(isurface)) then
      self%naturalW = cairo_image_surface_get_width(isurface)
      self%naturalH = cairo_image_surface_get_height(isurface)
    else
      self%naturalW = gtk_drawing_area_get_content_width(self%canvas)
      self%naturalH = gtk_drawing_area_get_content_height(self%canvas)
    end if
    if (self%naturalW <= 0 .or. self%naturalH <= 0) then
      self%naturalW = self%width
      self%naturalH = self%height
    end if
  end if

  call gtk_widget_set_size_request(self%canvas, -1_c_int, -1_c_int)
  if (self%autoSize) then
    call gtk_drawing_area_set_content_width(self%canvas, PLOT_MIN_W)
    call gtk_drawing_area_set_content_height(self%canvas, PLOT_MIN_H)
    call gtk_widget_set_hexpand(self%canvas, TRUE)
    call gtk_widget_set_vexpand(self%canvas, TRUE)
    call gtk_widget_set_halign(self%canvas, GTK_ALIGN_FILL)
    call gtk_widget_set_valign(self%canvas, GTK_ALIGN_FILL)
    if (c_associated(self%box1)) call gtk_widget_set_vexpand(self%box1, TRUE)
    ! The canvas, and nothing else in the box, takes the extra height.
    if (c_associated(self%expander)) call gtk_widget_set_vexpand(self%expander, FALSE)
  else
    call gtk_widget_set_hexpand(self%canvas, FALSE)
    call gtk_widget_set_vexpand(self%canvas, FALSE)
    call gtk_widget_set_halign(self%canvas, GTK_ALIGN_START)
    call gtk_widget_set_valign(self%canvas, GTK_ALIGN_START)
  end if
  if (associated(plot_canvas_hook)) call plot_canvas_hook(self%canvas)
end subroutine

! The automatic size for an available area: the plot's own aspect ratio,
! as large as fits; a tall (stacked) plot fits the width only and scrolls.
subroutine autoTargetSize(self, availW, availH, tW, tH)
  class(zoaplottab) :: self
  integer(c_int), intent(in) :: availW, availH
  integer(c_int), intent(out) :: tW, tH
  real :: aspect

  aspect = 0.7
  if (self%naturalW > 0 .and. self%naturalH > 0) aspect = real(self%naturalH)/real(self%naturalW)
  tW = max(availW, PLOT_MIN_W)
  if (aspect <= 1.0) then
    tW = min(tW, int(real(max(availH, PLOT_MIN_H))/aspect))
    tW = max(tW, PLOT_MIN_W)
  end if
  tH = max(int(real(tW)*aspect), PLOT_MIN_H)
end subroutine

! Re-render the plot for an available area (automatic mode) or at exactly
! w x h (exact = .true., fixed mode): a new backing image of that size and a
! redraw from the stored multiplot.  KDP-drawn tabs (VIE) draw at the
! widget's size on every paint, so they only need a redraw.
subroutine renderAtSize(self, w, h, exact)
  use g, only: g_object_get_data, g_object_set_data
  use cairo, only: cairo_image_surface_get_width, cairo_image_surface_get_height, &
  &                cairo_image_surface_create, cairo_surface_reference, cairo_surface_destroy
  class(zoaplottab) :: self
  integer(c_int), intent(in) :: w, h
  logical, intent(in), optional :: exact
  integer(c_int) :: tW, tH
  type(c_ptr) :: isurface
  logical :: isExact

  if (.not. c_associated(self%canvas)) return
  if (.not. self%hasMplt) then
    call gtk_widget_queue_draw(self%canvas)
    return
  end if
  isExact = .false.
  if (present(exact)) isExact = exact
  if (isExact) then
    tW = max(w, 1_c_int)
    tH = max(h, 1_c_int)
  else
    if (w <= 0 .or. h <= 0) return
    call self%autoTargetSize(w, h, tW, tH)
    ! a tall plot is taller than the tab: make the canvas that tall (scroll)
    if (self%naturalH > self%naturalW) call gtk_drawing_area_set_content_height(self%canvas, tH)
  end if

  isurface = g_object_get_data(self%canvas, "backing-surface"//c_null_char)
  if (c_associated(isurface)) then
    if (cairo_image_surface_get_width(isurface) == tW .and. &
    &   cairo_image_surface_get_height(isurface) == tH) return
    call cairo_surface_destroy(isurface)
  end if
  isurface = cairo_image_surface_create(CAIRO_FORMAT_RGB24, tW, tH)
  isurface = cairo_surface_reference(isurface)   ! Prevent accidental deletion
  call g_object_set_data(self%canvas, "backing-surface"//c_null_char, isurface)
  self%mplt%width = tW
  self%mplt%height = tH
  self%mplt%area = self%canvas
  call self%mplt%draw()
  call gtk_widget_queue_draw(self%canvas)
end subroutine

! PLTSIZE w h: this tab stays w x h pixels until PLTSIZE AUTO.
subroutine setFixedSize(self, w, h)
  class(zoaplottab) :: self
  integer(c_int), intent(in) :: w, h
  self%autoSize = .false.
  call self%applySizingMode()
  call gtk_drawing_area_set_content_width(self%canvas, w)
  call gtk_drawing_area_set_content_height(self%canvas, h)
  call self%renderAtSize(w, h, exact=.true.)
end subroutine

! PLTSIZE AUTO: back to following the tab.  The canvas's next allocation
! fires "resize", which re-renders it at the new size.
subroutine setAutoSize(self)
  class(zoaplottab) :: self
  self%autoSize = .true.
  call self%applySizingMode()
  call gtk_widget_queue_resize(self%canvas)
end subroutine

subroutine addEntry_runCommand(self, labelTxt, valueStr, command, SETTING_CODE)
  use gtk_hl_entry
  use gtk, only: gtk_entry_get_buffer, gtk_entry_buffer_set_text
  implicit none
  class(zoatab) :: self
  character(len=*), intent(in) :: valueStr
  character(len=*), intent(in) :: labelTxt
  character(len=*), intent(in) :: command
  integer, optional :: SETTING_CODE ! TODO:  Make this not optional once all plots are converted
  type(c_ptr) :: entryBox, newLabel

  entryBox = hl_gtk_entry_new(60_c_int, editable=TRUE, &
  & activate=c_funloc(callback_runCommandFromSpinBox_new), data=self%box1)  

  call gtk_entry_buffer_set_text(gtk_entry_get_buffer(entryBox), &
  & valueStr//c_null_char, -1)

    ! Store the commands in the name field of the widget, as we will have access to it 
    ! in the callback fcn                                                
    call gtk_widget_set_name(entryBox, trim(command)//c_null_char)

    newlabel = gtk_label_new(labelTxt//c_null_char)

    if(present(SETTING_CODE)) then 
      call self%settings%addLabelandWidget_new(newLabel, entryBox, SETTING_CODE)
    else
      call self%settings%addLabelandWidget(newLabel, entryBox)
    end if


  end subroutine


  subroutine addSpinButtonFromPS(self, ps)
    use type_utils, only: int2str
    implicit none
    class(zoatab) :: self
    type(plot_setting) :: ps
    type(c_ptr) :: spinBtn
  

    spinBtn = gtk_spin_button_new (gtk_adjustment_new(value=ps%default*1d0, &
                                                      & lower=ps%min*1d0, &
                                                      & upper=ps%max*1d0, &
                                                      & step_increment=1d0, &
                                                      & page_increment=1d0, &
                                                      & page_size=0d0), &
                                                      & climb_rate=2d0, &
                                                      & digits=3_c_int)
  
      ! Store the commands in the name field of the widget, as we will have access to it 
      ! in the callback fcn                                                
      call gtk_widget_set_name(spinBtn, trim(int2str(ps%ID))//c_null_char)
      !call gtk_widget_set_name(spinBtn, trim(command)//c_null_char)
  
      call self%settings%addSpinBox(ps%label, spinBtn, &
      & c_funloc(callback_runCommandFromSpinBox_new), self%box1, ps%ID)
  
  end subroutine

subroutine callback_runCommandFromSpinBox(widget, gdata ) bind(c)
  use command_utils, only:  removeLeadingBlanks
  use type_utils, only: int2str
  implicit none
  type(c_ptr), value, intent(in) :: widget, gdata
  integer :: intVal
 character(len=23) :: ffieldstr
 character(len=140) :: cmdOrig
 character(len=10) :: cmdToUpdate
 character(len=150) :: cmdNew
 type(c_ptr) :: cstr, buff2
 character(len=50) :: choice
 integer :: locDelim
 character(len=150), pointer :: command_base



 call c_f_pointer(gdata, command_base)

 cstr = gtk_widget_get_name(widget)
 call convert_c_string(cstr, cmdToUpdate)
 cstr= gtk_widget_get_name(gdata) 
 call convert_c_string(cstr, cmdOrig)


 !locDelim = INDEX(command_base, "--")
 !cmdToUpdate = command_base(1:locDelim-1)
 !cmdOrig = command_base(locDelim+2:len(command_base))

 !cstr = gtk_widget_get_name(gtk_widget_get_parent(gtk_widget_get_parent(widget)))


 !realData = gtk_spin_button_get_value(widget)
 !TODO:  Find a better way to tell if the widget is spin button vs entry or separate out fcns
if (cmdToUpdate(1:1).NE.'c') then
   intVal = INT(gtk_spin_button_get_value(widget))
   ffieldstr = int2str(intVal)
else
  buff2 = gtk_entry_get_buffer(widget)
  call c_f_string_copy(gtk_entry_buffer_get_text(buff2), ffieldstr)
end if
    
 call updateCommand(cmdOrig, trim(cmdToUpdate), ffieldstr, cmdNew)

 call gtk_Widget_set_name(gdata, trim(cmdNew)//c_null_char)

 CALL PROCESKDP(cmdNew)

end subroutine

function findTabParent(widget) result(tabIdx)
  use command_utils, only: isInputNumber
  use type_utils, only: str2int

 implicit none
 type(c_ptr) :: widget
 type(c_ptr) :: cstr, p1, p2
 character(len=140) :: winName
 integer :: tabIdx
 integer :: i

 !Different tab types have the parent in different locations.  This is a bad design so should fixt this
 ! at tome point
 tabIdx = -1
 p1 = gtk_widget_get_parent(widget)
 cstr= gtk_widget_get_name(p1) 
 call convert_c_string(cstr, winName)
do i=1,5
  p1 = gtk_widget_get_parent(p1)
  cstr= gtk_widget_get_name(p1) 
  call convert_c_string(cstr, winName)
  if (isInputNumber(trim(winName)) .EQV. .TRUE.) then
    tabIdx = str2int(trim(winName))
    return
  end if

end do

end function

subroutine callback_runCommandFromSpinBox_new(widget, gdata ) bind(c)
  use command_utils, only:  removeLeadingBlanks
  use type_utils, only: int2str, str2int
  use zoa_ui
  use hl_gtk_zoa
  implicit none
  type(c_ptr), value, intent(in) :: widget, gdata
  real(c_double) :: realData
  integer :: intVal
 character(len=23) :: ffieldstr

 character(len=20) :: strSettingCode
 type(c_ptr) :: cstr, buff2
 integer :: setting_code

 character(len=150), pointer :: command_base

 integer :: tabIdx
 logical :: result



 call c_f_pointer(gdata, command_base)

 cstr = gtk_widget_get_name(widget)
 call convert_c_string(cstr, strSettingCode)
setting_code = str2int(trim(strSettingCode))
tabIdx = findTabParent(gdata)


select case(getSettingUIType(tabIdx, setting_code))

case (UITYPE_COMBO)
  result = updateTabPlotCommand(tabIdx, setting_code, &
  & real(hl_zoa_combo_get_selected_list2_id(widget)))

case (UITYPE_SPINBUTTON)
  result = updateTabPlotCommand(tabIdx, setting_code, gtk_spin_button_get_value(widget))
case (UITYPE_ENTRY)
  buff2 = gtk_entry_get_buffer(widget)
  call c_f_string_copy(gtk_entry_buffer_get_text(buff2), ffieldstr)  
 result = updateTabPlotCommand(tabIdx, setting_code, trim(ffieldstr))
end select

    
if (result) call PROCESKDP(getTabPlotCommand(tabIdx))

end subroutine

 subroutine updateCommand(cmdOrig, cmdToUpdate, newVal, cmdNew)
  use strings, only: parse
  implicit none
  character(len=*) :: cmdOrig
  character(len=*) :: cmdToUpdate
  character(len=*) :: newVal
  character(len=150), intent(inout) :: cmdNew
  character(len=80) :: tokens(40)
  character(len=1), parameter :: blank = " "
  integer :: locBlank, locCmd, i, numTokens, j
  character(len=10), dimension(5) :: specialCmds
  logical :: boolSpecialCmd

  
  locBlank= 0
  locBlank = index(cmdOrig, blank)
  if (locBlank.LT.1) then
     cmdNew = trim(cmdOrig)//blank//cmdToUpdate//trim(newVal)

     !PRINT *, "New command is supposed to be ", cmdOrig//", "//cmdToUpdate//" "//newVal
  else
     locCmd = 0
     ! trim() copy so parse never mutates the caller's string, even
     ! transiently (parse compacts its argument in place, then restores).
     call parse(trim(cmdOrig(locBlank+1:len(cmdOrig))), blank, tokens, numTokens)
     do i=1,numTokens
       locCmd = index(tokens(i), cmdToUpdate)
       if (locCmd.GT.0) then
         tokens(i) = cmdToUpdate//trim(newVal)
         ! Build New Command, should be separate method
         cmdNew = cmdOrig(1:locBlank)
         do j=1,numTokens
           cmdNew = trim(cmdNew)//" "//trim(tokens(j))
         end do
         return
       end if
       end do
       ! If we got here it means command was not found.  Add to end of initial command
       cmdNew = trim(cmdOrig)//" "//cmdToUpdate//newVal

  end if


end subroutine

 subroutine addListBox_new(self, labelText, set, callbackFunc, callbackData, defaultSetting, winName, SETTING_CODE)

  use hl_gtk_zoa
  use kdp_data_types
   implicit none
   class(zoatab) :: self
   character(len=*), intent(in) :: labelText
   character(len=*), intent(in) :: winName
   type(c_funptr), intent(in)   :: callbackFunc
   type(c_ptr), intent(in)   :: callbackData
   integer, intent(in) :: defaultSetting
   integer, optional :: SETTING_CODE
  type(idText) :: set(:)


 ! Local only
  type(c_ptr) :: newlabel, newwidget

  ! Create Objects
  newlabel = gtk_label_new(labelText//c_null_char)
  call hl_gtk_combo_box_listid_new(newwidget, set)
  call hl_zoa_combo_set_selected_by_list2_id(newwidget, defaultSetting)
  call g_signal_connect (newwidget, "changed"//c_null_char, callbackFunc, callbackData)

  call gtk_widget_set_name(newwidget, winName//c_null_char)

  ! Update settings lists
  if(present(SETTING_CODE)) then
    call self%settings%addLabelandWidget_new(newlabel, newwidget, SETTING_CODE)
  else
    call self%settings%addLabelandWidget(newlabel, newwidget)
  end if




end subroutine

 subroutine addListBoxSettingTextID(self, labelText, set, callbackFunc, callbackData)

  use hl_gtk_zoa
  use kdp_data_types

   class(zoatab) :: self
   character(len=*), intent(in) :: labelText
   type(c_funptr), intent(in)   :: callbackFunc
   type(c_ptr), optional, intent(in)   :: callbackData

  type(idText) :: set(:)

  call self%settings%addListBoxTextID(labelText, set, callbackFunc, callbackData)


end subroutine


 subroutine addListBoxSetting(self, labelText, refArray, valArray, callbackFunc, callbackData)

   use hl_gtk_zoa
   implicit none

   class(zoatab) :: self
   character(len=*), intent(in) :: labelText
   type(c_funptr), intent(in)   :: callbackFunc
   type(c_ptr), optional, intent(in)   :: callbackData
    character(kind=c_char, len=*) :: valArray(:)
    integer(c_int), dimension(:) :: refArray

    call self%settings%addListBox(labelText, refArray, valArray, callbackFunc, callbackData)

 end subroutine

 function getTitle(self) result(strName)
  class(zoatab) :: self
  character(len=100) :: strName
  type(c_ptr) :: cstr, label

  label = gtk_widget_get_first_child(self%tab_label)
  cstr = gtk_label_get_text(label)
  call convert_c_string(cstr, strName)

end function


 subroutine final_zoatab(self, useToolBar)
  implicit none
  class(zoatab) :: self
  logical, optional :: useToolBar

  type(c_ptr) :: scrolled_tab, box_plotmanip, btn


   !call self%buildSettings()
   self%expander = self%settings%build()
   !if (self%settings%useToolbar) call self%settings%init_toolbar(self%canvas, box_plotmanip)
   call gtk_widget_set_name(self%expander, self%plotCommand)


   call gtk_box_append(self%box1, self%expander)
   call gtk_widget_set_vexpand (self%box1, FALSE)



   scrolled_tab = gtk_scrolled_window_new()
   call gtk_scrolled_window_set_child(scrolled_tab, self%box1)

   call self%finishTab(scrolled_tab)



end subroutine



 subroutine final_zoaplottab(self, useToolBar)
   use zoa_plot_manip_toolbar, only: createPlotManipulationToolbar
   implicit none
   class(zoaplottab) :: self
   logical, optional :: useToolBar

   type(c_ptr) :: scrolled_tab, box_plotmanip, btn

   ! I got crashes when trying to open up VIE plots for the first time 
   !if (c_associated(self%expander)) call gtk_box_remove(self%box1, self%expander)

    
    !call self%buildSettings()
    self%expander = self%settings%build()
    !if (self%settings%useToolbar) call self%settings%init_toolbar(self%canvas, box_plotmanip)
    call gtk_widget_set_name(self%expander, self%plotCommand)


    if (present(useToolBar)) then
      if (useToolBar) then
       ! call LogTermFOR("Here is where I would like to init toolbar!")
       call createPlotManipulationToolbar(self%canvas, box_plotmanip) 
       call gtk_box_append(self%box1, box_plotmanip)
       call gtk_widget_set_vexpand(box_plotmanip, FALSE)   ! see applySizingMode
    end if
    end if
    

    ! We create a vertical box container:
    call gtk_box_append(self%box1, self%expander)
    call gtk_widget_set_vexpand (self%box1, FALSE)


    call gtk_box_append(self%box1, self%canvas)

    scrolled_tab = gtk_scrolled_window_new()
    call gtk_scrolled_window_set_child(scrolled_tab, self%box1)

    call self%finishTab(scrolled_tab)
    call self%applySizingMode()


 end subroutine

 subroutine final_zoadatatab(self, useToolBar)

  use zoa_plot_manip_toolbar, only: createPlotManipulationToolbar
  implicit none
  class(zoadatatab) :: self
  logical, optional :: useToolBar

  type(c_ptr) :: scroll_win_data


   !call self%buildSettings()
   self%expander = self%settings%build()
   !if (self%settings%useToolbar) call self%settings%init_toolbar(self%canvas, box_plotmanip)
   call gtk_widget_set_name(self%expander, self%plotCommand)


   ! Settings and text scroll together, as in the other tabs.  A text view
   ! that is not the scrolled window's own child reports no text width, so
   ! zoatabMgr%fitDataTabWidth sizes it to its longest line once filled.
   call gtk_box_append(self%box1, self%expander)
   call gtk_widget_set_vexpand (self%box1, FALSE)


   scroll_win_data = gtk_scrolled_window_new()
   call gtk_box_append(self%box1, self%textView)
   call gtk_scrolled_window_set_child(scroll_win_data, self%box1)
   call gtk_widget_set_vexpand (self%box1, TRUE)

   call self%finishTab(scroll_win_data)


  end subroutine

function textView_context_menu(controller, keyval, keycode, state, gdata) result(ret) bind(c)
    type(c_ptr), value, intent(in) :: controller, gdata
    integer(c_int), value, intent(in) :: keyval, keycode, state
    logical(c_bool) :: ret
    character(len=20) :: keyname
    integer(c_int) :: key_q

    ret = .TRUE.


end function

 subroutine final_zoaplotdatatab(self, useToolBar)
  use g
  use zoa_plot_manip_toolbar, only: createPlotManipulationToolbar
  implicit none
  class(zoaplotdatatab) :: self
  logical, optional :: useToolBar
  integer :: dataLoc, plotLoc

  type(c_ptr) :: scrolled_tab, box_plotmanip, btn, scroll_win_data, base
   type(c_ptr) :: dcname
   character(len=80) :: dname
   type(c_ptr) :: cptr, dataLabel 
   character(len=80) :: fstring


  integer :: location

   !call self%buildSettings()
   self%expander = self%settings%build()
   !if (self%settings%useToolbar) call self%settings%init_toolbar(self%canvas, box_plotmanip)
   call gtk_widget_set_name(self%expander, self%plotCommand)

   if (present(useToolBar)) then
     if (useToolBar) then
      call createPlotManipulationToolbar(self%canvas, box_plotmanip) 
      call gtk_box_append(self%box1, box_plotmanip)
      call gtk_widget_set_vexpand(box_plotmanip, FALSE)   ! see applySizingMode
   end if
   end if
   
   ! We create a vertical box container:
   call gtk_box_append(self%box1, self%expander)
   call gtk_widget_set_vexpand (self%box1, FALSE)
   ! No settings (a MULTIPLOT page): an empty panel would suggest there
   ! were some.  Kept but hidden (the sizing code still refers to it).
   if (self%psm%numSettings == 0) call gtk_widget_set_visible(self%expander, FALSE)


   call gtk_box_append(self%box1, self%canvas)

   scrolled_tab = gtk_scrolled_window_new()
   call gtk_scrolled_window_set_child(scrolled_tab, self%box1)

   plotLoc  = gtk_notebook_append_page(self%dataNotebook, scrolled_tab, gtk_label_new("Plot"//c_null_char))
   
   dataLabel = gtk_label_new("Data"//c_null_char)

   ! Textview was attached to a scrolled win during init to be compatible with updateTerminalLog (for better or worse) 
   dataLoc = gtk_notebook_append_page(self%dataNotebook, gtk_widget_get_parent(self%textView), dataLabel)
   

  ! THis is to fix the tab length to label + close button vs extending across the entire window
   call gtk_widget_set_halign(gtk_widget_get_parent(dataLabel), GTK_ALIGN_START)
   call gtk_widget_set_hexpand(gtk_widget_get_parent(gtk_widget_get_parent(dataLabel)),FALSE)


   call gtk_notebook_set_current_page(self%dataNotebook, plotLoc)
   ! The lens drawing has no data to list: just the plot, no Plot/Data tabs
   if (self%ID_PLOTTYPE == ID_PLOTTYPE_LENSDRAW) &
     call gtk_notebook_set_show_tabs(self%dataNotebook, FALSE)

   call self%finishTab(self%dataNotebook)
   call self%applySizingMode()
   
end subroutine

! This should be common for all zoatab types to be compatible with other program features (eg dock/undock, eventually DND)
subroutine finishTab(self, page)
  use g, only : g_object_set_data, g_strdup
  class(zoatab) :: self
  type(c_ptr) :: page

   ! Set a key so I can keep track of tabs when docked/undocked.  Using the title of the plot, since that is what is shown on the menu and 
   ! it is unique.

  call g_object_set_data(page, "tab-id"//c_null_char, &
  & g_strdup(trim(self%getTitle())//c_null_char))   
  self%tabNum = gtk_notebook_append_page(self%notebook, page, self%tab_label)
  call gtk_notebook_set_current_page(self%notebook, self%tabNum)
  call gtk_widget_set_name(self%box1, trim(self%plotCommand)//c_null_char)

  ! Tooltip on the settings expander: the command that generates this plot
  ! (the first word of the stored plot command, eg "VIE P1 ; ... ; GO" -> VIE).
  if (c_associated(self%expander)) then
    block
      character(len=len(self%plotCommand)) :: cmdWord
      integer :: sp
      cmdWord = adjustl(self%plotCommand)
      sp = index(trim(cmdWord), ' ')
      if (sp > 1) cmdWord = cmdWord(1:sp-1)
      if (len_trim(cmdWord) > 0) then
        call gtk_widget_set_tooltip_text(self%expander, &
        & "Plot command: "//trim(cmdWord)//c_null_char)
      end if
    end block
  end if

  ! THis is to fix the tab length to label + close button vs extending across the entire window
  call gtk_widget_set_halign(gtk_widget_get_parent(self%tab_label), GTK_ALIGN_START)
  call gtk_widget_set_hexpand(gtk_widget_get_parent(gtk_widget_get_parent(self%tab_label)),FALSE)
  call gtk_notebook_set_tab_detachable(self%notebook, page, TRUE)
  self%isDocked = .TRUE. ! Should probably set this some
  call updateMenuBar()  ! Need to rebuild menubar with every new plot to populate the docked/undocked window  

 

end subroutine


 subroutine createCairoDrawingAreaForDraw(canvas, width, height, ID_PLOTTYPE)
     use gtk, only: gtk_drawing_area_new, gtk_drawing_area_set_content_width, &
     & gtk_drawing_area_set_content_height, gtk_drawing_area_set_draw_func
     use gtk_draw_hl
     !use kdp_interfaces, only : ROUTEDRAWING
     !use kdp_draw, only: DRAWOPTICALSYSTEM

     type(c_ptr), intent(inout) :: canvas
     integer(kind=c_int), intent(in)  :: width, height, ID_PLOTTYPE

     integer(kind=c_int), target :: TARGET_NEWPLOT

     if (ID_PLOTTYPE > 0) THEN
        canvas = gtk_drawing_area_new()
        !  canvas = hl_gtk_drawing_area_new(size=[width, height])
        !TARGET_NEWPLOT = ID_PLOTTYPE

        call gtk_drawing_area_set_content_width(canvas, width)
        call gtk_drawing_area_set_content_height(canvas, height)
      end if




 end subroutine

subroutine zoatab_newPlot(self)

  class(zoaplottab) :: self
  !type(c_ptr) :: parent_window

end subroutine

end module zoa_tab
