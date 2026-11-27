! This module is reponsible for all of the analysis windows, whether plots or pure
! text.  
module zoa_tab_manager
  use zoa_ui
  use zoa_tab
  use gtk
  use gtk_hl_container
  use collections
  implicit none


! Maybe this should go away and be replaced by just tabObj
! should settings be a "child" of zoatab?    
type zoatabData
  !integer :: typeCode
  class(zoatab), allocatable :: tabObj

end type


!Purpose
! Keep track of all tabs that are open. 
! Tabs are any analysis that is done that is shown in a separate window
! Handle any requests related to tabs (whether a plot exists, close a tab, etc)
type  zoatabManager
  type(list) :: tabData
  type(zoatabData), dimension(99) :: tabInfo
  ! a data tab's scroll position, kept across a refresh (clearDataTab saves,
  ! restoreDataTabScroll puts back); < 0 when none is saved
  real(c_double), dimension(99) :: scrollH = -1.0d0, scrollV = -1.0d0
  type(c_ptr) :: buffer
  type(c_ptr) :: textView
  integer :: tabNum = 0
  type(c_ptr) :: notebook

 contains

   procedure :: addMsgTab
   procedure :: rePlotIfNeeded
   procedure :: removePlotTab
   procedure :: doesPlotExist
   procedure :: doesPlotExist_new
   procedure :: getNumberOfPlotsByCode
   procedure :: getLowestAvailablePlotNum
   procedure :: getTabTitle
   procedure :: getTabIdxByID
   procedure :: addMultiPlotTab
   procedure :: addDataTab
   procedure :: addGenericMultiPlotTab ! May be obsolete with tweak to init process
   procedure :: updateGenericMultiPlotTab
   procedure :: finalizeNewPlotTab
   procedure :: updateInputCommand
   procedure :: findTabIndex
   procedure :: closeAllTabs
   procedure, public :: closeAllTabsSilent
   procedure, public :: forgetTabsInNotebook
   procedure :: finalize_with_psm
   procedure, public :: saveTabsToZin
   procedure, public :: restoreTabsFromZin
   procedure, public :: restorePlotTab
  procedure, public :: exportActivePlotPng
  procedure, public :: sizeActivePlot

   !Support for KDP (now only VIE) plot
   procedure :: genSaveOutputText

   procedure :: updateUISettingsIfNeeded
   procedure :: getWidgetBySettingCode

   procedure :: getTypeCode
   procedure :: clearDataTab
   procedure :: restoreDataTabScroll
   procedure :: updateTabPositions
   

 end type

! pending scroll restores (restoreDataTabScroll / restoreScrollTick)
type(c_ptr), save :: rsSw(99) = c_null_ptr
real(c_double), save :: rsH(99) = 0.0d0, rsV(99) = 0.0d0
integer, save :: rsTries(99) = 0
integer(c_int), save :: rsTimer = 0


contains

function getTypeCode(self, idx) result (TYPE_CODE)
  class(zoatabManager) :: self
  integer, intent(in) :: idx
  integer :: TYPE_CODE
  !TYPE_CODE = self%tabInfo(idx)%typeCode
  if(allocated(self%tabInfo(idx)%tabObj)) then    
     TYPE_CODE = self%tabInfo(idx)%tabObj%ID_PLOTTYPE
  else
    TYPE_CODE = -1
  end if
end function

! This doubles as an init routine
subroutine addMsgTab(self, notebook, winTitle)

    class(zoatabManager) :: self
    type(c_ptr) :: notebook
    character(len=*) :: winTitle

    self%notebook = notebook

    !self%textView = gtk_text_view_new ()
    !call gtk_text_view_set_editable(self%textView, FALSE)

    !self%buffer = gtk_text_view_get_buffer (self%textView)
    !call gtk_text_buffer_set_text (self%buffer, &
    !    & "ZOA Log Message Window"//C_NEW_LINE//c_null_char,&
    !    & -1_c_int)
    !scrollWin = gtk_scrolled_window_new()
    !label = gtk_label_new(winTitle//c_null_char)

    !call gtk_scrolled_window_set_child(scrollWin, self%textView)
    !tabPos = gtk_notebook_append_page (self%notebook, scrollWin, label)
    !PRINT *, "Notebook ptr is ", self%notebook


end subroutine

subroutine updateTabPositions(self)
! Since tabs can be docked/docked, during those events need to update tab positions
! Use tab title as key   
  use g
  implicit none
  class(zoatabManager) :: self
  type(c_ptr) :: child, cptr
  character(len=100) :: tabTitle
  integer :: i, objIdx

  i = 0
  child = gtk_notebook_get_nth_page(self%notebook, 0)
  do while (c_associated(child))
    child = c_null_ptr
    i = i + 1
    child = gtk_notebook_get_nth_page(self%notebook, i)

    if (c_associated(child)) then

    cptr = g_object_get_data(child, 'tab-id'//c_null_char)
    if (c_associated(cptr)) then
      call c_f_string(cptr, tabTitle) 
     else 
     end if

     objIdx = self%getTabIdxByID(tabTitle)
     if (objIdx /= -1) then
        self%tabInfo(objIdx)%tabObj%tabNum = i
     end if
    end if


  end do

end subroutine

subroutine clearDataTab(self, objIdx)
  use gtk_hl_entry, only: hl_gtk_text_view_delete
  implicit none
  class(zoatabManager) :: self
  integer :: objIdx
  type(zoaplotdatatab) :: tmpTab
  type(c_ptr) :: buffer

  type(c_ptr) :: sw

  ! remember where the reader was: the refill starts from an empty buffer
  sw = dataTabScroller(self, objIdx)
  if (c_associated(sw)) then
    self%scrollH(objIdx) = gtk_adjustment_get_value(gtk_scrolled_window_get_hadjustment(sw))
    self%scrollV(objIdx) = gtk_adjustment_get_value(gtk_scrolled_window_get_vadjustment(sw))
  end if

  select type (tmpTab => self%tabInfo(objIdx)%tabObj)
  type is (zoaplotdatatab)
     buffer = gtk_text_view_get_buffer(tmpTab%textView)
     call hl_gtk_text_view_delete(c_null_ptr, buffer=buffer)
     type is (zoadatatab)
     buffer = gtk_text_view_get_buffer(tmpTab%textView)
     call hl_gtk_text_view_delete(c_null_ptr, buffer=buffer)
end select

end subroutine

! After a data tab is filled (new or refreshed): size its text to the
! longest line, then -- on a refresh -- scroll back to where clearDataTab
! found it.  GTK lays the text out in idle time, so the scroll range is not
! there yet: a short timer (restoreScrollTick) keeps applying the position
! until the range reaches it (or gives up after ~1 s, the text now shorter).
subroutine restoreDataTabScroll(self, objIdx)
  use g, only: g_timeout_add, g_object_ref
  class(zoatabManager) :: self
  integer, intent(in) :: objIdx
  type(c_ptr) :: sw, ref

  if (objIdx < 1 .or. objIdx > size(self%scrollV)) return
  call fitDataTabWidth(self, objIdx)
  if (self%scrollV(objIdx) < 0.0d0) return
  sw = dataTabScroller(self, objIdx)
  if (c_associated(sw) .and. .not. c_associated(rsSw(objIdx))) then
    ref = g_object_ref(sw)
    rsSw(objIdx) = sw
    rsH(objIdx) = self%scrollH(objIdx)
    rsV(objIdx) = self%scrollV(objIdx)
    rsTries(objIdx) = 0
    if (applySavedScroll(objIdx)) continue
    if (rsTimer == 0) rsTimer = g_timeout_add(20_c_int, c_funloc(restoreScrollTick), c_null_ptr)
  end if
  self%scrollH(objIdx) = -1.0d0
  self%scrollV(objIdx) = -1.0d0
end subroutine

! Sets the saved position; true once the scroll range reaches it.
logical function applySavedScroll(k) result(done)
  integer, intent(in) :: k
  type(c_ptr) :: va, ha
  va = gtk_scrolled_window_get_vadjustment(rsSw(k))
  ha = gtk_scrolled_window_get_hadjustment(rsSw(k))
  call gtk_adjustment_set_value(va, rsV(k))
  call gtk_adjustment_set_value(ha, rsH(k))
  done = gtk_adjustment_get_upper(va) - gtk_adjustment_get_page_size(va) >= rsV(k) - 0.5d0 .and. &
  &      gtk_adjustment_get_upper(ha) - gtk_adjustment_get_page_size(ha) >= rsH(k) - 0.5d0
end function

function restoreScrollTick(gdata) result(again) bind(c)
  use g, only: g_object_unref
  type(c_ptr), value :: gdata
  integer(c_int) :: again
  integer :: k
  again = 0
  do k = 1, size(rsSw)
    if (.not. c_associated(rsSw(k))) cycle
    rsTries(k) = rsTries(k) + 1
    if (applySavedScroll(k) .or. rsTries(k) >= 50) then
      call g_object_unref(rsSw(k))
      rsSw(k) = c_null_ptr
    else
      again = 1
    end if
  end do
  if (again == 0) rsTimer = 0
end function

! A data-only tab's text view sits in a box inside the tab's scrolled window
! (settings and text scroll together), where GTK gives it no width of its
! own: the window's width cut wide tables off.  Ask for the longest line.
subroutine fitDataTabWidth(self, objIdx)
  use gtk_sup, only: gtktextiter
  use g, only: g_object_unref
  use pango, only: pango_layout_get_pixel_size
  class(zoatabManager) :: self
  integer, intent(in) :: objIdx
  type(c_ptr) :: tv, buffer, layout
  type(gtktextiter), target :: it
  integer(c_int) :: i, n, maxc, ok
  integer(c_int), target :: w, h

  if (.not. allocated(self%tabInfo(objIdx)%tabObj)) return
  tv = c_null_ptr
  select type (t => self%tabInfo(objIdx)%tabObj)
  type is (zoadatatab)
    tv = t%textView
  end select
  if (.not. c_associated(tv)) return
  buffer = gtk_text_view_get_buffer(tv)
  n = gtk_text_buffer_get_line_count(buffer)
  maxc = 0
  do i = 0, n - 1
    ok = gtk_text_buffer_get_iter_at_line(buffer, c_loc(it), i)
    maxc = max(maxc, gtk_text_iter_get_chars_in_line(c_loc(it)))
  end do
  ! monospace: ten characters' width / 10
  layout = gtk_widget_create_pango_layout(tv, "0000000000"//c_null_char)
  call pango_layout_get_pixel_size(layout, c_loc(w), c_loc(h))
  call g_object_unref(layout)
  call gtk_widget_set_size_request(tv, int(real(maxc)*real(w)/10.0) + 24_c_int, -1_c_int)
end subroutine

! The scrolled window around a data tab's text, or null.
function dataTabScroller(self, objIdx) result(sw)
  class(zoatabManager) :: self
  integer, intent(in) :: objIdx
  type(c_ptr) :: sw, tv

  sw = c_null_ptr
  tv = c_null_ptr
  if (.not. allocated(self%tabInfo(objIdx)%tabObj)) return
  select type (t => self%tabInfo(objIdx)%tabObj)
  type is (zoaplotdatatab)
    tv = t%textView
  type is (zoadatatab)
    tv = t%textView
  end select
  if (c_associated(tv)) sw = gtk_widget_get_ancestor(tv, gtk_scrolled_window_get_type())
end function

function  findTabIndex_new(self) result(newTabIndex)
  class(zoatabManager) :: self
  integer :: i
  integer :: newTabIndex

  do i=1,self%tabNum
    if (.not.ALLOCATED(self%tabInfo(i)%tabObj)) then
        !PRINT *, "Found empty slot at ", i
        newTabIndex = i
        return
      end if
  end do

  ! If we get here then add at the end
  !PRINT *, "Increment max number of tabs"
  self%tabNum = self%tabNum + 1
  newTabIndex = self%tabNum

end function


function  findTabIndex(self) result(newTabIndex)
  class(zoatabManager) :: self
  integer :: i
  integer :: newTabIndex

  do i=1,self%tabNum
    if (.not.ALLOCATED(self%tabInfo(i)%tabObj)) then
        !PRINT *, "Found empty slot at ", i
        newTabIndex = i
        return
      end if
  end do

  ! If we get here then add at the end
  !PRINT *, "Increment max number of tabs"
  self%tabNum = self%tabNum + 1
  newTabIndex = self%tabNum

end function

!TODO:  Combine this with finalizewithpsm at some point
subroutine finalizeNewPlotTab(self, idx)
    class(zoatabManager) :: self
    integer :: idx

    type(c_ptr) :: currPage
    integer(kind=c_int) :: currPageIndex
    character(len=3) :: outChar
    type(zoatab) :: tmpTab

    !TODO:  Fix this - don't like how this flat is set secretly for lens draw
    select type(tmpTab => self%tabInfo(idx)%tabObj)
    type is (zoaplottab) 
    call tmpTab%finalizeWindow(tmpTab%useToolbar)
    type is (zoaplotdatatab) 
    call tmpTab%finalizeWindow(tmpTab%useToolbar)    
    type is (zoadatatab) 
    call tmpTab%finalizeWindow(tmpTab%useToolbar)    
        
  end select    
    


    ! This part is to enable close tab functionality
    currPageIndex = gtk_notebook_get_current_page(self%notebook)
    currPage = gtk_notebook_get_nth_page(self%notebook, currPageIndex)
    WRITE(outChar, '(I0.3)') idx
    call gtk_widget_set_name(currPage, outChar//c_null_char)


end subroutine

function addDataTab(self, PLOT_CODE, tabTitle) result(idx)
  class(zoatabManager) :: self
  integer, intent(in) :: PLOT_CODE
  character(len=*), intent(in) :: tabTitle
  integer :: idx

  idx = self%findTabIndex()

  allocate(zoadatatab :: self%tabInfo(idx)%tabObj)
  call self%tabInfo(idx)%tabObj%initialize(self%notebook, tabTitle, PLOT_CODE, c_null_ptr)

end function

! Added this so I could separate out initialization of the UI and creation of the multiplot object
! So I can register textViews to print data.
function addMultiPlotTab(self, PLOT_CODE, tabTitle) result(idx)
  class(zoatabManager) :: self
  integer, intent(in) :: PLOT_CODE
  character(len=*), intent(in) :: tabTitle
  integer :: idx

  idx = self%findTabIndex()

  allocate(zoaplotdatatab :: self%tabInfo(idx)%tabObj)
  call self%tabInfo(idx)%tabObj%initialize(self%notebook, tabTitle, PLOT_CODE, c_null_ptr)

end function

! I think this is where I should separate out the different tab types
! instead of allocating a zoatab, allocate a zoaplottab
! everything else could stay the same
! but then I can separate out the plot elements from zoatab type
! so I can add other types (eg a window with just text output)
function addGenericMultiPlotTab(self, PLOT_CODE, tabTitle, mplt) result(idx)
  class(zoatabManager) :: self
  integer :: PLOT_CODE
  character(len=*) :: tabTitle
  type(multiplot) :: mplt
  integer :: idx
  type(zoatab) :: tstTab

  idx = self%findTabIndex()

  allocate(zoaplotdatatab :: self%tabInfo(idx)%tabObj)
  call self%tabInfo(idx)%tabObj%initialize(self%notebook, tabTitle, PLOT_CODE, mplt%area)
  ! As far as I can tell, this is required to access a sub that is not in the parent type.  
  select type(tstTab => self%tabInfo(idx)%tabObj)
  type is (zoaplottab)
  !call self%tabInfo(idx)%tabObj%createGenericMultiPlot(mplt)
  call tstTab%createGenericMultiPlot(mplt)
  type is (zoaplotdatatab)
  !call self%tabInfo(idx)%tabObj%createGenericMultiPlot(mplt)
  call tstTab%createGenericMultiPlot(mplt)  
  ! I don't think this should be needed since it is assigned in intiialize, but maybe I added this
  ! for a reason previously?
  !tstTab%canvas = mplt%area
end select

end function

function getTabIdxByID(self, key) result(tabIdx)
  class(zoatabManager) :: self
  character(len=*) :: key
  integer :: tabIdx
  integer :: i

  ! The key is the tab_label object.
  tabIdx = -1
  do i=1,self%tabNum
    if(allocated(self%tabInfo(i)%tabObj)) then 
       if(self%getTabTitle(i) == key) then
         tabIdx = i
         return

      end if
    end if  
  end do

end function


! Support the KDP way of plotting
! It's possible the user via CLA, or another process (eg toolbar), updated settings 
! between the time the plot was created and it is redrawn.  
! This sub is to check for any differences and resolve them if needed.
  !Key assumption here is that the master settings are always stored in the psm
subroutine updateUISettingsIfNeeded(self, tabIdx)
  implicit none
  class(zoatabManager) :: self
  type(zoaplot_setting_manager) :: psm
  integer :: tabIdx
  logical :: boolResult
  type(c_ptr) :: widget

  integer :: i

  psm = self%tabInfo(tabIdx)%tabObj%psm

  do i=1,psm%numSettings
    widget = self%getWidgetBySettingCode(tabIdx, psm%ps(i)%ID)
    if(c_associated(widget)) then
      boolResult = isUISettingDifferent(widget, psm%ps(i))
    end if

  end do
  

end subroutine

function isUISettingDifferent(widget, ps) result(boolResult)
  use hl_gtk_zoa
  use type_utils, only: int2str
  implicit none
  type(c_ptr) :: widget
  type(plot_setting) :: ps
  logical :: boolResult
  real :: uiValue
  type(c_ptr) :: buff
  character(len=1024) :: ffieldstr

  boolResult = .FALSE.


  select case (ps%uitype)

  case(UITYPE_SPINBUTTON)
    uiValue = gtk_spin_button_get_value (widget)
    if (uiValue /= ps%default) then
      boolResult = .TRUE.
    end if

  case(UITYPE_ENTRY)
    buff = gtk_entry_get_buffer(widget)
    call c_f_string_copy(gtk_entry_buffer_get_text(buff), ffieldstr)     
    if (trim(ffieldstr) /= ps%defaultStr) then 
      boolResult = .TRUE.
      call gtk_entry_buffer_set_text(buff, ps%defaultStr//c_null_char, -1)
      call gtk_entry_set_buffer(widget, buff)
    end if

  case(UITYPE_COMBO)
    if ((hl_zoa_combo_get_selected_list2_id(widget)) /= INT(ps%default)) then
      boolResult = .TRUE.
      call hl_zoa_combo_set_selected_by_list2_id(widget, INT(ps%default))
    end if

  case(UITYPE_TOOLBAR)
    !Do nothing.  THis will be drawn separately
  end select 



end function

function getWidgetBySettingCode(self, tabIdx, SETTING_CODE) result(widget)
  implicit none
  class(zoatabManager) :: self
  integer :: tabIdx
  type(c_ptr) :: widget
  integer :: SETTING_CODE
  integer :: i

  widget = c_null_ptr
  do i=1,self%tabInfo(tabIdx)%tabObj%settings%numSettings
    if (SETTING_CODE == self%tabInfo(tabIdx)%tabObj%settings%settingCodes(i)) then
        widget = self%tabInfo(tabIdx)%tabObj%settings%settingobj_get(i,1)
        return
     end if
  end do

end function

subroutine updateGenericMultiPlotTab(self, objIdx, mplt)
  implicit none
  class(zoatabManager) :: self
  type(multiplot), intent(in) :: mplt
  integer, intent(in) :: objIdx

  select type (tmpTab =>self%tabInfo(objIdx)%tabObj )
  type is (zoaplottab)
  call tmpTab%updateGenericMultiPlot(mplt)
  type is (zoaplotdatatab)
  call tmpTab%updateGenericMultiPlot(mplt)  
  end select
end subroutine


 function doesPlotExist(self, PLOT_CODE, idxObj) result(plotFound)
   class(zoatabManager) :: self
   integer, intent(in) :: PLOT_CODE
   logical :: plotFound
   integer, intent(inout) :: idxObj
   integer :: i, tabPos

    !PRINT *, "Searching for existing plot... with plot code ", PLOT_CODE
    plotFound = .FALSE.
    idxObj = -1

    DO i = 1,self%tabNum
      if(self%getTypeCode(i) == PLOT_CODE) THEN
          idxObj = i
         plotFound = .TRUE.
         tabPos = i

       end if

    END DO
    !PRINT *, "After search, plotFound is ", plotFound

 end function

 function doesPlotExist_new(self, PLOT_CODE, idxObj, plotNum) result(plotFound)
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: PLOT_CODE
  logical :: plotFound
  integer, intent(inout) :: idxObj
  integer, intent(in) :: plotNum
  integer :: i

   !PRINT *, "Searching for existing plot... with plot code ", PLOT_CODE
   plotFound = .FALSE.
   idxObj = -1
   DO i = 1,self%tabNum
     if(self%getTypeCode(i) == PLOT_CODE) THEN
         if (self%tabInfo(i)%tabObj%psm%plotNum ==plotNum) then
         idxObj = i
        plotFound = .TRUE.
      end if
    end if

   END DO

end function

function getNumberOfPlotsByCode(self, PLOT_CODE) result(numPlots)
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: PLOT_CODE
  integer :: numPlots
  integer :: i 

  numPlots = 0
  DO i = 1,self%tabNum
   if(self%getTypeCode(i) == PLOT_CODE) THEN
      numPlots = numPlots + 1
    end if
  END DO


end function

! This is painful.  I'm guessing there is a better way to do this (eg store plot num separately), but for now this is what I have
function getLowestAvailablePlotNum(self, PLOT_CODE) result(plotNum)
  use strings
  use command_utils
  use type_utils
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: PLOT_CODE
  integer :: plotNum
  integer :: i, lowFound, highFound , pLoc, pNum  
  character(len=80) :: tokens(40), subString
  integer :: numTokens

  plotNum = 1 ! Lowest Possible Number
  lowFound = 0
  highFound = 0
  do i = 1,self%tabNum
    if(self%getTypeCode(i) == PLOT_CODE) THEN
      call parse(self%tabInfo(i)%tabObj%psm%generatePlotCommand(), ';', tokens, numTokens)
      pLoc = index(trim(tokens(1)),'P') 
      if (pLoc > 0) then
          subString = tokens(1)(pLoc+1:len(trim(tokens(1))))
        if (isInputNumber(subString)) then
            pNum = str2int(subString)
            ! Finally see what numbers I have
            if (lowFound == 0) then 
              ! First number found
              lowFound = pNum
              highFound = pNum
            else
              if (pNum > lowFound .AND. pNum > highFound) highFound = pNum
              if (pNum < lowFound) lowFound = pNum 
            end if
        end if
      end if
    end if
  end do
  if (plotNum >= lowFound ) plotNum = highFound + 1

end function

function getTabTitle(self, tabNum) result(strName)
  class(zoatabManager) :: self
  integer :: tabNum
  character(len=100) :: strName
  type(c_ptr) :: child, cstr, label

  child = gtk_notebook_get_nth_page(self%notebook, self%tabInfo(tabNum)%tabObj%tabNum)
  label = gtk_widget_get_first_child(self%tabInfo(tabNum)%tabObj%tab_label)
  cstr = gtk_label_get_text(label)
  call convert_c_string(cstr, strName)

end function



  subroutine rePlotIfNeeded(self)
    implicit none
    !use codeV_commands, only: cmd_loop, DRAW_LOOP

     class(zoatabManager) :: self
     integer :: i

     !call LogTermDebug("About to check replot for each tab")
     ! Do nothing if there are no tabs to cycle through
      
     DO i = 1,self%tabNum
           ! Not keeping track of tabs when it is closed, so as a 
           ! hack add this.  TODO:  Fix this properly
           if (allocated(self%tabInfo(i)%tabObj)) then
              !call LogTermFOR("About to call replot cmd " &
              !& //trim(self%tabInfo(i)%tabObj%plotCommand))
              call PROCESKDP(self%tabInfo(i)%tabObj%plotCommand)
          end if
     END DO


  end subroutine

  subroutine removePlotTab(self, tabIndex, tabInfoIndex)
    use type_utils
    class(zoatabManager) :: self
    integer, intent(in) :: tabIndex, tabInfoIndex

    ! A tab slot can legitimately be EMPTY.  Closing a single tab (see
    ! ui-utilities) deallocates that tabObj without compacting tabInfo or
    ! lowering tabNum, so the 1..tabNum sweeps in closeAllTabs /
    ! closeAllTabsSilent can land on a gap.  Dereferencing %tabObj%notebook
    ! there reads an unallocated polymorphic component and segfaults -- which
    ! is what crashed Zoa when answering "yes" to the close-plots prompt.
    if (tabInfoIndex < 1 .or. tabInfoIndex > size(self%tabInfo)) return
    if (.not. allocated(self%tabInfo(tabInfoIndex)%tabObj)) return

    ! Remove the tab's OWN page from its OWN notebook (the main one, or an
    ! undocked window's).  The page is found by the tab's label: callers'
    ! indices are unreliable -- closeAllTabs[Silent] pass 1 for every tab, and
    ! tabNum goes stale as other tabs close or move.  With index 1, an
    ! undocked tab (page 0 of its window's notebook) was never removed: after a
    ! lens restore its window kept the old drawing, no longer tracked.
    block
      type(c_ptr) :: nb, pg
      integer(c_int) :: p, idx
      nb = self%tabInfo(tabInfoIndex)%tabObj%notebook
      idx = -1
      do p = 0, gtk_notebook_get_n_pages(nb) - 1
        pg = gtk_notebook_get_nth_page(nb, p)
        if (c_associated(gtk_notebook_get_tab_label(nb, pg), &
        &                self%tabInfo(tabInfoIndex)%tabObj%tab_label)) then
          idx = p
          exit
        end if
      end do
      if (idx < 0) idx = int(tabIndex, c_int)
      call gtk_notebook_remove_page(nb, idx)
      ! An undocked window with no plots left is closed (never the main one).
      if (.not. c_associated(nb, self%notebook)) then
        if (gtk_notebook_get_n_pages(nb) == 0) then
          call gtk_window_close(gtk_widget_get_ancestor(nb, gtk_window_get_type()))
        end if
      end if
    end block
    

    !call gtk_notebook_remove_page(self%notebook, tabIndex)
    if (allocated(self%tabInfo(tabInfoIndex)%tabObj)) then
       select type (t => self%tabInfo(tabInfoIndex)%tabObj)
       class is (zoaplottab)
         if (t%hasMplt) call t%mplt%clear()
       end select
       DEALLOCATE(self%tabInfo(tabInfoIndex)%tabObj)
       ! If this is the last tab then reduce counter.  
       if (tabInfoIndex == self%tabNum) self%tabNum = self%tabNum - 1
    end if

  

  end subroutine

  subroutine updateInputCommand(self, objIdx, inputCmd)
    use global_widgets, only: uiSettingCommands, uiSetCmdsIdx
    implicit none

    class(zoatabManager) :: self
    integer, intent(in) :: objIdx
    character(len=*) :: inputCmd
    character(len=150) :: cmdOnly

    integer :: i, cmdLoc, tokLoc

    self%tabInfo(objIdx)%tabObj%plotCommand = inputCmd

     cmdLoc = index(inputCmd, ",")
     if (cmdLoc.GT.0) cmdOnly = inputCmd(1:cmdLoc-1)

    do i=1,uiSetCmdsIdx
      cmdLoc = index(uiSettingCommands(i), trim(cmdOnly))
      if (cmdLoc.GT.0) then
         !PRINT *, "Update command ", uiSettingCommands(i)! //" to "//inputCmd
         tokLoc = index(uiSettingCommands(i), "--")

         uiSettingCommands(i) = uiSettingCommands(i)(1:tokLoc+1)//trim(inputCmd)
         !PRINT *, "New Command is ", uiSettingCommands(i)
         return
       end if
    end do


  end subroutine

  subroutine closeAllTabs(self, dialogTxt)
    use gtk_hl_dialog
    implicit none
    class(zoatabManager) :: self
    character(len=*) :: dialogTxt
    integer :: i, resp
    character(len=80), dimension(3) :: msg

    msg(1) ="You are about to open a new lens system"
    msg(2) = "This will invalidate all open plots"
    msg(3) = "Do you want to close all plots?"   

    if (self%tabNum.EQ.0) return

    resp = hl_gtk_message_dialog_show(msg, GTK_BUTTONS_YES_NO, &
         & "Warning"//c_null_char)
    if (resp == GTK_RESPONSE_YES) then

       
      ! This part is sketchy as if the way tabs are handled changes in the
      ! future this could break.  The logic here is to set the first tab 
      ! and delete the objects associated with that tab.  Since 
      ! objects and tabs start out at a 1:1 correspondence, doing this 
      ! tabNum times should guarantee all open plots are closed.
      ! A more robust way if this causes proglems might be to clear 
      ! all tabObjs and close all tabs independently
      do i=1,self%tabNum
        call gtk_notebook_set_current_page(self%notebook, 1)
        call self%removePlotTab(1,i) ! This is dangerous to assume both indexes are the same.  TODO:  Need to look into this.
      end do
      self%tabNum = 0
    end if


  end subroutine

  ! Same removal loop as closeAllTabs, but without the modal YES/NO dialog --
  ! used when closing tabs programmatically (eg before restoring from a .zin
  ! companion file) where prompting the user makes no sense.
  ! An undocked plot window is being destroyed (closed by the user, by
  ! removePlotTab once empty, or at shutdown): forget the tabs that lived in
  ! its notebook, without touching their widgets, which are going with it.
  ! Left registered, their notebook pointer dangled and the next SAV (the
  ! autosave on exit included) crashed in save_undocked_plots.
  subroutine forgetTabsInNotebook(self, nb)
    class(zoatabManager) :: self
    type(c_ptr), value :: nb
    integer :: i
    if (.not. c_associated(nb) .or. c_associated(nb, self%notebook)) return
    do i = 1, self%tabNum
      if (.not. allocated(self%tabInfo(i)%tabObj)) cycle
      if (.not. c_associated(self%tabInfo(i)%tabObj%notebook, nb)) cycle
      select type (t => self%tabInfo(i)%tabObj)
      class is (zoaplottab)
        if (t%hasMplt) call t%mplt%clear()
      end select
      deallocate(self%tabInfo(i)%tabObj)
    end do
    do while (self%tabNum > 0)
      if (allocated(self%tabInfo(self%tabNum)%tabObj)) exit
      self%tabNum = self%tabNum - 1
    end do
  end subroutine

  subroutine closeAllTabsSilent(self)
    implicit none
    class(zoatabManager) :: self
    integer :: i

    if (self%tabNum.EQ.0) return

    do i=1,self%tabNum
      call gtk_notebook_set_current_page(self%notebook, 1)
      call self%removePlotTab(1,i) ! This is dangerous to assume both indexes are the same.  TODO:  Need to look into this.
    end do
    self%tabNum = 0

  end subroutine

subroutine finalize_with_psm(self, objIdx, psm, inputCmd)
  use iso_c_binding, only: c_null_char
  use type_utils, only: int2str
  use plot_setting_manager, only: zoaplot_setting_manager
  implicit none

  character(len=*), optional :: inputCmd
  integer, intent(in) :: objIdx
  integer :: i
  class(zoatabManager) :: self
  type(zoaplot_setting_manager) :: psm



  if(present(inputCmd)) self%tabInfo(objIdx)%tabObj%plotCommand = inputCmd

  do i=1,psm%numSettings

  select case (psm%ps(i)%uitype)

  case(UITYPE_SPINBUTTON)
    call self%tabInfo(objIdx)%tabObj%addSpinButtonFromPS(psm%ps(i))
      
  !  call self%tabInfo(objIdx)%tabObj%addSpinButton_runCommand_new( & 
  !  & trim(psm%ps(i)%label), psm%ps(i)%default, psm%ps(i)%min, psm%ps(i)%max, 3_c_int, &
  !  & trim(int2str(psm%ps(i)%ID)))

  case(UITYPE_ENTRY)
  call self%tabInfo(objIdx)%tabObj%addEntry_runCommand( &
  & psm%ps(i)%label, psm%ps(i)%defaultStr, trim(int2str(psm%ps(i)%ID)), psm%ps(i)%ID)   

  case(UITYPE_COMBO)
    call self%tabInfo(objIdx)%tabObj%addListBox_new(trim(psm%ps(i)%label), &
    & psm%ps(i)%set, c_funloc(callback_runCommandFromSpinBox_new), &
    & self%tabInfo(objIdx)%tabObj%box1, &
    & defaultSetting=INT(psm%ps(i)%default), winName=trim(int2str(psm%ps(i)%ID)), SETTING_CODE=psm%ps(i)%ID)
    ! call self%tabInfo(objIdx)%tabObj%addListBoxSettingTextID_new(psm%ps(i)%label, &
    ! & psm%ps(i)%set, c_funloc(callback_combo_listID), self%tabInfo(objIdx)%tabObj%box1)
    

  end select

  ! Each branch above adds exactly one label, so the setting just added is the
  ! last one.  Advertise the CLI command that changes it (ps%cmd may carry a
  ! trailing space, eg "NUMPTS ").
  if (len_trim(psm%ps(i)%cmd) > 0) then
    call self%tabInfo(objIdx)%tabObj%settings%setLastLabelTooltip( &
    & "Command: "//trim(psm%ps(i)%cmd))
  end if

  end do

  call registerPlotSettingManager(self, objIdx, psm)

end subroutine

subroutine registerPlotSettingManager(tabMgr, objIdx, psm)
  use plot_setting_manager, only: zoaplot_setting_manager
  use plot_setting_manager, only: zoaplot_setting_manager
  integer :: objIdx
  type(zoatabManager) :: tabMgr
  type(zoaplot_setting_manager) :: psm

  tabMgr%tabInfo(objIdx)%tabObj%psm = psm

end subroutine

! Writes every open tab to the .zin companion file (unit already opened
! access='stream' by the caller). One record per tab with an allocated
! tabObj: recordKind, ID_PLOTTYPE, title, plotCommand, psm, then -- for
! DATA records only -- the Data-tab text and the persisted multiplot.
! Writes the plot shown on the active tab to a PNG, straight from the cairo
! surface the tab draws into -- i.e. exactly what is on screen, at the size the
! widget is actually using.  That makes it an export feature and a diagnostic:
! if the file shows panels the window does not, the drawing is fine and the
! layout is not.
subroutine exportActivePlotPng(self, fileName, ok)
  use cairo, only: cairo_surface_write_to_png, cairo_image_surface_get_width, &
  &                cairo_image_surface_get_height, cairo_surface_destroy
  use gtk_sup, only: c_f_string
  use g, only: g_object_get_data
  use zoa_output, only: zoa_emit
  use type_utils, only: int2str
  implicit none
  class(zoatabManager) :: self
  character(len=*), intent(in) :: fileName
  logical, intent(out) :: ok
  ! A KDP tab's surface is created here rather than fetched, so it has to be
  ! released again once written.
  logical :: ownSurface
  integer :: objIdx, status
  integer(kind=c_int) :: currPageIndex
  type(c_ptr) :: currPage, cptr, isurface
  character(len=100) :: tabTitle

  ok = .FALSE.
  ownSurface = .FALSE.
  if (.not. c_associated(self%notebook)) then
    call zoa_emit("EXPORTPNG requires the GUI", "red")
    return
  end if

  ! Identify the active tab the same way close_zoaTab does: each notebook page
  ! carries its title as "tab-id".  The tab object's own tabNum is the page
  ! index it was created at and goes stale once tabs are closed or detached.
  currPageIndex = gtk_notebook_get_current_page(self%notebook)
  currPage = gtk_notebook_get_nth_page(self%notebook, currPageIndex)
  if (.not. c_associated(currPage)) then
    call zoa_emit("No active plot tab", "red")
    return
  end if

  tabTitle = ''
  cptr = g_object_get_data(currPage, "tab-id"//c_null_char)
  if (c_associated(cptr)) call c_f_string(cptr, tabTitle)

  objIdx = self%getTabIdxByID(trim(tabTitle))
  if (objIdx == -1) then
    call zoa_emit("Could not identify the active tab", "red")
    return
  end if
  if (.not. allocated(self%tabInfo(objIdx)%tabObj)) then
    call zoa_emit("Active tab has no plot to export", "red")
    return
  end if

  select type (t => self%tabInfo(objIdx)%tabObj)
  class is (zoaplottab)
    if (.not. c_associated(t%canvas)) then
      call zoa_emit("Active tab has no plot to export", "red")
      return
    end if
    isurface = g_object_get_data(t%canvas, "backing-surface"//c_null_char)
    if (.not. c_associated(isurface)) then
      call zoa_emit("Active tab has no drawing surface yet", "red")
      return
    end if
    status = INT(cairo_surface_write_to_png(isurface, trim(fileName)//c_null_char))
    if (status == 0) then
      ok = .TRUE.
      call zoa_emit("Wrote "//trim(fileName)//" ("// &
      & trim(int2str(INT(cairo_image_surface_get_width(isurface))))//"x"// &
      & trim(int2str(INT(cairo_image_surface_get_height(isurface))))//")", "black")
    else
      call zoa_emit("Could not write "//trim(fileName), "red")
    end if
    if (ownSurface) call cairo_surface_destroy(isurface)
  class default
    call zoa_emit("Active tab has no plot to export", "red")
  end select

end subroutine exportActivePlotPng

! PLTSIZE on the active plot tab (identified as exportActivePlotPng does):
! mode 'SET' fixes it at w x h pixels, 'AUTO' makes it follow its tab, '?'
! reports its size and mode.
subroutine sizeActivePlot(self, mode, w, h)
  use cairo, only: cairo_image_surface_get_width, cairo_image_surface_get_height
  use gtk_sup, only: c_f_string
  use g, only: g_object_get_data
  use zoa_output, only: zoa_emit
  use type_utils, only: int2str
  implicit none
  class(zoatabManager) :: self
  character(len=*), intent(in) :: mode
  integer, intent(in) :: w, h
  integer :: objIdx, curW, curH
  integer(kind=c_int) :: currPageIndex
  type(c_ptr) :: currPage, cptr, isurface
  character(len=100) :: tabTitle

  currPageIndex = gtk_notebook_get_current_page(self%notebook)
  currPage = gtk_notebook_get_nth_page(self%notebook, currPageIndex)
  if (.not. c_associated(currPage)) then
    call zoa_emit("PLTSIZE: no active plot tab", "red")
    return
  end if
  tabTitle = ''
  cptr = g_object_get_data(currPage, "tab-id"//c_null_char)
  if (c_associated(cptr)) call c_f_string(cptr, tabTitle)
  objIdx = self%getTabIdxByID(trim(tabTitle))
  if (objIdx == -1) then
    call zoa_emit("PLTSIZE: the active tab is not a plot", "red")
    return
  end if
  if (.not. allocated(self%tabInfo(objIdx)%tabObj)) then
    call zoa_emit("PLTSIZE: the active tab is not a plot", "red")
    return
  end if

  select type (t => self%tabInfo(objIdx)%tabObj)
  class is (zoaplottab)
    select case (mode)
    case ('SET')
      call t%setFixedSize(int(w, c_int), int(h, c_int))
    case ('AUTO')
      call t%setAutoSize()
    end select
    if (t%autoSize) then
      curW = gtk_widget_get_width(t%canvas)
      curH = gtk_widget_get_height(t%canvas)
      isurface = g_object_get_data(t%canvas, "backing-surface"//c_null_char)
      if (c_associated(isurface)) then
        curW = cairo_image_surface_get_width(isurface)
        curH = cairo_image_surface_get_height(isurface)
      end if
      call zoa_emit("PLTSIZE "//trim(int2str(curW))//" "//trim(int2str(curH))// &
      &             "  (automatic: follows the window)", "black")
    else
      call zoa_emit("PLTSIZE "//trim(int2str(int(gtk_drawing_area_get_content_width(t%canvas))))// &
      &             " "//trim(int2str(int(gtk_drawing_area_get_content_height(t%canvas))))// &
      &             "  (fixed)", "black")
    end if
  class default
    call zoa_emit("PLTSIZE: the active tab is not a plot", "red")
  end select
end subroutine sizeActivePlot

! Re-render a KDP-drawn tab (VIE) into a standalone image surface, the way its
! draw callback would paint the widget.  The caller owns the returned surface.
subroutine saveTabsToZin(self, unit)
  use iso_fortran_env, only: int32
  use mod_zin_io, only: zin_write_header, zin_write_str, ZIN_KIND_DATA, ZIN_KIND_REPLAY
  use gtk_sup, only: c_f_string_copy_alloc
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: unit
  integer :: i, n, recordKind
  type(gtktextiter), target :: iterStart, iterEnd
  type(c_ptr) :: buffer
  ! Deferred length: a dense PMA pupil map is a few hundred KB of table, so
  ! any fixed buffer silently cuts the restored Data tab off mid-number.
  character(len=:), allocatable :: dataText

  n = 0
  do i=1,self%tabNum
    if (allocated(self%tabInfo(i)%tabObj)) n = n + 1
  end do

  call zin_write_header(unit, n)

  do i=1,self%tabNum
    if (.not. allocated(self%tabInfo(i)%tabObj)) cycle

    recordKind = ZIN_KIND_REPLAY
    select type (t => self%tabInfo(i)%tabObj)
    class is (zoaplottab)
      if (t%hasMplt) recordKind = ZIN_KIND_DATA
    end select
    ! a MULTIPLOT page is restored by re-running its script (its subplots
    ! are whole multiplots, which the DATA record does not carry)
    if (self%tabInfo(i)%tabObj%ID_PLOTTYPE == ID_PLOTTYPE_MULTIPLOT) recordKind = ZIN_KIND_REPLAY
    ! (and a lens drawing: its pen commands are not in the DATA record)
    if (self%tabInfo(i)%tabObj%ID_PLOTTYPE == ID_PLOTTYPE_LENSDRAW) recordKind = ZIN_KIND_REPLAY

    write(unit) int(recordKind, int32)
    write(unit) int(self%tabInfo(i)%tabObj%ID_PLOTTYPE, int32)
    call zin_write_str(unit, trim(self%getTabTitle(i)))
    call zin_write_str(unit, trim(self%tabInfo(i)%tabObj%plotCommand))
    call self%tabInfo(i)%tabObj%psm%saveToBinary(unit)

    if (recordKind == ZIN_KIND_DATA) then
      dataText = ' '
      select type (t => self%tabInfo(i)%tabObj)
      class is (zoaplotdatatab)
        if (c_associated(t%textView)) then
          buffer = gtk_text_view_get_buffer(t%textView)
          if (c_associated(buffer)) then
            call gtk_text_buffer_get_start_iter(buffer, c_loc(iterStart))
            call gtk_text_buffer_get_end_iter(buffer, c_loc(iterEnd))
            call c_f_string_copy_alloc(gtk_text_buffer_get_text(buffer, &
            & c_loc(iterStart), c_loc(iterEnd), FALSE), dataText)
          end if
        end if
      end select
      ! len_trim, not trim: trim() on a several-hundred-KB deferred-length
      ! string is the same content, but keep the write itself cheap.
      call zin_write_str(unit, dataText(1:len_trim(dataText)))

      select type (t => self%tabInfo(i)%tabObj)
      class is (zoaplottab)
        call t%mplt%saveToBinary(unit)
      end select
    end if
  end do

end subroutine saveTabsToZin

! Reads the .zin companion file written by saveTabsToZin and recreates each
! tab. REPLAY records are recreated by re-running the plot command (the
! normal live-plot path rebuilds the tab); DATA records are recreated via
! restorePlotTab, which persists the deep-copied multiplot the same way a
! freshly-drawn plot does.
subroutine restoreTabsFromZin(self, unit)
  use iso_fortran_env, only: int32
  use mod_zin_io, only: zin_read_header, zin_read_str, zin_read_str_alloc, &
  &                     ZIN_KIND_DATA, ZIN_KIND_REPLAY
  use plot_setting_manager, only: zoaplot_setting_manager
  use zoa_output, only: zoa_emit
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: unit
  integer :: n, i, ios
  integer(int32) :: recordKind32, plotType32
  logical :: ok
  character(len=1040) :: title, plotCommand
  character(len=:), allocatable :: dataText
  type(zoaplot_setting_manager) :: psm
  type(multiplot) :: mplt

  call zin_read_header(unit, n, ok)
  if (.not. ok) return

  do i = 1, n
    read(unit, iostat=ios) recordKind32
    if (ios /= 0) then
      call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
      return
    end if
    read(unit, iostat=ios) plotType32
    if (ios /= 0) then
      call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
      return
    end if
    call zin_read_str(unit, title, ios)
    if (ios /= 0) then
      call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
      return
    end if
    call zin_read_str(unit, plotCommand, ios)
    if (ios /= 0) then
      call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
      return
    end if
    call psm%loadFromBinary(unit, ios)
    if (ios /= 0) then
      call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
      return
    end if

    if (int(recordKind32) == ZIN_KIND_REPLAY) then
      call PROCESKDP(trim(plotCommand))
    else if (int(recordKind32) == ZIN_KIND_DATA) then
      call zin_read_str_alloc(unit, dataText, ios)
      if (ios /= 0) then
        call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
        return
      end if
      call mplt%loadFromBinary(unit, ios)
      if (ios /= 0) then
        call zoa_emit("ZIN: zin file truncated/corrupt, stopping plot restore", "red")
        return
      end if
      call self%restorePlotTab(int(plotType32), trim(title), trim(plotCommand), psm, mplt, dataText)
      call mplt%clear()
    end if
  end do

end subroutine restoreTabsFromZin

! Composes addMultiPlotTab / updateInputCommand / updateGenericMultiPlotTab /
! finalize_with_psm / finalizeNewPlotTab in the same order initializeGoPlot +
! finalizeGoPlot_new use for a brand-new plot (see plot-functions.f90), then
! (for a DATA record) fills in the Data-tab text. psm%plotNum is restored
! verbatim from the file, so doesPlotExist_new/getLowestAvailablePlotNum
! naturally avoid P<n> collisions with the restored plot.
subroutine restorePlotTab(self, plotType, title, plotCommand, psm, mplt, dataText)
  use iso_c_binding, only: c_null_char, c_int
  use plot_setting_manager, only: zoaplot_setting_manager
  use gtk_sup, only: c_f_string_copy
  use gtk_draw_hl, only: hl_gtk_drawing_area_new
  implicit none
  class(zoatabManager) :: self
  integer, intent(in) :: plotType
  character(len=*), intent(in) :: title, plotCommand, dataText
  type(zoaplot_setting_manager) :: psm
  type(multiplot) :: mplt
  integer :: objIdx, w, h
  type(c_ptr) :: buffer

  ! A multiplot loaded from a .zin has no drawing area (c_null_ptr).  A new
  ! tab's canvas is also null until updateGenericMultiPlot adopts the
  ! multiplot's area (the "loose canvas" fallback every *_go routine relies
  ! on), and mp_draw dereferences that area's cairo context -- so give the
  ! restored multiplot a real hl_gtk drawing area first, exactly as a *_go
  ! does, at the size the plot was originally rendered at.
  w = mplt%width;  if (w <= 0) w = 1200
  h = mplt%height; if (h <= 0) h = 500
  mplt%area = hl_gtk_drawing_area_new(size=[w, h], has_alpha=FALSE)

  objIdx = self%addMultiPlotTab(plotType, trim(title)//c_null_char)
  call self%updateInputCommand(objIdx, plotCommand)
  call self%updateGenericMultiPlotTab(objIdx, mplt)
  call self%finalize_with_psm(objIdx, psm)
  call self%finalizeNewPlotTab(objIdx)

  if (len_trim(dataText) > 0) then
    select type (t => self%tabInfo(objIdx)%tabObj)
    class is (zoaplotdatatab)
      if (c_associated(t%textView)) then
        buffer = gtk_text_view_get_buffer(t%textView)
        if (c_associated(buffer)) then
          call gtk_text_buffer_set_text(buffer, trim(dataText)//c_null_char, -1_c_int)
        end if
      end if
    end select
  end if

end subroutine restorePlotTab


subroutine genSaveOutputText(self, fID)
  use type_utils, only: real2str, blankStr, int2str
  use strings
  use GLOBALS, only: zoaVersion
  class(zoatabManager) :: self
  integer :: fID
  integer :: ii, jj
  character(len=256) :: strOutLine
  character(len=1024) :: strFullCmd
  character(len=80) :: tokens(40)
  integer :: numTokens

  do ii=1,self%tabNum
    strFullCmd = self%tabInfo(ii)%tabObj%psm%generatePlotCommand()
    call parse(strFullCmd, ';', tokens, numTokens)
    do jj =1,numTokens
      write(fiD, *) trim(tokens(jj))
  end do 

  end do
end subroutine

end module
