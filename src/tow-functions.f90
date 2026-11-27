module tow_functions
    !use iso_c_binding, only:  c_null_char
    !use global_widgets, only: ioConfig
    !use handlers, only: zoatabMgr, ioConfig
    use handlers, only: zoatabMgr, ioConfig, c_null_char, ID_TOW_TAB, ID_TERMINAL_DEFAULT
    use plot_functions, only: zoaplot_setting_manager, getTabTextView, setPlotNum
    use type_utils, only: int2str, str2int
    implicit none
    
contains


subroutine initializeGoDataTab(psm,plot_code, plotName, replot, objIdx) 

    class(zoaplot_setting_manager) :: psm
    integer :: plot_code
    character(len=*) :: plotName

    character(len=1024) :: tabName, inputCmd
    integer :: pIdx
    integer, intent(out) :: objIdx
    logical, intent(out) :: replot


    pIdx = psm%plotNum
    inputCmd = trim(psm%generatePlotCommand())
    replot = .FALSE.
    if (pIdx /= -1 ) then
       replot = zoatabMgr%doesPlotExist_new(plot_code, objIdx, pIdx)
    end if


    !replot = zoatabMgr%doesPlotExist(ID_PLOTTYPE_ZERN_VS_FIELD, objIdx)
    if (replot) then
      call zoatabMgr%updateInputCommand(objIdx, inputCmd)
      call zoatabMgr%clearDataTab(objIdx)
     else
      ! A command that names a tab number that does not exist yet (a .zin
      ! REPLAY record, a session restore) keeps that number -- appending
      ! another one made "SEIDEL P1 P1"; otherwise take the lowest free one.
      if (psm%plotNum < 1) psm%plotNum = zoatabMgr%getLowestAvailablePlotNum(plot_code)
      call setPlotNum(psm%baseCmd, psm%plotNum)
      inputCmd = trim(psm%generatePlotCommand())
      tabName = plotName
      if  (psm%plotNum > 1) then
        tabName = trim(tabName)//" "//int2str(psm%plotNum)
      end if  
      
      objIdx = zoatabMgr%addDataTab(plot_code, &
      & trim(tabName)//c_null_char)
      call zoatabMgr%updateInputCommand(objIdx, inputCmd)
    end if


  end subroutine

  subroutine finalizeGoDataTab(psm, replot, objIdx)

    class(zoaplot_setting_manager) :: psm

    integer :: objIdx
    logical :: replot

    if(replot .EQV. .FALSE. ) then
      call zoaTabMgr%finalize_with_psm(objIdx, psm)
      call zoaTabMgr%finalizeNewPlotTab(objIdx)
    end if
    ! width to the longest line; a refresh scrolls back to where it was
    call zoaTabMgr%restoreDataTabScroll(objIdx)

  end subroutine

! At present, this will generate a zoadatatab, execute all of the commands in cmdTOW, and then redirect
! output to standard dialog
! eventually will look for special commands and generate settings for them
subroutine tow_go(psm, cmdTOW, optionOpen)
    use GLOBALS, only: HEADLESS_MODE

    class(zoaplot_setting_manager) :: psm
    character(len=*) :: cmdTOW
    ! true when the commands left an option (MTF, SPO ...) open: CODE V's
    ! TOW; MTF; ...; GO runs the option with that one GO
    interface
      logical function optionOpen()
      end function
    end interface

    integer :: objIdx
    logical :: replot

    ! headless there is no tab to send the output to (building one crashed
    ! in GTK): run the commands with their output where it normally goes
    if (HEADLESS_MODE) then
      CALL PROCESKDP(cmdTOW)
      if (optionOpen()) CALL PROCESKDP('GO')
      return
    end if

    call initializeGoDataTab(psm,ID_TOW_TAB, "Output Data", replot, objIdx)
    
    call ioConfig%setTextViewFromPtr(getTabTextView(objIdx))
    ! TODO:  This does not support mutiple windows.  Need to fix this after initial testing
    CALL PROCESKDP(cmdTOW)
    if (optionOpen()) CALL PROCESKDP('GO')
    call ioConfig%setTextView(ID_TERMINAL_DEFAULT)

    call finalizeGoDataTab(psm, replot, objIdx)


end subroutine

end module