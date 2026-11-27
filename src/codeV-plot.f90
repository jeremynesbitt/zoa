submodule (codeV_commands) mod_plot
implicit none
contains
    !## cmd:      PLO
    !## syntax:   PLO SUR | BAR
    !## category: Plot Settings
    !## desc:     PMA plot type: SUR = OPD surface map (default), BAR = bar chart
    !##           of the Fringe Zernike coefficients fitted to the wavefront.
    !##
    !## cmd:      ZFR
    !## syntax:   ZFR n
    !## category: Plot Settings
    !## desc:     PMA: number of Zernike terms shown in the BAR chart and Data
    !##           tab, 1-37 (default 37). The fit itself is always 37 terms.
    !##
    !## cmd:      AST
    !## syntax:   AST x
    !## category: Plot Settings
    !## desc:     FIE plot: field-curvature x-axis spans -x..+x (0 = autoscale).
    !##           The legacy astigmatism-table command is now ASTK.
    !##
    !## cmd:      DST
    !## syntax:   DST x
    !## category: Plot Settings
    !## desc:     FIE plot: distortion x-axis spans -x%..+x% (0 = autoscale).
    !##
    !## cmd:      NUMPTS
    !## syntax:   NUMPTS n
    !## category: Plot Settings
    !## desc:     Set the number of field samples for a vs-field plot.
    !##
    !## cmd:      ASTFLD
    !## syntax:   ASTFLD X | Y
    !## category: Plot Settings
    !## desc:     Select the field direction for the astigmatism plot.
    !##
    !## cmd:      TRAC
    !## syntax:   TRAC RECT | RAND | RING
    !## category: Plot Settings
    !## desc:     Set the spot-diagram ray-trace pattern for the active plot.
    !##
    !## cmd:      AIRY
    !## syntax:   AIRY ON | OFF
    !## category: Plot Settings
    !## desc:     Spot diagram: overlay the Airy disk on every field point.
    !##           Draws a black circle of radius 1.22*lambda*F/#, using the
    !##           working (image-space) F-number.  Off by default.  While it
    !##           is on the plot is scaled squarely so the disk is a circle.
    !##
    !## cmd:      NUMRINGS
    !## syntax:   NUMRINGS n
    !## category: Plot Settings
    !## desc:     Spot diagram: number of rings when the tracing method is
    !##           RING, 1-50 (default 20).  The pattern is evenly spaced radii
    !##           with six more rays on each successive ring.
    !##
    !## cmd:      RECTDENS
    !## syntax:   RECTDENS n
    !## category: Plot Settings
    !## desc:     Set the spot-diagram rectangular grid density for the active plot.
    !##
    !## cmd:      RSPH
    !## syntax:   RSPH [CHIEF | NOTILT | BEST]
    !## category: Plot Settings
    !## desc:     Reference sphere centre for wavefront calculations.
    !##           Inside a plot (e.g. PLTRMS) it sets that plot's own
    !##           Reference setting, applied only while the plot computes.
    !##           At the top level it sets the global default, as the legacy
    !##           KDP command did.  With no qualifier it reports the current
    !##           global setting.
    !##
    ! RSPH is context-aware: within a plot loop it is a per-plot setting (the
    ! plot brackets REFLOC around its own calculation and restores it), and at
    ! the top level it sets the legacy global directly.  It is registered as a
    ! zoaCmd, so the front door reaches this handler before the legacy
    ! NAMES/CMDER route -- the global branch below replicates what
    ! WAVSPOT4's RSPH did, rather than trying to feed the legacy parse globals.
    module procedure setReferenceSphere

        use strings, only: parse
        use DATLEN, only: REFLOC
        use DATSPD, only: DLLX, DLLY, DLLZ
        use plot_setting_manager, only: SETTING_RSPH

        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, newRefLoc
        logical :: found

        call parse(trim(iptStr), ' ', tokens, numTokens)

        ! Bare RSPH, or the legacy query form "RSPH ?": report the current
        ! global setting, with the reference-sphere displacements the legacy
        ! command showed for the non-chief cases.
        if (numTokens < 2 .or. trim(tokens(2)) == '?') then
            select case (REFLOC)
            case (3)
                call zoa_emit("Reference sphere centre removes tilt (NOTILT)", "black")
                call zoa_emit("  X displacement = "//trim(real2str(DLLX)), "black")
                call zoa_emit("  Y displacement = "//trim(real2str(DLLY)), "black")
            case (4)
                call zoa_emit("Reference sphere centre removes tilt and focus (BEST)", "black")
                call zoa_emit("  X displacement = "//trim(real2str(DLLX)), "black")
                call zoa_emit("  Y displacement = "//trim(real2str(DLLY)), "black")
                call zoa_emit("  Z displacement = "//trim(real2str(DLLZ)), "black")
            case default
                call zoa_emit("Reference sphere centre lies on the chief ray (CHIEF)", "black")
            end select
            return
        end if

        ! Inside a plot: hand it to the active plot's setting manager.
        if (cmd_loop /= 0) then
            call curr_psm%applySettingCommand(trim(tokens(1)), trim(tokens(2)), found)
            if (found) return
            ! Plot has no Reference setting -- fall through and treat it as the
            ! global command, so RSPH still does something predictable.
        end if

        newRefLoc = -1
        select case (trim(tokens(2)))
        case ('CHIEF')
            newRefLoc = 1
        case ('NOTILT')
            newRefLoc = 3
        case ('BEST')
            newRefLoc = 4
        end select

        if (newRefLoc < 0) then
            call zoa_emit("RSPH takes CHIEF, NOTILT or BEST", "red")
            return
        end if

        REFLOC = newRefLoc
        DLLX = 0.0D0
        DLLY = 0.0D0
        DLLZ = 0.0D0

        select case (newRefLoc)
        case (3)
            call zoa_emit("Reference sphere centre will remove tilt", "black")
        case (4)
            call zoa_emit("Reference sphere centre will remove tilt and focus", "black")
        case default
            call zoa_emit("Reference sphere centre will lie on the chief ray", "black")
        end select

    end procedure

    ! Plots follow their window by default: the plot is re-rendered at the
    ! largest size with its own aspect ratio that fits the tab.  PLTSIZE w h
    ! fixes the active plot's size in pixels instead; PLTSIZE AUTO returns it
    ! to following the window; PLTSIZE (or PLTSIZE ?) reports it.
    !## cmd:      PLTSIZE
    !## syntax:   PLTSIZE [w h | AUTO | ?]
    !## category: Plotting
    !## desc:     Set the active plot's size in pixels, or make it follow the window (AUTO).
    !##           GUI only.
    !##
    module procedure execPLTSIZE
        use zoa_ui_callbacks, only: notify_plot_size
        use command_utils, only: isInputNumber
        use type_utils, only: str2real8
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens, w, h
        real(kind=8) :: rw, rh

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 1 .or. (numTokens == 2 .and. trim(tokens(2)) == '?')) then
            call notify_plot_size('?', 0, 0)
        else if (numTokens == 2 .and. trim(tokens(2)) == 'AUTO') then
            call notify_plot_size('AUTO', 0, 0)
        else if (numTokens == 3 .and. isInputNumber(tokens(2)) .and. isInputNumber(tokens(3))) then
            rw = str2real8(trim(tokens(2)))
            rh = str2real8(trim(tokens(3)))
            if (rw /= anint(rw) .or. rh /= anint(rh) .or. rw < 50 .or. rh < 50 .or. &
                rw > 10000 .or. rh > 10000) then
                call zoa_emit("Error! PLTSIZE takes whole numbers of pixels from 50 to 10000", "red")
                return
            end if
            w = nint(rw)
            h = nint(rh)
            call notify_plot_size('SET', w, h)
        else
            call zoa_emit("Error! Expecting 'PLTSIZE w h', 'PLTSIZE AUTO' or 'PLTSIZE ?'", "red")
        end if
    end procedure execPLTSIZE

    !## cmd:      EXPORTPNG
    !## syntax:   EXPORTPNG file.png
    !## category: Plotting
    !## desc:     Write the plot on the active tab to a PNG, straight from the
    !##           surface it is drawn on -- i.e. exactly what is on screen, at
    !##           the size the window is using.  GUI only.
    !##
    module procedure execExportPng

        use zoa_ui_callbacks, only: notify_export_png

        implicit none

        character(len=1024) :: raw
        integer :: iSpace

        ! Use the ORIGINAL-case form: the front door case-folds the command it
        ! hands handlers, which would turn /tmp/all.png into /TMP/ALL.PNG.
        raw = trim(adjustl(currentCommandRaw))
        iSpace = index(trim(raw), ' ')

        ! Everything after the keyword is the path, taken whole rather than
        ! tokenized -- a chooser on macOS readily hands back a directory with
        ! a space in it ("Mobile Documents"), which splitting would reject.
        if (iSpace == 0) then
            call zoa_emit("Error! Expecting 'EXPORTPNG file.png'", "red")
            return
        end if

        if (len_trim(raw(iSpace+1:)) == 0) then
            call zoa_emit("Error! Expecting 'EXPORTPNG file.png'", "red")
            return
        end if

        call notify_export_png(trim(adjustl(raw(iSpace+1:))))

    end procedure

    ! Generic handler for plot settings whose keyword needs no bespoke logic.
    ! The active plot's setting manager already knows which setting owns the
    ! keyword, so one handler serves them all -- register any new setting
    ! keyword here rather than writing another near-identical routine.
    module procedure setPlotSettingGeneric

        use strings, only: parse

        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: found

        call parse(trim(iptStr), ' ', tokens, numTokens)

        ! CODE V's FIE AST/DST CHR x: the value is taken; the curves are
        ! still for the reference wavelength (said so, not silently dropped)
        if (numTokens == 3 .and. trim(tokens(2)) == 'CHR') then
            call zoa_emit(trim(tokens(1))//" CHR: curves for all wavelengths are not available yet; "// &
            &             "reference wavelength only", "red")
            tokens(2) = tokens(3)
            numTokens = 2
        end if
        if (numTokens == 2) then
            call curr_psm%applySettingCommand(trim(tokens(1)), trim(tokens(2)), found)
            if (.not. found) then
                call zoa_emit(trim(tokens(1))//" is not a setting of the active plot", "red")
            end if
        else
            call zoa_emit("Error:  expected "//trim(tokens(1))//" value", "red")
        end if

    end procedure

    !## cmd:      SETFLD
    !## syntax:   SETFLD n
    !## category: Plot Settings
    !## desc:     Set the field point for the active plot (MTF, PSF, OPD).
    !##
    ! addFieldSetting (plot-setting-manager) has always emitted "SETFLD n" into
    ! the plot command, but no command was ever registered for it: every replot
    ! of an MTF/PSF/OPD plot answered "INVALID CMD LEVEL COMMAND", and changing
    ! the field point in those plots' settings did nothing.
    module procedure setPlotFieldPoint

        use command_utils, only: isInputNumber
        use plot_setting_manager, only: SETTING_FIELD
        use global_widgets, only: sysConfig

        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, fld
        logical :: found

        call parse(trim(iptStr), ' ', tokens, numTokens)

        if (numTokens == 2) then
            if (isInputNumber(tokens(2))) then
                fld = str2int(trim(tokens(2)))
                ! ALL is a legitimate value that deliberately sits outside the
                ! field range, so it must not be clamped -- doing so turned
                ! "show every field" into "show the last field".  Everything
                ! else is clamped to the current lens, because a stored command
                ! (replot, or a restored .zin) can name a field it no longer has.
                if (fld /= ID_SETTING_FIELD_ALL) then
                    if (fld < 1) fld = 1
                    if (fld > sysConfig%numFields) fld = sysConfig%numFields
                end if
                call curr_psm%updateSetting(SETTING_FIELD, fld)
            else
                ! Non-numeric, e.g. "SETFLD ALL": let the setting manager match
                ! it against the dropdown's options.  This used to fall through
                ! and do nothing, so ALL worked only while the setting still
                ! held its initial value.
                call curr_psm%applySettingCommand('SETFLD', trim(tokens(2)), found)
                if (.not. found) call zoa_emit("SETFLD: "//trim(tokens(2))// &
                & " is not a field option", "red")
            end if
        end if

    end procedure

    !## cmd:      SETWV
    !## syntax:   SETWV n
    !## category: Plot Settings
    !## desc:     Set the wavelength index for the active plot.
    !##
    module procedure setPlotWavelength
        
        use command_utils, only: isInputNumber

        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens) 
       
        ! a number (the dropdowns send their id, e.g. "2.0") or ALL
        if (numTokens  == 2) then
            if (isInputNumber(tokens(2))) then
                call curr_psm%updateWavelengthSetting(nint(str2real8(trim(tokens(2)))))
            else if (trim(tokens(2)) == 'ALL') then
                call curr_psm%updateWavelengthSetting(ID_SETTING_WAVELENGTH_ALL)
            end if
        end if
        
    end procedure

    !## cmd:      SETDENS
    !## syntax:   SETDENS n
    !## category: Plot Settings
    !## desc:     Set the sampling density for the active plot.
    !##
    module procedure setPlotDensity
        
        use command_utils, only: isInputNumber
     
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: found

        call parse(trim(iptStr), ' ', tokens, numTokens) 
       
        if (numTokens  == 2) then
            if (isInputNumber(tokens(2))) then
                call curr_psm%updateDensitySetting(str2int(tokens(2)))
            else
                ! Option text, e.g. "SETDENS 64x64" -- the density dropdown's
                ! own labels, so a stored/typed command in either form works.
                call curr_psm%applySettingCommand('SETDENS', trim(tokens(2)), found)
                if (.not. found) call zoa_emit("SETDENS: "//trim(tokens(2))// &
                & " is not a density option", "red")
            end if
        end if
        
    end procedure  
    !## cmd:      SETZERNC
    !## syntax:   SETZERNC 5..9 | 9,16,25
    !## category: Plot Settings
    !## desc:     Set which Zernike terms the Zernike plot shows (range or list).
    !##
    module procedure setPlotZernikeCoefficients
        
        use command_utils, only: isInputNumber

        implicit none


        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)

        !TODO:  Add error checking (min and max wavelength within range)
        if (numTokens  == 2) then
            if (.NOT.isInputNumber(tokens(2))) then
                call curr_psm%updateZernikeSetting(trim(tokens(2)))
            end if
        end if
        
    end procedure 

    !## cmd:      ZRNFLD
    !## syntax:   ZRNFLD ; [SETZERNC ...] ; GO
    !## category: Plotting
    !## desc:     Zernike-coefficient-vs-field plot.
    !##
    module procedure ZRNFLD
        !use ui_spot, only: spot_struct_settings, spot_settings
       ! use mod_plotopticalsystem

        implicit none
        type(zoaplot_setting_manager) :: psm

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: plotExists

        call parse(trim(iptStr), ' ', tokens, numTokens) 

        call psm%initialize(trim(iptStr))
        cmd_loop = ZERN_LOOP

        if (numTokens  == 2) then
            plotExists = checkForExistingPlot(tokens(1:2), psm, ID_PLOTTYPE_ZERN_VS_FIELD)
            ! If plotExiss then curr_psm is sst so we are good.  Seems like a bad design
            ! here but don't have a better soultion right now
           if (plotExists) return
        end if

        ! Set up settings
        call psm%addWavelengthSetting()
        ! Field points across the sweep (NUMPTS) and the pupil grid handed to
        ! CAPFN (SETDENS).  These used to be conflated: one "Density" setting
        ! was read as the field count while CAPFN ran bare and silently
        ! inherited whatever grid the previous CAPFN caller (eg PMA at 64) had
        ! left in KDP's CAPDEF global.
        call psm%addNumPointsSetting(10, 8, 21)
        call psm%addDensitySetting(32, 16, 512)
        call psm%addZernikeSetting("5..9")

        curr_psm = psm


    end procedure 


    ! psuedocode for checking plot input
    ! if user entered PX
    !    check if PX plot exists already
    !    if no, create new psm
    ! if user did not enter PX
    !   create new default settings
    ! in all cases update cmd_loop to plot loop

    module procedure execVIE
        !use ui_spot, only: spot_struct_settings, spot_settings
       ! use mod_plotopticalsystem

        implicit none
        type(zoaplot_setting_manager) :: psm

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: plotExists

        call parse(trim(iptStr), ' ', tokens, numTokens) 

        call psm%initialize(trim(iptStr))
        cmd_loop = VIE_LOOP

        !call LogTermFOR("About ot check VIE for existing plot")
        if (numTokens  == 2) then
            plotExists = checkForExistingPlot(tokens(1:2), psm, ID_PLOTTYPE_LENSDRAW)
            !ßcall LogTermFOR("VIE plot exists is "//bool2str(plotExists))
            ! If plotExiss then curr_psm is sst so we are good.  Seems like a bad design
            ! here but don't have a better soultion right now
           if (plotExists) return
        end if
        call psm%addLensDrawSettings()
        ! Set up settings
        !call psm%addWavelengthSetting()
        !call psm%addDensitySetting(10, 8, 21)
        curr_psm = psm
    end procedure  

    !## cmd:      PLTRMS
    !## syntax:   PLTRMS
    !## category: Plotting
    !## desc:     RMS wavefront/spot vs field plot.
    !##
    module procedure execRMSPlot
        implicit none

        logical :: boolResult
        type(zoaplot_setting_manager) :: psm


        call psm%initialize(trim(iptStr))
        !call psm%addDensitySetting(64,8,128)
        !1call psm%addFieldSetting()
        call psm%addRMSFieldSettings()

        boolResult = initiatePlotLoop(iptStr, ID_PLOTTYPE_RMSFIELD, psm)
        if(boolResult .EQV. .FALSE.) then
            call zoa_emit("Error in input. Should be either RIM or RIM PX, where X is plot num", "red")
        end if

    end procedure    

    !## cmd:      PLOTTHO
    !## syntax:   PLOTTHO
    !## category: Plotting
    !## desc:     Third-order (Seidel) aberration bar chart.
    !##
    module procedure execSeidelBarChart
        implicit none
        logical :: boolResult
        type(zoaplot_setting_manager) :: psm


        call psm%initialize(trim(iptStr))
        !call psm%addDensitySetting(64,8,128)
        !1call psm%addFieldSetting()
        call psm%addWavelengthSetting()

        boolResult = initiatePlotLoop(iptStr, ID_PLOTTYPE_SEIDEL, psm)
        if(boolResult .EQV. .FALSE.) then
            call zoa_emit("Error in input. Should be either RIM or RIM PX, where X is plot num", "red")
        end if

    end procedure    

    !## cmd:      SEIDEL
    !## syntax:   SEIDEL ; [SUNIT LENS|WAVES] ; GO
    !## category: Analysis
    !## desc:     Seidel aberration tables (OpticStudio's Seidel Coefficients):
    !##           Seidel S1-S5, CL, CT and wavefront W040..W220T coefficients
    !##           (in lens units, or waves with SUNIT WAVES), transverse and
    !##           longitudinal coefficients and the Petzval radius, by surface
    !##           with the sum last.  Opens a data tab that updates with the lens.
    !##
    module procedure execSeidelTable
        implicit none
        logical :: boolResult
        type(zoaplot_setting_manager) :: psm

        call psm%initialize(trim(iptStr))
        call psm%addSeidelUnitsSetting()
        boolResult = initiatePlotLoop(iptStr, ID_SEIDEL_TAB, psm)
        if (boolResult .EQV. .FALSE.) then
            call zoa_emit("Error in input. Should be either SEIDEL or SEIDEL PX, where X is the tab number", "red")
        end if
    end procedure

    !## cmd:      SINRAYTRA
    !## syntax:   SINRAYTRA ; [HX x] [HY y] [PX x] [PY y] [SETWV n] [COO DIR|TAN] ; GO
    !## category: Analysis
    !## desc:     Single ray trace (OpticStudio's): one real ray and the matching
    !##           paraxial ray at normalized field (HX, HY) and pupil (PX, PY)
    !##           and wavelength n, surface by surface in local coordinates, with
    !##           direction cosines (COO DIR, as PRLMN) or slope tangents (COO TAN,
    !##           as PRREF).  Opens a data tab that updates with the lens.
    !##           Defaults HX 0 HY 1 PX 0 PY 1, reference wavelength, DIR.
    !##
    module procedure execSinRayTra
        implicit none
        logical :: boolResult
        type(zoaplot_setting_manager) :: psm

        call psm%initialize(trim(iptStr))
        call psm%addSinRayTraSettings()
        boolResult = initiatePlotLoop(iptStr, ID_SINRAYTRA_TAB, psm)
        if (boolResult .EQV. .FALSE.) then
            call zoa_emit("Error in input. Should be either SINRAYTRA or SINRAYTRA PX, where X is the tab number", "red")
        end if
    end procedure

    ! The SINRAYTRA options (claimed by the dispatcher only inside SINRAYTRA).
    ! The settings panel sends the coordinates combo as its id (COO 1|2).
    module procedure srtSetOption
        use strings, only: parse
        use command_utils, only: isInputNumber
        use plot_setting_manager, only: SETTING_SRT_HX, SETTING_SRT_HY, SETTING_SRT_PX, &
            SETTING_SRT_PY, SETTING_SRT_COO
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens, code, n
        real(kind=real64) :: v

        call parse(trim(iptStr), ' ', tokens, numTokens)
        select case (trim(tokens(1)))
        case ('COO')
            n = 0
            if (numTokens == 2) then
                select case (trim(tokens(2)))
                case ('DIR'); n = 1
                case ('TAN'); n = 2
                case default
                    ! the settings combo sends its id as a real ("1.000000")
                    if (isInputNumber(trim(tokens(2)))) then
                        n = nint(str2real8(trim(tokens(2))))
                        if (n /= 1 .and. n /= 2) n = 0
                    end if
                end select
            end if
            if (n == 0) then
                call zoa_emit("Error:  SINRAYTRA: expected COO DIR|TAN", "red"); return
            end if
            call curr_psm%updateSetting(SETTING_SRT_COO, n)
        case default
            if (numTokens /= 2) then
                call zoa_emit("Error:  SINRAYTRA: expected "//trim(tokens(1))//" value", "red"); return
            end if
            if (.not. isInputNumber(trim(tokens(2)))) then
                call zoa_emit("Error:  SINRAYTRA: bad value "//trim(tokens(2)), "red"); return
            end if
            v = str2real8(trim(tokens(2)))
            if (abs(v) > 1.0_real64) then
                call zoa_emit("Error:  SINRAYTRA: "//trim(tokens(1))//" is normalized, -1..1", "red"); return
            end if
            select case (trim(tokens(1)))
            case ('HX'); code = SETTING_SRT_HX
            case ('HY'); code = SETTING_SRT_HY
            case ('PX'); code = SETTING_SRT_PX
            case default; code = SETTING_SRT_PY
            end select
            call curr_psm%updateSetting(code, trim(tokens(2)))
        end select
    end procedure

    !## cmd:      SUNIT
    !## syntax:   SUNIT LENS|WAVES
    !## category: Plot Settings
    !## desc:     Units of the SEIDEL Seidel and wavefront tables: lens units or
    !##           waves at the reference wavelength.
    !##
    module procedure setSeidelUnits
        use strings, only: parse
        use command_utils, only: isInputNumber
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens, id
        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (cmd_loop /= ID_SEIDEL_TAB) then
            call zoa_emit("SUNIT is a SEIDEL setting (SEIDEL ; SUNIT WAVES ; GO)", "red")
            return
        end if
        id = -1
        if (numTokens >= 2) then
            select case (trim(tokens(2)))
            case ('LENS', 'L');  id = ID_SEIDEL_UNITS_LENS
            case ('WAVES', 'WAVE', 'W'); id = ID_SEIDEL_UNITS_WAVES
            case default
                ! the settings combo sends the setting ID
                if (isInputNumber(trim(tokens(2)))) then
                    if (nint(str2real8(trim(tokens(2)))) == ID_SEIDEL_UNITS_LENS) id = ID_SEIDEL_UNITS_LENS
                    if (nint(str2real8(trim(tokens(2)))) == ID_SEIDEL_UNITS_WAVES) id = ID_SEIDEL_UNITS_WAVES
                end if
            end select
        end if
        if (id < 0) then
            call zoa_emit("SUNIT: usage: SUNIT LENS|WAVES", "red")
            return
        end if
        call curr_psm%updateSetting(ID_SEIDEL_UNITS, id)
    end procedure

    !## cmd:      PSF
    !## syntax:   PSF
    !## category: Plotting
    !## desc:     Point-spread-function plot.
    !##
    module procedure execPSF
        implicit none
        logical :: boolResult
        type(zoaplot_setting_manager) :: psm


        call psm%initialize(trim(iptStr))
        ! CAPFN pupil grid: KDP needs NRD >= 16 (it reset a smaller one to
        ! 16 without saying so)
        call psm%addDensitySetting(64,16,128)
        call psm%addFieldSetting()
        call psm%addWavelengthSetting()

        boolResult = initiatePlotLoop(iptStr, ID_PLOTTYPE_PSF, psm)
        if(boolResult .EQV. .FALSE.) then
            call zoa_emit("Error in input. Should be either RIM or RIM PX, where X is plot num", "red")
        end if

    end procedure       
    
    !## cmd:      MTF
    !## syntax:   MTF [FRQ | THF] [Pn]
    !## category: Plotting
    !## desc:     Modulation-transfer-function plot: vs frequency at focus FFO (FRQ, the default), or at one frequency (FRE) through the focus positions FFO/IFO/NFO (THF).
    !##
    module procedure execMTF
        use strings, only: parse
        use plot_functions, only: isPlotNumToken
        use plot_setting_manager, only: SETTING_MTF_FRE
        implicit none
        type(zoaplot_setting_manager) :: psm
        real :: maxFreq, fre
        character(len=80) :: tokens(40), pTok
        integer :: numTokens, k, plotCode
        logical :: thf

        ! MTF [FRQ | THF] [Pn].  THF tabs are their own plot type, so their
        ! numbers P1, P2 ... are separate from the frequency plots'.
        call parse(trim(iptStr), ' ', tokens, numTokens)
        thf = .false.
        pTok = ''
        do k = 2, numTokens
            select case (trim(tokens(k)))
            case ('FRQ'); thf = .false.
            case ('THF'); thf = .true.
            case default
                if (isPlotNumToken(trim(tokens(k)))) then
                    pTok = tokens(k)
                else
                    call zoa_emit("Error:  MTF: expected MTF [FRQ|THF], not "//trim(tokens(k)), "red")
                    return
                end if
            end select
        end do
        plotCode = ID_PLOTTYPE_MTF
        if (thf) plotCode = ID_PLOTTYPE_MTF_THF

        call psm%initialize(trim(iptStr))
        cmd_loop = plotCode
        if (len_trim(pTok) > 0) then
            if (checkForExistingPlot([character(len=80) :: tokens(1), pTok], psm, plotCode)) return
        end if

        ! The pupil grid of the CAPFN that DOTF autocorrelates (64 x 64 by
        ! default; 16 x 16 is too coarse for the MTF).
        call psm%addPowerOfTwoImageSetting(64,16,128)

        ! No wavelength setting: the MTF is polychromatic (DOTF weights every
        ! wavelength), like CODE V's default.  SETFLD ALL: every field on one
        ! plot (field 1 stays the default).
        call psm%addFieldSetting(allowAll=.true., defaultField=1)
        maxFreq = getDefaultMaxFrequency()
        if (thf) then
            ! FRE: the frequency charted through focus.  Default a quarter of
            ! the cutoff, rounded (CODE V's IFR default is too low to show
            ! the focus dependence).
            fre = real(max(1, nint(maxFreq/4.0)))
            call psm%addGenericSetting(SETTING_MTF_FRE, 'Frequency [lp]', fre, &
            & 0.0, 100000.0, 'FRE', 'FRE '//trim(real2str(fre)), UITYPE_SPINBUTTON)
        else
            call psm%addGenericSetting(SETTING_MAX_FREQUENCY, 'Maximum Frequency [lp]', maxFreq, &
            & 0.0, 100000.0, 'MFR', 'MFR '//trim(real2str(maxFreq)), UITYPE_SPINBUTTON)
            call psm%addGenericSetting(SETTING_FREQUENCY_INTERVAL, 'Frequency Interval [lp]', maxFreq/100.0, &
            & 0.0, 100000.0, 'IFR', 'IFR '//trim(real2str(maxFreq/100.0)), UITYPE_SPINBUTTON)
        end if
        curr_psm = psm

    end procedure

end submodule