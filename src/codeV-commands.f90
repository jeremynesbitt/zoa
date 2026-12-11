! THis module contains Code V style commands and translates them to KDP style commands
! TODO:
! Convert all subs here to new implemenation that accepts string input and zoa_cmd
! Add useful things to zoa_cmd.  Some ideas
! An identifier to describe the type of command (or commands) it is.  FOr example,
! a lens update command or a plot command or a command that updates a plot
! Or adding a description for help that explains the command
! or an identifier that explains the type of command it is for error checking (eg 
! command should be of format CMD Sk ACTION)
! Other items
! Should redirect output from UI to somewhere else (fake element) when calling KDP cmds
! from codeV cmds.  For example, if the user enters in THI SO 125, in the ui will see
! U L; CHO 0; TH 125; EOS.  While this is helpful for developers, not so for regular users
! So add some logic that if not in debug mode, in exec codeV cmd, start by redirect output to 
! fake textView, print code v cmd, then when done redirect output to window

module codeV_commands
    use iso_c_binding, only: c_ptr
    use cmd_loop_state, only: cmd_loop
    use zoa_ui
    use iso_fortran_env, only: real64
    use plot_setting_manager, only: zoaplot_setting_manager
    use type_utils
    use zoa_output, only: zoa_emit
    use strings
    use globals
    
    implicit none
    interface
    module subroutine execSUR(iptStr)
    character(len=*) :: iptStr
    end subroutine execSUR
    module subroutine setPlotWavelength(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotWavelength
   module subroutine setPlotFieldPoint(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotFieldPoint
   module subroutine setPlotSettingGeneric(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotSettingGeneric
   module subroutine setReferenceSphere(iptStr)
   character(len=*) :: iptStr
   end subroutine setReferenceSphere
   module subroutine execExportPng(iptStr)
   character(len=*) :: iptStr
   end subroutine execExportPng
   module subroutine execPLTSIZE(iptStr)
   character(len=*) :: iptStr
   end subroutine execPLTSIZE
   module subroutine execSYSDATA(iptStr)
   character(len=*) :: iptStr
   end subroutine execSYSDATA
   module subroutine execDDR(iptStr)
   character(len=*) :: iptStr
   end subroutine execDDR
   module subroutine execTRACECMP(iptStr)
   character(len=*) :: iptStr
   end subroutine execTRACECMP
   module subroutine execENGINETEST(iptStr)
   character(len=*) :: iptStr
   end subroutine execENGINETEST
   module subroutine execRAYENGINE(iptStr)
   character(len=*) :: iptStr
   end subroutine execRAYENGINE

   module subroutine execTHREADS(iptStr)
    character(len=*) :: iptStr
   end subroutine execTHREADS
   module subroutine execSEARCHPATH(iptStr)
    character(len=*) :: iptStr
   end subroutine execSEARCHPATH
   module subroutine setFNO(iptStr)
    character(len=*) :: iptStr
   end subroutine setFNO
   module subroutine setNAO(iptStr)
    character(len=*) :: iptStr
   end subroutine setNAO
   module subroutine setFLOAT(iptStr)
    character(len=*) :: iptStr
   end subroutine setFLOAT
   module subroutine setPlotDensity(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotDensity
   module subroutine setPlotZernikeCoefficients(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotZernikeCoefficients
   module subroutine ZRNFLD(iptStr)
   character(len=*) :: iptStr
   end subroutine ZRNFLD
   module subroutine execZRN(iptStr)
   character(len=*) :: iptStr
   end subroutine execZRN
   !## cmd:      VIE
   !## syntax:   VIE ; [settings] ; GO
   !## category: Plotting
   !## desc:     Draw the lens layout (2D/3D system view).
   !##
   module subroutine execVie(iptStr)
   character(len=*) :: iptStr
   end subroutine execVie
   module subroutine execRMSPlot(iptStr)
   character(len=*) :: iptStr
   end subroutine execRMSPlot
   module subroutine execSeidelBarChart(iptStr)
   character(len=*) :: iptStr
   end subroutine execSeidelBarChart
   module function adjustImageFocus(x) result(f)
   double precision, intent(in) :: x
   double precision :: f
   end function adjustImageFocus
   module subroutine findBestFocus(iptStr)
   character(len=*) :: iptStr
   end subroutine findBestFocus
   module subroutine execFAN(iptStr)
   character(len=*) :: iptStr
   end subroutine execFAN
   module function checkForExistingPlot(tokens, psm, plot_code) result(plotExists)
   character(len=*), dimension(:) :: tokens
   type(zoaplot_setting_manager), intent(inout) :: psm
   integer, intent(in) :: plot_code
   logical :: plotExists
   end function checkForExistingPlot
   module function initiatePlotLoop(iptStr, plot_code, psm) result(boolResult)
   character(len=*) :: iptStr
   integer :: plot_code
   type(zoaplot_setting_manager) :: psm
   logical :: boolResult
   end function initiatePlotLoop
   module subroutine setPlotScale(iptStr)
   character(len=*) :: iptStr
   end subroutine setPlotScale
   module subroutine updateMaxFrequency(iptStr)
   character(len=*) :: iptStr
   end subroutine updateMaxFrequency
   module subroutine updateFrequencyInterval(iptStr)
   character(len=*) :: iptStr
   end subroutine updateFrequencyInterval
   module subroutine execRayAberrationPlot(iptStr)
   character(len=*) :: iptStr
   end subroutine execRayAberrationPlot
   module subroutine execPMAPlot(iptStr)
   character(len=*) :: iptStr
   end subroutine execPMAPlot
   module subroutine execAstigFieldCurvDistPlot(iptStr)
   character(len=*) :: iptStr
   end subroutine execAstigFieldCurvDistPlot
   module subroutine execTOW(iptStr)
   character(len=*) :: iptStr
   end subroutine execTOW
   module subroutine execAUT(iptStr)
   character(len=*) :: iptStr
   end subroutine execAUT
   module subroutine execTAR(iptStr)
   character(len=*) :: iptStr
   end subroutine execTAR
   module subroutine execSPO(iptStr)
   character(len=*) :: iptStr
   end subroutine execSPO
   module subroutine execSPO_old(iptStr)
   character(len=*) :: iptStr
   end subroutine execSPO_old
   module subroutine execCIR(iptStr)
   character(len=*) :: iptStr
   end subroutine execCIR
   module subroutine execSTO(iptStr)
   character(len=*) :: iptStr
   end subroutine execSTO
   module subroutine execRestore(iptStr)
   character(len=*) :: iptStr
   end subroutine execRestore
   module subroutine exportLensToCodeV(iptStr)
   character(len=*) :: iptStr
   end subroutine exportLensToCodeV
   module subroutine exportLensToZemax(iptStr)
   character(len=*) :: iptStr
   end subroutine exportLensToZemax
   module subroutine execSAV(iptStr)
   character(len=*) :: iptStr
   end subroutine execSAV
   ! Reusable lens-save entry point (also the future timed-autosave hook):
   ! writes the .zoa lens text and notifies the GUI to save the companion
   ! .zin plot file. Keep this free of any command-line parsing.
   module subroutine saveLensSystem(fName, dirName, overwrite, quiet)
    character(len=*), intent(in) :: fName
    character(len=*), intent(in), optional :: dirName
    logical, intent(in), optional :: overwrite
    logical, intent(in), optional :: quiet
   end subroutine saveLensSystem
   module subroutine execSaveSessionToFile(iptStr)
   character(len=*) :: iptStr
   end subroutine execSaveSessionToFile
   module subroutine execSetWavelengthIndex(iptStr)
   character(len=*) :: iptStr
   end subroutine execSetWavelengthIndex
   module subroutine execRMD(iptStr)
   character(len=*) :: iptStr
   end subroutine execRMD
   module subroutine execSetCodeVCmd()
   end subroutine execSetCodeVCmd
   module subroutine setMagSolve(iptStr)
   character(len=*) :: iptStr
   end subroutine setMagSolve
   module subroutine deleteStuff(iptStr)
   character(len=*) :: iptStr
   end subroutine deleteStuff
   module subroutine setEPD(iptStr)
    character(len=*) :: iptStr
   end subroutine setEPD
   module subroutine setParaxialImageSolve()
   end subroutine setParaxialImageSolve
   module function getSetGlassText(strInput) result(strOut)
   character(len=*) :: strInput
   character(len=1024) :: strOut
   end function getSetGlassText
   module subroutine applyGlassText(glassCmd)
   character(len=*) :: glassCmd
   end subroutine applyGlassText
   module subroutine updateVarCodes(iptStr)
   character(len=*) :: iptStr
   end subroutine updateVarCodes
   module subroutine updateConstraint(iptStr)
   character(len=*) :: iptStr
   end subroutine updateConstraint
   module subroutine execNBR(iptStr)
   character(len=*) :: iptStr
   end subroutine execNBR
   module subroutine execCLI(iptStr)
   character(len=*) :: iptStr
   end subroutine execCLI
   module subroutine execETH(iptStr)
   character(len=*) :: iptStr
   end subroutine execETH
   module subroutine updateGeneralConstraint(iptStr)
   character(len=*) :: iptStr
   end subroutine updateGeneralConstraint
   module subroutine insertSurf(iptStr)
   character(len=*) :: iptStr
   end subroutine insertSurf
   module subroutine setDim(iptStr)
   character(len=*) :: iptStr
   end subroutine setDim
   module subroutine newLens()
   end subroutine newLens
   module subroutine resetToNewLensTemplate()
   end subroutine resetToNewLensTemplate
   module subroutine setLensTitle(iptStr)
   character(len=*) :: iptStr
   end subroutine setLensTitle
   module subroutine processFileComment(iptStr)
   character(len=*) :: iptStr
   end subroutine processFileComment
   module subroutine setFieldWeights(iptStr)
   character(len=*) :: iptStr
   end subroutine setFieldWeights
   module subroutine setWavelengthWeights(iptStr)
   character(len=*) :: iptStr
   end subroutine setWavelengthWeights
   module subroutine setField(iptStr)
   character(len=*) :: iptStr
   end subroutine setField
   module subroutine setWavelength(iptStr)
   character(len=*) :: iptStr
   end subroutine setWavelength
   module subroutine setSurfaceCodeVStyle(iptStr)
   character(len=*) :: iptStr
   end subroutine setSurfaceCodeVStyle
   module subroutine scaleSystem(iptStr)
   character(len=*) :: iptStr
   end subroutine scaleSystem
   module function getDefaultMaxFrequency() result(maxFreq)
   real :: maxFreq
   end function getDefaultMaxFrequency
   module subroutine updateOptimImprovementGoal(iptStr)
   character(len=*) :: iptStr
   end subroutine updateOptimImprovementGoal
   module subroutine setErrorFunctionOption(iptStr)
    character(len=*) :: iptStr
   end subroutine setErrorFunctionOption
   module subroutine setOptimInteractive(iptStr)
    character(len=*) :: iptStr
   end subroutine setOptimInteractive
   module subroutine updateOptimCycles(iptStr)
   character(len=*) :: iptStr
   end subroutine updateOptimCycles
   module subroutine listVariables(iptStr)
   character(len=*) :: iptStr
   end subroutine listVariables
   module subroutine defineUserRay(iptStr)
   character(len=*) :: iptStr
   end subroutine defineUserRay
   module subroutine definePupilPoint(iptStr)
   character(len=*) :: iptStr
   end subroutine definePupilPoint
   module subroutine addAberrationTerms(iptStr)
   character(len=*) :: iptStr
   end subroutine addAberrationTerms
   module subroutine opdGridWizard(iptStr)
   character(len=*) :: iptStr
   end subroutine opdGridWizard
   module subroutine displayOperand(iptStr)
   character(len=*) :: iptStr
   end subroutine displayOperand
   module subroutine fieSetOption(iptStr)
   character(len=*) :: iptStr
   end subroutine fieSetOption
   module subroutine updateRMSPlotType(iptStr)
   character(len=*) :: iptStr
   end subroutine updateRMSPlotType
   module subroutine aut_ui(iptStr)
   character(len=*) :: iptStr
   end subroutine aut_ui
   module subroutine updateDatabase(iptStr)
   character(len=*) :: iptStr
   end subroutine updateDatabase
   module subroutine changeDatabase(iptStr)
   character(len=*) :: iptStr
   end subroutine changeDatabase
   module subroutine evaluateCmd(iptStr)
   character(len=*) :: iptStr
   end subroutine evaluateCmd
   module function evalFunc(iptStr, logResult, okOut) result(res)
   character(len=*) :: iptStr
   logical, optional :: logResult
   logical, optional, intent(out) :: okOut
   real(kind=long) :: res
   end function evalFunc
   module subroutine listConstraints(iptStr)
   character(len=*) :: iptStr
   end subroutine listConstraints
   module subroutine deleteConstraints(iptStr)
   character(len=*) :: iptStr
   end subroutine deleteConstraints
   module subroutine executeGo()
   end subroutine executeGo
   module subroutine setLens()
   end subroutine setLens
   module subroutine flipSurfaces(iptStr)
   character(len=*) :: iptStr
   end subroutine flipSurfaces
   module function getSymmetryPlane(surfs) result(midPoint)
   integer, dimension(:) :: surfs
   real :: midPoint
   end function getSymmetryPlane
   module function isInputSurfaceParameter(iptStr) result(boolResult)
   character(len=*) :: iptStr
   logical :: boolResult
   end function isInputSurfaceParameter
   module subroutine setPickup(param1, si, sj, scale, offset, param2)
   character(len=*) :: param1
   integer :: si, sj
   real(long) :: scale, offset
   character(len=*), optional :: param2
   end subroutine setPickup
   module subroutine parsePickupInput(iptStr)
   character(len=*) :: iptStr
   end subroutine parsePickupInput
   module subroutine processZoaFileInput(iptStr, printOnly)
   character(len=*) :: iptStr
   logical, optional :: printOnly
   end subroutine processZoaFileInput
   module subroutine printFile(iptStr)
   character(len=*) :: iptStr
   end subroutine printFile
   module subroutine getRayData(iptStr)
   character(len=*) :: iptStr
   end subroutine getRayData
   module subroutine setThickness(iptStr)
    character(len=*) :: iptStr
   end subroutine setThickness
   module subroutine setGlass(iptStr)
    character(len=*) :: iptStr
   end subroutine setGlass
   module subroutine setCurvature(iptStr)
    character(len=*) :: iptStr
   end subroutine setCurvature
   module subroutine setCurvatureX(iptStr)
    character(len=*) :: iptStr
   end subroutine setCurvatureX
   module subroutine setRadius(iptStr)
    character(len=*) :: iptStr
   end subroutine setRadius
   module subroutine execPSF(iptStr)
    character(len=*) :: iptStr
   end subroutine execPSF
   module subroutine execMTF(iptStr)
    character(len=*) :: iptStr
   end subroutine execMTF
   module subroutine execAsphere(iptStr)
    character(len=*) :: iptStr
   end subroutine execAsphere
   module subroutine execSphere(iptStr)
    character(len=*) :: iptStr
   end subroutine execSphere
   module subroutine execConic(iptStr)
    character(len=*) :: iptStr
   end subroutine execConic
   module subroutine execLensModule(iptStr)
    character(len=*) :: iptStr
   end subroutine execLensModule
   module subroutine execSeidelTable(iptStr)
    character(len=*) :: iptStr
   end subroutine execSeidelTable
   module subroutine execSinRayTra(iptStr)
    character(len=*) :: iptStr
   end subroutine execSinRayTra
   module subroutine srtSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine srtSetOption
   module subroutine setSeidelUnits(iptStr)
    character(len=*) :: iptStr
   end subroutine setSeidelUnits
   module subroutine updateAsphereTerms(iptStr)
    character(len=*) :: iptStr
   end subroutine updateAsphereTerms
   module subroutine updateConicConstant(iptStr)
    character(len=*) :: iptStr
   end subroutine updateConicConstant
   module subroutine updateSurfaceLabel(iptStr)
    character(len=*) :: iptStr
   end subroutine updateSurfaceLabel
   module subroutine execEDI(iptStr)
    character(len=*) :: iptStr
   end subroutine execEDI
   module subroutine setVignettingList(iptStr)
    character(len=*) :: iptStr
   end subroutine setVignettingList
   module subroutine execRECMACRO(iptStr)
    character(len=*) :: iptStr
   end subroutine execRECMACRO
   module subroutine execGENCON(iptStr)
    character(len=*) :: iptStr
   end subroutine execGENCON
   module subroutine execTERM(iptStr)
    character(len=*) :: iptStr
   end subroutine execTERM
   module subroutine execRESAUTO(iptStr)
    character(len=*) :: iptStr
   end subroutine execRESAUTO
   module subroutine execTHO(iptStr)
    character(len=*) :: iptStr
   end subroutine execTHO
   module subroutine execSET(iptStr)
    character(len=*) :: iptStr
   end subroutine execSET
   module subroutine execRAYREF(iptStr)
    character(len=*) :: iptStr
   end subroutine execRAYREF
   module subroutine execUndo(iptStr)
    character(len=*) :: iptStr
   end subroutine execUndo
   module subroutine execRedo(iptStr)
    character(len=*) :: iptStr
   end subroutine execRedo
   module subroutine execZOO(iptStr)
    character(len=*) :: iptStr
   end subroutine execZOO
   module subroutine execPOS(iptStr)
    character(len=*) :: iptStr
   end subroutine execPOS
   ! VIE lens-drawing setting commands (NUMRAYS/DRAWSI/DRAWSF/ELEV/AZI/ORIENT).
   ! All route here; the keyword selects which curr_psm setting to update.
   ! recursive: the ORIENT case re-dispatches its trailing pairs through itself.
   recursive module subroutine adjustVieSettings(iptStr)
    character(len=*) :: iptStr
   end subroutine adjustVieSettings
   ! Shared lens-restore sequence (reset if needed + load + typed-store rebuild +
   ! undo baseline) used by RES, RESAUTO and File > Open.
   module subroutine loadLensFromZoaPath(fullPath)
    character(len=*), intent(in) :: fullPath
   end subroutine loadLensFromZoaPath
   ! Diagnostic self-check for the .zin binary serializers (mod_zin_io /
   ! zoaplot / multiplot / zoaplot_setting_manager). Test hook, not
   ! user-facing -- no !## docblock.
   module subroutine execZINTEST(iptStr)
    character(len=*) :: iptStr
   end subroutine execZINTEST
   module subroutine setDecenterValue(iptStr)
    character(len=*) :: iptStr
   end subroutine setDecenterValue
   module subroutine setDecenterType(iptStr)
    character(len=*) :: iptStr
   end subroutine setDecenterType
   module subroutine setApertureValue(iptStr)
    character(len=*) :: iptStr
   end subroutine setApertureValue
   module subroutine incrementSurfValue(iptStr)
    character(len=*) :: iptStr
   end subroutine incrementSurfValue
   module subroutine breakSurface(iptStr)
    character(len=*) :: iptStr
   end subroutine breakSurface
   module subroutine setAfocal(iptStr)
    character(len=*) :: iptStr
   end subroutine setAfocal
   module subroutine writeLensSeq(iptStr)
    character(len=*) :: iptStr
   end subroutine writeLensSeq
   module subroutine listPickups(iptStr)
    character(len=*) :: iptStr
   end subroutine listPickups
   module subroutine listZoom(iptStr)
    character(len=*) :: iptStr
   end subroutine listZoom
   module subroutine dezoom(iptStr)
    character(len=*) :: iptStr
   end subroutine dezoom
   module subroutine listGlobalSurfaces(iptStr)
    character(len=*) :: iptStr
   end subroutine listGlobalSurfaces
   module subroutine setRefSphereLocation(iptStr)
    character(len=*) :: iptStr
   end subroutine setRefSphereLocation
   module subroutine spoSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine spoSetOption
   module subroutine mtfSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine mtfSetOption
   module subroutine rimSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine rimSetOption
   module subroutine execMULTIPLOT(iptStr)
    character(len=*) :: iptStr
   end subroutine execMULTIPLOT
   module subroutine execSUBPLOT(iptStr)
    character(len=*) :: iptStr
   end subroutine execSUBPLOT
   module subroutine multiplotGo()
   end subroutine multiplotGo
   module subroutine setFocusRange(iptStr)
    character(len=*) :: iptStr
   end subroutine setFocusRange
   module subroutine execRAD(iptStr)
    character(len=*) :: iptStr
   end subroutine execRAD
   module subroutine radSetPER(iptStr)
    character(len=*) :: iptStr
   end subroutine radSetPER
   module subroutine radSetNRD(iptStr)
    character(len=*) :: iptStr
   end subroutine radSetNRD
   module subroutine cancelOption(iptStr)
    character(len=*) :: iptStr
   end subroutine cancelOption
   module subroutine execWAV(iptStr)
    character(len=*) :: iptStr
   end subroutine execWAV
   module subroutine wavSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine wavSetOption
   module subroutine execFMA(iptStr)
    character(len=*) :: iptStr
   end subroutine execFMA
   module subroutine fmaSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine fmaSetOption
   module subroutine execFOO(iptStr)
    character(len=*) :: iptStr
   end subroutine execFOO
   module subroutine fooSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine fooSetOption
   module subroutine pmaSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine pmaSetOption
   module subroutine execHELP(iptStr)
    character(len=*) :: iptStr
   end subroutine execHELP
   module subroutine execCA(iptStr)
    character(len=*) :: iptStr
   end subroutine execCA
   module subroutine execCOP(iptStr)
    character(len=*) :: iptStr
   end subroutine execCOP
   module subroutine execAPE(iptStr)
    character(len=*) :: iptStr
   end subroutine execAPE
   module subroutine execSOL(iptStr)
    character(len=*) :: iptStr
   end subroutine execSOL
   module subroutine execVAR(iptStr)
    character(len=*) :: iptStr
   end subroutine execVAR
   module subroutine execSIN(iptStr)
    character(len=*) :: iptStr
   end subroutine execSIN
   module subroutine execFAB(iptStr)
    character(len=*) :: iptStr
   end subroutine execFAB
   module subroutine fabSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine fabSetOption
   module subroutine execTRA(iptStr)
    character(len=*) :: iptStr
   end subroutine execTRA
   module subroutine traSetOption(iptStr)
    character(len=*) :: iptStr
   end subroutine traSetOption
   module subroutine execCSO(iptStr)
    character(len=*) :: iptStr
   end subroutine execCSO
   module subroutine execPRV(iptStr)
    character(len=*) :: iptStr
   end subroutine execPRV
   module subroutine prvLine(iptStr)
    character(len=*) :: iptStr
   end subroutine prvLine
   module subroutine prvImportLine(line, done)
    character(len=*), intent(in) :: line
    logical, intent(out) :: done
   end subroutine prvImportLine
   module subroutine prvDelete(iptStr)
    character(len=*) :: iptStr
   end subroutine prvDelete
   module subroutine execGLI(iptStr)
    character(len=*) :: iptStr
   end subroutine execGLI
   module subroutine execTLI(iptStr)
    character(len=*) :: iptStr
   end subroutine execTLI
   module subroutine execMLI(iptStr)
    character(len=*) :: iptStr
   end subroutine execMLI
   module subroutine execGPR(iptStr)
    character(len=*) :: iptStr
   end subroutine execGPR
    end interface


    type zoa_cmd
      character(len=8) :: cmd
      procedure (cmdImplementation), pointer, nopass :: execFunc

    end type

    abstract interface
    subroutine cmdImplementation (iptStr)
       import zoa_cmd
       !class(zoa_cmd) :: self
       character(len=*) ::iptStr
       !real, intent (in) :: z
    end subroutine cmdImplementation 
 end interface    


    character(len=4), dimension(500) :: surfCmds
    type(zoa_cmd), dimension(1000) :: zoaCmds

    type(zoaplot_setting_manager)  :: curr_psm
    character(len=10024) :: cmdTOW

    ! .TRUE. while a macro (RES macro:...) is being executed.  A LEN NEW inside
    ! a macro is a deliberate user action and prompts to discard open plots; a
    ! LEN NEW that is merely the first line of a .zoa lens file being restored
    ! is structural and must not prompt.  See newLens.
    logical :: in_macro_load = .FALSE.

    ! Fallback telemetry (see recordFallback / execFallbackReport): how often
    ! each word fell through to a legacy router -- CONTRO/CMDER at the CMD
    ! level (F1), LENUP at the lens-update level (F6) -- keyed by word+level.
    integer, parameter :: MAX_FALLBACK = 2000
    character(len=8) :: fallbackWords(MAX_FALLBACK)
    character(len=4) :: fallbackLevels(MAX_FALLBACK)
    integer          :: fallbackCounts(MAX_FALLBACK) = 0
    integer          :: nFallback = 0
    logical          :: fbLogChecked = .FALSE.
    logical          :: fbLogOn = .FALSE.
    character(len=256) :: fbLogFile = ''

    ! cmd_loop (the open command loop) lives in cmd_loop_state; see there.
    integer, parameter :: VIE_LOOP = 1
    integer, parameter :: DRAW_LOOP = 2 ! While plot is being drawn
    integer, parameter :: SPO_LOOP = 3
    integer, parameter :: ZERN_LOOP = 4
    integer, parameter :: TOW_LOOP = 5
    integer, parameter :: AUT_LOOP = 6
    integer, parameter :: TAR_LOOP = 7
    ! Distinct from TAR_LOOP: with the two equal, a saved lens's TAR merit
    ! block was read as UPD CON edits, so after any CHA n every loaded entry
    ! overwrote row n and only the last one survived.
    integer, parameter :: CON_UPDATE_LOOP = 8
    integer, parameter :: WAV_LOOP = 9
    integer, parameter :: FAB_LOOP = 10
    ! PRV ... END: every line is private glass data (a label can be any word)
    integer, parameter :: PRV_LOOP = 11
    integer, parameter :: TRA_LOOP = 12

    ! ROF (ray output format): the items RSI and SIN list, and their Fw.d
    ! format.  nRof = 0 keeps RSI's own listing (X Y Z XANG YANG); SIN then
    ! lists CODE V's default X Y Z TNX TNY LEN.
    integer, parameter :: ROF_MAX = 15
    character(len=4) :: rofItems(ROF_MAX) = ''
    integer :: nRof = 0
    integer :: rofW = 14, rofD = 6


    ! Views saved by nested kdp_silent_begin calls (see kdpApiSilenceOn).
    type(c_ptr), private :: silenceSaved(32)
    integer, private :: silenceDepth = 0


    contains

    subroutine initializeCmds()
        ! This is called when the program is initialized (currently INITKDP.FOR)
        use iso_c_binding, only: c_null_ptr
        use global_widgets, only: ioConfig
        use mod_kdp_api, only: kdp_api_set_hooks

        integer :: i
        character(len=1), dimension(8) :: evenAsphereTerms = ['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H']
        character(len=2), dimension(9) :: asphereVarCodes  = ['AC', 'BC', 'CC', 'DC', 'EC', 'FC', 'GC', 'HC', 'IC']

        ! Initialize all command slots to empty (prevents garbage matches)
        do i = 1, size(zoaCmds)
            zoaCmds(i)%cmd = ''
            zoaCmds(i)%execFunc => null()
        end do

        ! Initialize null ptr textView to dump KDP print statements when needed
        call ioConfig%registerTextView(c_null_ptr, ID_TERMINAL_KDPDUMP)

        ! Wire mod_kdp_api's store-resync/post-EOS hooks.  kdp_api itself may
        ! only depend on DATMAI + mod_parsed_command (module-cycle rule), so
        ! it reaches ldm/global_widgets through these registered procedures.
        call kdp_api_set_hooks(kdpApiRefreshSurf, kdpApiRefreshAll, kdpApiPostEos, &
             kdpApiSilenceOn, kdpApiSilenceOff)


        !zoaCmds(2)%cmd = 'WL'
        !zoaCmds(2)%execFunc => setWavelength
        do i = 1,499
            zoaCmds(i)%cmd = 'S'//trim(int2str(i))
            zoaCmds(i)%execFunc => setSurfaceCodeVStyle    
        end do        
        zoaCmds(500)%cmd = "SAV"
        zoaCmds(500)%execFunc => execSAV
        zoaCmds(501)%cmd = "REF"
        zoaCmds(501)%execFunc => execSetWavelengthIndex  
        zoaCmds(502)%cmd = "RES"
        zoaCmds(502)%execFunc => execRestore 
        zoaCmds(503)%cmd = "VIE"
        zoaCmds(503)%execFunc => execVie    
        zoaCmds(504)%cmd = "SUR"
        zoaCmds(504)%execFunc => execSUR                               
        zoaCmds(505)%cmd = "STO"
        zoaCmds(505)%execFunc => execSTO    
        zoaCmds(506)%cmd = "S"
        zoaCmds(506)%execFunc => setSurfaceCodeVStyle    
        zoaCmds(507)%cmd = "SO"
        zoaCmds(507)%execFunc => setSurfaceCodeVStyle
        ! S0 (digit-zero) is the object surface too -- it is what genSaveOutputText
        ! writes ('S'//int2str(0)), so a saved/currlens.zoa reload must dispatch it
        ! (isSurfCommand already treats 'S0' and 'SO' identically).
        zoaCmds(719)%cmd = "S0"
        zoaCmds(719)%execFunc => setSurfaceCodeVStyle
        zoaCmds(720)%cmd = "ZRN"
        zoaCmds(720)%execFunc => execZRN
        zoaCmds(721)%cmd = "ZINTEST"
        zoaCmds(721)%execFunc => execZINTEST
        zoaCmds(508)%cmd = 'WL'
        zoaCmds(508)%execFunc => setWavelength    
        zoaCmds(509)%cmd = 'STOP'
        zoaCmds(509)%execFunc => execSTO  
        zoaCmds(510)%cmd = 'YAN'
        zoaCmds(510)%execFunc => setField
        zoaCmds(511)%cmd = 'XAN'
        zoaCmds(511)%execFunc => setField                                    
        zoaCmds(512)%cmd = 'CIR'
        zoaCmds(512)%execFunc => execCIR  
        zoaCmds(513)%cmd = 'SI'
        zoaCmds(513)%execFunc => setSurfaceCodeVStyle 
        zoaCmds(514)%cmd = 'WTW'
        zoaCmds(514)%execFunc => setWavelengthWeights          
        zoaCmds(515)%cmd = 'WTF'
        zoaCmds(515)%execFunc => setFieldWeights
        zoaCmds(516)%cmd = 'YOB'
        zoaCmds(516)%execFunc => setField
        zoaCmds(517)%cmd = 'XOB'
        zoaCmds(517)%execFunc => setField     
        zoaCmds(518)%cmd = 'INS'
        zoaCmds(518)%execFunc => insertSurf                         
        zoaCmds(519)%cmd = 'FAN'
        zoaCmds(519)%execFunc => execFAN        
        zoaCmds(520)%cmd = 'RSI'
        zoaCmds(520)%execFunc => execRSI         
        zoaCmds(521)%cmd = 'NBR'
        zoaCmds(521)%execFunc => execNBR      
        zoaCmds(522)%cmd = 'FIO'
        zoaCmds(522)%execFunc => execFIO   
        zoaCmds(523)%cmd = 'BES'
        zoaCmds(523)%execFunc => findBestFocus     
        zoaCmds(524)%cmd = 'SPO'
        zoaCmds(524)%execFunc => execSPO   
        zoaCmds(525)%cmd = 'ZRNFLD'
        zoaCmds(525)%execFunc => ZRNFLD     
        zoaCmds(526)%cmd = 'SETWV'
        zoaCmds(526)%execFunc => setPlotWavelength
        zoaCmds(722)%cmd = 'SETFLD'
        zoaCmds(722)%execFunc => setPlotFieldPoint
        ! Plot-setting keywords handled generically via the active plot's
        ! setting manager (see setPlotSettingGeneric).
        ! Before adding one, check it is NOT in the legacy NAMES.f90 table:
        ! the front door dispatches zoaCmds ahead of the legacy parser, so
        ! reusing a legacy word hijacks it.  NRD belongs to the legacy parser
        ! (NAMES.f90 WCC(1613), CMDER/WAVSPOT2) and must NOT be listed here.
        zoaCmds(723)%cmd = 'TRAC'
        zoaCmds(723)%execFunc => setPlotSettingGeneric
        zoaCmds(724)%cmd = 'RECTDENS'
        zoaCmds(724)%execFunc => setPlotSettingGeneric
        zoaCmds(726)%cmd = 'NUMPTS'
        zoaCmds(726)%execFunc => setPlotSettingGeneric
        zoaCmds(727)%cmd = 'ASTFLD'
        zoaCmds(727)%execFunc => setPlotSettingGeneric
        ! FIE plot x-axis scales.  AST was the legacy astigmatism-table word;
        ! that command is now ASTK (NAMES.f90 / CMDER / raytra9) so AST could
        ! take this meaning.
        zoaCmds(728)%cmd = 'AST'
        zoaCmds(728)%execFunc => setPlotSettingGeneric
        zoaCmds(729)%cmd = 'DST'
        zoaCmds(729)%execFunc => setPlotSettingGeneric
        ! PMA (OPD) plot: plot type and Zernike term count.
        zoaCmds(730)%cmd = 'PLO'
        zoaCmds(730)%execFunc => setPlotSettingGeneric
        zoaCmds(731)%cmd = 'ZFR'
        zoaCmds(731)%execFunc => setPlotSettingGeneric
        ! RSPH exists in NAMES.f90 (WCC(643)), so registering it here hijacks
        ! the legacy command by design: setReferenceSphere reproduces the
        ! legacy global behaviour at top level and acts as a plot setting
        ! inside a plot loop.
        zoaCmds(732)%cmd = 'RSPH'
        zoaCmds(732)%execFunc => setReferenceSphere
        zoaCmds(733)%cmd = 'AIRY'
        zoaCmds(733)%execFunc => setPlotSettingGeneric
        zoaCmds(734)%cmd = 'NUMRINGS'
        zoaCmds(734)%execFunc => setPlotSettingGeneric
        zoaCmds(735)%cmd = 'EXPORTPNG'
        zoaCmds(735)%execFunc => execExportPng
        zoaCmds(736)%cmd = 'TRACECMP'
        zoaCmds(736)%execFunc => execTRACECMP
        zoaCmds(737)%cmd = 'ENGINETEST'
        zoaCmds(737)%execFunc => execENGINETEST
        zoaCmds(738)%cmd = 'RAYENGINE'
        zoaCmds(738)%execFunc => execRAYENGINE
        zoaCmds(739)%cmd = 'THREADS'
        zoaCmds(739)%execFunc => execTHREADS
        zoaCmds(740)%cmd = 'SEARCHPATH'
        zoaCmds(740)%execFunc => execSEARCHPATH
        zoaCmds(741)%cmd = 'FNO'
        zoaCmds(741)%execFunc => setFNO
        zoaCmds(742)%cmd = 'NAO'
        zoaCmds(742)%execFunc => setNAO
        zoaCmds(743)%cmd = 'FLOAT'
        zoaCmds(743)%execFunc => setFLOAT
        zoaCmds(744)%cmd = 'PLTSIZE'
        zoaCmds(744)%execFunc => execPLTSIZE
        zoaCmds(745)%cmd = 'SYSDATA'
        zoaCmds(745)%execFunc => execSYSDATA
        zoaCmds(746)%cmd = 'DDR'
        zoaCmds(746)%execFunc => execDDR
        zoaCmds(747)%cmd = 'PTZ'
        zoaCmds(747)%execFunc => updateConstraint
        zoaCmds(748)%cmd = 'GENCON'
        zoaCmds(748)%execFunc => execGENCON
        ! Paraxial ray operands UMX..ICY (slots 749-760), same parser as EFL.
        block
            use optim_types, only: PARAXIAL_OPERANDS
            integer :: ip
            do ip = 1, size(PARAXIAL_OPERANDS)
                zoaCmds(748+ip)%cmd = PARAXIAL_OPERANDS(ip)
                zoaCmds(748+ip)%execFunc => updateConstraint
            end do
        end block
        zoaCmds(761)%cmd = 'AST3'
        zoaCmds(761)%execFunc => updateConstraint
        zoaCmds(762)%cmd = 'RECMACRO'
        zoaCmds(762)%execFunc => execRECMACRO
        zoaCmds(763)%cmd = 'XIM'
        zoaCmds(763)%execFunc => setField
        zoaCmds(764)%cmd = 'VUY'
        zoaCmds(764)%execFunc => setVignettingList
        zoaCmds(765)%cmd = 'VLY'
        zoaCmds(765)%execFunc => setVignettingList
        zoaCmds(766)%cmd = 'VUX'
        zoaCmds(766)%execFunc => setVignettingList
        zoaCmds(767)%cmd = 'VLX'
        zoaCmds(767)%execFunc => setVignettingList
        ! Tilts and decenters (CODE V): values, then the decenter types.
        zoaCmds(768)%cmd = 'XDE'
        zoaCmds(768)%execFunc => setDecenterValue
        zoaCmds(769)%cmd = 'YDE'
        zoaCmds(769)%execFunc => setDecenterValue
        zoaCmds(770)%cmd = 'ZDE'
        zoaCmds(770)%execFunc => setDecenterValue
        zoaCmds(771)%cmd = 'ADE'
        zoaCmds(771)%execFunc => setDecenterValue
        zoaCmds(772)%cmd = 'BDE'
        zoaCmds(772)%execFunc => setDecenterValue
        zoaCmds(773)%cmd = 'CDE'
        zoaCmds(773)%execFunc => setDecenterValue
        zoaCmds(774)%cmd = 'DAR'
        zoaCmds(774)%execFunc => setDecenterType
        zoaCmds(775)%cmd = 'BEN'
        zoaCmds(775)%execFunc => setDecenterType
        zoaCmds(776)%cmd = 'REV'
        zoaCmds(776)%execFunc => setDecenterType
        zoaCmds(777)%cmd = 'RET'
        zoaCmds(777)%execFunc => setDecenterType
        zoaCmds(778)%cmd = 'XOD'
        zoaCmds(778)%execFunc => setDecenterValue
        zoaCmds(779)%cmd = 'YOD'
        zoaCmds(779)%execFunc => setDecenterValue
        zoaCmds(780)%cmd = 'ZOD'
        zoaCmds(780)%execFunc => setDecenterValue
        ! Rectangular / elliptical apertures, aperture decenter and rotation
        ! (CIR is execCIR, which hands CIR OBS to setApertureValue).
        zoaCmds(781)%cmd = 'REX'
        zoaCmds(781)%execFunc => setApertureValue
        zoaCmds(782)%cmd = 'REY'
        zoaCmds(782)%execFunc => setApertureValue
        zoaCmds(783)%cmd = 'ELX'
        zoaCmds(783)%execFunc => setApertureValue
        zoaCmds(784)%cmd = 'ELY'
        zoaCmds(784)%execFunc => setApertureValue
        zoaCmds(785)%cmd = 'ADX'
        zoaCmds(785)%execFunc => setApertureValue
        zoaCmds(786)%cmd = 'ADY'
        zoaCmds(786)%execFunc => setApertureValue
        zoaCmds(787)%cmd = 'ARO'
        zoaCmds(787)%execFunc => setApertureValue
        zoaCmds(788)%cmd = 'XRI'
        zoaCmds(788)%execFunc => setField
        zoaCmds(789)%cmd = 'YRI'
        zoaCmds(789)%execFunc => setField
        zoaCmds(790)%cmd = 'TIN'
        zoaCmds(790)%execFunc => incrementSurfValue
        zoaCmds(791)%cmd = 'CIY'
        zoaCmds(791)%execFunc => incrementSurfValue
        zoaCmds(792)%cmd = 'BRE'
        zoaCmds(792)%execFunc => breakSurface
        zoaCmds(793)%cmd = 'AFC'
        zoaCmds(793)%execFunc => setAfocal
        zoaCmds(794)%cmd = 'WRL'
        zoaCmds(794)%execFunc => writeLensSeq
        zoaCmds(795)%cmd = 'PKL'
        zoaCmds(795)%execFunc => listPickups
        zoaCmds(796)%cmd = 'ZLI'
        zoaCmds(796)%execFunc => listZoom
        zoaCmds(797)%cmd = 'DEZ'
        zoaCmds(797)%execFunc => dezoom
        zoaCmds(798)%cmd = 'GSC'
        zoaCmds(798)%execFunc => listGlobalSurfaces
        zoaCmds(799)%cmd = 'RSL'
        zoaCmds(799)%execFunc => setRefSphereLocation
        zoaCmds(809)%cmd = 'RAD'
        zoaCmds(809)%execFunc => execRAD
        zoaCmds(810)%cmd = 'CAN'
        zoaCmds(810)%execFunc => cancelOption
        zoaCmds(811)%cmd = 'WAV'
        zoaCmds(811)%execFunc => execWAV
        zoaCmds(812)%cmd = 'FMA'
        zoaCmds(812)%execFunc => execFMA
        zoaCmds(813)%cmd = 'FOO'
        zoaCmds(813)%execFunc => execFOO
        zoaCmds(814)%cmd = 'FAB'
        zoaCmds(814)%execFunc => execFAB
        zoaCmds(815)%cmd = 'CSO'
        zoaCmds(815)%execFunc => execCSO
        zoaCmds(816)%cmd = 'GLI'
        zoaCmds(816)%execFunc => execGLI
        zoaCmds(817)%cmd = 'TLI'
        zoaCmds(817)%execFunc => execTLI
        zoaCmds(818)%cmd = 'MLI'
        zoaCmds(818)%execFunc => execMLI
        zoaCmds(819)%cmd = 'GPR'
        zoaCmds(819)%execFunc => execGPR
        zoaCmds(820)%cmd = 'PRV'
        zoaCmds(820)%execFunc => execPRV
        zoaCmds(821)%cmd = 'TRA'
        zoaCmds(821)%execFunc => execTRA
        ! Lens modules (CODE V MOD, eikonal-based lens)
        zoaCmds(822)%cmd = 'MOD'
        zoaCmds(822)%execFunc => execLensModule
        zoaCmds(823)%cmd = 'MFL'
        zoaCmds(823)%execFunc => execLensModule
        zoaCmds(824)%cmd = 'MRD'
        zoaCmds(824)%execFunc => execLensModule
        zoaCmds(825)%cmd = 'MFF'
        zoaCmds(825)%execFunc => execLensModule
        zoaCmds(826)%cmd = 'MBF'
        zoaCmds(826)%execFunc => execLensModule
        zoaCmds(827)%cmd = 'MEN'
        zoaCmds(827)%execFunc => execLensModule
        zoaCmds(828)%cmd = 'MFD'
        zoaCmds(828)%execFunc => execLensModule
        zoaCmds(829)%cmd = 'MED'
        zoaCmds(829)%execFunc => execLensModule
        zoaCmds(830)%cmd = 'MWL'
        zoaCmds(830)%execFunc => execLensModule
        zoaCmds(831)%cmd = 'MCO'
        zoaCmds(831)%execFunc => execLensModule
        zoaCmds(832)%cmd = 'SEIDEL'
        zoaCmds(832)%execFunc => execSeidelTable
        zoaCmds(833)%cmd = 'SUNIT'
        zoaCmds(833)%execFunc => setSeidelUnits
        zoaCmds(834)%cmd = 'SINRAYTRA'
        zoaCmds(834)%execFunc => execSinRayTra
        ! Through-focus range (CODE V FFO / IFO / NFO)
        zoaCmds(835)%cmd = 'FFO'
        zoaCmds(835)%execFunc => setFocusRange
        zoaCmds(836)%cmd = 'IFO'
        zoaCmds(836)%execFunc => setFocusRange
        zoaCmds(837)%cmd = 'NFO'
        zoaCmds(837)%execFunc => setFocusRange
        ! MULTIPLOT page of subplots (SUBPLOT r c picks the region)
        zoaCmds(838)%cmd = 'MULTIPLOT'
        zoaCmds(838)%execFunc => execMULTIPLOT
        zoaCmds(839)%cmd = 'SUBPLOT'
        zoaCmds(839)%execFunc => execSUBPLOT
        ! AUT exit controls: maximum / minimum number of cycles
        zoaCmds(840)%cmd = 'MXC'
        zoaCmds(840)%execFunc => updateOptimCycles
        zoaCmds(841)%cmd = 'MNC'
        zoaCmds(841)%execFunc => updateOptimCycles
        zoaCmds(842)%cmd = 'VLI'
        zoaCmds(842)%execFunc => listVariables
        zoaCmds(843)%cmd = 'ROF'
        zoaCmds(843)%execFunc => execROF
        zoaCmds(844)%cmd = 'SIN'
        zoaCmds(844)%execFunc => execSIN
        zoaCmds(845)%cmd = 'APE'
        zoaCmds(845)%execFunc => execAPE
        zoaCmds(846)%cmd = 'SOL'
        zoaCmds(846)%execFunc => execSOL
        zoaCmds(847)%cmd = 'VAR'
        zoaCmds(847)%execFunc => execVAR
        zoaCmds(848)%cmd = 'COP'
        zoaCmds(848)%execFunc => execCOP
        zoaCmds(849)%cmd = 'CA'
        zoaCmds(849)%execFunc => execCA
        zoaCmds(850)%cmd = 'HELP'
        zoaCmds(850)%execFunc => execHELP
        zoaCmds(851)%cmd = 'HEL'
        zoaCmds(851)%execFunc => execHELP
        zoaCmds(852)%cmd = 'CON'
        zoaCmds(852)%execFunc => execConic
        ! Tilt / decenter / pivot control codes (CODE V XDC..CDC, XOC..ZOC).
        block
            use zoa_ui, only: TILT_VAR_NAMES
            do i = 1, size(TILT_VAR_NAMES)
                zoaCmds(799+i)%cmd = TILT_VAR_NAMES(i)
                zoaCmds(799+i)%execFunc => updateVarCodes
            end do
        end block
        zoaCmds(527)%cmd = 'SETDENS'
        zoaCmds(527)%execFunc => setPlotDensity     
        zoaCmds(528)%cmd = 'SETZERNC'
        zoaCmds(528)%execFunc => setPlotZernikeCoefficients    
        zoaCmds(529)%cmd = 'TOW'
        zoaCmds(529)%execFunc => execTOW   
        zoaCmds(530)%cmd = 'FIE'
        zoaCmds(530)%execFunc => execAstigFieldCurvDistPlot                              
        zoaCmds(531)%cmd = 'PMA'
        zoaCmds(531)%execFunc => execPMAPlot                              
        zoaCmds(532)%cmd = 'SSI'
        zoaCmds(532)%execFunc => setPlotScale     
        zoaCmds(533)%cmd = 'RIM'
        zoaCmds(533)%execFunc => execRayAberrationPlot                                    
        zoaCmds(534)%cmd = 'PLOTTHO'
        zoaCmds(534)%execFunc => execSeidelBarChart
        zoaCmds(535)%cmd = 'PLTRMS'
        zoaCmds(535)%execFunc => execRMSPlot
        zoaCmds(536)%cmd = 'XOFF'
        zoaCmds(536)%execFunc => execXOFF
        zoaCmds(537)%cmd = 'YOFF'
        zoaCmds(537)%execFunc => execYOFF                
        zoaCmds(538)%cmd = 'SAVESESS'
        zoaCmds(538)%execFunc => execSaveSessionToFile                                       
        zoaCmds(539)%cmd = 'CLI'
        zoaCmds(539)%execFunc => execCLI              
        zoaCmds(540)%cmd = 'YIM'
        zoaCmds(540)%execFunc => setField        
        zoaCmds(541)%cmd = 'IND'
        zoaCmds(541)%execFunc => printRefractiveIndices  
        zoaCmds(542)%cmd = 'AUT'
        zoaCmds(542)%execFunc => execAUT 
        !zoaCmds(543)%cmd = 'FRZ'
        !zoaCmds(543)%execFunc => freezeParams 
        zoaCmds(544)%cmd = 'THC'
        zoaCmds(544)%execFunc => updateVarCodes    
        zoaCmds(545)%cmd = 'CCY'
        zoaCmds(545)%execFunc => updateVarCodes           
        zoaCmds(546)%cmd = 'EFL'
        zoaCmds(546)%execFunc => updateConstraint                         
        zoaCmds(547)%cmd = 'TAR'
        zoaCmds(547)%execFunc => execTAR     
        zoaCmds(548)%cmd = 'FRZ'
        zoaCmds(548)%execFunc => execFreeze    
        zoaCmds(549)%cmd = 'TCO'
        zoaCmds(549)%execFunc => updateConstraint   
        zoaCmds(550)%cmd = 'FLY'
        zoaCmds(550)%execFunc => flipSurfaces    
        zoaCmds(551)%cmd = 'SCA'
        zoaCmds(551)%execFunc => scaleSystem    
        zoaCmds(552)%cmd = 'PIK'
        zoaCmds(552)%execFunc => parsePickupInput 
        zoaCmds(553)%cmd = 'RED'
        zoaCmds(553)%execFunc => setMagSolve           
        zoaCmds(554)%cmd = 'TAS'
        zoaCmds(554)%execFunc => updateConstraint     
        zoaCmds(555)%cmd = 'IMC'
        zoaCmds(555)%execFunc => updateConstraint    
        zoaCmds(556)%cmd = 'PTB'
        zoaCmds(556)%execFunc => updateConstraint   
        zoaCmds(557)%cmd = 'PRT'
        zoaCmds(557)%execFunc => printFile    
        zoaCmds(558)%cmd = 'THI'
        zoaCmds(558)%execFunc => setThickness
        zoaCmds(559)%cmd = 'KC' ! TODO:  Verify this is the correct value
        zoaCmds(559)%execFunc => updateVarCodes                            
        zoaCmds(560)%cmd = 'GLA'
        zoaCmds(560)%execFunc => setGlass
        zoaCmds(561)%cmd = 'CUY'
        zoaCmds(561)%execFunc => setCurvature  
        zoaCmds(562)%cmd = 'DEL'
        zoaCmds(562)%execFunc => deleteStuff   
        zoaCmds(563)%cmd = 'RDY'
        zoaCmds(563)%execFunc => setRadius    
        zoaCmds(564)%cmd = 'TIT'
        zoaCmds(564)%execFunc => setLensTitle
        zoaCmds(565)%cmd = 'DIM'
        zoaCmds(565)%execFunc => setDim                        
        zoaCmds(566)%cmd = 'PSF'
        zoaCmds(566)%execFunc => execPSF    
        zoaCmds(567)%cmd = 'MTF'
        zoaCmds(567)%execFunc => execMTF       
        zoaCmds(568)%cmd = 'MFR'
        zoaCmds(568)%execFunc => updateMaxFrequency         
        zoaCmds(569)%cmd = 'IFR'
        zoaCmds(569)%execFunc => updateFrequencyInterval                             
        zoaCmds(570)%cmd = 'CY'
        zoaCmds(570)%execFunc => getRayData    
        zoaCmds(571)%cmd = 'CX'
        zoaCmds(571)%execFunc => getRayData    
        zoaCmds(572)%cmd = 'ASP'
        zoaCmds(572)%execFunc => execAsphere                                            
        do i=1,8
            zoaCmds(572+i)%cmd      = evenAsphereTerms(i)
            zoaCmds(572+i)%execFunc => updateAsphereTerms
        end do        
        zoaCmds(581)%cmd = 'K'          
        zoaCmds(581)%execFunc => updateConicConstant  
        zoaCmds(582)%cmd = '!'          
        zoaCmds(582)%execFunc => processFileComment          
        zoaCmds(583)%cmd = 'ZOA2CV'
        zoaCmds(583)%execFunc => exportLensToCodeV  
        zoaCmds(584)%cmd = 'ZOA2ZMX'
        zoaCmds(584)%execFunc => exportLensToZemax  
        zoaCmds(585)%cmd = 'SLB'
        zoaCmds(585)%execFunc => updateSurfaceLabel    
        zoaCmds(586)%cmd = 'SAS'
        zoaCmds(586)%execFunc => updateConstraint   
        zoaCmds(587)%cmd = 'RMSDATA'
        zoaCmds(587)%execFunc => updateRMSPlotType         
        zoaCmds(588)%cmd = 'IMP'
        zoaCmds(588)%execFunc => updateOptimImprovementGoal   
        zoaCmds(589)%cmd = 'AUTUI'
        zoaCmds(589)%execFunc => aut_ui      
        zoaCmds(590)%cmd = 'UPD'
        zoaCmds(590)%execFunc => updateDatabase    
        zoaCmds(591)%cmd = 'CHA'
        zoaCmds(591)%execFunc => changeDatabase  
        zoaCmds(592)%cmd = 'EVA'
        zoaCmds(592)%execFunc => evaluateCmd

        ! ---- Batch migration from CMDER.FOR (simple commands) ----
        ! CV2PRG kept in CMDER.FOR (calls PROCESKDP internally, needs CMDER context)
        zoaCmds(679)%cmd = 'LCON'
        zoaCmds(679)%execFunc => listConstraints
        zoaCmds(680)%cmd = 'DCON'
        zoaCmds(680)%execFunc => deleteConstraints
        zoaCmds(681)%cmd = "RMD"
        zoaCmds(681)%execFunc => execRMD
        zoaCmds(682)%cmd = "EDI"
        zoaCmds(682)%execFunc => execEDI
        zoaCmds(683)%cmd = "TERM"
        zoaCmds(683)%execFunc => execTERM
        zoaCmds(684)%cmd = "SPH"
        zoaCmds(684)%execFunc => execSphere
        zoaCmds(685)%cmd = "RESAUTO"
        zoaCmds(685)%execFunc => execRESAUTO
        zoaCmds(686)%cmd = "THO"
        zoaCmds(686)%execFunc => execTHO
        zoaCmds(687)%cmd = "SET"
        zoaCmds(687)%execFunc => execSET
        zoaCmds(688)%cmd = "UNDO"
        zoaCmds(688)%execFunc => execUndo
        zoaCmds(689)%cmd = "REDO"
        zoaCmds(689)%execFunc => execRedo
        zoaCmds(690)%cmd = "ZOO"
        zoaCmds(690)%execFunc => execZOO
        zoaCmds(691)%cmd = "POS"
        zoaCmds(691)%execFunc => execPOS
        zoaCmds(692)%cmd = "RAYREF"
        zoaCmds(692)%execFunc => execRAYREF
        ! VIE lens-drawing setting commands (valid inside a VIE ; ... ; GO loop)
        zoaCmds(693)%cmd = "NUMRAYS"
        zoaCmds(693)%execFunc => adjustVieSettings
        zoaCmds(694)%cmd = "DRAWSI"
        zoaCmds(694)%execFunc => adjustVieSettings
        zoaCmds(695)%cmd = "DRAWSF"
        zoaCmds(695)%execFunc => adjustVieSettings
        zoaCmds(696)%cmd = "ELEV"
        zoaCmds(696)%execFunc => adjustVieSettings
        zoaCmds(697)%cmd = "AZI"
        zoaCmds(697)%execFunc => adjustVieSettings
        zoaCmds(698)%cmd = "ORIENT"
        zoaCmds(698)%execFunc => adjustVieSettings

        ! 20th-order asphere coefficient (completes A..I; KDP command AL)
        zoaCmds(699)%cmd = 'I'
        zoaCmds(699)%execFunc => updateAsphereTerms

        ! CODE V-style variable codes for the asphere coefficients A4..A20
        ! (param cmd + 'C', paralleling CCY/THC/KC):  <code> Sj 0 = variable,
        ! <code> Sj 100 = frozen.  All route through updateVarCodes, which
        ! passes the command name to the name->VAR_* maps.
        ! (The legacy KDP commands CC and AC were renamed CCK/ACK to free
        ! these names.)
        ! CAUTION: this loop occupies slots 700-708; the next free slot is 709.
        ! (A CUX registration at 700 was once silently clobbered by this loop.)
        do i=1,9
            zoaCmds(699+i)%cmd      = asphereVarCodes(i)
            zoaCmds(699+i)%execFunc => updateVarCodes
        end do

        zoaCmds(709)%cmd = 'CUX'
        zoaCmds(709)%execFunc => setCurvatureX

        ! Glass variable code (GLC Sj 0 = variable, GLC Sj 100 = frozen).
        ! Placeholder depth: updates the ldm%vars bookkeeping (lens-editor
        ! icon) only -- the optimizer has no glass-variable support yet
        ! (see updateOptimVarsNew).
        zoaCmds(710)%cmd = 'GLC'
        zoaCmds(710)%execFunc => updateVarCodes

        ! Edge-thickness listing (typed-surface sag; verification vehicle for
        ! the optimizer's MNE/MAE general constraints).
        zoaCmds(711)%cmd = 'ETH'
        zoaCmds(711)%execFunc => execETH

        ! Optimizer general constraints (set inside the AUT/TAR loop).
        zoaCmds(712)%cmd = 'MXT'
        zoaCmds(712)%execFunc => updateGeneralConstraint
        zoaCmds(713)%cmd = 'MNT'
        zoaCmds(713)%execFunc => updateGeneralConstraint
        zoaCmds(714)%cmd = 'MNE'
        zoaCmds(714)%execFunc => updateGeneralConstraint
        zoaCmds(715)%cmd = 'MNA'
        zoaCmds(715)%execFunc => updateGeneralConstraint
        zoaCmds(716)%cmd = 'MAE'
        zoaCmds(716)%execFunc => updateGeneralConstraint

        ! Diagnostic: report which command words fell through to the legacy
        ! router this session (drives data-driven retirement of NAMES/CMDER).
        zoaCmds(717)%cmd = 'FALLBACK'
        zoaCmds(717)%execFunc => execFallbackReport

        zoaCmds(718)%cmd = 'EPD'
        zoaCmds(718)%execFunc => setEPD


    end subroutine

    function startCodeVLensUpdateCmd(iptCmd) result(boolResult)

        character(len=*) :: iptCmd
        integer :: ii
        logical :: boolResult
        integer :: spacePos
        character(len=40) :: valStr

        boolResult = .FALSE.

        ! Bare VAR is the legacy wavefront variance and bare CA a legacy word;
        ! the CODE V forms take arguments (checked here: a word the front door
        ! declines comes back through CMDER's hook)
        if (trim(iptCmd) == 'VAR' .or. trim(iptCmd) == 'CA') then
            if (len_trim(adjustl(currentCommand)) <= len_trim(iptCmd)) return
        end if

        if (cmd_loop == PRV_LOOP) then
            call prvLine(currentCommand)
            boolResult = .TRUE.
            return
        end if

        ! RAD plot settings.  Not registered commands: NRD is also a legacy
        ! KDP command (CAPFN pupil grid), and a registered word that falls
        ! back to the legacy parser comes straight back here (CMDER's hook).
        if (cmd_loop == ID_PLOTTYPE_RAD) then
            select case (trim(iptCmd))
            case ('NRD')
                call radSetNRD(currentCommand); boolResult = .TRUE.; return
            case ('PER')
                call radSetPER(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! FMA options (NRD is also a legacy command; see RAD above).
        if (cmd_loop == ID_PLOTTYPE_FMA) then
            select case (trim(iptCmd))
            case ('FFD', 'NFX', 'NFY', 'NRD', 'XMI', 'XMA', 'YMI', 'YMA', 'LIS')
                call fmaSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! SPO options (ORI is FOO's plot origin and a lens-draw word elsewhere;
        ! ANN the annotations)
        if (cmd_loop == SPO_LOOP) then
            if (trim(iptCmd) == 'ORI' .or. trim(iptCmd) == 'ANN') then
                call spoSetOption(currentCommand); boolResult = .TRUE.; return
            end if
        end if

        ! AUT / TAR (a saved merit block): RAY Rk Fj x y defines a user
        ! reference ray (RAY is the legacy single-ray trace elsewhere)
        if ((cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP) .and. trim(iptCmd) == 'RAY') then
            call defineUserRay(currentCommand); boolResult = .TRUE.; return
        end if
        ! AUT / TAR / UPD CON: pupil points (ENT), user-defined error function
        ! terms (ABR) and the wavefront wizard (OPDGRID)
        if (cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP .or. cmd_loop == CON_UPDATE_LOOP) then
            select case (trim(iptCmd))
            case ('ENT'); call definePupilPoint(currentCommand); boolResult = .TRUE.; return
            case ('ABR'); call addAberrationTerms(currentCommand); boolResult = .TRUE.; return
            case ('OPDGRID'); call opdGridWizard(currentCommand); boolResult = .TRUE.; return
            case ('DSP'); call displayOperand(currentCommand); boolResult = .TRUE.; return
            end select
        end if
        ! AUT / TAR (a saved merit block): INT Y|N, interactive optimization
        ! (INT is a legacy word elsewhere)
        if ((cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP .or. cmd_loop == CON_UPDATE_LOOP) &
            .and. trim(iptCmd) == 'INT') then
            call setOptimInteractive(currentCommand); boolResult = .TRUE.; return
        end if
        ! AUT / TAR: the error function controls (DEL, OBS, SAP, ... mean
        ! other things outside it)
        if (cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP) then
            select case (trim(iptCmd))
            case ('ERR', 'DEL', 'WTA', 'OBS', 'SAP', 'MER', 'SAG', 'DMD', 'WTC', 'WFR')
                call setErrorFunctionOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if
        ! UPD CON (how the optimizer window changes a setting without running
        ! AUT): the same controls, except WTC (it needs the constraint just
        ! entered) and a DEL that is not DEL x (DEL CON n keeps its meaning).
        if (cmd_loop == CON_UPDATE_LOOP) then
            select case (trim(iptCmd))
            case ('ERR', 'WTA', 'OBS', 'SAP', 'MER', 'SAG', 'DMD', 'WFR')
                call setErrorFunctionOption(currentCommand); boolResult = .TRUE.; return
            case ('DEL')
                block
                    use command_utils, only: isInputNumber
                    character(len=80) :: dtok(4)
                    integer :: nd
                    call parse(trim(currentCommand), ' ', dtok, nd)
                    if (nd == 2) then
                        if (isInputNumber(trim(dtok(2)))) then
                            call setErrorFunctionOption(currentCommand); boolResult = .TRUE.; return
                        end if
                    end if
                end block
            end select
        end if

        ! FIE options (LSA, ZFO, FFD mean other things elsewhere)
        if (cmd_loop == ID_PLOTTYPE_AST) then
            select case (trim(iptCmd))
            case ('LSA', 'ZFO', 'FFD')
                call fieSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! RIM options (WFR: wave instead of ray aberration)
        if (cmd_loop == ID_PLOTTYPE_RIM) then
            if (trim(iptCmd) == 'WFR') then
                call rimSetOption(currentCommand); boolResult = .TRUE.; return
            end if
        end if

        ! MTF options: NRD (the pupil grid; the legacy NRD outside), and in
        ! MTF THF, FRE (the frequency charted through focus)
        if (cmd_loop == ID_PLOTTYPE_MTF .or. cmd_loop == ID_PLOTTYPE_MTF_THF) then
            if (trim(iptCmd) == 'NRD' .or. trim(iptCmd) == 'PLO' .or. &
            &   (trim(iptCmd) == 'FRE' .and. cmd_loop == ID_PLOTTYPE_MTF_THF)) then
                call mtfSetOption(currentCommand); boolResult = .TRUE.; return
            end if
        end if

        ! PMA display options; LIS (the listing is the Data tab) in PMA, PSF
        ! and MTF, and DIS in PSF.
        if (cmd_loop == ID_PLOTTYPE_OPD) then
            select case (trim(iptCmd))
            case ('DIS', 'CON', 'ADW', 'RAN', 'LIS', 'PLO', 'ZFR')
                call pmaSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if
        if (cmd_loop == ID_PLOTTYPE_PSF .or. cmd_loop == ID_PLOTTYPE_MTF .or. &
        &   cmd_loop == ID_PLOTTYPE_MTF_THF) then
            if (trim(iptCmd) == 'LIS' .or. (trim(iptCmd) == 'DIS' .and. cmd_loop == ID_PLOTTYPE_PSF)) then
                call pmaSetOption(currentCommand); boolResult = .TRUE.; return
            end if
        end if

        ! SINRAYTRA options (PX/PY/HX/HY/COO are claimed only inside it).
        if (cmd_loop == ID_SINRAYTRA_TAB) then
            select case (trim(iptCmd))
            case ('HX', 'HY', 'PX', 'PY', 'COO')
                call srtSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! FOO options (NRD and AZI are commands outside FOO).
        if (cmd_loop == ID_PLOTTYPE_FOO) then
            select case (trim(iptCmd))
            case ('SUR', 'BOU', 'NRD', 'RAR', 'AZI', 'DAP', 'ORI', 'LIS', &
            &     'CLE', 'OBS', 'SKI', 'FUL', 'LST', 'LEG', 'DOT', 'DSI', 'SSI', &
            &     'SF', 'SFX', 'SFY', 'FLD', 'SNB', 'SLB', 'LLA', 'SAP', 'WED')
                call fooSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! FAB options (SUR, SAG, BES, ... mean other things outside FAB).
        if (cmd_loop == FAB_LOOP) then
            select case (trim(iptCmd))
            case ('SUR', 'IND', 'SPA', 'SAG', 'BES', 'FRI', 'SLO', 'ZLI', 'GSC')
                call fabSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! TRA options (FUL/NRD mean other things outside TRA).
        if (cmd_loop == TRA_LOOP) then
            select case (trim(iptCmd))
            case ('FUL', 'NRD', 'PLI')
                call traSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! WAV options.  BES/NRD/WTF mean other things outside WAV, so they
        ! are claimed only while the option is open.
        if (cmd_loop == WAV_LOOP) then
            select case (trim(iptCmd))
            case ('BES', 'NOM', 'THR', 'RFO', 'NRD', 'WTF', 'CPL')
                call wavSetOption(currentCommand); boolResult = .TRUE.; return
            end select
        end if

        ! (VIE-loop setting subcommands NUMRAYS/DRAWSI/DRAWSF/ELEV/AZI/ORIENT are
        !  now registered CodeV commands routed to adjustVieSettings, below.)

        do ii=1,size(zoaCmds)
        if (iptCmd == zoaCmds(ii)%cmd) then
            if (cmd_loop == TOW_LOOP .AND. iptCmd /= 'GO') then
                if (len(trim(cmdTOW)) == 0) then
                    cmdTOW = currentCommand
                else
                    cmdTOW = trim(cmdTOW)//'; '//currentCommand
                end if
                boolResult = .TRUE.
                return
            end if
                
            if (.not. associated(zoaCmds(ii)%execFunc)) then
                print *, "BUG: null execFunc for cmd=[", trim(zoaCmds(ii)%cmd), "] iptCmd=[", trim(iptCmd), "] ii=", ii
                boolResult = .FALSE.
                return
            end if
            call zoaCmds(ii)%execFunc(currentCommand)
            boolResult = .TRUE.
            return
        end if
        end do

        ! Inside AUT / TAR / UPD CON, any optimizer operand name is a merit
        ! entry (CT S3 > 2, OAL S1..5 = 20, ...).  Outside those loops such
        ! words (OAL, EXP, ...) keep their legacy meaning.
        if (cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP .or. cmd_loop == CON_UPDATE_LOOP) then
            block
                use optim_types, only: isNameInEvaluatorList
                ! (the full first word: iptCmd is cut to 8 characters, and
                ! a user-defined @NAME can be longer)
                character(len=80) :: w1
                integer :: sp
                sp = index(trim(adjustl(currentCommand))//' ', ' ')
                w1 = adjustl(currentCommand)
                w1 = w1(1:sp-1)
                if (isNameInEvaluatorList(trim(w1)) > 0) then
                    call updateConstraint(currentCommand)
                    boolResult = .TRUE.
                    return
                end if
            end block
        end if

        select case (iptCmd)
           
        case('GO')
            CALL executeGo()
            boolResult = .TRUE.
            return
         
        case ('PIM')
            call setParaxialImageSolve()
            boolResult = .TRUE.
            return
        ! (EPD is now a normal zoaCmds entry -> setEPD(iptStr), caught by the
        !  registry loop above.)
        ! case ('CUY')
        !     call setCurvature()
        !     boolResult = .TRUE.
        !     return             
            
        case ('SETC')
            call execSetCodeVCmd()
            boolResult = .TRUE.
            return              

        end select

        ! Handle Sk separately
        ! IF(isSurfCommand(iptCmd)) then
        !     CALL setSurfaceCodeVStyle(iptCmd)
        !     return
        !   END IF

    end function

    ! New-first dispatch -- "the flip".  Called from PRO3's per-instruction
    ! loop immediately BEFORE `CALL CONTRO`, once the parse globals
    ! (WC/WQ/W1..W5/S/DF/SQ/SST/STI) and currentCommand are fully populated.
    ! At CMD level a registered CodeV command is dispatched straight to its
    ! handler, so it bypasses CONTRO's NAMES-validation gate and the legacy
    ! CMDER/level machinery -- new commands no longer need a NAMES entry and
    ! never touch the legacy dispatch.  Everything else (legacy words, other
    ! program levels) falls through to CONTRO unchanged.
    !
    ! This mirrors the existing CMDER hook (`startCodeVLensUpdateCmd(WC)` at
    ! CMDER.f90:426) exactly -- same globals, same handler -- only moved one
    ! step earlier, ahead of the NAMES gate.  Gated to F1==1 (CMD level): the
    ! lens-update (F6) hook stays inside CONTRO because its dispatch is
    ! conditioned on CONTG level validation we must not skip.  Verified: no
    ! CMDER pre-hook special case (LEN NEW, '?', spectral START/WAVLN/ITF...,
    ! *TST, MACROUI) is a registered zoaCmd, so nothing is shadowed.
    ! Front-door dispatch for one command segment (already split on ';' by
    ! PROCESKDP) -- "the flip".  Runs BEFORE the legacy parser: at CMD level a
    ! registered CodeV command is handled directly, so it never enters
    ! PROCES/PRO3/CONTRO and never touches the legacy tokenizer or NAMES gate.
    ! Returns .false. (and records the word for retirement telemetry) when the
    ! caller should fall back to `INPUT = seg; CALL PROCES` -- the legacy parser
    ! then runs its full tokenization for that segment exactly as before.
    !
    ! Every registered zoaCmds handler self-tokenizes currentCommand (the
    ! former wrap_* legacy bridges, which read the DATMAI parse globals, were
    ! moved back into CMDER), so front-dooring a command -- before PRO3 has
    ! populated those globals -- is safe.  Case is folded to upper to match
    ! PRO2's `CALL UPPER`.  Only the common space-delimited form is
    ! front-doored; anything else (comma-attached word, non-CMD level) falls
    ! through to the legacy parser, which handles it -- graceful, never a miss.
    ! The CMDER:426 hook remains as the safety net for commands that reach
    ! PROCES directly (kdp_exec, legacy-internal INPUT=).
    function dispatchCodeVSegment(seg) result(handled)
        use DATMAI, only: F1
        character(len=*), intent(in) :: seg
        logical :: handled
        character(len=1024) :: segU
        ! as long as the segment itself: parse stops with a runtime error on a
        ! word longer than its token buffer (a long folder or file name)
        character(len=1024) :: tokens(40)
        integer :: numTokens
        character(len=8)   :: token

        handled = .FALSE.
        if (len_trim(seg) == 0) return
        ! A PRV ... END block is read at any level: a lens file has it
        ! inside LEN ... GO, at lens input.
        if (cmd_loop == PRV_LOOP .or. uppercase(trim(adjustl(seg))) == 'PRV') then
            currentCommand = uppercase(trim(adjustl(seg)))
            currentCommandRaw = trim(adjustl(seg))
            if (cmd_loop == PRV_LOOP) then
                call prvLine(currentCommand)
            else
                call execPRV(currentCommand)
            end if
            handled = .TRUE.
            return
        end if
        if (F1 /= 1) return                     ! CMD level only

        ! Fold case for the command-word lookup, but PROTECT quoted strings
        ! (strings::uppercase does this): a title like TIT 'OSDmirror' keeps
        ! its case in currentCommand rather than being force-uppercased.
        segU = uppercase(adjustl(seg))
        ! In AUT (and TAR / UPD CON) a constraint is NAME = value, NAME > a < b;
        ! CODE V does not need blanks around = < > (EFL=20, imd=0).
        if (cmd_loop == AUT_LOOP .or. cmd_loop == TAR_LOOP .or. cmd_loop == CON_UPDATE_LOOP) &
            segU = spaceRelations(segU)
        call parse(trim(segU), ' ', tokens, numTokens)
        if (numTokens < 1) return
        token = tokens(1)                       ! len-8 truncation on assignment

        ! currentCommand is the case-folded form PRO3 would have set (quoted
        ! strings kept their case in the fold above); handlers self-tokenize it.
        currentCommand = trim(segU)
        currentCommandRaw = trim(adjustl(seg))
        ! A MULTIPLOT page records its script: every command at its level,
        ! except the GO that closes the page (appended when it is drawn)
        block
            use plot_composer, only: comp_active, comp_record
            if (comp_active()) then
                if (.not. (token == 'GO' .and. cmd_loop == 0)) call comp_record(seg)
            end if
        end block
        ! TOW collects everything up to its GO -- legacy commands too (FIR,
        ! which is not a zoaCmd, used to run at once, to the console)
        if (cmd_loop == TOW_LOOP .and. token /= 'GO') then
            if (len_trim(cmdTOW) == 0) then
                cmdTOW = trim(adjustl(seg))
            else
                cmdTOW = trim(cmdTOW)//'; '//trim(adjustl(seg))
            end if
            handled = .TRUE.
            return
        end if
        handled = startCodeVLensUpdateCmd(token)
        if (.not. handled) call recordFallback(token)
    end function

    ! Blanks around each = < > outside quotes ("EFL=20" -> "EFL = 20").
    function spaceRelations(t) result(o)
        character(len=*), intent(in) :: t
        character(len=len(t)+60) :: o
        integer :: i, k
        character :: q
        o = ''
        k = 0
        q = ' '
        do i = 1, len_trim(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
            else if (t(i:i) == "'" .or. t(i:i) == '"') then
                q = t(i:i)
            else if (index('=<>', t(i:i)) > 0 .and. k + 3 <= len(o)) then
                o(k+1:k+3) = ' '//t(i:i)//' '
                k = k + 3
                cycle
            end if
            if (k + 1 > len(o)) exit
            o(k+1:k+1) = t(i:i)
            k = k + 1
        end do
    end function spaceRelations

    ! Fallback telemetry: tallies command words that fell through to a legacy
    ! router (a word never observed here over real use + the test suite is a
    ! deletion candidate).  level is 'CMD' (default) or 'LENS' (the lens-update
    ! level, recorded by CONTRO before LENUP).  In-memory always; when the env
    ! var ZOA_FALLBACK_LOG names a file, each word is also appended there --
    ! 'WORD' for the CMD level, 'WORD<tab>LENS' for the lens-update level -- so
    ! a `meson test` run produces a corpus.
    subroutine recordFallback(word, level)
        character(len=*), intent(in) :: word
        character(len=*), intent(in), optional :: level
        integer :: i, u, ios
        character(len=8) :: w
        character(len=4) :: lv
        logical :: found

        w = adjustl(word)
        if (w == ' ' .or. w == '?') return       ! blanks/queries are noise
        lv = 'CMD'
        if (present(level)) lv = level

        found = .FALSE.
        do i = 1, nFallback
            if (fallbackWords(i) == w .and. fallbackLevels(i) == lv) then
                fallbackCounts(i) = fallbackCounts(i) + 1
                found = .TRUE.
                exit
            end if
        end do
        if (.not. found .and. nFallback < MAX_FALLBACK) then
            nFallback = nFallback + 1
            fallbackWords(nFallback)  = w
            fallbackLevels(nFallback) = lv
            fallbackCounts(nFallback) = 1
        end if

        if (.not. fbLogChecked) then
            call get_environment_variable('ZOA_FALLBACK_LOG', fbLogFile)
            fbLogOn = (len_trim(fbLogFile) > 0)
            fbLogChecked = .TRUE.
        end if
        if (fbLogOn) then
            open(newunit=u, file=trim(fbLogFile), position='append', &
                 action='write', iostat=ios)
            if (ios == 0) then
                if (lv == 'CMD') then
                    write(u,'(A)') trim(w)
                else
                    write(u,'(A)') trim(w)//achar(9)//trim(lv)
                end if
                close(u)
            end if
        end if
    end subroutine

    ! FALLBACK command: report the legacy-fallback tally, most-hit first.
    !## cmd:      FALLBACK
    !## syntax:   FALLBACK
    !## category: Utilities
    !## desc:     Report the legacy-command fallback tally (retirement telemetry).
    !##
    subroutine execFallbackReport(iptStr)
        character(len=*) :: iptStr
        integer :: i, j, order(MAX_FALLBACK), tmp

        if (nFallback == 0) then
            call zoa_emit("No legacy-fallback commands recorded this session.", "black")
            return
        end if

        do i = 1, nFallback
            order(i) = i
        end do
        ! simple selection sort by count descending (nFallback is small)
        do i = 1, nFallback-1
            do j = i+1, nFallback
                if (fallbackCounts(order(j)) > fallbackCounts(order(i))) then
                    tmp = order(i); order(i) = order(j); order(j) = tmp
                end if
            end do
        end do

        call zoa_emit("Legacy-fallback command tally (word: hits; (U L) = lens-update level):", "black")
        do i = 1, nFallback
            if (fallbackLevels(order(i)) == 'LENS') then
                call zoa_emit("  "//fallbackWords(order(i))//" (U L) : "// &
                     & trim(int2str(fallbackCounts(order(i)))), "black")
            else
                call zoa_emit("  "//fallbackWords(order(i))//" : "// &
                     & trim(int2str(fallbackCounts(order(i)))), "black")
            end if
        end do
    end subroutine
     
    ! Would like to move these cmd_parser to command-utils, but there is a circulat
    ! dependency due to updateTerminalLog I need to solve.  Sigh.
    subroutine cmd_parser_get_real_pair(tokens, real1, real2, real1Bounds, real2Bounds) 
    ! Look for 2 and only 2 inputs that don't have a string character in them    
        use command_utils, only: isInputNumber
        implicit none
        character(len=*), dimension(:) :: tokens
        real(kind=real64) :: real1, real2
        real(kind=real64) :: tmpVal
        real, dimension(2), optional :: real1Bounds
        real, dimension(2), optional :: real2Bounds
        integer :: i, numRealInputs 

        numRealInputs = 0

        if(size(tokens) > 1) then
            do i=2,size(tokens)
                if (isInputNumber(tokens(i))) then
                    numRealInputs = numRealInputs + 1
                    select case(numRealInputs)
                    case (1)
                        if (present(real1Bounds)) then
                            tmpVal = str2real8(tokens(i))
                            if (tmpVal >= real1Bounds(1) .AND. tmpVal <= real1Bounds(2)) then
                                real1 = tmpVal
                            else
                                call zoa_emit("Error:  Real 1 Input Outside Bounds "//trim(tokens(i)), "red")
                                return
                            end if
                        else
                            real1 = str2real8(tokens(i))
                        end if

                    case (2)
                        if (present(real2Bounds)) then
                            tmpVal = str2real8(tokens(i))
                            if (tmpVal >= real1Bounds(1) .AND. tmpVal <= real1Bounds(2)) then
                                real2 = tmpVal
                            else
                                call zoa_emit("Error:  Real 2 Input Outside Bounds "//trim(tokens(i)), "red")
                                return
                            end if
                        else
                            real2 = str2real8(tokens(i))
                        end if                        
                      
                    case default
                        call zoa_emit("Warning:  Detected more than two valid inputs.  Ignoring "//trim(tokens(i)), "red")

                    end select
                end if
            end do
        end if        

    
    end subroutine

    ! Word i of the command as the user typed it (case kept), for file names:
    ! the front door folds the whole line to upper case, so SAV/RES of
    ! 'shafGauss_3' used to write/look for SHAFGAUSS_3.ZOA (wrong on a
    ! case-sensitive file system, and not what was typed).  Uses
    ! currentCommandRaw only when it is this command (its word i folds to
    ! the token the handler parsed); otherwise returns the folded token.
    function rawCommandWord(i, folded) result(w)
        integer, intent(in) :: i
        character(len=*), intent(in) :: folded
        character(len=1024) :: w
        character(len=1024) :: rt(40)
        integer :: n
        w = folded
        call parse(trim(currentCommandRaw), ' ', rt, n)
        if (n >= i) then
            if (trim(uppercase(trim(rt(i)))) == trim(folded)) w = rt(i)
        end if
    end function

    function cmd_parser_get_integer_range(iptStr, intArr) result(goodResult)
        use command_utils, only: isInputNumber
        implicit none
        logical :: goodResult
        character(len=*) :: iptStr
        integer, allocatable :: intArr(:)
        integer :: i, s0, sf, dotLoc

        goodResult = .FALSE.
        ! Check for ellipsis
        dotLoc = index(iptStr,'..') 
        if(dotLoc > 0) then
            ! Require input to be i..k

            if(isInputNumber(iptStr(2:dotLoc-1)).AND. &
            &  isInputNumber(iptStr(dotLoc+2:len(iptStr)))) then
               goodResult = .TRUE.
               s0 = str2int(iptStr(1:dotLoc-1))
               sf = str2int(iptStr(dotLoc+2:len(iptStr)))
               intArr = (/ (i,i=s0,sf)/)
            else
                call zoa_emit("Error:  Could not convert input to X..Y "//iptStr, "red")
            end if
        else ! No dots found
            if(isInputNumber(iptStr)) then
            goodResult = .TRUE.
            ! Assignment auto-(re)allocates, so this is safe even when the
            ! caller invokes us again for another token of the same prefix
            ! (e.g. "f1 f2"); explicit allocate() would abort as already
            ! allocated. Repeated bare tokens are last-wins; use "f1..k"
            ! to request a range.
            intArr = [ str2int(iptStr) ]
            end if
        end if


    end function
    

    function cmd_parser_get_int_input_for_prefix(prefix, tokens) result(intArr)
        use global_widgets, only: sysConfig
        use command_utils, only: isInputNumber

        implicit none
        character(len=*) :: prefix
        character(len=*), dimension(:) :: tokens
        integer, allocatable :: intArr(:)
        integer :: i
        logical :: userDefined 

        userDefined = .FALSE.
        
        if(size(tokens) > 1) then
            do i=2,size(tokens)
                if (uppercase(tokens(i)(1:len(prefix))) == uppercase(prefix) ) then
                    userDefined = cmd_parser_get_integer_range(tokens(i)(2:len(tokens(i))), intArr)

                    !if (isInputNumber(tokens(i)(2:len(tokens)))) then
                    !    userDefined = .TRUE.
                    !    allocate(fields(1))
                    !    fields = str2int(tokens(i)(2:len(tokens)))
                    !end if
                end if
                !call LogTermFOR("Tokens "// tokens(i))

            end do
        end if

        !Default is all fields
        if (.NOT.userDefined) then

            select case (prefix)

            case ('f')
                intArr =  (/ (i,i=1,sysConfig%numFields)/)
            case ('w')
                intArr =  (/ (i,i=1,sysConfig%numWavelengths)/)
            case default
                allocate(intArr(1))
                intArr(1) = 0

            end select
        end if




    end function

    !## cmd:      XOFF
    !## syntax:   XOFF X
    !## category: Analysis
    !## desc:     Set the chief-ray X offset for the wavefront calculation.
    !##
    subroutine execXOFF(iptStr)
        use command_utils, only: isInputNumber

        implicit none
        !class(zoa_cmd) :: self
        character(len=*) :: iptStr

        character(len=80) :: tokens(40)
        integer :: numTokens
        INTEGER VIEXOF,VIEYOF, VIEROT
  
        COMMON/OFFVIE/VIEXOF,VIEYOF,VIEROT


        call parse(trim(iptStr), ' ', tokens, numTokens) 

        if (numTokens==2) then
            if (isInputNumber(tokens(2))) then
                VIEXOF = INT(str2real8(tokens(2)))
            end if
        end if

    end subroutine

    !## cmd:      YOFF
    !## syntax:   YOFF X
    !## category: Analysis
    !## desc:     Set the chief-ray Y offset for the wavefront calculation.
    !##
    subroutine execYOFF(iptStr)
        use command_utils, only: isInputNumber

        implicit none
        !class(zoa_cmd) :: self
        character(len=*) :: iptStr

        character(len=80) :: tokens(40)
        integer :: numTokens
        INTEGER VIEXOF,VIEYOF, VIEROT
  
        COMMON/OFFVIE/VIEXOF,VIEYOF,VIEROT


        call parse(trim(iptStr), ' ', tokens, numTokens) 

        if (numTokens==2) then
            if (isInputNumber(tokens(2))) then
                VIEYOF =  INT(str2real8(tokens(2)))
            end if
        end if

    end subroutine

    !## cmd:      FRZ
    !## syntax:   FRZ
    !## category: Optimization
    !## desc:     Freeze all variables (clear optimization variable codes).
    !##
    subroutine execFreeze(iptStr)
        
        use optim_types, only: optim
        

        implicit none

        character(len=*) :: iptStr     
        character(len=80) :: tokens(40)
        integer :: numTokens
        
        call parse(trim(iptStr), ' ', tokens, numTokens) 

        if(numTokens == 2) then
            if (tokens(2) == 'SA') then
                call optim%freezeAllSurfaces()
            end if
            if (tokens(2) == 'CON') then
                call optim%removeAllConstraints()
            end if

        else
            call zoa_emit("Error!  FRZ must include a qualifier, such as SA to freeze control variables", "red")
        end if
        

    end subroutine

    !## cmd:      ROF
    !## syntax:   ROF [item ...] ['Fw.d']
    !## category: Analysis
    !## desc:     Ray output format for RSI and SIN: the items listed per surface --
    !##           X Y Z (intersection), L M N (direction cosines after the surface),
    !##           TNX TNY (direction tangents), AOI AOR (angles of incidence and
    !##           refraction, degrees), LEN (path length from the previous surface),
    !##           SRL SRM SRN (surface normal) -- and the number format ('F12.8').
    !##           ROF alone restores the defaults (RSI's X Y Z XANG YANG listing;
    !##           SIN lists X Y Z TNX TNY LEN).
    !##
    subroutine execROF(iptStr)
        use strings, only: parse
        implicit none
        character(len=*) :: iptStr
        character(len=80) :: tokens(40), t
        integer :: numTokens, i, n, w, d, ios, p
        character(len=4) :: items(ROF_MAX)
        logical :: fmtGiven

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 1) then
            nRof = 0; rofItems = ''; rofW = 14; rofD = 6
            return
        end if
        n = 0; fmtGiven = .false.; w = rofW; d = rofD
        do i = 2, numTokens
            t = tokens(i)
            if (t(1:1) == "'" .or. t(1:1) == '"') then
                ! 'Fw.d'
                t = t(2:)
                p = index(t, "'") + index(t, '"')
                if (p > 0) t = t(1:p-1)
                ios = 1
                p = index(t, '.')
                if (t(1:1) == 'F' .and. p > 2) then
                    read(t(2:p-1), *, iostat=ios) w
                    if (ios == 0) read(t(p+1:), *, iostat=ios) d
                end if
                if (ios /= 0 .or. w < 4 .or. w > 30 .or. d < 0 .or. d > w - 3) then
                    call zoa_emit("Error:  ROF: expected a format like 'F12.6' (width 4..30)", "red")
                    return
                end if
                fmtGiven = .true.
                cycle
            end if
            select case (trim(t))
            case ('X', 'Y', 'Z', 'L', 'M', 'N', 'TNX', 'TNY', 'AOI', 'AOR', 'LEN', 'SRL', 'SRM', 'SRN')
                if (n == ROF_MAX) then
                    call zoa_emit("Error:  ROF: at most 15 items", "red"); return
                end if
                n = n + 1
                items(n) = trim(t)
            case default
                call zoa_emit("Error:  ROF: unknown item "//trim(t)// &
                &   " (X Y Z L M N TNX TNY AOI AOR LEN SRL SRM SRN, or 'Fw.d')", "red")
                return
            end select
        end do
        if (n > 0) then
            nRof = n; rofItems = ''; rofItems(1:n) = items(1:n)
        else if (fmtGiven .and. nRof == 0) then
            ! a format alone: CODE V's default items
            nRof = 6; rofItems = ''
            rofItems(1:6) = [character(len=4) :: 'X', 'Y', 'Z', 'TNX', 'TNY', 'LEN']
        end if
        rofW = w; rofD = d
    end subroutine execROF

    ! One ray's data per surface s0..s1, the ROF items in the ROF format
    ! (a value too wide for it is written in E format).  rr is RAYRAY's
    ! layout, columns lo.. (the object surface first).
    subroutine printRayTable(rr, lo, s0, s1, items)
        use kdp_utils, only: OUTKDP
        use iso_fortran_env, only: real64
        implicit none
        integer, intent(in) :: lo, s0, s1
        real(real64), intent(in) :: rr(:, lo:)
        character(len=*), intent(in) :: items(:)
        character(len=1000) :: line
        character(len=40) :: cell, fmtF, fmtE
        real(real64) :: v, rad2deg
        integer :: s, k, p

        rad2deg = 45.0_real64/atan(1.0_real64)
        write(fmtF, '("(F",I0,".",I0,")")') rofW, rofD
        write(fmtE, '("(ES",I0,".",I0,")")') rofW, max(1, min(rofD, rofW - 7))
        line = 'SURF'
        p = 4
        do k = 1, size(items)
            line(p+1:p+rofW+1) = repeat(' ', rofW + 1 - len_trim(items(k)))//trim(items(k))
            p = p + rofW + 1
        end do
        call OUTKDP(trim(line))
        do s = s0, s1
            write(line, '(I4)') s
            p = 4
            do k = 1, size(items)
                v = rayItemValue(rr(:, s), items(k))
                write(cell, fmtF) v
                if (index(cell(1:rofW), '*') > 0) write(cell, fmtE) v
                line(p+1:p+rofW+1) = ' '//cell(1:rofW)
                p = p + rofW + 1
            end do
            call OUTKDP(trim(line))
        end do
    contains
        real(real64) function rayItemValue(c, item) result(r)
            real(real64), intent(in) :: c(:)
            character(len=*), intent(in) :: item
            select case (trim(item))
            case ('X'); r = c(1)
            case ('Y'); r = c(2)
            case ('Z'); r = c(3)
            case ('L'); r = c(4)
            case ('M'); r = c(5)
            case ('N'); r = c(6)
            case ('LEN'); r = c(8)
            case ('AOI'); r = acos(max(-1.0_real64, min(1.0_real64, c(9))))*rad2deg
            case ('AOR'); r = acos(max(-1.0_real64, min(1.0_real64, c(10))))*rad2deg
            case ('SRL'); r = c(13)
            case ('SRM'); r = c(14)
            case ('SRN'); r = c(15)
            case ('TNX', 'TNY')
                if (c(6) == 0.0_real64) then
                    r = huge(1.0_real64)
                else if (trim(item) == 'TNX') then
                    r = c(4)/c(6)
                else
                    r = c(5)/c(6)
                end if
            case default; r = 0.0_real64
            end select
        end function rayItemValue
    end subroutine printRayTable

    ! This is a very important command that performs ray traces for a user defined
    ! number of field points, wavelengths, and relative aperture locations
    ! The output depends on the cmd level
    ! For normal operation a table will be output with the results
    ! If in VIE level it will save the rays intersection coordinates for use with plooting
    ! Format RSI fi..k wi..k relApeX relApeY
    !## cmd:      RSI
    !## syntax:   RSI [Fk|Fi..j] [Wn] XR YR  |  RSI Fk Rs  |  RSI [Wn] XR YR thXR thYR
    !## category: Analysis
    !## desc:     Trace a single ray and list it surface by surface (see ROF).
    !##           XR YR are relative pupil coordinates; without Fk the ray is
    !##           on axis, without Wn at the reference wavelength (CODE V's
    !##           defaults).  Rs (R1..R5) is a reference ray of field Fk,
    !##           vignetting included; thXR thYR give a relative field.
    !##
    subroutine execRSI(iptStr)
        use global_widgets, only: sysConfig, curr_lens_data
        use command_utils, only : isInputNumber
        use strings, only: parse
        use DATLEN, only: RAYRAY, NEWOBJ, NEWIMG, RAYEXT
        use DATMAI, only: PII, TWOPII
        use result_builder
        use mod_kdp_api, only: kdp_fob, kdp_ray
        use iso_fortran_env, only: real64

        implicit none

        character(len=*) :: iptStr
        character(len=80) :: tokens(40)
        integer :: numTokens
        integer, allocatable :: fields(:), wavelengths(:)
        real(kind=real64) :: relApeX, relApeY
        integer :: i, j
        integer :: nrayWavs, nrayFields
        logical :: multipleRays
        integer :: nNum
        real(kind=real64) :: numVals(4), fieldX, fieldY
        logical :: fieldGiven
        integer :: refRay
        real(kind=real64) :: vig(4)

        ! Structured-result locals
        integer :: nsurfs, surf_idx, nrows
        character(len=16), allocatable :: row_labels(:)
        character(len=8), parameter :: col_labels(5) = &
            ['X    ', 'Y    ', 'Z    ', 'XANG ', 'YANG ']
        real(real64), allocatable :: tdata(:,:)
        real(real64) :: xa, ya, deg_per_rad
        character(len=8) :: surf_label

        ! Defaults
        relApeX = 0.0
        relApeY = 0.0

        call parse(trim(iptStr), ' ', tokens, numTokens)

        ! Rs: a reference ray (R1 chief, R2/R3 upper/lower, R4/R5 +X/-X rim)
        refRay = 0
        do i = 2, numTokens
            if (tokens(i)(1:1) == 'R' .and. len_trim(tokens(i)) == 2) then
                if (index('12345', tokens(i)(2:2)) > 0) then
                    refRay = index('12345', tokens(i)(2:2))
                    ! (drop it: the other parsers see only F/W and numbers)
                    tokens(i:numTokens-1) = tokens(i+1:numTokens)
                    numTokens = numTokens - 1
                    exit
                end if
            end if
        end do

        ! CODE V's RSI XR YR thXR thYR: pupil X Y and relative field X Y -- one
        ! ray at that field, at the reference wavelength unless Wk is given.
        nNum = 0
        do i = 2, numTokens
            if (isInputNumber(trim(tokens(i)))) then
                nNum = nNum + 1
                if (nNum <= 4) numVals(nNum) = str2real8(trim(tokens(i)))
            end if
        end do
        if (nNum == 3 .or. nNum > 4) then
            call zoa_emit("Error:  expected RSI [Fk] [Wk] XR YR  or  RSI [Wk] XR YR thXR thYR", "red")
            return
        end if
        fieldGiven = nNum == 4
        if (fieldGiven) then
            relApeX = numVals(1); relApeY = numVals(2)
            fieldY = numVals(4); fieldX = numVals(3)
            allocate(fields(1)); fields(1) = 0
            if (any([(tokens(i)(1:1) == 'W', i = 2, numTokens)])) then
                wavelengths = cmd_parser_get_int_input_for_prefix('w', tokens(1:numTokens))
            else
                allocate(wavelengths(1)); wavelengths(1) = sysConfig%getRefWavelengthIndex()
            end if
        else
            ! CODE V defaults: on axis without Fk, the reference wavelength
            ! without Wk
            if (any([(tokens(i)(1:1) == 'F', i = 2, numTokens)])) then
                fields = cmd_parser_get_int_input_for_prefix('f', tokens(1:numTokens))
            else
                fieldGiven = .true.
                fieldX = 0.0_real64; fieldY = 0.0_real64
                allocate(fields(1)); fields(1) = 0
            end if
            if (any([(tokens(i)(1:1) == 'W', i = 2, numTokens)])) then
                wavelengths = cmd_parser_get_int_input_for_prefix('w', tokens(1:numTokens))
            else
                allocate(wavelengths(1)); wavelengths(1) = sysConfig%getRefWavelengthIndex()
            end if
            call cmd_parser_get_real_pair(tokens(1:numTokens), relApeX, relApeY, &
            & real1Bounds=[-1.0,1.0], real2Bounds=[-1.0,1.0])
        end if
        if (refRay > 0 .and. (fieldGiven .or. nNum > 0)) then
            call zoa_emit("Error:  RSI: a reference ray goes with a field and no pupil "// &
            &             "coordinates: RSI Fk Rs", "red")
            return
        end if
        !fields = cmd_parser_get_fields(tokens(1:numTokens))
        do i=1,size(fields)
            call LogTermFOR("RSI fields are "//int2str(fields(i)))

        end do
        do i=1,size(wavelengths)
            call LogTermFOR("RSI wavelengths are "//int2str(wavelengths(i)))
        end do

        call LogTermFOR("Relative X Aperture is " // real2str(relApeX))
        call LogTermFOR("Relative Y Aperture is " // real2str(relApeY))

        nrayWavs   = size(wavelengths)
        nrayFields = size(fields)
        multipleRays = (nrayWavs * nrayFields > 1)

        ! Now that we have inputs, trace all rays needed.
        do i = 1,nrayWavs
        do j = 1,nrayFields
            !SAVE_KDP(1)=SAVEINPT(1)

            ! TODO:  Put COLRAY value into sysConfig (current field Color)
            !COLRAY = sysConfig%fieldColorCodes(fields(j))
            !WRITE(INPUT, *) "FOB ", )
            if (fieldGiven) then
                call kdp_fob(fieldY, fieldX)
            else
                call kdp_fob(sysConfig%relativeFields(2,fields(j)), sysConfig%relativeFields(1,fields(j)))
            end if
            if (refRay > 0 .and. .not. fieldGiven) then
                vig = sysConfig%getVignetting(fields(j))
                relApeX = 0.0_real64; relApeY = 0.0_real64
                select case (refRay)
                case (2); relApeY =  (1.0_real64 - vig(1))
                case (3); relApeY = -(1.0_real64 - vig(2))
                case (4); relApeX =  (1.0_real64 - vig(3))
                case (5); relApeX = -(1.0_real64 - vig(4))
                end select
            end if
            !REST_KDP(1)=RESTINPT(1)


      ! Add loop for wavelengths
      ! By definition RSI only traces a ray of a single angle
            !SAVE_KDP(1)=SAVEINPT(1)
            call kdp_ray(relApeY, relApeX, real(wavelengths(i), real64))
            if (nRof > 0) then
                ! ROF items: the table of the chosen ray data
                if (RAYEXT) then
                    call printRayTable(RAYRAY(:, NEWOBJ:NEWIMG), NEWOBJ, NEWOBJ, NEWIMG, &
                    &                  rofItems(1:nRof))
                else
                    call zoa_emit("RSI: the ray does not trace", "red")
                end if
            else
                CALL PROCESKDP("PRXYZ ALL")
            end if
            !REST_KDP(1)=RESTINPT(1)
    end do ! fields
   end do  !  wavelengths

        ! --- Populate result_builder from the last traced ray ---
        ! RAYRAY indices run from NEWOBJ to NEWIMG (object surface to image surface).
        ! NEWOBJ is typically 0 (object surface), NEWIMG is the last surface index.
        nsurfs = NEWIMG - NEWOBJ + 1   ! total number of surfaces including object
        nrows  = nsurfs

        allocate(row_labels(nrows))
        allocate(tdata(nrows, 5))

        deg_per_rad = 180.0_real64 / PII

        do surf_idx = 1, nrows
            ! Surface index into RAYRAY: NEWOBJ + surf_idx - 1
            i = NEWOBJ + surf_idx - 1
            write(surf_label, '("S",I0)') i
            row_labels(surf_idx) = trim(surf_label)

            tdata(surf_idx, 1) = RAYRAY(1, i)   ! X
            tdata(surf_idx, 2) = RAYRAY(2, i)   ! Y
            tdata(surf_idx, 3) = RAYRAY(3, i)   ! Z

            ! XANG: RAYRAY(11,i) is UX in radians; apply RS-equivalent wrap then convert to degrees
            xa = RAYRAY(11, i)
            if (xa > PII)     xa = xa - TWOPII
            if (xa < -PII)    xa = xa + TWOPII
            tdata(surf_idx, 4) = xa * deg_per_rad  ! XANG in degrees

            ! YANG: RAYRAY(12,i) is UY in radians; apply RS-equivalent wrap then convert to degrees
            ya = RAYRAY(12, i)
            if (ya > PII)     ya = ya - TWOPII
            if (ya < -PII)    ya = ya + TWOPII
            tdata(surf_idx, 5) = ya * deg_per_rad  ! YANG in degrees
        end do

        call result_begin("raytrace")
        if (fieldGiven) then
            ! (a relative field, not a field number)
            call result_set_meta("field", "("//trim(real2str(fieldX))//", "//trim(real2str(fieldY))//")")
        else
            call result_set_meta("field",   int2str(fields(nrayFields)))
        end if
        call result_set_meta("wavelength", int2str(wavelengths(nrayWavs)))
        call result_set_meta("relApeX", real2str(relApeX))
        call result_set_meta("relApeY", real2str(relApeY))
        if (multipleRays) then
            call result_add_message( &
                "Multiple fields/wavelengths traced; table contains last ray only " // &
                "(f"//int2str(fields(nrayFields))// &
                " w"//int2str(wavelengths(nrayWavs))//")")
        end if

        call result_add_table("ray", row_labels, col_labels, tdata)

        deallocate(row_labels)
        deallocate(tdata)

    end subroutine

    !## cmd:      FIO
    !## syntax:   FIO
    !## category: Analysis
    !## desc:     Print the results of the first-order (paraxial) ray trace.
    !##
    subroutine execFIO(iptStr)

        use global_widgets, only: curr_par_ray_trace, curr_lens_data, sysConfig
        use kdp_utils

        implicit none        

        !class(zoa_cmd) :: self
        character(len=*) :: iptStr
        character(len=80) :: tokens(40)
        character(len=3), dimension(4) :: colHeaders
        real(kind=long), dimension(4,curr_lens_data%num_surfaces):: dataArray

        dataArray(1,:) = curr_par_ray_trace%marginal_ray_height
        dataArray(2,:) = curr_par_ray_trace%marginal_ray_angle        
        dataArray(3,:) = curr_par_ray_trace%chief_ray_height
        dataArray(4,:) = curr_par_ray_trace%chief_ray_angle

        colHeaders(1) = "HMY"
        colHeaders(2) = "UMY"
        colHeaders(3) = "HCY"
        colHeaders(4) = "UCY"

        call OUTKDP('   '//trim(sysConfig%lensTitle))
        call logDataVsSurface(dataArray, colHeaders)
      
        ! call updateTerminalLog("UMY"//blankStr(5)//"HMY"//blankStr(5)//"UCY"//blankStr(5)//"HCY", "black")
        ! do i=1,curr_lens_data%num_surfaces
        !     call updateTerminalLog(trim(real2str(curr_par_ray_trace%marginal_ray_angle(i)))//blankStr(2)// &
        !     &                      trim(real2str(curr_par_ray_trace%marginal_ray_height(i)))//blankStr(2)// &
        !     &                      trim(real2str(curr_par_ray_trace%chief_ray_angle(i)))//blankStr(2)// &
        !     &                      trim(real2str(curr_par_ray_trace%chief_ray_height(i))), "black" )


        ! end do

    end subroutine

    !## cmd:      IND
    !## syntax:   IND
    !## category: System Parameters
    !## desc:     List the refractive indices of each surface at each wavelength.
    !##
    subroutine printRefractiveIndices(iptStr)

        use global_widgets, only: curr_par_ray_trace, curr_lens_data, sysConfig
        use kdp_utils
        use mod_lens_data_manager
 

        implicit none        

        !class(zoa_cmd) :: self
        character(len=*) :: iptStr
        integer :: i,j
        character(len=1024) :: outStr

        call OUTKDP('   '//trim(sysConfig%lensTitle))
        call OUTKDP('REFRACTIVE INDICES')
        outStr = '   GLASS CODE'
        do j=1,sysConfig%numWavelengths
            outStr = trim(outStr)//blankStr(6)//real2str(1000.0*sysConfig%getWavelength(j),2)
        end do
        call OUTKDP(trim(outStr))
        do i=0,ldm%getLastSurf()
            if (ldm%isGlassSurf(i)) then
                outStr = blankStr(3)//ldm%getGlassName(i)
                do j=1,sysConfig%numWavelengths
                    ! 6 decimals to match what the glass catalogs quote; the
                    ! stored index is real64, so the default F9.5 was rounding
                    ! away a digit the data actually has.
                    outStr=trim(outStr)//blankStr(5)//real2str(ldm%getSurfIndex(i,j), 6)
                end do
                call outKDP(trim(outStr))
            end if
        end do




    end subroutine



    ! Plot/focus command implementations live in codeV-commands-plots.f90

    ! Save/restore and lens-update command implementations live in codeV-commands-lensops.f90




    ! Edit/update/UI command implementations live in codeV-commands-editops.f90

      ! Utility command implementations live in codeV-commands-utils.f90

      ! A surface spec -- Sk, SO/S0, SI, or a range Si..j -- as the first and
      ! last surface (s0 <= s1).  Emits an error and returns .false. if bad.
      logical function parseSurfaceSpec(tok, s0, s1) result(ok)
        use mod_lens_data_manager, only: ldm
        use command_utils, only: isInputNumber
        use zoa_output, only: zoa_emit
        character(len=*), intent(in) :: tok
        integer, intent(out) :: s0, s1
        integer, allocatable :: surfs(:)
        character(len=80) :: t

        ok = .false.
        s0 = -1; s1 = -1
        t = adjustl(tok)
        if (t(1:1) /= 'S' .or. len_trim(t) < 2) then
            call zoa_emit("Error:  expected a surface (Sk, SI or Si..j), got "//trim(t), "red")
            return
        end if
        if (trim(t) == 'SO') then
            s0 = 0
        else if (trim(t) == 'SI') then
            s0 = ldm%getLastSurf()
        else if (index(t, '..') > 0) then
            ! Si..I: through the image surface (CODE V)
            if (trim(t(index(t, '..')+2:)) == 'I') &
            &   t = t(1:index(t, '..')+1)//trim(int2str(ldm%getLastSurf()))
            if (.not. cmd_parser_get_integer_range(trim(t(2:)), surfs)) then
                call zoa_emit("Error:  bad surface range "//trim(t), "red")
                return
            end if
            s0 = minval(surfs); s1 = maxval(surfs)
        else if (isInputNumber(trim(t(2:)))) then
            s0 = nint(str2real8(trim(t(2:))))
        else
            call zoa_emit("Error:  bad surface "//trim(t), "red")
            return
        end if
        if (s1 < 0) s1 = s0
        if (s0 < 0 .or. s1 > ldm%getLastSurf()) then
            call zoa_emit("Error:  surface "//trim(t)//" is not in the lens (S0..S"// &
            &  trim(int2str(ldm%getLastSurf()))//")", "red")
            return
        end if
        ok = .true.
      end function

      function isSurfCommand(tstCmd) result(boolResult)
        implicit none
        character(len=*) :: tstCmd
        logical :: boolResult
        integer :: i

        boolResult = .FALSE.
        
        ! Special case:  SO or S0 (letter-O and digit-zero both mean the object surface)
        if (tstCmd.EQ.'SO' .OR. tstCmd.EQ.'S0') then
            boolResult = .TRUE.
            return
        end if

        do i=1,size(surfCmds)
            surfCmds(i) = 'S'//trim(int2str(i))
            if(tstCmd.EQ.surfCmds(i)) then
                boolResult = .TRUE.
            end if

        end do

        if (tstCmd.EQ.'SI') then
            boolResult = .TRUE.
            return
        end if        

        ! SA for SUR command
        if (tstCmd.EQ.'SA') then
            boolResult = .TRUE.
            return
        end if        





      end function

     ! This is a way to deal with this allocatable atring issue  
!       type string
!       character(len=:), allocatable :: s
!    end type string
! ! create an array of strings where each element is separately allocatable
!    type(string) :: month(4)
!    integer :: j   
!    month(1)%s = 'January'   
!    month(2)%s = 'February'
!    month(3)%s = 'March'
!    month(4)%s = 'April'
!    print *, (month(j)%s, ' ', j=1,size(month))
!    print *, (len(month(j)%s), j=1, size(month))

      function isCodeVCommand(tstCmd) result(boolResult)
        implicit none 

        logical :: boolResult
        character(len=*) :: tstCmd
        type(string) :: tstCmds(6+size(zoaCmds))
        integer :: i


        ! TODO:  Find some better way to do this.  For now, brute force it
        ! codeVCmds = [character(len=4) :: 'YAN', 'TIT', 'WL', 'SO','S','GO', &
        ! &'DIM', 'RDY', 'THI', 'INS', 'GLA', 'PIM', 'EPD', 'CUY', &
        ! & 'DEL', 'RED', 'SETC', 'AAA', 'AAA']
        ! do i=1,size(zoaCmds)
        !    codeVCmds(i+17) = zoaCmds(i)%cmd
        ! end do

        ! This hard coding of cmds is temporary, until I migrate these to new format

        !tstCmds(1)%s = 'YAN'
        !tstCmds(2)%s = 'TIT'
        !tstCmds(3)%s = 'WL'
        !tstCmds(8)%s = 'RDY'
        !tstCmds(9)%s = 'THI'
        !tstCmds(10)%s = 'INS'
        !tstCmds(11)%s = 'GLA'
        !tstCmds(14)%s = 'CUY'
        !tstCmds(16)%s = 'RED'        
        tstCmds(1)%s = 'GO'
        tstCmds(2)%s = 'DIM'
        tstCmds(3)%s = 'PIM'
        tstCmds(4)%s = 'EPD'
        tstCmds(5)%s = 'DEL'
        tstCmds(6)%s = 'SETC'
        do i=1,size(zoaCmds)
            tstCmds(6+i)%s = zoaCmds(i)%cmd
        end do



        boolResult = .FALSE.
        do i=1,size(tstCmds)
            if (tstCmds(i)%s.EQ.tstCmd) then
                boolResult = .TRUE.
                return
            end if
        end do
        ! If we've gotten here check if it is a surface command
        boolResult = isSurfCommand(tstCmd)

      end function

      ! ---- mod_kdp_api hooks (registered in initializeCmds) ----------------
      ! These give the dependency-free kdp_api access to the typed-surface
      ! store and the CONTRO post-command refresh pair.
      subroutine kdpApiRefreshSurf(surf)
        use mod_lens_data_manager, only: ldm
        integer, intent(in) :: surf
        call ldm%refresh_typed_surf_geom(surf)
      end subroutine

      subroutine kdpApiRefreshAll()
        use mod_lens_data_manager, only: ldm
        call ldm%load_surfaces_from_alens()
      end subroutine

      subroutine kdpApiPostEos()
        use global_widgets, only: curr_lens_data, sysConfig, lens_editor_window
        use lens_editor, only: rebuildLensEditorTable
        use iso_c_binding, only: c_associated
        call curr_lens_data%update()
        call sysConfig%updateParameters()
        ! Mirror CONTRO's post-EOS UI refresh: a typed kdp_api edit (RDY/CUY/THI,
        ! the optimizer) commits via LENUP+LNSEOS without passing through CONTRO,
        ! so the lens editor table must be rebuilt here or it goes stale.
        if (c_associated(lens_editor_window)) then
            call rebuildLensEditorTable()
        end if
      end subroutine

      ! kdp_silent_begin/end brackets nest (a silenced handler run from
      ! PROCESSILENT, or from another silenced handler), so each begin saves
      ! the view it found and its end returns to exactly that view.  Ending on
      ! a fixed ID_TERMINAL_DEFAULT broke an enclosing bracket's restore; the
      ! single-slot restoreTextView() breaks because the EOS traces inside the
      ! bracket redirect output themselves.
      subroutine kdpApiSilenceOn()
        use global_widgets, only: ioConfig
        if (silenceDepth < size(silenceSaved)) then
            silenceDepth = silenceDepth + 1
            silenceSaved(silenceDepth) = ioConfig%currentTextView()
        end if
        call ioConfig%setTextView(ID_TERMINAL_KDPDUMP)
      end subroutine

      subroutine kdpApiSilenceOff()
        use global_widgets, only: ioConfig
        if (silenceDepth > 0) then
            call ioConfig%returnToTextView(silenceSaved(silenceDepth))
            silenceDepth = silenceDepth - 1
        else
            call ioConfig%setTextView(ID_TERMINAL_DEFAULT)
        end if
      end subroutine
      ! ----------------------------------------------------------------------

      ! executeCodeVLensUpdateCommand (the legacy 'U L; <text>; EOS' funnel that
      ! re-parsed formatted command strings through PROCESKDP) has been retired:
      ! every lens-update caller now drives mod_kdp_api's kdp_lens_* typed API
      ! directly.  See project_kdp_api_flip.

      function getSurfNumFromSurfCommand(iptCmd) result(surfNum)
        use mod_lens_data_manager
        use global_widgets, only: curr_lens_data
        use command_utils, only: isInputNumber
        use mod_kdp_api, only: kdp_silent_begin, kdp_silent_end, kdp_lens_begin, &
                               kdp_lens_end, kdp_chg, kdp_lens_cmd
        use iso_fortran_env, only: real64
        implicit none
        character(len=*) :: iptCmd
        integer :: surfNum, ptrIdx

        !print *, "IPTCMD is ", iptCmd
        !print *, "len of iptCmd is ", len(iptCmd)

        surfnum = -1 ! For error checking

        if(len(iptCmd).EQ.1) then ! It is S, which means we either move to the next surface or add a surface before
                                  ! the last surface.
            ptrIdx = ldm%getSurfacePointer()
            if (ptrIdx >= ldm%getLastSurf()-1) then
                ! At (or past) the last real surface: add a new surface before the
                ! image, then advance the pointer to it so following modifiers and
                ! the next bare S act on / after the surface just added.  (The
                ! pointer must be set explicitly: a recompute inside the update --
                ! e.g. REFS from a STO -- resets the global SURF, so the bare S/STO/
                ! CIR sequence emitted by a saved lens would otherwise overwrite an
                ! existing surface instead of adding one.  See setSurfacePointer.)
                surfNum = curr_lens_data%num_surfaces-1
                call kdp_silent_begin()
                call kdp_lens_begin()
                call kdp_chg(surfNum)
                call kdp_lens_cmd('INSK', w1=real(surfNum, real64))
                call kdp_lens_end()
                call kdp_silent_end()
                call ldm%setSurfacePointer(surfNum)
            else ! Move pointer to next surface
                call ldm%incrementSurfacePointer()
                surfNum = ptrIdx+1
            end if
            !surfNum = 1
            return
        end if
        if(len(iptCmd).EQ.2) then
            if (iptCmd(2:2).EQ.'O' .OR. iptCmd(2:2).EQ.'0') then ! SO or S0 (letter-O or digit-zero)
                surfNum = 0
                return
            end if
            if (iptCmd(2:2).EQ.'I') then ! CMD is SI
                surfNum = curr_lens_data%num_surfaces-1 ! Not sure thsi is correct
                ! Following modifiers without Sk (e.g. ADE, XDE in a .zoa)
                ! act on the image surface.
                call ldm%setSurfacePointer(surfNum)
                return
            end if
        end if

        if(len(iptCmd).GT.1) then
            if (isInputNumber(iptCmd(2:len(iptCmd)))) surfNum = str2int(iptCmd(2:len(iptCmd)))
        end if




      end function

      

    function isSpecialGlass(tstStr) result(boolResult)
        character(len=*) :: tstStr
        logical :: boolResult

        boolResult = .FALSE.

        if(tstStr.EQ.'AIR') boolResult = .TRUE.
        if(tstStr.EQ.'REFL') boolResult = .TRUE.


    end function


    

    
    
    ! THis should go somewhere else, but not sure where so keep it here for now
    

    


    

    

    !Format PIK PARAM Si [PARAM] Sj [sf off]
    !Set value of Si based on Sj*sf + off and param2 if it exists

    ! The error checking/parsing here is a mess.  There must be a better way but not confident enough of a design to 
    ! eval this at present

    


    

    



    !Format:  CMD sk wk fk rx ry 
    


        !        
    !     (iptCmd)
    !     use command_utils, only : checkCommandInput, getInputNumber
    !     character(len=*) :: iptCmd
    !     integer :: surfNum

    !     surfNum = getSurfNumFromSurfCommand(trim(iptCmd))

        
       
    !     if (checkCommandInput([ID_CMD_NUM], max_num_terms=3)) then
    !         call executeCodeVLensUpdateCommand('CHG '//trim(int2str(surfNum))// &
    !         & '; RD, ' // real2str(getInputNumber(1))//";TH, "// &
    !         & real2str(getInputNumber(2)))
    !     end if            

    !   end subroutine



end module

! External shim so GUI code can invoke the shared lens-restore sequence
! without `use codeV_commands`, which would create a module dependency cycle
! (codev_commands -> lens_editor -> handlers -> zoamenubar). Same convention
! as KDP_EXEC/PROCESKDP: implicit interface, no use needed by the caller.
subroutine LOAD_ZOA_FILE(fullPath)
  use codeV_commands, only: loadLensFromZoaPath
  implicit none
  character(len=*), intent(in) :: fullPath
  call loadLensFromZoaPath(fullPath)
end subroutine
