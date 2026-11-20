submodule (codeV_commands) mod_sur
use mod_kdp_api, only: kdp_lens_begin, kdp_chg, kdp_lens_cmd, kdp_lens_end, &
                       kdp_silent_begin, kdp_silent_end
implicit none
contains
!## cmd:      SUR
!## syntax:   SUR
!## category: Utilities
!## desc:     Surface data command.
!##
module procedure execSUR
    ! for now support SUR SA only
    ! New code - add abstraction of row titles and new columns of RMD GLA CCY THC GLC
                
        use strings, only: parse
        use mod_lens_data_manager

        implicit none

        !class(zoa_cmd) :: self
        integer :: ii
        character(len=80) :: tokens(40)
        character(len=256) :: fullLine
        character(len=4)  :: surfTxt
        character(len=23) :: radTxt
        character(len=23) :: thiTxt
        character(len=15) :: glaTxt
        character(len=10) :: rmdTxt
        integer :: numTokens

        !numSurfaces = curr_lens_data%num_surfaces
        !call LogTermFOR("Num Surfaces is "//trim(int2str(curr_lens_data%num_surfaces)))

        integer :: s1, s2, k
        logical :: rangeOk

        call parse(trim(iptStr), ' ', tokens, numTokens)
        ! SUR [Sk | Si..j | SA] [F]: no surface -> the surface pointer; F
        ! (control codes) is accepted -- the listing always shows them.
        s1 = ldm%getSurfacePointer(); s2 = s1
        rangeOk = .true.
        do k = 2, numTokens
            if (trim(tokens(k)) == 'F') cycle
            rangeOk = surfRange(trim(tokens(k)), s1, s2)
            if (.not. rangeOk) exit
        end do
        if (rangeOk) then
            block
                !call logTermFOR("SUR Cmd here!")
                ! SA
                fullLine = blankStr(10)//"RDY"//blankStr(10)//"THI"//blankStr(5)//"RMD"//blankStr(10)//"GLA" &
                & //blankStr(10)//"CCY"//blankStr(5)//"THC"//blankStr(5)//"GLC"
                call zoa_emit(trim(fullLine), "black")
                ! 12/12/24:  Change this to 0 indexed surfaees
                do ii=s1,s2
                    surfTxt = ldm%getSurfName(ii)//':'
                    if (ldm%getSurfRad(ii) == 0) then
                        radTxt = 'INFINITY'
                    else ! Should abstract this with THI
                        if(ldm%getSurfRad(ii) < 0) then
                           radTxt = real2str(ldm%getSurfRad(ii),3)
                        else
                           radTxt = real2str(ldm%getSurfRad(ii),5)
                        end if
                    end if
                    if (ldm%getSurfThi(ii) > 1e10) then
                        thiTxt = 'INFINITY'
                    else
                        
                        if (ldm%getSurfThi(ii) < 0) then
                            thiTxt = real2str(ldm%getSurfThi(ii),3)
                        else
                            thiTxt = real2str(ldm%getSurfThi(ii),5)
                        end if

                    end if
                    glaTxt = ldm%getGlassName(ii)
  

                    if (glaTxt(1:4).EQ.'REFL') then
                        rmdTxt = 'REFL'//blankStr(6)
                    else
                        rmdTxt = blankStr(len(rmdTxt))
                    end if

                    glaTxt = getGlassText(ii)


                    fullLine = surfTxt//blankStr(4)//trim(radTxt)// &
                    & blankStr(4)//trim(thiTxt)//blankStr(5)//rmdTxt &
                    & //glaTxt//ldm%getCCYCodeAsStr(ii)//blankStr(5)//ldm%getTHCCodeAsStr(ii)//blankStr(5) &
                    & //ldm%getGLCCodeAsStr(ii)


                    call zoa_emit(trim(fullLine), "black")


                end do
                ! Pseudocode for a better solution
                ! call ldm%gatherSpecialSurfaces(nSpecial, specTypes)
                ! if (nSpecial > 0) then 
                ! do ii=1,nSpecial
                ! surfs = ldm%getAllSurfacesOfType(specTypes(ii))
                ! print ldm%getSurfaceTypeName(specTypes(ii)) 
                ! print ldm%getSurfaceTypeExtraParamNames(specTypes(ii))
                ! print ldm%getSurfaceTypeExtraParamValues(specTypes(ii))
                ! end 
                !
                ! If there are special surfaces, print extra parameters.  For now only look for aspheres
                do ii=s1,s2
                    if (ldm%getSurfTypeName(ii) == 'Conic') then
                        call zoa_emit('___', "black")
                        call zoa_emit('CONICS', "black")
                        fullLine = '# '//trim(int2str(ii))//' K '//trim(real2str(ldm%getConicConstant(ii)))
                        call zoa_emit(trim(fullLine), "black")
                    end if
                    if (ldm%getSurfTypeName(ii) == 'Asphere') then 
                        call zoa_emit('___', "black")
                        call zoa_emit('ASPHERES', "black")

                        fullLine = '# '//trim(int2str(ii))//' K '//trim(real2str(ldm%getConicConstant(ii)))
                        call zoa_emit(trim(fullLine), "black")
                    end if
                end do
                



            end block
        else
            call zoa_emit("Error:  expected SUR [Sk | Si..j | SA] [F]", "red")
        end if

    contains

        ! Sk, Si..j, SA, SO, SS, SI (with +-n: SI-1) -> s1..s2
        logical function surfRange(t, a, b) result(ok)
            character(len=*), intent(in) :: t
            integer, intent(out) :: a, b
            integer :: d
            ok = .false.
            a = 0; b = 0
            if (t == 'SA') then
                a = 0; b = ldm%getLastSurf(); ok = .true.; return
            end if
            d = index(t, '..')
            if (d > 0) then
                a = oneSurf(t(1:d-1))
                if (t(d+2:d+2) == 'S') then          ! S2..SI as well as S2..3
                    b = oneSurf(t(d+2:))
                else
                    b = oneSurf('S'//t(d+2:))
                end if
            else
                a = oneSurf(t); b = a
            end if
            ok = a >= 0 .and. b >= a .and. b <= ldm%getLastSurf()
        end function

        integer function oneSurf(t) result(n)
            character(len=*), intent(in) :: t
            integer :: k, off, ios, base
            n = -1
            if (len(t) < 2 .or. t(1:1) /= 'S') return
            k = scan(t(2:), '+-')
            off = 0
            if (k > 1) then
                read(t(k+2:), *, iostat=ios) off
                if (ios /= 0) return
                if (t(k+1:k+1) == '-') off = -off
            else
                k = len(t)
            end if
            select case (t(2:k))
            case ('O'); base = 0
            case ('S'); base = ldm%getStopSurf()
            case ('I'); base = ldm%getLastSurf()
            case default
                read(t(2:k), *, iostat=ios) base
                if (ios /= 0) return
            end select
            n = base + off
        end function

    end procedure

    !## cmd:      THI
    !## syntax:   THI Sk X  |  THI Sk <qual> j
    !## category: Surface Parameters
    !## desc:     Sets the thickness on surface Sk to X.
    !##           Sk can be S0 (object), S1..SN (surface by number), or Si (current surface).
    !##           X is the new thickness value in current lens units.
    !##           A solve qualifier sets a thickness solve instead: HMY j (paraxial
    !##           marginal height, KDP PY), HCY j (chief height, PCY), HMX/HCX for XZ.
    !##
    module procedure setThickness
        logical :: handled
        call tryCodeVSolve(iptStr, 'THI', handled)
        if (.not. handled) call execTranslatedSurfCmd(iptStr, 'TH')

    end procedure

    !## cmd:      GLA
    !## syntax:   GLA Sk name
    !## category: Surface Parameters
    !## desc:     Sets the glass at surface Sk to the named material.
    !##           Searches through available glass catalogs for the name.
    !##           Use a numeric nd,vd pair (e.g. 1.5,50) to specify a model glass.
    !##
    module procedure setGlass
        use command_utils, only : checkCommandInput, getInputNumber, isInputNumber
        use glass_manager, only: parseModelGlassEntry, rangeWarnSurf, rangeWarnText
        use type_utils, only: int2str
        use DATMAI
        use strings

        implicit none
        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens


        !call updateTerminalLog("Starting to update GLA ", "blue" )
        call parse(iptStr, ' ', tokens, numTokens)

        if(isSurfCommand(trim(tokens(2)))) then
            surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
            rangeWarnSurf = -1
            call kdp_silent_begin()
            call kdp_lens_begin()
            call kdp_chg(surfNum)
            call applyGlassText(trim(getSetGlassText(trim(tokens(3)))))
            call kdp_lens_end()
            call kdp_silent_end()
            ! the lens update ran silently: report a glass outside its range
            if (rangeWarnSurf == surfNum) then
                call zoa_emit('GLA S'//trim(int2str(surfNum))//': '// &
                    trim(rangeWarnText)//'; its indices are set to 1.0', 'red')
            end if
        else
            call zoa_emit("Surface not input correctly.  Should be SO or Sk where k is the surface of interest", "red")
            return
        end if                
               
    end procedure

    function getGlassText(surf) result(glaTxt)
        use type_utils, only: blankStr
        use mod_lens_data_manager
        implicit none
        character(len=15) :: glaTxt
        integer, intent(in) :: surf

        glaTxt = blankStr(len(glaTxt))! Initialize

        glaTxt = ldm%getGlassName(surf)
        !glaTxt = curr_lens_data%glassnames(surf)


        ! if (glaTxt(1:1).NE.' ') then
        ! !else
        !     glaTxt = trim(curr_lens_data%glassnames(surf))//'_'//trim(curr_lens_data%catalognames(surf))
        ! end if 

        if (glaTxt(1:4).EQ.'REFL') then
            glaTxt = blankStr(len(glaTxt))         
        end if   

    end function

    !## cmd:      CUY
    !## syntax:   CUY Sk X  |  CUY Sk <qual> j
    !## category: Surface Parameters
    !## desc:     Sets the YZ curvature (1/radius) on surface Sk to X.
    !##           Sk can be S0 (object), S1..SN (surface by number), or Si (current surface).
    !##           A solve qualifier sets a curvature solve instead: AMY (aplanatic
    !##           marginal, KDP APY), ACY (aplanatic chief, APCY), IMY j (angle of
    !##           incidence, PIY), ICY j (PICY), UMY j (ray slope, PUY), UCY j (PUCY).
    !##
    module procedure setCurvature
        use command_utils, only : isInputNumber
        use strings, only: parse
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: handled

        ! Solve form (CUY Sk <qual> j) handled by the shared helper.
        call tryCodeVSolve(iptStr, 'CUY', handled)
        if (handled) return

        call parse(iptStr, ' ', tokens, numTokens)
        if(isSurfCommand(trim(tokens(2)))) then
            surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
            if (numTokens > 2) then
               if (isInputNumber(trim(tokens(3)))) then ! FORMAT: CUY Sk VAL
                ! Like RDY: refresh the edited surface's typed-store radius
                ! before the finalizing EOS so a PIM/PY solve resolves off the
                ! new curvature.  Typed path (no text round-trip).
                call setSurfParamTyped(surfNum, 'CV', trim(tokens(3)))
               else
                call zoa_emit("Unrecognized YZ curvature solve.  Expect e.g. CUY Sk UMY j", "red")
               end if ! Tokens > 2 loop
            else
                call zoa_emit("No Angle Solve Specified.  Please try again", "red")
            end if

        else
            call zoa_emit("Surface not input correctly.  Should be SO or Sk where k is the surface of interest", "red")
            return
        end if

    end procedure

    !## cmd:      CUX
    !## syntax:   CUX Sk <qual> j
    !## category: Surface Parameters
    !## desc:     Sets an XZ (X-toric) curvature solve on surface Sk.  Qualifiers:
    !##           AMX (aplanatic marginal, KDP APX), ACX (aplanatic chief, APCX),
    !##           IMX j (angle of incidence, PIX), ICX j (PICX), UMX j (ray slope,
    !##           PUX), UCX j (PUCX).
    !##
    module procedure setCurvatureX
        implicit none
        logical :: handled

        call tryCodeVSolve(iptStr, 'CUX', handled)
        if (.not. handled) call zoa_emit( &
        & "Unrecognized XZ curvature solve.  Expect e.g. CUX Sk UMX j", "red")

    end procedure

    !## cmd:      RDY
    !## syntax:   RDY Sk X
    !## category: Surface Parameters
    !## desc:     Sets the radius of surface Sk to X.
    !##           Sk can be S0 (object), S1..SN (surface by number), or Si (current surface).
    !##           X is the new radius value in current lens units.
    !##
    module procedure setRadius
        use strings
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(iptStr, ' ', tokens, numTokens)
        if (numTokens < 3) then
            ! Missing value; tokens(3) would be uninitialized (parse leaves
            ! unused slots stale), so guard before setSurfParamTyped.
            call zoa_emit("RDY needs a surface and a value, e.g. 'RDY S2 100'.", "red")
            return
        end if
        if(isSurfCommand(trim(tokens(2)))) then
            surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
            ! Typed path; the refreshSurf resync (this surface's typed-store
            ! radius from ALENS, *before* the finalizing EOS traces) is inside
            ! setSurfParamTyped -- otherwise a PIM/PY solve would resolve off
            ! the stale frozen radius and lag one edit behind.
            call setSurfParamTyped(surfNum, 'RD', trim(tokens(3)))
        else
            call zoa_emit("Surface not input correctly.  Should be SO or Sk where k is the surface of interest", "red")
            return
        end if             
       
    end procedure

    !## cmd:      ASP
    !## syntax:   ASP Sk
    !## category: Surface Parameters
    !## desc:     Make surface Sk an asphere type.  If in lens editor mode or when loading a lens will operate on the current surface
    !##
    module procedure execAsphere
        use strings, only: parse
        use mod_lens_data_manager
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, surfNum

        call parse(iptStr, ' ', tokens, numTokens)

        select case (numTokens)
        case (1)
            surfNum = ldm%getSurfacePointer()
        case default
            if (.not. isSurfCommand(trim(tokens(2)))) then
                call zoa_emit("ASP: usage: ASP [Sk]", "red")
                return
            end if
            surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
        end select

        call ldm%setSurfaceType(surfNum, 'ASP')
        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        call kdp_lens_end()
        call kdp_silent_end()
    end procedure

    !## cmd:      SPH
    !## syntax:   SPH Sk
    !## category: Surface Parameters
    !## desc:     Make surface Sk spherical type.  If in lens edit mode, will set the current surface to spherical type
    !##
    module procedure execSphere
        use strings, only: parse
        use mod_lens_data_manager
        use lens_module, only: lm_store, lm_remove
        use type_utils, only: int2str
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, surfNum

        call parse(iptStr, ' ', tokens, numTokens)

        if (numTokens < 2 .or. .not. isSurfCommand(trim(tokens(2)))) then
            call zoa_emit("SPH: usage: SPH Sk", "red")
            return
        end if
        surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
        ! a lens module's front surface goes back to an ordinary surface
        if (lm_store(surfNum)%active) then
            call lm_remove(surfNum)
            call zoa_emit("SPH: lens module on S"//trim(int2str(surfNum))//" removed", "black")
        end if
        call ldm%setSurfaceType(surfNum, 'SPH')
        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        call kdp_lens_end()
        call kdp_silent_end()
    end procedure

    !## cmd:      CON
    !## syntax:   CON [Sk]
    !## category: Surface Parameters
    !## desc:     Make surface Sk a conic: a sphere plus the conic constant K, no higher-order terms.
    !##           From an asphere the K is kept and the A..J coefficients are dropped.  K on a
    !##           spherical surface also makes it a conic.  Without Sk (lens input) the current surface.
    !##
    module procedure execConic
        use strings, only: parse
        use mod_lens_data_manager
        use mod_surface, only: surf_asphere_coeff
        use type_utils, only: int2str
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, surfNum, order
        logical :: hadTerms

        call parse(iptStr, ' ', tokens, numTokens)

        if (numTokens == 1) then
            surfNum = ldm%getSurfacePointer()
        else if (numTokens == 2 .and. isSurfCommand(trim(tokens(2)))) then
            surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
        else
            call zoa_emit("CON: usage: CON [Sk]", "red")
            return
        end if
        if (surfNum < 0 .or. surfNum > ldm%getLastSurf()) then
            call zoa_emit("CON: no surface S"//trim(int2str(surfNum)), "red")
            return
        end if

        hadTerms = .false.
        do order = 2, 20, 2
            if (surf_asphere_coeff(surfNum, order) /= 0.0_real64) hadTerms = .true.
        end do
        call ldm%setSurfaceType(surfNum, 'CON')
        if (hadTerms) call zoa_emit("CON: aspheric coefficients of S"// &
            trim(int2str(surfNum))//" removed (K kept)", "black")
        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        call kdp_lens_end()
        call kdp_silent_end()
    end procedure

    !## cmd:      I
    !## syntax:   I Sk c1 c2 ...
    !## category: Surface Parameters
    !## desc:     Set the aspheric (4th..) coefficients of surface Sk.  $z = \dfrac{c r^2}{1+\sqrt{1-(1+k)c^2 r^2}}$.
    !##
    module procedure updateAsphereTerms
        use strings
        use DATLEN, only: ALENS
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        character(len=2) :: aspKDP
        integer :: numTokens

        call parse(iptStr, ' ', tokens, numTokens)

        ! Copied from CV2PRG (essentially)
        select case(trim(tokens(1)))
        case('A')
           aspKDP =  'AD'
        case('B')
            aspKDP = 'AE'
        case('C')
            aspKDP = 'AF'
        case('D')
            aspKDP = 'AG'
        case('E')
            aspKDP = 'AH'
        case('F')
            aspKDP = 'AI'
        case('G')
            aspKDP = 'AJ'
        case('H')
            aspKDP = 'AK'
        case('I')
            aspKDP = 'AL'

        end select

        ! A..H apply to aspheric surfaces only (CODE V).  KDP stores the
        ! coefficient without marking the surface aspheric, so the term was
        ! silently ignored by the tracer until something else (K /= 0, or the
        ! ASP line of a saved file) set the flag: make the surface an ASP first.
        block
            use mod_lens_data_manager, only: ldm
            use mod_surface, only: surf_is_asphere
            use command_utils, only: isInputNumber
            use type_utils, only: str2real8
            integer :: sTarget
            logical :: nonzero
            sTarget = -1
            nonzero = .false.
            if (numTokens == 3 .and. isSurfCommand(trim(tokens(2)))) then
                sTarget = getSurfNumFromSurfCommand(trim(tokens(2)))
                if (isInputNumber(trim(tokens(3)))) nonzero = str2real8(trim(tokens(3))) /= 0.0_real64
            else if (numTokens == 2 .and. isInputNumber(trim(tokens(2)))) then
                sTarget = ldm%getSurfacePointer()
                nonzero = str2real8(trim(tokens(2))) /= 0.0_real64
            end if
            if (sTarget >= 1 .and. nonzero) then
                ! (a SPH or a CON: CON has no A..J terms)
                if (ldm%surfKind(sTarget) /= 'ASP') call ldm%setSurfaceType(sTarget, 'ASP')
            end if
            call execTranslatedSurfCmd(iptStr, aspKDP)
            ! The tracer's typed copy of the surface takes the new term.
            if (sTarget >= 0) call ldm%refresh_typed_surf_asphere(sTarget)
        end block
    end procedure   
    
    ! Format
    ! K Sk Val - update on lens Sk
    ! K Val - update current lens (eg when loading from file)
    ! K Sk - return val on current lens (not currently implemented) 
    !## cmd:      K
    !## syntax:   K Sk X
    !## category: Surface Parameters
    !## desc:     Set the conic constant of surface Sk to X.
    !##
    module procedure updateConicConstant
        use command_utils, only: isInputNumber
        use strings, only: parse
        use mod_surface, only: set_surf_conic, set_surf_asphere_flag, surf_is_asphere
        use mod_lens_data_manager
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens
        real(real64) :: newVal

        call parse(iptStr, ' ', tokens, numTokens)

        select case (numTokens)
        case(2)
            if (isSurfCommand(trim(tokens(2)))) then
                call zoa_emit("K: no value specified for surface "//trim(tokens(2)), "red")
                return
            else if (isInputNumber(trim(tokens(2)))) then
                surfNum = ldm%getSurfacePointer()
                read(tokens(2), *) newVal
                call applyConicUpdate(surfNum, newVal)
                return
            end if
        case(3)
            if (isSurfCommand(trim(tokens(2)))) then
                surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
                if (isInputNumber(trim(tokens(3)))) then
                    read(tokens(3), *) newVal
                    call applyConicUpdate(surfNum, newVal)
                    return
                end if
            end if
        end select

        call zoa_emit("K: usage: K [Sk] value", "red")

    contains

        subroutine applyConicUpdate(s, val)
            use type_utils, only: int2str
            integer, intent(in)      :: s
            real(real64), intent(in) :: val
            call set_surf_conic(s, val)
            ! Mirror what the KDP CC handler does: mark asphere when K != 0
            if (val /= 0.0_real64) call set_surf_asphere_flag(s, .true.)
            call ldm%load_surfaces_from_alens()
            call kdp_silent_begin()
            call kdp_lens_begin()
            call kdp_chg(s)
            call kdp_lens_end()
            call kdp_silent_end()
        end subroutine

    end procedure

    !## cmd:      SLB
    !## syntax:   SLB Sk 'label'
    !## category: Surface Parameters
    !## desc:     Set a text label on surface Sk.
    !##
    module procedure updateSurfaceLabel
        call execTranslatedSurfCmd(iptStr, 'LBL')    
    end procedure

    ! Expected Format for iptStr:
    ! cmd Sk Val - update on lens Sk
    ! cmd Val - update current lens (eg when loading from file)
    ! cmd Sk - return val on current lens (not currently implemented) 
    ! kdpCmd - the translated command for cmd
    ! Typed one-surface parameter set: CHG surf; <kdpCmd> value; EOS with the
    ! surface's typed-store geometry re-synced before the EOS traces.
    subroutine setSurfParamTyped(surfNum, kdpCmd, valStr)
        use mod_kdp_api, only: kdp_lens_begin, kdp_chg, kdp_lens_cmd, &
                               kdp_lens_end, kdp_silent_begin, kdp_silent_end
        use type_utils, only: str2real8
        use command_utils, only: isInputNumber
        integer, intent(in) :: surfNum
        character(len=*), intent(in) :: kdpCmd, valStr

        ! Guard the value: str2real8 does an internal READ that aborts the
        ! program on a blank/non-numeric string (the old executeCodeVLensUpdate-
        ! Command text path degraded gracefully).  A user typo (e.g. "RDY S2"
        ! with no value) must not crash.
        if (.not. isInputNumber(trim(valStr))) then
            call zoa_emit("Expected a numeric value for "//trim(kdpCmd)// &
                & " -- e.g. 'RDY Sk 100'.", "red")
            return
        end if

        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        call kdp_lens_cmd(kdpCmd, w1=str2real8(valStr))
        call kdp_lens_end(refreshSurf=surfNum)
        call kdp_silent_end()
    end subroutine

    subroutine execTranslatedSurfCmd(iptStr, kdpCmd)
        use command_utils, only: isInputNumber, removeQuotes
        use mod_lens_data_manager
        use mod_kdp_api, only: kdp_lens_begin, kdp_chg, kdp_lens_cmd, &
                               kdp_lens_end, kdp_silent_begin, kdp_silent_end
        use type_utils, only: str2real8

        character(len=*) :: iptStr
        character(len=*) :: kdpCmd
        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(iptStr, ' ', tokens, numTokens)

        select case (numTokens)

        case(2)
            if (isSurfCommand(trim(tokens(2)))) then
                    surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
            else
                if (isInputNumber(trim(tokens(2)))) then
                    ! Value only: applies at the current surface pointer.
                    ! Typed path -- the value goes into W1 exactly, no text.
                    call kdp_silent_begin()
                    call kdp_lens_begin()
                    call kdp_lens_cmd(kdpCmd, w1=str2real8(trim(tokens(2))))
                    call kdp_lens_end()
                    call kdp_silent_end()
                    return
                else
                    ! Some commands are not numbers
                    if (trim(kdpCmd) == 'LBL') then
                        surfNum = ldm%getSurfacePointer()
                        tokens(2) = removeQuotes(trim(tokens(2)))
                        ! SLABEL sets LBL(SURF)=WS at the current surface pointer.
                        call kdp_silent_begin()
                        call kdp_lens_begin()
                        call kdp_lens_cmd('LBL', ws=trim(tokens(2)))
                        call kdp_lens_end()
                        call kdp_silent_end()
                        return
                    end if

                ! If not number and no special case then complain
                call zoa_emit("Error! For "//trim(tokens(1))//"expect second argument to be Sk &
                & or value to update for current lens pointer surface ", "red")
                return
                end if
            end if

        case(3) ! K Sk Val
            if (isSurfCommand(trim(tokens(2)))) then
                surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
            end if
            if (isInputNumber(trim(tokens(3)))) then
                call kdp_silent_begin()
                call kdp_lens_begin()
                call kdp_chg(surfNum)
                call kdp_lens_cmd(kdpCmd, w1=str2real8(trim(tokens(3))))
                call kdp_lens_end()
                call kdp_silent_end()
                return
            else
                ! Special case
                if (trim(kdpCmd) == 'LBL') then
                    tokens(3) = removeQuotes(trim(tokens(3)))
                    call kdp_silent_begin()
                    call kdp_lens_begin()
                    call kdp_chg(surfNum)
                    call kdp_lens_cmd('LBL', ws=trim(tokens(3)))
                    call kdp_lens_end()
                    call kdp_silent_end()
                end if
            end if
        end select


    end subroutine

    ! Try to interpret "<verb> Sk <qual> [val]" as a CODE V solve (e.g.
    ! THI S2 HCY 1.5, CUY S3 UMY 0.1, CUX S3 AMX).  If tokens(3) is a solve
    ! qualifier for this verb, issue the matching KDP solve on surface Sk and
    ! set handled=.TRUE.  Otherwise handled=.FALSE. and the caller falls back
    ! to its normal (plain value) handling.  All the command<->KDP knowledge
    ! lives in the solve_manager kind table.
    subroutine tryCodeVSolve(iptStr, verb, handled)
        use iso_fortran_env, only: real64
        use command_utils, only: isInputNumber
        use solve_manager, only: solve_kdp_from_codev, solve_kind_from_cmd, SOLVE_KINDS
        character(len=*), intent(in) :: iptStr, verb
        logical, intent(out) :: handled
        integer :: surfNum, numTokens, kidx
        character(len=80) :: tokens(40)
        character(len=8) :: kdpWord
        real(real64) :: target

        handled = .FALSE.
        call parse(iptStr, ' ', tokens, numTokens)
        if (numTokens < 3) return
        if (.not. isSurfCommand(trim(tokens(2)))) return

        ! Is tokens(3) a solve qualifier for this verb?  (Empty => it's a plain
        ! numeric value, or garbage; let the caller deal with it.)
        kdpWord = solve_kdp_from_codev(verb, trim(tokens(3)))
        if (len_trim(kdpWord) == 0) return

        surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
        target = 0.0d0
        if (numTokens >= 4) then
            if (isInputNumber(trim(tokens(4)))) read(tokens(4), *) target
        end if

        kidx = solve_kind_from_cmd(trim(kdpWord))
        ! Typed solve: the kind word into WC, the target straight into W1 (no
        ! real2str,4 quantization).  Aplanatic kinds (nparams==0) take no value.
        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        if (SOLVE_KINDS(kidx)%nparams == 0) then
            call kdp_lens_cmd(trim(SOLVE_KINDS(kidx)%kdp_cmd))
        else
            call kdp_lens_cmd(trim(SOLVE_KINDS(kidx)%kdp_cmd), w1=target)
        end if
        call kdp_lens_end(refreshSurf=surfNum)
        call kdp_silent_end()
        handled = .TRUE.
    end subroutine


end submodule