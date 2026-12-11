submodule (codeV_commands) mod_codev_editops
use mod_kdp_api, only: kdp_silent_begin, kdp_silent_end, kdp_lens_begin, &
                       kdp_lens_end, kdp_chg, kdp_lens_cmd
use iso_fortran_env, only: real64
implicit none
    ! the last SCA factor (SCA SPC applies it to the specification data)
    real(kind=real64) :: lastScaleFactor = 1.0_real64

contains

    !## cmd:      CCY
    !## syntax:   CCY Sk n | CCY Si..j n
    !## category: Optimization
    !## desc:     Set the YZ-curvature variable code on surface(s).
    !##
    !## cmd:      GLC
    !## syntax:   GLC Sk n
    !## category: Optimization
    !## desc:     Set the glass variable code on surface(s).
    !##
    !## cmd:      KC
    !## syntax:   KC Sk n
    !## category: Optimization
    !## desc:     Set the conic-constant variable code on surface(s).
    !##
    !## cmd:      THC
    !## syntax:   THC Sk n | THC Si..j n
    !## category: Optimization
    !## desc:     Set the thickness variable code on surface(s).
    !##
    !## cmd:      XDC
    !## syntax:   XDC|YDC|ZDC|ADC|BDC|CDC|XOC|YOC|ZOC Sk|Si..j 0|100
    !## category: Optimization
    !## desc:     Vary (0) or freeze (100) the decenter (XDC/YDC/ZDC), tilt (ADC/BDC/CDC) or
    !##           tilt pivot point (XOC/YOC/ZOC) of surface Sk in AUT.
    !##
    module procedure updateVarCodes
        use command_utils, only : isInputNumber
        use mod_lens_data_manager
        use optim_types
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: processResult
        integer :: s0, sf, dotLoc

        processResult = .FALSE.
        call parse(iptStr, ' ', tokens, numTokens)

        if (trim(tokens(1)) == 'GLC') then
            call glassVariables()
            return
        end if

        if (numTokens == 3) then
            dotLoc = index(tokens(2), '..')
            if (dotLoc > 0) then
                if (isInputNumber(tokens(2)(2:dotLoc-1)) .and. &
                & isInputNumber(tokens(2)(dotLoc+2:len(tokens(2))))) then
                    s0 = str2int(tokens(2)(2:dotLoc-1))
                    sf = str2int(tokens(2)(dotLoc+2:len(tokens(2))))
                    processResult = .TRUE.
                else
                    call zoa_emit("Error:  Incorrect surface number input "//trim(tokens(2)), "red")
                end if
            else
                surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
                if (surfNum .ne. -1) then
                    s0 = surfNum
                    sf = surfNum
                    processResult = .TRUE.
                else
                    call zoa_emit("Error:  Incorrect surface number input "//trim(tokens(2)), "red")
                end if
            end if
        end if

        if (processResult) then
            if (isInputNumber(trim(tokens(3)))) then
                call ldm%updateOptimVars(trim(tokens(1)), s0, sf, str2int(trim(tokens(3))))
                call updateOptimVarsNew(trim(tokens(1)), s0, sf, str2int(trim(tokens(3))))
            end if
        else
            call zoa_emit("Error:  Variable code must be number "//trim(tokens(3)), "red")
        end if

    contains

        ! GLC Sk|Si..j [A|B|C|D|E|IND|DLN] 0|100|n (CODE V): vary the glass.
        ! A catalog glass becomes its equivalent model glass (nd, vd); IND
        ! varies nd only, DLN vd only, otherwise both.  A..E (CODE V: keep to a
        ! glass-map boundary) vary both within the simple map nd 1.4..2.1, vd
        ! 15..100 that bounds every glass variable here.
        subroutine glassVariables()
            use mod_surface, only: surf_fict_n, surf_fict_v
            use DATLEN, only: GLANAM
            use glass_catalog, only: gc_find_catalog, gc_find_glass, gc_index
            character(len=4) :: which
            integer :: n, s, ic, ig
            real(real64) :: nd, nF, nC, vd
            character(len=40) :: lbl, orig
            which = 'BOTH'
            if (numTokens == 4) then
                select case (trim(tokens(3)))
                case ('IND'); which = 'IND'
                case ('DLN'); which = 'DLN'
                case ('A', 'B', 'C', 'D', 'E')
                case default
                    call zoa_emit("Error:  expected GLC Sk|Si..j [A..E|IND|DLN] 0|100", "red"); return
                end select
            else if (numTokens /= 3) then
                call zoa_emit("Error:  expected GLC Sk|Si..j [A..E|IND|DLN] 0|100", "red"); return
            end if
            if (.not. isInputNumber(trim(tokens(numTokens)))) then
                call zoa_emit("Error:  GLC: the code must be a number (0, 100 or a coupling group)", "red")
                return
            end if
            n = str2int(trim(tokens(numTokens)))
            if (.not. parseSurfaceSpec(trim(tokens(2)), s0, sf)) return
            do s = max(s0, 1), sf
                if (n /= 100) then
                    ! the glass as a model glass first
                    if (GLANAM(s, 1)(1:5) /= 'MODEL') then
                        if (len_trim(GLANAM(s, 2)) == 0 .or. GLANAM(s, 2)(1:3) == 'AIR' .or. &
                        &   GLANAM(s, 2)(1:4) == 'REFL') then
                            call zoa_emit("GLC S"//trim(int2str(s))//": no glass to vary (air or mirror)", "red")
                            cycle
                        end if
                        ic = gc_find_catalog(trim(GLANAM(s, 1)))
                        ig = 0
                        if (ic > 0) then
                            if (.not. gc_find_glass(ic, trim(GLANAM(s, 2)), ig)) ig = 0
                        end if
                        if (ig == 0) then
                            call zoa_emit("GLC S"//trim(int2str(s))//": "//trim(GLANAM(s, 2))// &
                            &   " is not a catalog glass; cannot vary it", "red")
                            cycle
                        end if
                        nd = gc_index(ic, ig, 0.5875618_real64)
                        nF = gc_index(ic, ig, 0.4861327_real64)
                        nC = gc_index(ic, ig, 0.6562725_real64)
                        vd = (nd - 1.0_real64)/(nF - nC)
                        write(lbl, '(F0.6,":",F0.4)') nd, vd
                        orig = GLANAM(s, 2)
                        call setGlass('GLA S'//trim(int2str(s))//' '//trim(lbl))
                        call zoa_emit("GLC S"//trim(int2str(s))//": "//trim(orig)// &
                        &   " varies as model glass nd "//trim(real2str(surf_fict_n(s), 5))// &
                        &   ", vd "//trim(real2str(surf_fict_v(s), 3)), "black")
                    end if
                end if
                if (which /= 'DLN') then
                    call ldm%updateOptimVars('GLCN', s, s, n)
                    call updateOptimVarsNew('GLCN', s, s, n)
                end if
                if (which /= 'IND') then
                    call ldm%updateOptimVars('GLCV', s, s, n)
                    call updateOptimVarsNew('GLCV', s, s, n)
                end if
                ! the lens editor's GLC column
                if (n == 100) then
                    if (ldm%vars(s, VAR_GLN) == 100 .and. ldm%vars(s, VAR_GLV) == 100) &
                    &   call ldm%updateOptimVars('GLC', s, s, 100)
                else
                    call ldm%updateOptimVars('GLC', s, s, n)
                end if
            end do
        end subroutine glassVariables

    end procedure updateVarCodes

    ! Unified merit-entry parser, dispatched for every registered evaluator
    ! name (EFL, TCO, TAS, PTB, IMC, SAS; SPO arrives via execSPO) inside the
    ! AUT/TAR/UPD CON loops:
    !   NAME = v | NAME > v | NAME < v   -> hard constraint
    !   NAME v [w]                       -> objective term, target v, weight w
    !                                       (default 1); minimized as
    !                                       w*(value-v)**2
    !## cmd:      EFL
    !## syntax:   EFL = v | EFL v [w]
    !## category: Optimization
    !## desc:     Effective focal length merit entry (constraint with =, or operand with target v, weight w).
    !##
    !## cmd:      IMC
    !## syntax:   IMC = v | IMC v [w]
    !## category: Optimization
    !## desc:     Image-clearance / distance merit entry.
    !##
    !## cmd:      PTB
    !## syntax:   PTB = v | PTB v [w]
    !## category: Optimization
    !## desc:     Petzval-blur merit entry.
    !##
    !## cmd:      PTZ
    !## syntax:   PTZ = v | PTZ v [w]
    !## category: Optimization
    !## desc:     Petzval-curvature merit entry (1/R of the Petzval surface, lens units^-1).
    !##
    !## cmd:      SAS
    !## syntax:   SAS = v | SAS v [w]
    !## category: Optimization
    !## desc:     Transverse spherical aberration merit entry.
    !##
    !## cmd:      TAS
    !## syntax:   TAS = v | TAS v [w]
    !## category: Optimization
    !## desc:     Tangential-astigmatism merit entry.
    !##
    !## cmd:      AST3
    !## syntax:   AST3 = v | AST3 v [w]
    !## category: Optimization
    !## desc:     Third-order astigmatism sum merit entry (the AST3 SUM shown by THO).
    !##
    !## cmd:      TCO
    !## syntax:   TCO = v | TCO v [w]
    !## category: Optimization
    !## desc:     Transverse coma merit entry.
    !##
    !## cmd:      UMX
    !## syntax:   UMX [Sk] [Wm] [Zn] = v | UMX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial marginal ray exit angle merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      UMY
    !## syntax:   UMY [Sk] [Wm] [Zn] = v | UMY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial marginal ray exit angle merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      HMX
    !## syntax:   HMX [Sk] [Wm] [Zn] = v | HMX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial marginal ray height merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      HMY
    !## syntax:   HMY [Sk] [Wm] [Zn] = v | HMY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial marginal ray height merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      IMX
    !## syntax:   IMX [Sk] [Wm] [Zn] = v | IMX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial marginal ray incidence angle (index*i) merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      IMY
    !## syntax:   IMY [Sk] [Wm] [Zn] = v | IMY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial marginal ray incidence angle (index*i) merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      UCX
    !## syntax:   UCX [Sk] [Wm] [Zn] = v | UCX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial chief ray exit angle merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      UCY
    !## syntax:   UCY [Sk] [Wm] [Zn] = v | UCY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial chief ray exit angle merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      HCX
    !## syntax:   HCX [Sk] [Wm] [Zn] = v | HCX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial chief ray height merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      HCY
    !## syntax:   HCY [Sk] [Wm] [Zn] = v | HCY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial chief ray height merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      ICX
    !## syntax:   ICX [Sk] [Wm] [Zn] = v | ICX [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     X-Z paraxial chief ray incidence angle (index*i) merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      ICY
    !## syntax:   ICY [Sk] [Wm] [Zn] = v | ICY [Sk] [Wm] [Zn] v [w]
    !## category: Optimization
    !## desc:     Y-Z paraxial chief ray incidence angle (index*i) merit entry (default image surface, reference wavelength).
    !##
    !## cmd:      CT
    !## syntax:   CT Sk = v | CT Sk v [w]
    !## category: Optimization
    !## desc:     Center thickness after surface Sk.
    !##
    !## cmd:      ET
    !## syntax:   ET Sk [MEC] = v | ET Sk [MEC] v [w]
    !## category: Optimization
    !## desc:     Edge thickness after surface Sk: the worst case along the reference
    !##           rays (as MNE/MAE).  With MEC, the mechanical clearance: the
    !##           smallest gap between the two surfaces as drawn (each curve to its
    !##           own drawn aperture, then flat to its element edge), out to the
    !##           smaller element edge.  A CT or ET constraint on Sk turns the
    !##           general constraints off for Sk.
    !##
    !## cmd:      SD
    !## syntax:   SD Sk = v | SD Sk v [w]
    !## category: Optimization
    !## desc:     Semi-diameter of surface Sk (assigned clear aperture, else the ray-traced extent).
    !##
    !## cmd:      ATC
    !## syntax:   ATC Sk = v | ATC Sk v [w]
    !## category: Optimization
    !## desc:     Center thickness after Sk divided by the diameter.
    !##
    !## cmd:      ATE
    !## syntax:   ATE Sk = v | ATE Sk v [w]
    !## category: Optimization
    !## desc:     Edge thickness after Sk divided by the diameter.
    !##
    !## cmd:      OAL
    !## syntax:   OAL [Si..j] = v | OAL [Si..j] v [w]
    !## category: Optimization
    !## desc:     Distance from Si to Sj (thicknesses Si..j-1; default S1 to the last surface before the image).
    !##
    !## cmd:      EFY
    !## syntax:   EFY [Si..j] = v | EFY [Si..j] v [w]
    !## category: Optimization
    !## desc:     Effective focal length of the system or of surfaces Si..j (Y-Z plane).
    !##
    !## cmd:      EFX
    !## syntax:   EFX [Si..j] = v | EFX [Si..j] v [w]
    !## category: Optimization
    !## desc:     Effective focal length in the X-Z plane (equal to EFY: torics are not traced).
    !##
    !## cmd:      TT
    !## syntax:   TT = v | TT v [w]
    !## category: Optimization
    !## desc:     Total track, object to image.
    !##
    !## cmd:      ENP
    !## syntax:   ENP = v | ENP v [w]
    !## category: Optimization
    !## desc:     Paraxial entrance pupil position from S1.
    !##
    !## cmd:      EXP
    !## syntax:   EXP = v | EXP v [w]
    !## category: Optimization
    !## desc:     Paraxial exit pupil position from the last surface before the image.
    !##
    !## cmd:      AX
    !## syntax:   AX [Wj] [Wm] = v | AX [Wj] [Wm] v [w]
    !## category: Optimization
    !## desc:     Axial colour: paraxial image distance at Wj minus at Wm (default W1 and the last wavelength).
    !##
    !## cmd:      LAT
    !## syntax:   LAT [Wj] [Wm] = v | LAT [Wj] [Wm] v [w]
    !## category: Optimization
    !## desc:     Lateral colour: paraxial chief ray image height at Wj minus at Wm.
    !##
    !## cmd:      DIY
    !## syntax:   DIY [Fk] = v | DIY [Fk] v [w]
    !## category: Optimization
    !## desc:     Distortion fraction (0.05 = 5%) of field k, Y coordinate (default the last field). DIX for X.
    !##
    !## cmd:      Y
    !## alias:    X Z L M N SRL SRM SRN
    !## syntax:   Y [Sk] [Ri|Ei] [Fk|Hx Hy] [Wm] = v | Y [Sk] [Ri|Ei] [Fk|Hx Hy] [Wm] v [w]
    !## category: Optimization
    !## desc:     Real ray data at Sk (default the image surface): X Y Z coordinates, L M N direction cosines after Sk, SRL SRM SRN surface normal, all in Sk's local coordinates.  The ray: reference ray Ri (R1 chief, R2..R5 the vignetted edges, R6..R9 user rays from RAY) or pupil point Ei (ENT Ei [VIG] x y), of field Fk (default F1) or field point Hx<v> Hy<v> (see AOI), at wavelength Wm (default the reference).
    !##
    !## cmd:      AOI
    !## syntax:   AOI Sk [Ri|Ei] [Fk|Hx Hy] = v | AOI Sk [Ri|Ei] [Fk|Hx Hy] v [w]
    !## category: Optimization
    !## desc:     Angle of incidence (deg) of reference ray Ri (default R1) or pupil point Ei (ENT) of field k (default F1) at Sk. AOR: angle of refraction.  Hx<v> Hy<v> (Zoa extension) in place of Fk: a relative field point, -1..1 of the largest X and Y field as RSI's thXR thYR (a missing one is 0; vignetting interpolated between the defined fields).
    !##
    !## cmd:      OPD
    !## syntax:   OPD [Ri|Ei] [Fk|Hx Hy] [Wm] = v | OPD [Ri|Ei] [Fk|Hx Hy] [Wm] v [w]
    !## category: Optimization
    !## desc:     Optical path difference (waves of Wm) of reference ray Ri (default R1, the chief ray) or pupil point Ei (ENT) of field k (default F1) at wavelength m (default the reference), against the field's chief ray and the RSL reference sphere -- the value RIM WFR plots.  For any pupil point: ENT E1 x y, then OPD E1 Fk (or RAY R6 Fk x y, then OPD R6 Fk); for a whole pupil grid, OPDGRID.  Hx<v> Hy<v> in place of Fk: a relative field point (see AOI).
    !##
    !## cmd:      MXA
    !## syntax:   MXA = v | MXA v [w]
    !## category: Optimization
    !## desc:     Largest angle of incidence (deg) of any reference ray at any surface.
    !##
    !## cmd:      YCN
    !## syntax:   YCN [Fk] [Wm] = v | YCN [Fk] [Wm] v [w]
    !## category: Optimization
    !## desc:     Y centroid of the spot of field k (default F1) at wavelength m. XCN for X.
    !##
    module procedure updateConstraint
        use command_utils, only : isInputNumber
        use mod_lens_data_manager
        use optim_types
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        character(len=256) :: normalStr
        integer :: ci, ni
        real(long) :: w
        type(merit_entry) :: q
        logical :: qOk

        if (cmd_loop == AUT_LOOP .OR. cmd_loop == TAR_LOOP .OR. cmd_loop == CON_UPDATE_LOOP) then
            normalStr = ''
            ni = 1
            do ci = 1, len_trim(iptStr)
                select case (iptStr(ci:ci))
                case ('=', '<', '>')
                    normalStr(ni:ni) = ' '; ni = ni + 1
                    normalStr(ni:ni) = iptStr(ci:ci); ni = ni + 1
                    normalStr(ni:ni) = ' '; ni = ni + 1
                case default
                    normalStr(ni:ni) = iptStr(ci:ci); ni = ni + 1
                end select
            end do
            call parse(trim(normalStr), ' ', tokens, numTokens)

            ! [Sk] [Wm] [Zn] qualifiers (paraxial ray operands) come right
            ! after the name; take them out so the forms below are unchanged.
            call takeMeritQualifiers(tokens, numTokens, q, qOk)
            if (.not. qOk) return

            if (numTokens == 5 .AND. isRel(tokens(2)) .AND. isRel(tokens(4)) .AND. &
            &   isInputNumber(trim(tokens(3))) .AND. isInputNumber(trim(tokens(5))) .AND. &
            &   trim(tokens(2)) /= trim(tokens(4)) .AND. trim(tokens(2)) /= '=' .AND. &
            &   trim(tokens(4)) /= '=') then
                ! Two-sided bound (CODE V): NAME > a < b -- two constraints
                if (cmd_loop == CON_UPDATE_LOOP) then
                    call zoa_emit("Error:  one entry holds one bound; add NAME > a < b in AUT", "red")
                    return
                end if
                call addConstraint(trim(tokens(1)), str2real8(tokens(3)), trim(tokens(2)), &
                &                  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
                call addConstraint(trim(tokens(1)), str2real8(tokens(5)), trim(tokens(4)), &
                &                  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
            else if (numTokens == 3 .AND. .not. isInputNumber(trim(tokens(2)))) then
                ! Constraint form: NAME <op> value
                if ((trim(tokens(2)) == '=' .OR. trim(tokens(2)) == '>' .OR. trim(tokens(2)) == '<') &
                &   .AND. isInputNumber(trim(tokens(3)))) then
                    if (cmd_loop == CON_UPDATE_LOOP) then
                        call addConstraint(trim(tokens(1)), str2real8(tokens(3)), trim(tokens(2)), idxConUpdate, &
                        &                  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
                    else
                        call addConstraint(trim(tokens(1)), str2real8(tokens(3)), trim(tokens(2)), &
                        &                  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
                    end if
                else
                    call zoa_emit("Error:  Expect NAME = value (or > <), or NAME target [weight]", "red")
                end if
            else if (numTokens >= 2 .AND. isInputNumber(trim(tokens(2)))) then
                ! Objective form: NAME target [weight]
                w = 1.0_long
                if (numTokens >= 3 .AND. isInputNumber(trim(tokens(3)))) w = str2real8(tokens(3))
                if (cmd_loop == CON_UPDATE_LOOP) then
                    call addMeritEntry(trim(tokens(1)), ID_ROLE_OBJECTIVE, str2real8(tokens(2)), &
                    &                  weight=w, idxToUpdate=idxConUpdate, iS=q%iS, iW=q%iW, iZ=q%iZ, &
                    &                  iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
                else
                    call addMeritEntry(trim(tokens(1)), ID_ROLE_OBJECTIVE, str2real8(tokens(2)), weight=w, &
                    &                  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, mec=q%mec, &
                &                  hasH=q%hasH, hx=q%hx, hy=q%hy)
                end if
            else
                call zoa_emit("Error:  Expect NAME = value (or > <), or NAME target [weight]", "red")
            end if
        else
            call zoa_emit("Error:  Can only set constraint in AUT loop! ", "red")
        end if
    contains
        logical function isRel(t)
            character(len=*), intent(in) :: t
            isRel = trim(t) == '=' .or. trim(t) == '<' .or. trim(t) == '>'
        end function
    end procedure updateConstraint

    ! Removes the qualifier tokens following the merit-entry name (tokens(1))
    ! and returns them in q (a merit_entry used only for its qualifier
    ! fields).  Which qualifiers an operand takes, and in what order they
    ! fill its fields, comes from meritQualLayout: Sk (or Si..j), Wm (a second
    ! Wm for AX/LAT), Fk, Ri, Zn.  Defaults (absent): image surface,
    ! reference wavelength, field/ray unset, active zoom position.
    ! ok = .false. after an error.
    subroutine takeMeritQualifiers(tokens, numTokens, q, ok)
        use command_utils, only : isInputNumber
        use optim_types, only: merit_entry, meritQualLayout, meritQualRequired, MERIT_NPAR, &
        &                      MAX_ENT, optim, meritTakesFieldPoint
        use mod_lens_data_manager, only: ldm
        use global_widgets, only: sysConfig
        use zoom_manager, only: zoom_num_configs, zoom_current_config
        character(len=80), intent(inout) :: tokens(:)
        integer, intent(inout) :: numTokens
        type(merit_entry), intent(out) :: q
        logical, intent(out) :: ok
        character(len=80) :: t
        character(len=MERIT_NPAR) :: lay, req
        integer :: v, s0, s1, nW
        logical :: seenS

        q%iS = -1; q%iS2 = -1; q%iW = 0; q%iW2 = 0; q%iZ = 0; q%iF = 0; q%iR = 0
        q%iE = 0
        q%mec = .false.
        q%hasH = .false.; q%hx = 0.0_long; q%hy = 0.0_long
        ok = .true.
        lay = meritQualLayout(trim(tokens(1)))
        req = meritQualRequired(trim(tokens(1)))
        nW = 0
        seenS = .false.
        do while (numTokens >= 2)
            t = tokens(2)
            ! MEC (CODE V): ET at the mechanical edges instead of along the
            ! reference rays.  IDS and the overage factor/constant are not
            ! supported.
            if (trim(t) == 'MEC' .or. trim(t) == 'IDS') then
                if (trim(t) == 'IDS') then
                    call zoa_emit("Error:  ET: the IDS option is not supported (ET Sk MEC)", "red")
                    ok = .false.; return
                end if
                if (trim(tokens(1)) /= 'ET') then
                    call zoa_emit("Error:  MEC is supported on ET only (ET Sk MEC)", "red")
                    ok = .false.; return
                end if
                q%mec = .true.
                tokens(2:numTokens-1) = tokens(3:numTokens)
                numTokens = numTokens - 1
                if (numTokens >= 2) then
                    if (isInputNumber(trim(tokens(2))) .and. numTokens >= 3) then
                        if (isInputNumber(trim(tokens(3))) .or. trim(tokens(3)) == 'IDS') then
                            call zoa_emit("Error:  ET MEC: the IDS and overage factor/constant "// &
                            &  "options are not supported", "red")
                            ok = .false.; return
                        end if
                    end if
                end if
                cycle
            end if
            ! A field point Hx<v> Hy<v> (Zoa extension: -1..1 of the largest
            ! X / Y field, as RSI's thXR thYR) in place of Fk; a missing one is 0
            if ((t(1:2) == 'HX' .or. t(1:2) == 'HY') .and. len_trim(t) > 2) then
                if (isInputNumber(trim(t(3:)))) then
                    if (.not. meritTakesFieldPoint(trim(tokens(1)))) then
                        call zoa_emit("Error:  "//trim(tokens(1))//" takes no field point (Hx Hy); "// &
                        &  "use a field Fk", "red")
                        ok = .false.; return
                    end if
                    if (q%iF > 0) then
                        call zoa_emit("Error:  "//trim(tokens(1))//": give a field Fk or a field "// &
                        &  "point Hx Hy, not both", "red")
                        ok = .false.; return
                    end if
                    q%hasH = .true.
                    if (t(1:2) == 'HX') then
                        q%hx = str2real8(trim(t(3:)))
                    else
                        q%hy = str2real8(trim(t(3:)))
                    end if
                    tokens(2:numTokens-1) = tokens(3:numTokens)
                    numTokens = numTokens - 1
                    cycle
                end if
            end if
            if (len_trim(t) < 2) exit
            if (index('SWZFRE', t(1:1)) == 0) exit
            if (.not. (isInputNumber(trim(t(2:))) .or. trim(t) == 'SI' .or. trim(t) == 'SO' &
            &          .or. ((t(1:1) == 'S' .or. t(1:1) == 'W') .and. index(t, '..') > 0))) exit

            if (.not. takes(t(1:1))) then
                call zoa_emit("Error:  "//trim(tokens(1))//" takes no "//trim(t)//" qualifier", "red")
                ok = .false.; return
            end if

            select case (t(1:1))
            case ('S')
                if (index(t, '..') > 0 .and. index(lay, 'G') == 0) then
                    call zoa_emit("Error:  "//trim(tokens(1))//" takes one surface, not "//trim(t), "red")
                    ok = .false.; return
                end if
                if (.not. parseSurfaceSpec(trim(t), s0, s1)) then
                    ok = .false.; return
                end if
                q%iS = s0
                if (s1 /= s0) q%iS2 = s1
                seenS = .true.
            case ('W')
                ! Wj..m: the pair of a two-wavelength operand (AX, LAT)
                if (index(t, '..') > 0 .and. index(lay, 'V') > 0 .and. nW == 0) then
                    block
                        integer :: p, a, b
                        p = index(t, '..')
                        a = -1; b = -1
                        if (isInputNumber(t(2:p-1)) .and. isInputNumber(trim(t(p+2:)))) then
                            a = str2int(t(2:p-1)); b = str2int(trim(t(p+2:)))
                        end if
                        if (a < 1 .or. b < 1 .or. a > sysConfig%numWavelengths .or. &
                        &   b > sysConfig%numWavelengths) then
                            call zoa_emit("Error:  bad wavelength pair "//trim(t)//" (W1..W"// &
                            &  trim(int2str(sysConfig%numWavelengths))//")", "red")
                            ok = .false.; return
                        end if
                        q%iW = a; q%iW2 = b; nW = 2
                    end block
                else if (index(t, '..') > 0) then
                    call zoa_emit("Error:  "//trim(tokens(1))//" takes one wavelength, not "//trim(t), "red")
                    ok = .false.; return
                else
                v = str2int(trim(t(2:)))
                if (v < 1 .or. v > sysConfig%numWavelengths) then
                    call zoa_emit("Error:  wavelength "//trim(t)//" is not defined (W1..W"// &
                    &  trim(int2str(sysConfig%numWavelengths))//")", "red")
                    ok = .false.; return
                end if
                nW = nW + 1
                if (nW == 1) then
                    q%iW = v
                else if (index(lay, 'V') > 0 .and. nW == 2) then
                    q%iW2 = v
                else
                    call zoa_emit("Error:  "//trim(tokens(1))//": too many wavelengths", "red")
                    ok = .false.; return
                end if
                end if
            case ('F')
                v = str2int(trim(t(2:)))
                if (v < 1 .or. v > sysConfig%numFields) then
                    call zoa_emit("Error:  field "//trim(t)//" is not defined (F1..F"// &
                    &  trim(int2str(sysConfig%numFields))//")", "red")
                    ok = .false.; return
                end if
                if (q%hasH) then
                    call zoa_emit("Error:  "//trim(tokens(1))//": give a field Fk or a field "// &
                    &  "point Hx Hy, not both", "red")
                    ok = .false.; return
                end if
                q%iF = v
            case ('R')
                v = str2int(trim(t(2:)))
                ! R6..R9 (user rays, RAY Rk Fj x y) only for the ray-data
                ! operands; the others use the stored R1..R5
                select case (trim(tokens(1)))
                case ('X', 'Y', 'Z', 'L', 'M', 'N', 'SRL', 'SRM', 'SRN', 'OPD')
                    if (v < 1 .or. v > 9) then
                        call zoa_emit("Error:  ray "//trim(t)//" is not a reference ray (R1..R9)", "red")
                        ok = .false.; return
                    end if
                case default
                    if (v < 1 .or. v > 5) then
                        call zoa_emit("Error:  ray "//trim(t)//" is not a reference ray (R1..R5)", "red")
                        ok = .false.; return
                    end if
                end select
                if (q%iE > 0) then
                    call zoa_emit("Error:  "//trim(tokens(1))//": give a ray Ri or a pupil point Ei, not both", "red")
                    ok = .false.; return
                end if
                q%iR = v
            case ('E')
                ! a pupil point (ENT Ei x y)
                v = str2int(trim(t(2:)))
                if (v < 1 .or. v > MAX_ENT) then
                    call zoa_emit("Error:  pupil point "//trim(t)//" is out of range (E1..E"// &
                    &  trim(int2str(MAX_ENT))//")", "red")
                    ok = .false.; return
                end if
                if (.not. optim%entDefined(v)) then
                    call zoa_emit("Error:  pupil point "//trim(t)//" is not defined (ENT "//trim(t)//" x y)", "red")
                    ok = .false.; return
                end if
                if (q%iR > 0) then
                    call zoa_emit("Error:  "//trim(tokens(1))//": give a ray Ri or a pupil point Ei, not both", "red")
                    ok = .false.; return
                end if
                q%iE = v
            case ('Z')
                v = str2int(trim(t(2:)))
                if (v < 1 .or. v > max(1, zoom_num_configs())) then
                    call zoa_emit("Error:  zoom position "//trim(t)//" is not defined", "red")
                    ok = .false.; return
                end if
                ! The optimizer works on the active zoom position only (no
                ! multi-position optimization yet), so Zn must name it.
                if (v /= max(1, zoom_current_config())) then
                    call zoa_emit("Error:  "//trim(t)//" is not the active zoom position (POS "// &
                    &  trim(int2str(max(1, zoom_current_config())))// &
                    &  "); optimizing other positions is not supported yet", "red")
                    ok = .false.; return
                end if
                q%iZ = v
            end select

            tokens(2:numTokens-1) = tokens(3:numTokens)
            numTokens = numTokens - 1
        end do
        if (index(req, 'S') > 0 .and. .not. seenS) then
            call zoa_emit("Error:  "//trim(tokens(1))//" needs a surface (Sk)", "red")
            ok = .false.; return
        end if
        ! Hx scales the largest X field: with none (a Y-only lens) it would
        ! silently trace on axis
        if (q%hasH .and. q%hx /= 0.0_long .and. sysConfig%refFieldValue(1) == 0.0_long) then
            call zoa_emit("Error:  "//trim(tokens(1))//": Hx needs an X field (the lens has "// &
            &  "only Y fields; Hx is a fraction of the largest X field)", "red")
            ok = .false.; return
        end if
        ! the user rays R6..R9 are defined per field (RAY Rk Fj x y)
        if (q%hasH .and. q%iR >= 6) then
            call zoa_emit("Error:  "//trim(tokens(1))//": user ray R"//trim(int2str(q%iR))// &
            &  " belongs to a field Fk; at a field point Hx Hy use a pupil point Ei", "red")
            ok = .false.; return
        end if

    contains

        logical function takes(letter)
            character(len=1), intent(in) :: letter
            select case (letter)
            case ('S'); takes = index(lay, 'S') > 0 .or. index(lay, 'G') > 0
            case ('W'); takes = index(lay, 'W') > 0
            case default; takes = index(lay, letter) > 0
            end select
        end function
    end subroutine

    !## cmd:      NBR
    !## syntax:   NBR ELE Si..j
    !## category: Plot Settings
    !## desc:     Set the surface range for the lens drawing.
    !##
    module procedure execNBR
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: boolResult
        integer, allocatable :: surfaces(:)

        call parse(trim(iptStr), ' ', tokens, numTokens)
        boolResult = .FALSE.
        if (numTokens > 2) then
            select case(trim(tokens(2)))
            case('ELE')
                if (tokens(3)(1:1) == 'S') then
                    boolResult = cmd_parser_get_integer_range(tokens(3)(2:len(tokens(3))), surfaces)
                    if (boolResult) then
                        if (cmd_loop == VIE_LOOP) then
                            call LogTermFOR("Upating Surfaces in ld_settings")
                            call curr_psm%updateSetting(ID_LENS_FIRSTSURFACE, surfaces(1))
                            call curr_psm%updateSetting(ID_LENS_LASTSURFACE, surfaces(size(surfaces)))
                        end if
                    end if
                end if
            case default
                boolResult = .FALSE.
            end select
        end if
        if (.not. boolResult) then
            call zoa_emit("Unable to parse command.  Expect NBR ELE Si..j Got " // trim(iptStr), "black")
        end if
    end procedure execNBR

    ! General-constraint settings (MXT/MNT/MNE/MNA/MAE): global limits applied
    ! automatically to every VARIABLE thickness at AUT;GO.  Inside the AUT/TAR
    ! loop:  "MXT 14.0" sets, bare "MXT" prints the current value.
    !## cmd:      MAE
    !## syntax:   MAE X
    !## category: Optimization
    !## desc:     Set the minimum edge air spacing (general constraint): the worst
    !##           case along the reference rays, for air spaces thinnest at the
    !##           edge.  Use ET Sk MEC for the mechanical edges.
    !##
    !## cmd:      MNA
    !## syntax:   MNA X
    !## category: Optimization
    !## desc:     Set the minimum axial air spacing (general constraint).
    !##
    !## cmd:      MNE
    !## syntax:   MNE X
    !## category: Optimization
    !## desc:     Set the minimum element edge thickness (general constraint): the
    !##           worst case along the reference rays, for elements thinnest at the
    !##           edge (MNT holds the others).
    !##
    !## cmd:      MNT
    !## syntax:   MNT X
    !## category: Optimization
    !## desc:     Set the minimum element center thickness (general constraint).
    !##
    !## cmd:      MXT
    !## syntax:   MXT X
    !## category: Optimization
    !## desc:     Set the maximum element center thickness (general constraint, inside AUT).
    !##
    module procedure updateGeneralConstraint
        use command_utils, only : isInputNumber
        use optim_types, only: optim
        use type_utils, only: real2str, str2real8
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        real(long) :: v
        logical :: setIt

        if (cmd_loop /= AUT_LOOP .AND. cmd_loop /= TAR_LOOP .AND. cmd_loop /= CON_UPDATE_LOOP) then
            call zoa_emit("Error:  General constraints (MXT/MNT/MNE/MNA/MAE) are set inside the AUT loop", "red")
            return
        end if

        call parse(trim(iptStr), ' ', tokens, numTokens)
        setIt = .FALSE.
        if (numTokens >= 2) then
            if (isInputNumber(trim(tokens(2)))) then
                v = str2real8(tokens(2))
                setIt = .TRUE.
            end if
        end if

        select case (trim(tokens(1)))
        case('MXT')
            if (setIt) then
                optim%mxt = v
            else
                call zoa_emit("MXT (max element thickness) = "//trim(real2str(optim%mxt)), "black")
            end if
        case('MNT')
            if (setIt) then
                optim%mnt = v
            else
                call zoa_emit("MNT (min element thickness) = "//trim(real2str(optim%mnt)), "black")
            end if
        case('MNE')
            if (setIt) then
                optim%mne = v
            else
                call zoa_emit("MNE (min edge thickness) = "//trim(real2str(optim%mne)), "black")
            end if
        case('MNA')
            if (setIt) then
                optim%mna = v
            else
                call zoa_emit("MNA (min axial air spacing) = "//trim(real2str(optim%mna)), "black")
            end if
        case('MAE')
            if (setIt) then
                optim%mae = v
            else
                call zoa_emit("MAE (min air spacing at edge) = "//trim(real2str(optim%mae)), "black")
            end if
        end select
    end procedure updateGeneralConstraint

    !## cmd:      GENCON
    !## syntax:   GENCON YES|NO
    !## category: Optimization
    !## desc:     Turn the general constraints (MXT/MNT/MNE/MNA/MAE) on or off; bare GENCON queries. Set inside AUT or UPD CON.
    !##
    module procedure execGENCON
        use optim_types, only: optim
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens

        if (cmd_loop /= AUT_LOOP .AND. cmd_loop /= TAR_LOOP .AND. cmd_loop /= CON_UPDATE_LOOP) then
            call zoa_emit("Error:  GENCON is set inside the AUT loop (or UPD CON)", "red")
            return
        end if

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens < 2) then
            if (optim%genConOn) then
                call zoa_emit("GENCON YES (general constraints MXT/MNT/MNE/MNA/MAE are on)", "black")
            else
                call zoa_emit("GENCON NO (general constraints MXT/MNT/MNE/MNA/MAE are off)", "black")
            end if
            return
        end if

        select case (trim(tokens(2)))
        case ('YES', 'Y', 'ON')
            optim%genConOn = .true.
        case ('NO', 'N', 'OFF')
            optim%genConOn = .false.
        case default
            call zoa_emit("Error:  GENCON takes YES or NO", "red")
        end select
    end procedure execGENCON

    ! ETH: list every gap's center and edge thickness.  EDGE is the worst
    ! case along the reference rays (what MNE/MAE and ET Sk control; the
    ! larger of the two semi-diameters when no ray crosses both surfaces);
    ! MEC EDGE the mechanical clearance of the drawn element edges (ET Sk
    ! MEC).  See mod_edge_thickness.
    !## cmd:      ETH
    !## syntax:   ETH
    !## category: Apertures
    !## desc:     List every gap's center thickness, its edge thickness along the
    !##           reference rays (what MNE/MAE and ET Sk control) and its
    !##           mechanical edge clearance at the drawn element edges (ET Sk MEC).
    !##
    module procedure execETH
        use global_widgets, only: curr_lens_data
        use kdp_data_types, only: check_clear_apertures
        use mod_lens_data_manager, only: ldm
        use mod_edge_thickness, only: ray_edge_thickness, mec_edge_thickness, &
        &                             et_refresh_rays
        use kdp_utils, only: OUTKDP
        use type_utils, only: int2str, real2str
        implicit none

        integer :: k, lastSurf
        real(real64) :: edge, mec
        logical :: ok
        character(len=8) :: gapTyp
        character(len=120) :: outStr

        ! Refresh the typed store + auto apertures (same pattern as CLI),
        ! and the reference rays.
        call ldm%load_surfaces_from_alens()
        call check_clear_apertures(curr_lens_data, ldm%surfaces)
        call et_refresh_rays()

        lastSurf = ldm%getLastSurf()
        if (lastSurf < 2) then
            call OUTKDP('ETH: no gaps to list')
            return
        end if

        call OUTKDP('GAP        TYPE      CENTER        EDGE          MEC EDGE')
        do k = 1, lastSurf-1
            if (ldm%isGlassSurf(k)) then
                gapTyp = 'GLASS'
            else
                gapTyp = 'AIR'
            end if
            edge = ray_edge_thickness(k, ok)
            if (.not. ok) edge = ldm%edge_thickness(k, &
            &   max(ldm%getEvalSemiDia(k), ldm%getEvalSemiDia(k+1)))
            mec = mec_edge_thickness(k)
            write(outStr, '(A, 2X, A8, 2X, A12, 2X, A12, 2X, A12)') &
            &  'S'//trim(int2str(k))//'-S'//trim(int2str(k+1)), gapTyp, &
            &  trim(real2str(ldm%getSurfThi(k), 5)), trim(real2str(edge, 5)), &
            &  trim(real2str(mec, 5))
            call OUTKDP(trim(outStr))
        end do
    end procedure execETH

    !## cmd:      CLI
    !## syntax:   CLI
    !## category: Apertures
    !## desc:     Check/refresh the clear apertures.
    !##
    module procedure execCLI
        use global_widgets, only: curr_lens_data
        use command_utils, only: isInputNumber
        use kdp_data_types, only: check_clear_apertures
        use mod_lens_data_manager, only: ldm
        use DATLEN
        implicit none

        integer :: i
        character(len=80) :: tokens(40)
        character(len=4)  :: surfTxt
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)
        call LogTermFOR("Calling check_clear_apetures")
        ! Size the typed surface array for the current lens, then fill each
        ! surface's clap%auto_* with ray-traced extents.
        call ldm%load_surfaces_from_alens()
        call check_clear_apertures(curr_lens_data, ldm%surfaces)
        call zoa_emit(blankStr(7)//"Y-FAN"//blankStr(5)//"X-FAN", "black")
        do i=2,curr_lens_data%num_surfaces
            surfTxt = blankStr(2)//trim(int2str(i-1))
            if (i==1) surfTxt = "OBJ"
            if (i==curr_lens_data%ref_stop) surfTxt = "STO"
            if (i==curr_lens_data%num_surfaces) surfTxt = "IMG"
            call zoa_emit(trim(surfTxt)//blankStr(2)// &
            & trim(real2str(ldm%surfaces(i-1)%s%clap%auto_semi_y))//blankStr(5)// &
            & trim(real2str(ldm%surfaces(i-1)%s%clap%auto_semi_x)), "black")
        end do
    end procedure execCLI

    !## cmd:      INS
    !## syntax:   INS Sk | INS Si..j
    !## category: Surface Parameters
    !## desc:     Insert one or more new surfaces before surface k (or over the range i..j).
    !##
    module procedure insertSurf
        use command_utils, only: isInputNumber
        use mod_lens_data_manager, only: ldm
        use global_widgets, only: curr_lens_data
        implicit none

        integer :: surfNum, i, s0, sf, dotLoc
        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: movePIM
        integer :: pimSurf

        call parse(trim(iptStr), ' ', tokens, numTokens)

        if (numTokens == 2) then
            dotLoc = index(tokens(2), '..')
            if (dotLoc > 0) then
                if (isInputNumber(tokens(2)(2:dotLoc-1)) .AND. &
                & isInputNumber(tokens(2)(dotLoc+2:len(tokens(2))))) then
                    s0 = str2int(tokens(2)(2:dotLoc-1))
                    sf = str2int(tokens(2)(dotLoc+2:len(tokens(2))))
                    do i=s0,sf
                        ! num_surfaces shifts up by 1 each iteration, so check against current value
                        movePIM = (i == curr_lens_data%num_surfaces - 1) .AND. &
                                & ldm%isPIMSolveOnSurf(i - 1)
                        pimSurf = i - 1
                        call kdp_silent_begin()
                        call kdp_lens_begin()
                        call kdp_lens_cmd('INSK', w1=real(i, real64))
                        call kdp_lens_end(refreshAll=.TRUE.)
                        call kdp_silent_end()
                        if (movePIM) then
                            call kdp_silent_begin()
                            call kdp_lens_begin()
                            call kdp_chg(pimSurf)
                            call kdp_lens_cmd('TSD')
                            call kdp_lens_end()
                            call kdp_lens_begin()
                            call kdp_chg(i)
                            call kdp_lens_cmd('PY', w1=0.0d0)
                            call kdp_lens_end()
                            call kdp_silent_end()
                        end if
                    end do
                else
                    call zoa_emit("Error:  Incorrect surface number input "//trim(tokens(2)), "red")
                end if
            else
                surfNum = getSurfNumFromSurfCommand(trim(tokens(2)))
                if (surfNum .NE. -1) then
                    movePIM = (surfNum == curr_lens_data%num_surfaces - 1) .AND. &
                            & ldm%isPIMSolveOnSurf(surfNum - 1)
                    call kdp_silent_begin()
                    call kdp_lens_begin()
                    call kdp_lens_cmd('INSK', w1=real(surfNum, real64))
                    call kdp_lens_end(refreshAll=.TRUE.)
                    call kdp_silent_end()
                    if (movePIM) then
                        call kdp_silent_begin()
                        call kdp_lens_begin()
                        call kdp_chg(surfNum - 1)
                        call kdp_lens_cmd('TSD')
                        call kdp_lens_end()
                        call kdp_lens_begin()
                        call kdp_chg(surfNum)
                        call kdp_lens_cmd('PY', w1=0.0d0)
                        call kdp_lens_end()
                        call kdp_silent_end()
                    end if
                else
                    call zoa_emit("Error:  Incorrect surface number input "//trim(tokens(2)), "red")
                end if
            end if
        end if
    end procedure insertSurf

    !## cmd:      DIM
    !## syntax:   DIM M|C|I
    !## category: System Parameters
    !## desc:     Set the lens units: M (mm), C (cm), or I (inches).
    !##
    module procedure setDim
        ! Self-tokenizing (parse the raw line) rather than reading the DATMAI
        ! qualifier global via getQualWord -- so this works when the front door
        ! dispatches it before PRO3 has run.
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(iptStr, ' ', tokens, numTokens)
        if (numTokens < 2) then
            call zoa_emit("DIM takes only M(mm), C(cm), or I(inches) as input", "red")
            return
        end if

        select case (trim(tokens(2)))
        case ('M', 'C', 'I')
            call kdp_silent_begin()
            call kdp_lens_begin()
            select case (trim(tokens(2)))
            case ('M'); call kdp_lens_cmd('UNITS', wq='MM')
            case ('C'); call kdp_lens_cmd('UNITS', wq='CM')
            case ('I'); call kdp_lens_cmd('UNITS', wq='IN')
            end select
            call kdp_lens_end()
            call kdp_silent_end()
        case default
            call zoa_emit("DIM takes only M(mm), C(cm), or I(inches) as input", "red")
        end select
    end procedure setDim

    ! Shared "the lens is being replaced" reset: every entry point that loads or
    ! creates a lens (LEN NEW, CV2PRG, ZMX2PRG, RES/.zoa restore) funnels through
    ! here so per-lens extra state is cleared ONE way -- by running the
    ! newlens.zoa template macro (DCON ALL, DEL VIG, DEL APE SA, then a minimal
    ! template lens), exactly what LEN NEW has always done.  Deliberate
    ! exception: undo restore_snapshot keeps its minimal direct resets (it must
    ! not touch the undo baseline, and snapshots fully encode the state).
    module procedure resetToNewLensTemplate
        use mod_lens_data_manager
        use zoom_manager, only: zoom_reset
        use zoa_file_handler, only: findDataFile, getFileSep
        implicit none

        integer :: ios, fID
        character(len=200) :: line
        character(len=1024) :: templatePath

        ! A new lens starts single-config; clear any prior zoom before loading.
        ! (Per-field vignetting is cleared by the DEL VIG line in newlens.zoa;
        ! clear + edge apertures by its DEL APE SA; constraints by DCON ALL.)
        call zoom_reset()
        call ldm%clearSurfaceTypes()  ! explicit CON/ASP types belong to the lens
        block
            use glass_catalog, only: gc_prv_clear
            use bulk_absorption, only: abs_set
            call gc_prv_clear()         ! private glasses belong to the lens
            call abs_set(.false.)       ! so does SET ABS (saved with it)
        end block
        block
            use lens_module, only: lm_reset
            call lm_reset()             ! and its lens modules (MOD)
        end block
        block
            use ref_sphere_settings, only: rsl_reset
            use focus_settings, only: focus_reset
            call rsl_reset()
            call focus_reset()          ! FFO/IFO/NFO belong to the lens
        end block
        ! the default edge aperture belongs to the lens (saved as DDR EDG):
        ! a new or loaded lens starts with no margin
        sysConfig%defaultEdgeScaleFactor = 1.0_long
        ! Field weights belong to the lens (saved as WTF): a lens file without
        ! WTF (e.g. a CODE V import) must not inherit the previous lens's.
        sysConfig%fieldWeights = 1.0_long
        ! newunit (not a hardcoded unit): this also runs nested inside
        ! process_zoa_file when a script line triggers a lens load.
        ! The template: the macro folder, then the search path, then the
        ! install's Macros folder.
        templatePath = findDataFile('Macros', 'newlens.zoa')
        if (len_trim(templatePath) == 0) &
            templatePath = trim(basePath)//'Macros'//getFileSep()//'newlens.zoa'
        open(newunit=fID, file=trim(templatePath), iostat=ios)
        if (ios /= 0) stop "Error opening file "

        do
            read(fID, '(A)', iostat=ios) line
            if (ios /= 0) then
                exit
            else
                call PROCESKDP(trim(line))
            end if
        end do
        close(unit=fID)
        ldm%vars(:,:) = 100
        ! Rebuild the typed surface store from the freshly-loaded template so it
        ! does not carry stale surfaces from a previous lens.  Without this, a
        ! per-surface geometry refresh on the *next* lens can act on a leftover
        ! store, making an otherwise-identical macro non-idempotent on re-run.
        call ldm%load_surfaces_from_alens()
    end procedure resetToNewLensTemplate

    module procedure newLens
        use undo_manager, only: undo_reset_baseline
        use zoa_ui_callbacks, only: notify_close_all_tabs
        use zoa_file_handler, only: zoa_file_depth
        implicit none

        ! A new lens invalidates every open plot, so offer to discard them --
        ! the same prompt CV2PRG/ZMX2PRG show.  Automatically a no-op headless
        ! (the callback is unregistered) and when no plots are open
        ! (closeAllTabs returns immediately).
        !
        ! Only for a LEN NEW the user actually drove: typed at the prompt
        ! (zoa_file_depth == 0) or run from a macro.  A LEN NEW that is just the
        ! first line of a .zoa lens file being restored is structural -- that
        ! path manages tabs itself (closing them and restoring from the .zin
        ! companion), and prompting there would fire on every RES.
        if (zoa_file_depth == 0 .or. in_macro_load) then
            call notify_close_all_tabs("You are about to open a new " //&
            &"lens system.  This will invalidate all plots.   " //&
            &"Press yes to close them.")
        end if

        call resetToNewLensTemplate()
        ! A new lens replaces the system: reset undo history with it as baseline.
        call undo_reset_baseline()
    end procedure newLens

    !## cmd:      TIT
    !## syntax:   TIT 'text'
    !## category: System Parameters
    !## desc:     Set the lens title.
    !##
    module procedure setLensTitle
        ! Extract the quoted title from this command's own text (iptStr),
        ! not the raw INPUT parse global.  Quoted-string case is preserved on
        ! both dispatch paths now (the front door's fold and PRO2's UPPER both
        ! protect quotes), so iptStr carries the title verbatim.
        implicit none
        character(len=80) :: restOfString, title
        integer :: blankLoc, lQ, rQ

        blankLoc = index(trim(iptStr), ' ', BACK=.FALSE.)
        if (blankLoc == 0) return                 ! no argument
        restOfString = iptStr(blankLoc+1:len_trim(iptStr))
        lQ = index(restOfString, '''', BACK=.FALSE.)
        rQ = index(restOfString, '''', BACK=.TRUE.)
        if (lQ /= rQ .and. rQ > lQ) then
            title = restOfString(lQ+1:rQ-1)
            ! SLI sets LI=WS (with SST=1), so the title goes straight into the
            ! string field -- and typed avoids PRO3 having to re-tokenize a
            ! multi-word title out of the command text.
            call kdp_silent_begin()
            call kdp_lens_begin()
            call kdp_lens_cmd('LI', ws=trim(title))
            call kdp_lens_end()
            call kdp_silent_end()
        end if
    end procedure setLensTitle

    !## cmd:      !
    !## syntax:   ! text
    !## category: Utilities
    !## desc:     Comment line (ignored); used in .zoa files.
    !##
    module procedure processFileComment
    end procedure processFileComment

    !## cmd:      WTF
    !## syntax:   WTF w1 [w2 ...] | WTF Fk w
    !## category: Fields & Wavelengths
    !## desc:     Set the field weights (relative; used by the SPO optimizer operand, 0 drops a field).
    !##
    ! WTF w1 [w2 ...] : field weights for fields 1..n (CODE V; relative,
    ! default 1.0).   WTF Fk w : the weight of field k.
    module procedure setFieldWeights
        use global_widgets, only: sysConfig
        use zoa_ui_callbacks, only: notify_replot
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens, i, k
        real(real64) :: w(10)
        logical :: ok

        call parse(trim(iptStr), ' ', tokens, numTokens)
        call parseFieldList(tokens, numTokens, 'WTF', w, k, i, ok)
        if (.not. ok) return
        if (k > 0) then
            sysConfig%fieldWeights(k) = w(1)
        else
            sysConfig%fieldWeights(1:i) = w(1:i)
        end if
        call notify_replot()
    end procedure setFieldWeights

    !## cmd:      VUY
    !## syntax:   VUY|VLY|VUX|VLX f1 [f2 ...]  |  VUY Fk f
    !## category: Fields & Wavelengths
    !## desc:     Vignetting factors (CODE V): the fraction of the entrance-pupil radius
    !##           cut off at +Y (VUY), -Y (VLY), +X (VUX), -X (VLX), for fields 1..n,
    !##           or for field k alone.  SET VIG computes them from the apertures.
    !##
    module procedure setVignettingList
        use global_widgets, only: sysConfig
        use zoa_ui_callbacks, only: notify_replot
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens, i, k, r
        real(real64) :: v(10)
        logical :: ok

        call parse(trim(iptStr), ' ', tokens, numTokens)
        select case (trim(tokens(1)))
        case ('VUY'); r = 1
        case ('VLY'); r = 2
        case ('VUX'); r = 3
        case default; r = 4
        end select
        call parseFieldList(tokens, numTokens, trim(tokens(1)), v, k, i, ok)
        if (.not. ok) return
        if (k > 0) then
            sysConfig%vignetting(r, k) = v(1)
        else
            sysConfig%vignetting(r, 1:i) = v(1:i)
        end if
        call notify_replot()
    end procedure setVignettingList

    ! Shared parsing for per-field value lists: "<cmd> v1 [v2 ...]" (n values,
    ! n <= number of fields) or "<cmd> Fk v" (k > 0 returned).
    subroutine parseFieldList(tokens, numTokens, cmd, vals, k, n, ok)
        use command_utils, only: isInputNumber
        use global_widgets, only: sysConfig
        character(len=80), intent(in) :: tokens(:)
        integer, intent(in) :: numTokens
        character(len=*), intent(in) :: cmd
        real(real64), intent(out) :: vals(10)
        integer, intent(out) :: k, n
        logical, intent(out) :: ok
        integer :: i

        ok = .false.; k = 0; n = 0; vals = 0.0_real64
        if (numTokens < 2) then
            call zoa_emit("Error:  Expect "//cmd//" v1 [v2 ...] (one per field) or "//cmd//" Fk v", "red")
            return
        end if
        if (tokens(2)(1:1) == 'F' .and. isInputNumber(trim(tokens(2)(2:)))) then
            k = str2int(trim(tokens(2)(2:)))
            if (k < 1 .or. k > sysConfig%numFields .or. numTokens < 3) then
                call zoa_emit("Error:  "//cmd//": field "//trim(tokens(2))//" out of range or no value", "red")
                return
            end if
            if (.not. isInputNumber(trim(tokens(3)))) then
                call zoa_emit("Error:  "//cmd//": "//trim(tokens(3))//" is not a number", "red")
                return
            end if
            vals(1) = str2real8(trim(tokens(3)))
            ok = .true.
            return
        end if
        n = numTokens - 1
        if (n > sysConfig%numFields) then
            call zoa_emit("Error:  "//cmd//": "//trim(int2str(n))//" values for "// &
            &  trim(int2str(sysConfig%numFields))//" fields", "red")
            return
        end if
        do i = 1, n
            if (.not. isInputNumber(trim(tokens(i+1)))) then
                call zoa_emit("Error:  "//cmd//": "//trim(tokens(i+1))//" is not a number", "red")
                return
            end if
            vals(i) = str2real8(trim(tokens(i+1)))
        end do
        ok = .true.
    end subroutine

    !## cmd:      WTW
    !## syntax:   WTW s1 [s2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the spectral (wavelength) weights.
    !##
    module procedure setWavelengthWeights
        use global_widgets, only: sysConfig
        implicit none

        integer :: i
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)
        do i=2,numTokens
            call sysConfig%setSpectralWeights(i-1, real(str2real8(trim(tokens(i))),8))
        end do
    end procedure setWavelengthWeights

    !## cmd:      XAN
    !## syntax:   XAN a1 [a2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the X field angles (degrees).
    !##
    !## cmd:      XOB
    !## syntax:   XOB h1 [h2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the X object heights.
    !##
    !## cmd:      YAN
    !## syntax:   YAN a1 [a2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the Y field angles (degrees).
    !##
    !## cmd:      YIM
    !## syntax:   YIM h1 [h2 ...]   (XIM for X)
    !## alias:    XIM
    !## category: Fields & Wavelengths
    !## desc:     Set the Y paraxial image heights (field specification).
    !##
    !## cmd:      YRI
    !## syntax:   YRI h1 [h2 ...]   (XRI for X)
    !## alias:    XRI
    !## category: Fields & Wavelengths
    !## desc:     Set the Y real image heights (field specification).
    !##
    !## cmd:      YOB
    !## syntax:   YOB h1 [h2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the Y object heights.
    !##
    module procedure setField
        use kdp_utils, only: inLensUpdateLevel
        use global_widgets, only: sysConfig
        implicit none

        integer :: i, numFields
        character(len=80) :: tokens(40)
        integer :: numTokens
        real(kind=real64), allocatable :: absFields(:)
        integer, parameter :: X_COL = 1
        integer, parameter :: Y_COL = 2
        integer :: FLD_COL

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (tokens(1)(1:1) == 'Y') FLD_COL = Y_COL     ! YAN YOB YIM YRI
        if (tokens(1)(1:1) == 'X') FLD_COL = X_COL     ! XAN XOB XIM XRI

        numFields = numTokens-1
        ! The field tables hold 10 fields (11 values overran them and crashed)
        if (numFields > 10) then
            call zoa_emit("Error:  "//trim(tokens(1))//" takes at most 10 fields", "red")
            return
        end if
        call sysConfig%setFieldTypeFromString(trim(tokens(1)))
        allocate(absFields(numFields))
        do i=1,numFields
            absFields(i) = str2real8(trim(tokens(i+1)))
        end do
        call sysConfig%setNumFields(numFields)
        call sysConfig%setAbsoluteFields(absFields, FLD_COL)
    end procedure setField

    !## cmd:      WL
    !## syntax:   WL w1 [w2 ...]
    !## category: Fields & Wavelengths
    !## desc:     Set the system wavelengths (nm); up to 10 values.
    !##
    module procedure setWavelength
        use global_widgets, only: sysConfig
        implicit none

        integer :: i, numWavelengths
        character(len=80) :: tokens(40)
        integer :: numTokens
        real(kind=real64) :: wvReal
        logical :: CVERROR
        real(kind=real64) :: wv(10)
        character(len=32)  :: wvStr

        call parse(trim(iptStr), ' ', tokens, numTokens)
        numWavelengths = numTokens-1

        ! Up to 10 wavelengths (KDP WV holds 1-5, WV2 6-10).
        if (numTokens > 11) then
            call zoa_emit("Error:  WL takes at most 10 wavelengths", "red")
            return
        end if
        if (numTokens <= 11) then
            wv = 0.0_real64
            do i=2,numTokens
                call ATODCODEV(tokens(i)(1:23), wvReal, CVERROR)
                ! Preserve the exact wavelength the legacy WV text path produced
                ! (D23.15 round-trip): this diffraction intermediate is
                ! ill-conditioned to 1 ULP, so quantizing here keeps results
                ! byte-identical while still eliminating the PROCESKDP dispatch.
                write(wvStr, '(D23.15)') wvReal/1000.0_long
                read(wvStr, *) wv(i-1)
                call sysConfig%setSpectralWeights(i-1, 1.0D0)
            end do
            call kdp_silent_begin()
            call kdp_lens_begin()
            call kdp_lens_cmd('WV', w1=wv(1), w2=wv(2), w3=wv(3), w4=wv(4), w5=wv(5))
            if (numWavelengths > 5) &
            &  call kdp_lens_cmd('WV2', w1=wv(6), w2=wv(7), w3=wv(8), w4=wv(9), w5=wv(10))
            ! CODE V: the reference wavelength defaults to the center one (left
            ! of center for an even count) -- counting the wavelengths given,
            ! not the 0.0 placeholders saved files carry; a REF after the WL
            ! overrides it
            if (count(wv > 0.0_real64) > 0) &
            &  call kdp_lens_cmd('CW', w1=real((count(wv > 0.0_real64)+1)/2, real64))
            call kdp_lens_end()
            call kdp_silent_end()
        end if
    end procedure setWavelength

    !## cmd:      S
    !## syntax:   S [rd th glass]
    !## alias:    SO S0
    !## category: Surface Parameters
    !## desc:     Advance to / add the next surface (optionally set radius, thickness, glass).
    !##
    !## cmd:      SI
    !## syntax:   SI [rd th glass]
    !## category: Surface Parameters
    !## desc:     Select the image surface.
    !##
    !## cmd:      SO
    !## syntax:   SO [rd th glass]
    !## category: Surface Parameters
    !## desc:     Select the object surface (S0).
    !##
    module procedure setSurfaceCodeVStyle
        use mod_lens_data_manager
        use command_utils, only: isInputNumber
        use global_widgets, only: curr_lens_data
        implicit none

        integer :: surfNum
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)

        if (numTokens == 1) then
            call zoa_emit("No info given besides surface identifier!  Please try again", "red")
            return
        end if
        if (.not. isInputNumber(trim(tokens(2)))) then
            call zoa_emit("Expect numeric radius, e.g. S3 -78", "red"); return
        end if
        if (numTokens >= 3 .and. .not. isInputNumber(trim(tokens(3)))) then
            call zoa_emit("Expect numeric thickness, e.g. S3 -78 2.5", "red"); return
        end if

        surfNum = getSurfNumFromSurfCommand(trim(tokens(1)))
        call kdp_silent_begin()
        call kdp_lens_begin()
        call kdp_chg(surfNum)
        call kdp_lens_cmd('RD', w1=str2real8(trim(tokens(2))))
        if (numTokens >= 3) call kdp_lens_cmd('TH', w1=str2real8(trim(tokens(3))))
        if (numTokens == 4) then
            if (.not. isSpecialGlass(trim(tokens(4)))) then
                call applyGlassText(trim(getSetGlassText(trim(tokens(4)))))
            else
                call kdp_lens_cmd(trim(tokens(4)))
            end if
        end if
        call kdp_lens_end(refreshSurf=surfNum)
        call kdp_silent_end()
        ! During a .zoa load the surrounding lens level is already open, so the
        ! transaction above is nested and does NOT fire the post-EOS refresh that
        ! CONTRO runs after every parsed command.  Sync curr_lens_data here so the
        ! next bare-S (getSurfNumFromSurfCommand) counts surfaces from fresh data.
        call curr_lens_data%update()
    end procedure setSurfaceCodeVStyle

    !## cmd:      SCA
    !## syntax:   SCA FAC|OAL|TT|EFL|EFY|EFX [Si..j] [SPC] value  |  SCA DIM I|C|M  |  SCA SPC
    !## category: Lens System Commands
    !## desc:     Scale the lens, or the segment Si..j: FAC by a factor (negative flips
    !##           it), OAL to that overall length (Si..Sj vertices), TT to that total
    !##           track, EFL/EFY/EFX to that focal length (of the segment, with
    !##           Si..j).  The specification data (EPD, object heights) is scaled too
    !##           only with SPC; SCA SPC scales it by the last factor afterwards.
    !##           SCA DIM I|C|M converts the lens and its specification data to
    !##           inches, centimetres or millimetres.
    !##
    module procedure scaleSystem
        use command_utils, only : isInputNumber
        use mod_lens_data_manager, only: ldm
        use mod_system, only: sys_units
        use mod_surface, only: surf_thickness, set_surf_thickness
        use expr_eval, only: eval_expression
        use mod_parsed_command, only: kdp_exec
        use DATLEN, only: SYSTEM, ALENS
        use zoa_ui_callbacks, only: notify_replot
        implicit none

        character(len=80) :: tokens(40), what, rng
        integer :: numTokens, k, s0, s1, img
        logical :: spc, haveV, ok
        real(kind=real64) :: v, cur, f, thj, conv(4)
        real(kind=real64), allocatable :: sysSave(:)
        character(len=200) :: msg
        character(len=40) :: ftxt

        call parse(trim(iptStr), ' ', tokens, numTokens)
        what = ''; rng = ''; spc = .false.; haveV = .false.
        do k = 2, numTokens
            select case (trim(tokens(k)))
            case ('FAC', 'OAL', 'TT', 'EFL', 'EFY', 'EFX', 'DIM')
                what = tokens(k)
            case ('SPC')
                spc = .true.
            case default
                if (isInputNumber(trim(tokens(k))) .and. .not. haveV) then
                    v = str2real8(trim(tokens(k))); haveV = .true.
                else if (tokens(k)(1:1) == 'S' .and. len_trim(rng) == 0) then
                    rng = tokens(k)
                else if (trim(what) == 'DIM' .and. len_trim(tokens(k)) == 1) then
                    rng = tokens(k)          ! the DIM target I/C/M
                else
                    call zoa_emit("Error:  SCA: unexpected "//trim(tokens(k)), "red"); return
                end if
            end select
        end do

        img = ldm%getLastSurf()
        ! SCA SPC: the specification data by the last factor
        if (len_trim(what) == 0 .and. spc .and. .not. haveV) then
            call scaleSpecOnly(lastScaleFactor)
            return
        end if

        if (trim(what) == 'DIM') then
            ! units 1 in, 2 cm, 3 mm, 4 m: millimetres per unit
            conv = [25.4_real64, 10.0_real64, 1.0_real64, 1000.0_real64]
            select case (trim(rng))
            case ('I'); k = 1
            case ('C'); k = 2
            case ('M'); k = 3
            case default
                call zoa_emit("Error:  expected SCA DIM I|C|M", "red"); return
            end select
            f = conv(nint(sys_units()))/conv(k)
            call applyScale(f, -1, -1, .true.)
            call setDim('DIM '//trim(rng))
            return
        end if

        if (len_trim(what) == 0 .or. .not. haveV) then
            call zoa_emit("Error:  expected SCA FAC|OAL|TT|EFL|EFY|EFX [Si..j] [SPC] value", "red")
            return
        end if
        s0 = -1; s1 = -1
        if (len_trim(rng) > 0) then
            if (.not. parseSurfaceSpec(trim(rng), s0, s1)) return
            if (trim(what) == 'TT') then
                call zoa_emit("Error:  SCA TT takes no surface range", "red"); return
            end if
        end if

        select case (trim(what))
        case ('FAC')
            f = v
        case default
            ! the current value through the evaluator of the same name
            if (trim(what) == 'EFL') what = 'EFY'
            if (len_trim(rng) > 0) then
                call eval_expression('('//trim(what)//' '//trim(rng)//')', cur, ok, msg)
            else
                call eval_expression('('//trim(what)//')', cur, ok, msg)
            end if
            if (.not. ok .or. cur == 0.0_real64) then
                call zoa_emit("Error:  SCA: "//trim(what)//" is "//merge('zero          ', 'not computable', ok), "red")
                return
            end if
            f = v/cur
        end select
        if (f == 0.0_real64) then
            call zoa_emit("Error:  SCA: the factor cannot be 0", "red"); return
        end if
        call applyScale(f, s0, s1, spc)

    contains

        ! Legacy SC over S(i)..S(j) (all surfaces when i < 0), keeping Sj's own
        ! thickness (the gap after the segment) and, without SPC, the
        ! specification data.
        subroutine applyScale(fac, i, j, withSpec)
            real(kind=real64), intent(in) :: fac
            integer, intent(in) :: i, j
            logical, intent(in) :: withSpec
            write(ftxt, '(F32.17)') fac
            sysSave = SYSTEM
            call kdp_silent_begin()
            if (i >= 0) then
                thj = surf_thickness(j)
                call kdp_exec('SC '//trim(adjustl(ftxt))//', '//trim(int2str(i))//', '// &
                &             trim(int2str(j)))
            else
                call kdp_exec('SC '//trim(adjustl(ftxt)))
            end if
            call kdp_silent_end()
            if (.not. withSpec) SYSTEM = sysSave
            call kdp_silent_begin()
            call kdp_lens_begin()
            if (i >= 0 .and. j < img) then
                call kdp_chg(j)
                call kdp_lens_cmd('TH', w1=thj)
            end if
            call kdp_lens_end()
            call kdp_silent_end()
            lastScaleFactor = fac
            call notify_replot()
        end subroutine applyScale

        ! The specification data only (as legacy SC scales it).
        subroutine scaleSpecOnly(fac)
            real(kind=real64), intent(in) :: fac
            real(kind=real64), allocatable :: lensSave(:,:)
            if (fac == 1.0_real64) then
                call zoa_emit("SCA SPC: no previous scale factor (1)", "black"); return
            end if
            ! scale everything, then put the lens surfaces back
            lensSave = ALENS
            call kdp_silent_begin()
            call kdp_exec('SC '//trim(adjustl(ftxt_of(fac))))
            call kdp_silent_end()
            ALENS = lensSave
            call kdp_silent_begin()
            call kdp_lens_begin()
            call kdp_lens_end()
            call kdp_silent_end()
            call notify_replot()
        end subroutine scaleSpecOnly

        function ftxt_of(x) result(t)
            real(kind=real64), intent(in) :: x
            character(len=40) :: t
            write(t, '(F32.17)') x
        end function

    end procedure scaleSystem

    module function getDefaultMaxFrequency() result(maxFreq)
        use DATSPD
        use iso_fortran_env, only: real64
        ! CUTTOFF (WAVSPOT5.f90) is an external routine with real64 outputs.
        ! These were default REAL, called with no interface: CUTTOFF wrote 8
        ! bytes into each 4-byte actual, corrupting the adjacent stack (ERROR
        ! among it).  The interface makes any such mismatch a compile error.
        interface
            subroutine CUTTOFF(FREQ1, FREQ2, ERROR)
                import real64
                real(real64) :: FREQ1, FREQ2
                logical :: ERROR
            end subroutine CUTTOFF
        end interface
        real(real64) :: FREQ1, FREQ2
        real :: maxFreq
        logical :: ERROR
        ERROR = .FALSE.
        ! Always define the result: the error path used to return with maxFreq
        ! never assigned, so a failed CUTTOFF produced a garbage/zero maximum
        ! frequency that was then baked into the plot command as "MFR 0.00000".
        maxFreq = 0.0
        call CUTTOFF(FREQ1, FREQ2, ERROR)
        if (ERROR) then
            call zoa_emit('ERROR IN OBJECT/IMAGE SPACE FREQUENCY RELATIONSHIP', "red")
            return
        end if
        if (SPACEBALL .EQ. 1) then
            maxFreq = real(FREQ2)
        else
            maxFreq = real(FREQ1)
        end if
    end function getDefaultMaxFrequency

    !## cmd:      IMP
    !## syntax:   IMP X
    !## category: Optimization
    !## desc:     Set the optimizer improvement goal (solver accuracy, default 0.01); kept until changed or a lens is loaded.
    !##
    module procedure updateOptimImprovementGoal
        use command_utils
        use optim_types, only: optim

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: boolResult

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 1) then
            block
                character(len=20) :: impTxt
                write(impTxt, '(ES12.4)') optim%imp
                call zoa_emit('IMP (improvement goal) = '//trim(adjustl(impTxt)), "black")
            end block
        else if (numTokens == 2 .AND. isInputNumber(trim(tokens(2)))) then
            if (str2real8(trim(tokens(2))) <= 0.0_long) then
                call zoa_emit('Error:  IMP must be greater than 0', "red")
            else
                optim%imp = str2real8(trim(tokens(2)))
            end if
        else
            call zoa_emit('Error:  Expect IMP r, where r is a number', "red")
        end if
    end procedure updateOptimImprovementGoal

    !## cmd:      MXC
    !## syntax:   MXC n
    !## category: Optimization
    !## desc:     AUT: the maximum number of optimization cycles (default 25).
    !##
    !## cmd:      MNC
    !## syntax:   MNC n
    !## category: Optimization
    !## desc:     AUT: the minimum number of optimization cycles (default 2, as CODE V).
    !##
    module procedure updateOptimCycles
        use command_utils
        use optim_types, only: optim

        character(len=80) :: tokens(40)
        integer :: numTokens, n

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 1) then
            if (trim(tokens(1)) == 'MXC') then
                call zoa_emit('MXC (maximum cycles) = '//trim(int2str(optim%mxc)), "black")
            else
                call zoa_emit('MNC (minimum cycles) = '//trim(int2str(optim%mnc)), "black")
            end if
            return
        end if
        if (numTokens /= 2 .or. .not. isInputNumber(trim(tokens(2)))) then
            call zoa_emit('Error:  Expect '//trim(tokens(1))//' n', "red")
            return
        end if
        n = nint(str2real8(trim(tokens(2))))
        if (trim(tokens(1)) == 'MXC') then
            if (n < 1) then
                call zoa_emit('Error:  MXC must be at least 1', "red"); return
            end if
            optim%mxc = n
        else
            if (n < 0) then
                call zoa_emit('Error:  MNC must be 0 or more', "red"); return
            end if
            optim%mnc = n
        end if
        if (optim%mnc > optim%mxc) call zoa_emit('Note:  MNC is more than MXC; MXC limits the run', "black")
    end procedure updateOptimCycles

    !## cmd:      ERR
    !## syntax:   ERR CDV|USR|BTH|CON
    !## category: Optimization
    !## desc:     AUT: the error function -- CDV the CODE V error function (weighted
    !##           RMS transverse ray aberration over a pupil grid, all fields and
    !##           wavelengths), USR the objective terms you defined (NAME targ
    !##           weight), BTH both, CON constraints only (least change of the
    !##           variables).  Without ERR: your terms if any, otherwise CDV.
    !##
    !## cmd:      DEL
    !## syntax:   DEL pupil_increment
    !## category: Optimization
    !## desc:     AUT: the CDV ray grid spacing in pupil fractions (default 0.385, or
    !##           0.22 when the lens has aspheric surfaces).  DEL 0 restores it.
    !##
    !## cmd:      WTA
    !## syntax:   WTA weight
    !## category: Optimization
    !## desc:     AUT: CDV aperture weighting, w = 1 - WTA*rho^2 (default 0.5: the
    !##           rim counts half as much as the centre; 0 weights all rays equally).
    !##
    !## cmd:      OBS
    !## syntax:   OBS fraction
    !## category: Optimization
    !## desc:     AUT: CDV leaves out rays inside this fraction of the pupil radius
    !##           (a central obscuration; default 0).
    !##
    !## cmd:      SAP
    !## syntax:   SAP|MER|SAG [Y|N]
    !## category: Optimization
    !## desc:     AUT: the CDV ray pattern -- SAP the full square grid, MER only the
    !##           meridional (Y) fan, SAG only the sagittal (X) fan.  N restores
    !##           the default circular grid of skew rays.
    !##
    !## cmd:      WTC
    !## syntax:   WTC weight
    !## category: Optimization
    !## desc:     AUT: put the preceding = constraint into the error function with
    !##           this weight instead of solving it exactly.
    !##
    module procedure setErrorFunctionOption
        use command_utils, only: isInputNumber
        use optim_types
        character(len=80) :: tokens(40)
        integer :: numTokens
        real(kind=real64) :: v
        logical :: num

        call parse(trim(iptStr), ' ', tokens, numTokens)
        num = .false.
        if (numTokens == 2) num = isInputNumber(trim(tokens(2)))
        if (num) v = str2real8(trim(tokens(2)))
        select case (trim(tokens(1)))
        case ('ERR')
            if (numTokens == 2) then
                select case (trim(tokens(2)))
                case ('CDV'); optim%errMode = ERR_CDV; return
                case ('USR'); optim%errMode = ERR_USR; return
                case ('BTH'); optim%errMode = ERR_BTH; return
                case ('CON'); optim%errMode = ERR_CON; return
                end select
            end if
            call zoa_emit("Error:  AUT: expected ERR CDV|USR|BTH|CON", "red")
        case ('DEL')
            if (num) then
                if (v == 0.0_real64 .or. (v >= 0.01_real64 .and. v <= 1.0_real64)) then
                    optim%cdvDel = v; return
                end if
            end if
            call zoa_emit("Error:  AUT: expected DEL x, 0.01 <= x <= 1 (DEL 0: the default)", "red")
        case ('WTA')
            if (num) then
                if (v >= 0.0_real64 .and. v <= 1.0_real64) then
                    optim%cdvWta = v; optim%cdvWtaSet = .true.; return
                end if
            end if
            call zoa_emit("Error:  AUT: expected WTA w, 0 <= w <= 1", "red")
        case ('OBS')
            if (num) then
                if (v >= 0.0_real64 .and. v < 1.0_real64) then
                    optim%cdvObs = v; return
                end if
            end if
            call zoa_emit("Error:  AUT: expected OBS f, 0 <= f < 1", "red")
        case ('SAP', 'MER', 'SAG')
            block
                logical :: yes
                yes = .true.
                if (numTokens == 2) then
                    select case (trim(tokens(2)))
                    case ('Y', 'YES'); yes = .true.
                    case ('N', 'NO');  yes = .false.
                    case default
                        call zoa_emit("Error:  AUT: expected "//trim(tokens(1))//" [Y|N]", "red"); return
                    end select
                else if (numTokens > 2) then
                    call zoa_emit("Error:  AUT: expected "//trim(tokens(1))//" [Y|N]", "red"); return
                end if
                if (.not. yes) then
                    optim%cdvPattern = CDV_GRID
                else if (trim(tokens(1)) == 'SAP') then
                    optim%cdvPattern = CDV_SAP
                else if (trim(tokens(1)) == 'MER') then
                    optim%cdvPattern = CDV_MER
                else
                    optim%cdvPattern = CDV_SAG
                end if
            end block
        case ('WFR')
            if (numTokens == 1) then
                optim%cdvWfr = .true.; return
            end if
            if (numTokens == 2) then
                select case (trim(tokens(2)))
                case ('Y', 'YES'); optim%cdvWfr = .true.;  return
                case ('N', 'NO');  optim%cdvWfr = .false.; return
                end select
            end if
            call zoa_emit("Error:  AUT: expected WFR Y|N", "red")
        case ('DMD')
            if (numTokens == 2) then
                if (trim(tokens(2)) == 'N' .or. trim(tokens(2)) == 'NO') return
            end if
            call zoa_emit("AUT: DMD (colour from D-d) is not available; every wavelength is traced", "red")
        case ('WTC')
            if (.not. num .or. v <= 0.0_real64) then
                call zoa_emit("Error:  AUT: expected WTC weight (greater than 0)", "red"); return
            end if
            if (lastMeritSet < 1 .or. lastMeritSet > nM) then
                call zoa_emit("Error:  WTC: no constraint before it", "red"); return
            end if
            if (meritInUse(lastMeritSet)%role /= ID_ROLE_CONSTRAINT .or. &
            &   meritInUse(lastMeritSet)%conType /= ID_CON_EXACT) then
                call zoa_emit("Error:  WTC applies to the preceding = constraint", "red"); return
            end if
            meritInUse(lastMeritSet)%role = ID_ROLE_OBJECTIVE
            meritInUse(lastMeritSet)%weight = v
            meritInUse(lastMeritSet)%fromWTC = .true.
        end select
    end procedure setErrorFunctionOption

    !## cmd:      INT
    !## syntax:   INT [Y|N]
    !## category: Optimization
    !## desc:     AUT: interactive optimization -- after every cycle, ask whether
    !##           to continue (No stops with the lens at that cycle's solution).
    !##           Default N.  Without a GUI the run continues (nothing to ask).
    !##
    module procedure setOptimInteractive
        use optim_types, only: optim
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 1) then
            optim%interactive = .true.
            return
        end if
        if (numTokens == 2) then
            select case (trim(tokens(2)))
            case ('Y', 'YES'); optim%interactive = .true.;  return
            case ('N', 'NO');  optim%interactive = .false.; return
            end select
        end if
        call zoa_emit('Error:  AUT: expected INT [Y|N]', "red")
    end procedure setOptimInteractive

    !## cmd:      RAY
    !## syntax:   RAY Rk Fj x y
    !## category: Optimization
    !## desc:     AUT: define user reference ray Rk (R6..R9) of field Fj at relative pupil x, y, for ray constraints (Y R6 F3 SI = 0).
    !##
    module procedure defineUserRay
        use command_utils, only: isInputNumber
        use optim_types, only: optim
        use global_widgets, only: sysConfig
        character(len=80) :: tokens(40)
        integer :: numTokens, k, r, f, ios, nNum
        real(real64) :: v(2)

        call parse(trim(iptStr), ' ', tokens, numTokens)
        r = 0; f = 0; nNum = 0
        do k = 2, numTokens
            select case (tokens(k)(1:1))
            case ('R')
                read(tokens(k)(2:), *, iostat=ios) r
                if (ios /= 0) r = 0
            case ('F')
                read(tokens(k)(2:), *, iostat=ios) f
                if (ios /= 0) f = 0
            case default
                if (isInputNumber(trim(tokens(k))) .and. nNum < 2) then
                    nNum = nNum + 1
                    v(nNum) = str2real8(trim(tokens(k)))
                else
                    nNum = 3
                end if
            end select
        end do
        if (r < 6 .or. r > 9 .or. f < 1 .or. f > min(sysConfig%numFields, size(optim%userRayDefined, 2)) &
        &   .or. nNum /= 2) then
            call zoa_emit("Error:  expected RAY Rk Fj x y  (k = 6..9, x y relative pupil)", "red")
            return
        end if
        optim%userRayPupil(:, r, f) = v
        optim%userRayDefined(r, f) = .true.
    end procedure defineUserRay

    !## cmd:      ENT
    !## syntax:   ENT [Ei] [VIG] x y | ENT [Ei..j] LIS
    !## category: Optimization
    !## desc:     AUT: define pupil point Ei (E1..E1000; without Ei the next free one) at
    !##           relative pupil x, y -- fractions of the pupil radius, or with VIG of the
    !##           vignetted pupil (VUY VLY VUX VLX).  OPD Ei Fk Wm and ABR ... Ei..j OPD
    !##           use it.  ENT LIS lists the points.
    !##
    module procedure definePupilPoint
        use command_utils, only: isInputNumber
        use optim_types, only: optim, MAX_ENT
        character(len=80) :: tokens(40)
        integer :: numTokens, k, e, e2, nNum
        real(real64) :: v(2)
        logical :: vig, lis

        call parse(trim(iptStr), ' ', tokens, numTokens)
        e = 0; e2 = 0; nNum = 0; vig = .false.; lis = .false.
        do k = 2, numTokens
            if (trim(tokens(k)) == 'VIG') then
                vig = .true.
            else if (trim(tokens(k)) == 'LIS') then
                lis = .true.
            else if (tokens(k)(1:1) == 'E' .and. len_trim(tokens(k)) > 1) then
                if (.not. parseIndexRange(trim(tokens(k)(2:)), e, e2)) then
                    call zoa_emit("Error:  ENT: bad pupil point "//trim(tokens(k)), "red"); return
                end if
            else if (isInputNumber(trim(tokens(k))) .and. nNum < 2) then
                nNum = nNum + 1
                v(nNum) = str2real8(trim(tokens(k)))
            else
                nNum = 3
            end if
        end do
        if (lis) then
            if (e == 0) then
                e = 1; e2 = MAX_ENT
            end if
            call listPupilPoints(max(1, e), min(MAX_ENT, e2))
            return
        end if
        if (e2 /= e .or. nNum /= 2) then
            call zoa_emit("Error:  expected ENT [Ei] [VIG] x y  (x, y fractions of the pupil radius)", "red")
            return
        end if
        if (e == 0) then
            do k = 1, MAX_ENT
                if (.not. optim%entDefined(k)) then
                    e = k; exit
                end if
            end do
        end if
        if (e < 1 .or. e > MAX_ENT) then
            call zoa_emit("Error:  ENT: pupil points are E1..E"//trim(int2str(MAX_ENT)), "red"); return
        end if
        optim%entPupil(:, e) = v
        optim%entVig(e) = vig
        optim%entDefined(e) = .true.
    end procedure definePupilPoint

    subroutine listPupilPoints(e1, e2)
        use optim_types, only: optim
        integer, intent(in) :: e1, e2
        integer :: k, n
        character(len=120) :: line
        n = 0
        do k = e1, e2
            if (.not. optim%entDefined(k)) cycle
            if (n == 0) call zoa_emit("  POINT         X PUPIL         Y PUPIL", "black")
            n = n + 1
            write(line, '(2X,A6,2F16.10,A)') 'E'//trim(int2str(k)), optim%entPupil(1, k), &
            &  optim%entPupil(2, k), trim(merge('  VIG', '     ', optim%entVig(k)))
            call zoa_emit(trim(line), "black")
        end do
        if (n == 0) call zoa_emit("No pupil points defined (ENT Ei x y)", "black")
    end subroutine

    ! "k" or "i..j" -> a, b (b = a for a single index)
    logical function parseIndexRange(t, a, b) result(ok)
        use command_utils, only: isInputNumber
        character(len=*), intent(in) :: t
        integer, intent(out) :: a, b
        integer :: p
        ok = .false.
        a = 0; b = 0
        p = index(t, '..')
        if (p > 0) then
            if (.not. (isInputNumber(t(1:p-1)) .and. isInputNumber(trim(t(p+2:))))) return
            a = str2int(t(1:p-1)); b = str2int(trim(t(p+2:)))
        else
            if (.not. isInputNumber(trim(t))) return
            a = str2int(trim(t)); b = a
        end if
        ok = (a >= 1 .and. b >= a)
    end function

    !## cmd:      ABR
    !## syntax:   ABR [Fi..j] Ei..j|Ri..j [Wi..j] OPD [weight [target]]
    !## category: Optimization
    !## desc:     AUT: user-defined error function terms (CODE V ERR USR) -- one OPD term
    !##           (target, default 0; weight, default 1) for every field (default all with
    !##           a weight), pupil point Ei (ENT) or reference ray Ri, and wavelength (default
    !##           all with a weight).  The terms are added to the merit list one by one, as
    !##           OPD Ei Fk Wm.  Only the OPD item is supported.
    !##
    module procedure addAberrationTerms
        use command_utils, only: isInputNumber
        use optim_types, only: optim, MAX_ENT, addMeritEntry, ID_ROLE_OBJECTIVE, nM
        use global_widgets, only: sysConfig
        character(len=80) :: tokens(40)
        integer :: numTokens, k, f1, f2, p1, p2, w1, w2, nNum, f, p, l, nBefore
        real(real64) :: nums(2), wt, tg
        character(len=1) :: pk
        logical :: haveItem

        call parse(trim(iptStr), ' ', tokens, numTokens)
        f1 = 0; f2 = 0; p1 = 0; p2 = 0; w1 = 0; w2 = 0; nNum = 0; pk = ' '
        haveItem = .false.
        do k = 2, numTokens
            select case (tokens(k)(1:1))
            case ('F', 'E', 'R', 'W')
                if (trim(tokens(k)) == 'OPD') cycle
                if (len_trim(tokens(k)) > 1 .and. index('0123456789', tokens(k)(2:2)) > 0) then
                    select case (tokens(k)(1:1))
                    case ('F'); if (.not. parseIndexRange(trim(tokens(k)(2:)), f1, f2)) goto 90
                    case ('W'); if (.not. parseIndexRange(trim(tokens(k)(2:)), w1, w2)) goto 90
                    case default
                        if (pk /= ' ') then
                            call zoa_emit("Error:  ABR: give pupil points Ei or rays Ri, not both", "red"); return
                        end if
                        pk = tokens(k)(1:1)
                        if (.not. parseIndexRange(trim(tokens(k)(2:)), p1, p2)) goto 90
                    end select
                    cycle
                end if
            end select
            if (trim(tokens(k)) == 'OPD') then
                haveItem = .true.
            else if (isInputNumber(trim(tokens(k))) .and. nNum < 2) then
                nNum = nNum + 1
                nums(nNum) = str2real8(trim(tokens(k)))
            else if (isInputNumber(trim(tokens(k)))) then
                goto 90
            else
                call zoa_emit("Error:  ABR: "//trim(tokens(k))//" is not supported (only the OPD item)", "red")
                return
            end if
        end do
        if (.not. haveItem .or. pk == ' ') goto 90
        if (f1 == 0) then
            f1 = 1; f2 = sysConfig%numFields
        end if
        if (w1 == 0) then
            w1 = 1; w2 = sysConfig%numWavelengths
        end if
        if (f2 > sysConfig%numFields) then
            call zoa_emit("Error:  ABR: fields are F1..F"//trim(int2str(sysConfig%numFields)), "red"); return
        end if
        if (w2 > sysConfig%numWavelengths) then
            call zoa_emit("Error:  ABR: wavelengths are W1..W"//trim(int2str(sysConfig%numWavelengths)), "red"); return
        end if
        if (pk == 'E') then
            if (p2 > MAX_ENT) goto 90
            do p = p1, p2
                if (.not. optim%entDefined(p)) then
                    call zoa_emit("Error:  ABR: pupil point E"//trim(int2str(p))//" is not defined (ENT)", "red")
                    return
                end if
            end do
        else if (p2 > 9) then
            call zoa_emit("Error:  ABR: reference rays are R1..R9", "red"); return
        end if
        wt = 1.0_real64; tg = 0.0_real64
        if (nNum >= 1) wt = nums(1)
        if (nNum >= 2) tg = nums(2)
        if (wt < 0.0_real64) then
            call zoa_emit("Error:  ABR: the weight must not be negative", "red"); return
        end if
        nBefore = nM
        do f = f1, f2
            ! a field or wavelength with no weight is left out when all are
            ! asked for by default
            do p = p1, p2
                do l = w1, w2
                    if (pk == 'E') then
                        call addMeritEntry('OPD', ID_ROLE_OBJECTIVE, tg, weight=wt, iF=f, iW=l, iE=p)
                    else
                        call addMeritEntry('OPD', ID_ROLE_OBJECTIVE, tg, weight=wt, iF=f, iW=l, iR=p)
                    end if
                end do
            end do
        end do
        call zoa_emit("ABR: "//trim(int2str(nM - nBefore))//" OPD terms added ("// &
        &  trim(int2str(nM))//" in the merit list)", "black")
        return
90      call zoa_emit("Error:  expected ABR [Fi..j] Ei..j|Ri..j [Wi..j] OPD [weight [target]]", "red")
    end procedure addAberrationTerms

    !## cmd:      DSP
    !## syntax:   DSP name [qualifiers]
    !## category: Optimization
    !## desc:     AUT / TAR / UPD CON: display only (CODE V) -- the operand, with its
    !##           qualifiers as in a constraint (DSP EFY S2..5, DSP Y S4 R2 F3, an @NAME),
    !##           is evaluated and listed with the constraints each cycle but is never
    !##           part of the error function or a constraint.
    !##
    module procedure displayOperand
        use optim_types, only: isNameInEvaluatorList, merit_entry, addMeritEntry, idxConUpdate
        use zoa_ui, only: ID_ROLE_DISPLAY
        implicit none
        character(len=80) :: tokens(40)
        integer :: numTokens
        type(merit_entry) :: q
        logical :: ok

        call parse(trim(iptStr), ' ', tokens, numTokens)
        ! drop DSP: the operand name is then tokens(1), as for a constraint
        tokens(1:numTokens-1) = tokens(2:numTokens)
        numTokens = numTokens - 1
        if (numTokens < 1) then
            call zoa_emit("Error:  expected DSP name [qualifiers]", "red")
            return
        end if
        if (isNameInEvaluatorList(trim(tokens(1))) <= 0) then
            call zoa_emit("Error:  DSP: "//trim(tokens(1))//" is not an optimizer operand", "red")
            return
        end if
        call takeMeritQualifiers(tokens, numTokens, q, ok)
        if (.not. ok) return
        ! CODE V's optional Yes after the name: display it (the default)
        if (numTokens == 2) then
            if (trim(tokens(2)) == 'Y' .or. trim(tokens(2)) == 'YES') numTokens = 1
        end if
        if (numTokens > 1) then
            call zoa_emit("Error:  DSP "//trim(tokens(1))//": unexpected '"//trim(tokens(2))// &
            &  "' (a displayed operand has no target or weight)", "red")
            return
        end if
        if (cmd_loop == CON_UPDATE_LOOP) then
            call addMeritEntry(trim(tokens(1)), ID_ROLE_DISPLAY, 0.0_long, idxToUpdate=idxConUpdate, &
            &  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, &
            &  mec=q%mec, hasH=q%hasH, hx=q%hx, hy=q%hy)
        else
            call addMeritEntry(trim(tokens(1)), ID_ROLE_DISPLAY, 0.0_long, &
            &  iS=q%iS, iW=q%iW, iZ=q%iZ, iS2=q%iS2, iW2=q%iW2, iF=q%iF, iR=q%iR, iE=q%iE, &
            &  mec=q%mec, hasH=q%hasH, hx=q%hx, hy=q%hy)
        end if
    end procedure displayOperand

    !## cmd:      OPDGRID
    !## syntax:   OPDGRID rings arms [SYM Y|N] [WT w]
    !## category: Optimization
    !## desc:     AUT: wavefront wizard (Zoa; like OpticStudio's optimization wizard) --
    !##           fills the merit list with OPD terms on a polar pupil grid, Gaussian
    !##           quadrature in radius (rings, 1..20) and evenly spaced arms (1..72) from
    !##           +Y, for every field and wavelength with a weight.  Points are ENT E1..En
    !##           VIG (the vignetted pupil); each term is OPD Ek Fj Wm 0 weight, the weights
    !##           (quadrature x field x wavelength weights, times w, default 1) summing to w,
    !##           so the error function is w x the mean square OPD (waves^2).  SYM Y samples
    !##           only the +X half pupil (default: Y when no X field and no tilt or
    !##           decenter).  Replaces the pupil points and the OPD Ei terms of an earlier
    !##           OPDGRID or ABR.
    !##
    module procedure opdGridWizard
        use command_utils, only: isInputNumber
        use optim_types, only: optim, MAX_ENT, MAX_MERIT, addMeritEntry, ID_ROLE_OBJECTIVE, &
        &                      nM, meritInUse, lastMeritSet
        use global_widgets, only: sysConfig
        use mod_surface, only: surf_tilt_flag, surf_decenter_flag
        use mod_lens_data_manager, only: ldm
        character(len=80) :: tokens(40)
        integer :: numTokens, k, nRing, nArm, nPts, i, j, f, l, e, nTerms, nF, nW, nKept
        real(real64) :: total, u(20), a(20), r, th, x, y, fw(25), lw(10), aw, pw(MAX_ENT)
        logical :: sym, symGiven
        real(real64), parameter :: pi = 3.14159265358979323846_real64

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens < 3) goto 90
        if (.not. (isInputNumber(trim(tokens(2))) .and. isInputNumber(trim(tokens(3))))) goto 90
        nRing = str2int(trim(tokens(2)))
        nArm = str2int(trim(tokens(3)))
        if (nRing < 1 .or. nRing > 20 .or. nArm < 1 .or. nArm > 72) then
            call zoa_emit("Error:  OPDGRID: rings 1..20, arms 1..72", "red"); return
        end if
        total = 1.0_real64
        symGiven = .false.
        k = 4
        do while (k <= numTokens)
            select case (trim(tokens(k)))
            case ('SYM')
                if (k + 1 > numTokens) goto 90
                select case (trim(tokens(k+1)))
                case ('Y', 'YES'); sym = .true.
                case ('N', 'NO');  sym = .false.
                case default; goto 90
                end select
                symGiven = .true.
                k = k + 2
            case ('WT')
                if (k + 1 > numTokens) goto 90
                if (.not. isInputNumber(trim(tokens(k+1)))) goto 90
                total = str2real8(trim(tokens(k+1)))
                if (total <= 0.0_real64) then
                    call zoa_emit("Error:  OPDGRID: WT must be greater than 0", "red"); return
                end if
                k = k + 2
            case default
                goto 90
            end select
        end do
        if (.not. symGiven) then
            ! the +-X halves of the pupil see the same wavefront when the lens
            ! is symmetric about the YZ plane
            sym = all(sysConfig%relativeFields(1, 1:sysConfig%numFields) == 0.0_real64)
            do k = 0, ldm%getLastSurf()
                if (surf_tilt_flag(k) /= 0 .or. surf_decenter_flag(k) /= 0) sym = .false.
            end do
        end if

        ! field and wavelength weights, each summing to 1
        nF = min(sysConfig%numFields, size(fw)); nW = min(sysConfig%numWavelengths, size(lw))
        fw = 0.0_real64; lw = 0.0_real64
        fw(1:nF) = max(sysConfig%fieldWeights(1:min(nF, size(sysConfig%fieldWeights))), 0.0_real64)
        if (sum(fw) <= 0.0_real64) fw(1:nF) = 1.0_real64
        fw = fw/sum(fw)
        lw(1:nW) = max(sysConfig%spectralWeights(1:nW), 0.0_real64)
        if (sum(lw) <= 0.0_real64) lw(1:nW) = 1.0_real64
        lw = lw/sum(lw)

        ! the pupil points: ring i at r = sqrt(u_i), u_i the Gauss-Legendre
        ! nodes on [0, 1] (quadrature in r^2, i.e. in area), weight a_i; arms
        ! at theta = j*360/arms from +Y towards +X, weight 1/arms (2/arms for
        ! an off-axis arm of a symmetric half pupil)
        call gaussLegendre01(nRing, u(1:nRing), a(1:nRing))
        nPts = 0
        do i = 1, nRing
            r = sqrt(u(i))
            nKept = 0
            do j = 0, nArm - 1
                th = 2.0_real64*pi*j/nArm
                x = r*sin(th); y = r*cos(th)
                if (abs(x) < 1.0e-12_real64) x = 0.0_real64
                if (abs(y) < 1.0e-12_real64) y = 0.0_real64
                aw = 1.0_real64/nArm
                if (sym) then
                    if (x < 0.0_real64) cycle
                    if (x > 0.0_real64) aw = 2.0_real64/nArm
                end if
                if (nPts >= MAX_ENT) then
                    call zoa_emit("Error:  OPDGRID: too many pupil points", "red"); return
                end if
                nPts = nPts + 1
                optim%entPupil(:, nPts) = [x, y]
                pw(nPts) = a(i)*aw
            end do
        end do
        nTerms = nPts*count(fw(1:nF) > 0.0_real64)*count(lw(1:nW) > 0.0_real64)

        ! replace an earlier grid: the OPD Ei terms and the pupil points
        j = 0
        do i = 1, nM
            if (trim(meritInUse(i)%name) == 'OPD' .and. meritInUse(i)%iE > 0) cycle
            j = j + 1
            if (j /= i) meritInUse(j) = meritInUse(i)
        end do
        if (j + nTerms > MAX_MERIT) then
            call zoa_emit("Error:  OPDGRID: "//trim(int2str(nTerms))//" terms do not fit in the merit list ("// &
            &  trim(int2str(MAX_MERIT))//"); use fewer rings or arms", "red")
            return
        end if
        nM = j
        lastMeritSet = 0
        do e = 1, MAX_ENT
            if (e <= nPts) then
                optim%entDefined(e) = .true.
                optim%entVig(e) = .true.
            else
                optim%entDefined(e) = .false.
                optim%entVig(e) = .false.
                optim%entPupil(:, e) = 0.0_real64
            end if
        end do

        do f = 1, nF
            if (fw(f) <= 0.0_real64) cycle
            do e = 1, nPts
                do l = 1, nW
                    if (lw(l) <= 0.0_real64) cycle
                    call addMeritEntry('OPD', ID_ROLE_OBJECTIVE, 0.0_real64, &
                    &  weight=total*fw(f)*lw(l)*pw(e), iF=f, iW=l, iE=e)
                end do
            end do
        end do
        call zoa_emit("OPDGRID: "//trim(int2str(nRing))//" rings x "//trim(int2str(nArm))//" arms"// &
        &  trim(merge(" (symmetric: the +X half pupil)", "                               ", sym))// &
        &  " = "//trim(int2str(nPts))//" pupil points (E1..E"//trim(int2str(nPts))//"); "// &
        &  trim(int2str(nTerms))//" OPD terms", "black")
        return
90      call zoa_emit("Error:  expected OPDGRID rings arms [SYM Y|N] [WT w]", "red")
    end procedure opdGridWizard

    ! Gauss-Legendre nodes and weights on [0, 1] (weights sum to 1).
    subroutine gaussLegendre01(n, x, w)
        integer, intent(in) :: n
        real(real64), intent(out) :: x(n), w(n)
        real(real64), parameter :: pi = 3.14159265358979323846_real64
        real(real64) :: z, z1, p1, p2, p3, pp
        integer :: i, j, it
        do i = 1, n
            z = cos(pi*(i - 0.25_real64)/(n + 0.5_real64))
            do it = 1, 100
                p1 = 1.0_real64; p2 = 0.0_real64
                do j = 1, n
                    p3 = p2; p2 = p1
                    p1 = ((2*j - 1)*z*p2 - (j - 1)*p3)/j
                end do
                pp = n*(z*p1 - p2)/(z*z - 1.0_real64)
                z1 = z
                z = z1 - p1/pp
                if (abs(z - z1) < 1.0e-15_real64) exit
            end do
            ! node on [-1,1] -> [0,1]; weight 2/((1-z^2) pp^2) -> half
            x(n + 1 - i) = 0.5_real64*(1.0_real64 + z)
            w(n + 1 - i) = 1.0_real64/((1.0_real64 - z*z)*pp*pp)
        end do
    end subroutine

    !## cmd:      VLI
    !## syntax:   VLI [IA] [Y|N]
    !## category: Optimization
    !## desc:     List the variables (free, code 0) and coupled parameters (codes 1-99) with their values.
    !##
    module procedure listVariables
        use mod_lens_data_manager, only: ldm
        use mod_surface, only: surf_asphere_coeff, surf_decenter_x, surf_decenter_y, &
            surf_decenter_z, surf_alpha, surf_beta, surf_gamma, surf_pivot_x, surf_pivot_y, &
            surf_pivot_z, surf_glass_name, surf_fict_n, surf_fict_v
        character(len=7), parameter :: names(NUM_VAR_CODES) = [character(len=7) :: &
            'CCY', 'THC', 'KC ', 'AC ', 'BC ', 'CC ', 'DC ', 'EC ', 'FC ', 'GC ', 'HC ', 'IC ', &
            'GLC', 'XDC', 'YDC', 'ZDC', 'ADC', 'BDC', 'CDC', 'XOC', 'YOC', 'ZOC', &
            'GLC IND', 'GLC DLN']
        character(len=120) :: line
        character(len=30) :: valTxt
        integer :: s, j, code, n
        real(real64) :: v

        n = 0
        do s = 0, ldm%getLastSurf()
            do j = 1, min(NUM_VAR_CODES, ubound(ldm%vars, dim=2))
                code = ldm%vars(s, j)
                if (code < 0 .or. code >= 100) cycle
                if (n == 0) call zoa_emit('   SURF  CODE   COUPLING          VALUE', "black")
                n = n + 1
                select case (j)
                case (VAR_CURV);         v = ldm%getSurfCurv(s)
                case (VAR_THI);          v = ldm%getSurfThi(s)
                case (VAR_K);            v = ldm%getConicConstant(s)
                case (VAR_A4:VAR_A20);   v = surf_asphere_coeff(s, 4 + 2*(j - VAR_A4))
                case (VAR_XDE);          v = surf_decenter_x(s)
                case (VAR_YDE);          v = surf_decenter_y(s)
                case (VAR_ZDE);          v = surf_decenter_z(s)
                case (VAR_ADE);          v = surf_alpha(s)
                case (VAR_BDE);          v = surf_beta(s)
                case (VAR_CDE);          v = surf_gamma(s)
                case (VAR_XOD);          v = surf_pivot_x(s)
                case (VAR_YOD);          v = surf_pivot_y(s)
                case (VAR_ZOD);          v = surf_pivot_z(s)
                case (VAR_GLN);          v = surf_fict_n(s)
                case (VAR_GLV);          v = surf_fict_v(s)
                case default;            v = 0.0_real64
                end select
                if (j == VAR_GLA) then
                    valTxt = trim(surf_glass_name(s))
                else
                    write(valTxt, '(ES18.10)') v
                end if
                if (code == 0) then
                    write(line, '(3X,A4,3X,A7,A10,2X,A)') ldm%getSurfName(s), names(j), 'free', trim(valTxt)
                else
                    write(line, '(3X,A4,3X,A7,A6,I3,3X,A)') ldm%getSurfName(s), names(j), 'group ', code, trim(valTxt)
                end if
                call zoa_emit(trim(line), "black")
            end do
        end do
        if (n == 0) call zoa_emit('No variables (CCY Sk 0, THC Sk 0, ... make one)', "black")
    end procedure listVariables

    !## cmd:      RMSDATA
    !## syntax:   RMSDATA WAVE|SPOT
    !## category: Plot Settings
    !## desc:     Choose the data type for the RMS-vs-field plot.
    !##
    module procedure updateRMSPlotType
        use command_utils
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: boolResult

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 2) then
            select case(cmd_loop)
            case (ID_PLOTTYPE_RMSFIELD)
                if (lowercase(tokens(2)) == 'spot') then
                    call curr_psm%updateSetting(ID_RMS_DATA_TYPE, ID_RMS_DATA_SPOT)
                end if
                if (lowercase(tokens(2)) == 'wave') then
                    call curr_psm%updateSetting(ID_RMS_DATA_TYPE, ID_RMS_DATA_WAVE)
                end if
            end select
        end if
    end procedure updateRMSPlotType

    !## cmd:      AUTUI
    !## syntax:   AUTUI
    !## category: Optimization
    !## desc:     Open the optimizer setup window (merit operands, constraints, variables).
    !##
    module procedure aut_ui
        use iso_c_binding, only: c_associated
        use optimizer_ui
        use global_widgets, only: optimizer_window, my_window
        use globals, only: HEADLESS_MODE
        if (HEADLESS_MODE) then
            call zoa_emit("AUTUI requires GUI", "red")
            return
        end if
        if (.not. c_associated(optimizer_window)) then
            call optimizer_ui_new(my_window)
        end if
    end procedure aut_ui

    !## cmd:      UPD
    !## syntax:   UPD CON
    !## category: Optimization
    !## desc:     Enter an update loop to edit a data set (e.g. UPD CON for constraints).
    !##
    module procedure updateDatabase
        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numtokens < 2) then
            call zoa_emit('Error:  Expect UPD X, where X is the type of data to update', "red")
        else
            select case(trim(tokens(2)))
            case('CON')
                cmd_loop = CON_UPDATE_LOOP
                ! No row chosen yet: without CHA n an entry is appended.
                block
                    use optim_types, only: idxConUpdate
                    idxConUpdate = 0
                end block
            end select
        end if
    end procedure updateDatabase

    !## cmd:      CHA
    !## syntax:   CHA n ; <value>
    !## category: Optimization
    !## desc:     Change entry n inside the current UPD loop.
    !##
    module procedure changeDatabase
        use optim_types
        use command_utils, only: isInputNumber
        character(len=80) :: tokens(40)
        integer :: numTokens
        logical :: boolResult

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 2 .AND. isInputNumber(trim(tokens(2)))) then
            select case(cmd_loop)
            case(CON_UPDATE_LOOP)
                idxConUpdate = str2int(trim(tokens(2)))
            case default
                call zoa_emit('CHA Error: Not in update loop', "red")
            end select
        else
            call zoa_emit('Error:  Expect CHA r, where r is a number', "red")
        end if
    end procedure changeDatabase

    !## cmd:      EVA
    !## syntax:   EVA name [qualifiers]
    !## category: Analysis
    !## desc:     Evaluate a merit operand (with its Sk/Si..j/Wm/Fk/Ri/Zn qualifiers, as in AUT)
    !##           and print its value.
    !##
    module procedure evaluateCmd
        real(kind=long) :: result
        result = evalfunc(iptStr(4:len_trim(iptStr)), .TRUE.)
    end procedure evaluateCmd

    ! A merit operand name (EFL, SPO, ...) is evaluated directly from the
    ! evaluator registry.  Anything else is run as a command and read back
    ! from the scalar data register (the ray-data commands fill it).  When
    ! neither yields a value the result is 0 and an error is reported --
    ! never an undefined value.
    module procedure evalFunc
        use data_registers, only: getData
        use optim_types, only: evaluators, isNameInEvaluatorList
        use strings, only: uppercase
        character(len=:), allocatable :: what
        integer :: idx
        logical :: ok

        what = trim(adjustl(iptStr))
        res = 0.0_long
        idx = 0
        ok = .false.
        if (present(okOut)) okOut = .false.
        ! a plain number (an expression PROCESKDP has already evaluated:
        ! EVA (EFL) arrives as EVA 50.0107...)
        block
            use command_utils, only: isInputNumber
            if (isInputNumber(what)) then
                res = str2real8(what)
                if (present(okOut)) okOut = .true.
                if (present(logResult)) then
                    if (logResult) call LogTermUser(real2str(res))
                end if
                return
            end if
        end block
        ! "NAME [qualifiers]": a merit operand with its Sk / Si..j / Wm / Fk /
        ! Ri / Zn qualifiers, as in AUT.
        if (len(what) > 0) then
            block
                character(len=80) :: tk(40)
                integer :: nt
                call parse(uppercase(what), ' ', tk, nt)
                if (nt >= 1) idx = isNameInEvaluatorList(trim(tk(1)))
                if (idx > 0) then
                    block
                        use optim_types, only: merit_entry
                        type(merit_entry) :: e, q
                        logical :: qOk
                        call takeMeritQualifiers(tk, nt, q, qOk)
                        if (.not. qOk) return
                        if (nt > 1) then
                            call zoa_emit("Error:  EVA: unexpected '"//trim(tk(2))//"'", "red")
                            return
                        end if
                        e = evaluators(idx)
                        e%iS = q%iS; e%iS2 = q%iS2; e%iW = q%iW; e%iW2 = q%iW2
                        e%iZ = q%iZ; e%iF = q%iF; e%iR = q%iR; e%iE = q%iE; e%mec = q%mec
                        e%hasH = q%hasH; e%hx = q%hx; e%hy = q%hy
                        res = e%func()
                    end block
                end if
            end block
        end if
        if (idx > 0) then
            ok = .true.
        else if (len(what) > 0) then
            call getData(what, res, ok)
        else
            ok = .false.
        end if
        if (.not. ok) then
            if (.not. present(okOut)) &
                call zoa_emit("Error:  EVA cannot evaluate '"//what//"'", "red")
            return
        end if
        if (present(okOut)) okOut = .true.
        if (present(logResult)) then
            if (logResult) then
                call LogTermUser(real2str(res))
            end if
        end if
    end procedure evalFunc

    ! List the whole merit function: objective terms and constraints, with
    ! their role.  The # is the entry's position in the unified list (the
    ! index UPD CON; CHA n edits).
    !## cmd:      LCON
    !## syntax:   LCON
    !## category: Optimization
    !## desc:     List the current merit operands and constraints.
    !##
    module procedure listConstraints
        use optim_types, only: nM, meritInUse, meritNameField
        use type_utils, only: real2str
        use kdp_utils, only: OUTKDP
        implicit none
        integer :: i
        character(len=1) :: conTypeStr
        character(len=10) :: roleStr
        character(len=12) :: weightStr
        character(len=200) :: outStr
        character(len=14) :: targStr

        if (nM == 0) then
            call OUTKDP('No merit entries (operands or constraints) defined')
            call printGeneralConstraintFooter()
            return
        end if

        call OUTKDP('  #   NAME   ROLE         TYPE        TARGET   WEIGHT')
        call OUTKDP('  -   ----   ----------   ----   -----------   ------')
        do i = 1, nM
            targStr = trim(real2str(meritInUse(i)%targ))
            if (meritInUse(i)%role == ID_ROLE_CONSTRAINT) then
                roleStr = 'Constraint'
                conTypeStr = meritInUse(i)%getConstraintTypeAsText()
                weightStr = ''
            else if (meritInUse(i)%role == ID_ROLE_DISPLAY) then
                ! DSP: shown, no target or weight (its value is in the report)
                roleStr = 'Display'
                conTypeStr = ' '
                weightStr = ''
                targStr = ''
            else
                roleStr = 'Operand'
                conTypeStr = ' '
                weightStr = trim(real2str(meritInUse(i)%weight))
            end if
            write(outStr, '(I3, 3X, A, 3X, A10, 3X, A1, 3X, A14, 3X, A)') &
            &  i, meritNameField(meritInUse(i)), roleStr, conTypeStr, &
            &  trim(targStr), trim(weightStr)
            call OUTKDP(trim(outStr))
        end do
        call printGeneralConstraintFooter()
    end procedure listConstraints

    ! One-line summary of the general-constraint settings (they apply to
    ! variable thicknesses only; see updateGeneralConstraint).
    subroutine printGeneralConstraintFooter()
        use optim_types, only: optim
        use type_utils, only: real2str
        use kdp_utils, only: OUTKDP
        implicit none

        if (.not. optim%genConOn) then
            call OUTKDP('General constraints: OFF (GENCON NO)')
            return
        end if
        call OUTKDP('General (variable thicknesses): MXT '//trim(real2str(optim%mxt))// &
        &  '  MNT '//trim(real2str(optim%mnt))//'  MNE '//trim(real2str(optim%mne))// &
        &  '  MNA '//trim(real2str(optim%mna))//'  MAE '//trim(real2str(optim%mae)))
    end subroutine

    !## cmd:      DCON
    !## syntax:   DCON n
    !## category: Optimization
    !## desc:     Delete constraint/operand number n.
    !##
    module procedure deleteConstraints
        use optim_types, only: optim
        use kdp_utils, only: OUTKDP
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens == 2 .and. trim(tokens(2)) == 'ALL') then
            call optim%removeAllConstraints()
            call OUTKDP('All constraints removed')
        else
            call OUTKDP('Usage: DCON ALL')
        end if
    end procedure deleteConstraints

    !## cmd:      SET
    !## syntax:   SET VIG|EPD|FNO|NA|NAO|APE|AAP|SAP|CAP|ABS ...
    !## category: Utilities
    !## desc:     Set data from ray tracing: SET VIG [Fk|Fi..j] the vignetting factors from
    !##           the apertures; SET EPD|FNO|NA|NAO the pupil from the apertures (the
    !##           largest axial beam they pass); SET APE|AAP|SAP [Sk|Si..j] [EDG]
    !##           [CIR|REC|ELL [oversize [rotation]]] apertures from the ray footprint on
    !##           surfaces without one (centred, decentred, Y-decentred); SET CAP clear
    !##           apertures on every surface; SET ABS Y|N bulk absorption from the glass
    !##           catalogs in the real-ray energy.
    !##
    module procedure execSET
        use mod_lens_data_manager, only: ldm
        use global_widgets, only: sysConfig
        use type_utils, only: str2real8
        use command_utils, only: isInputNumber
        use zoa_ui_callbacks, only: notify_replot
        implicit none

        character(len=80) :: tokens(40)
        integer :: numTokens, fld
        real(kind=real64) :: vuy, vly, vux, vlx

        call parse(trim(iptStr), ' ', tokens, numTokens)
        if (numTokens >= 2 .and. trim(tokens(2)) == 'CAP') then
            ! SET CAP: auto-assign clear apertures to all surfaces from real ray tracing.
            ! SETCLAP is a CMD-level command handled in CMDER, so call it directly via
            ! PROCESKDP (do NOT wrap in 'U L'). Then refresh the typed surface objects so
            ! the lens editor reflects the new ALENS clap data.
            call PROCESKDP('SETCLAP REAL')
            call ldm%load_surfaces_from_alens()
        else if (numTokens >= 2 .and. trim(tokens(2)) == 'VIG') then
            ! SET VIG [Fk|Fi..j] (CODE V): compute the vignetting factors that
            ! make each field's ray bundle consistent with the user apertures.
            if (numTokens == 2) then
                call setVignettingFromApertures(1, sysConfig%numFields)
                return
            end if
            if (.not. isInputNumber(trim(tokens(3)))) then
                block
                    integer :: f1, f2
                    if (.not. parseFieldRange(trim(tokens(3)), sysConfig%numFields, f1, f2)) then
                        call zoa_emit("Usage: SET VIG [Fk|Fi..j]  (or SET VIG <field> vuy vly vux vlx)", "red")
                        return
                    end if
                    call setVignettingFromApertures(f1, f2)
                end block
                return
            end if
            ! SET VIG <field> <vuy> <vly> <vux> <vlx>: the factors themselves
            ! (CODE V: VUY/VLY/VUX/VLX).  Missing factors default to 0.
            fld = nint(str2real8(tokens(3)))
            if (fld < 1 .or. fld > sysConfig%numFields) then
                call zoa_emit("SET VIG: field index out of range", "red")
                return
            end if
            vuy = 0.0_real64; vly = 0.0_real64; vux = 0.0_real64; vlx = 0.0_real64
            if (numTokens >= 4) vuy = str2real8(tokens(4))
            if (numTokens >= 5) vly = str2real8(tokens(5))
            if (numTokens >= 6) vux = str2real8(tokens(6))
            if (numTokens >= 7) vlx = str2real8(tokens(7))
            call sysConfig%setVignetting(fld, vuy, vly, vux, vlx)
        else if (numTokens >= 2 .and. trim(tokens(2)) == 'ABS') then
            ! SET ABS Y|N: bulk absorption (glass catalog IT data) in the
            ! real-ray energy -- spot transmission, CAPFN/PSF/MTF weights
            block
                use bulk_absorption, only: abs_set, abs_on
                if (numTokens == 2) then
                    if (abs_on) then
                        call zoa_emit("SET ABS: bulk absorption is on", "black")
                    else
                        call zoa_emit("SET ABS: bulk absorption is off", "black")
                    end if
                    return
                end if
                select case (trim(tokens(3)))
                case ('Y', 'YES'); call abs_set(.true.)
                case ('N', 'NO');  call abs_set(.false.)
                case default
                    call zoa_emit("Usage: SET ABS Y|N", "red"); return
                end select
            end block
        else if (numTokens >= 2 .and. any(trim(tokens(2)) == ['EPD', 'FNO', 'NA ', 'NAO'])) then
            ! SET EPD|FNO|NA|NAO [Y|N]: the pupil from the apertures
            if (numTokens >= 3) then
                if (tokens(3)(1:1) == 'N') return
            end if
            call setPupilFromApertures(trim(tokens(2)))
        else if (numTokens >= 2 .and. any(trim(tokens(2)) == ['APE', 'AAP', 'SAP'])) then
            call setAperturesFromRays(tokens, numTokens)
        else
            call zoa_emit("Unknown SET subcommand. Try: SET CAP, SET VIG, SET ABS, SET EPD|FNO|NAO, "// &
            &             "SET APE|AAP|SAP", "red")
        end if
    end procedure execSET

    ! SET EPD|FNO|NA|NAO (CODE V): the largest axial beam the apertures pass,
    ! as the pupil specification.  On axis a relative pupil height scales the
    ! entrance pupil linearly, so the largest relative height h that passes
    ! (in +-Y and +-X; bisection) gives EPD' = h * EPD, which is then set in
    ! the requested form.
    subroutine setPupilFromApertures(form)
        use global_widgets, only: sysConfig, curr_par_ray_trace
        use mod_lens_data_manager, only: ldm
        use mod_ray_trace_engine, only: trace_context, ray_request, ray_result, trace_ray, RAY_OK
        use mod_ray_trace_builder, only: build_trace_context
        use mod_kdp_api, only: kdp_fob
        use mod_system, only: sys_wl_ref
        use mod_surface, only: surf_thickness
        use DATLEN, only: PXTRAY
        character(len=*), intent(in) :: form
        type(trace_context) :: ctx
        real(real64) :: h, lo, hi, mid, epd0, epd1, dirY(4), dirX(4), u0, val
        integer :: d, it, iwl
        logical :: limited

        dirY = [1.0_real64, -1.0_real64, 0.0_real64, 0.0_real64]
        dirX = [0.0_real64, 0.0_real64, 1.0_real64, -1.0_real64]
        iwl = int(sys_wl_ref())
        epd0 = curr_par_ray_trace%ENPUPDIA
        if (epd0 <= 0.0_real64) then
            call zoa_emit("SET "//form//": the lens has no entrance pupil to scale", "red"); return
        end if
        ! the beam is sized by apertures: without any (or with CA NO) a ray
        ! failure elsewhere would pass for the limit
        block
            use mod_lens_data_manager, only: get_aperture_spec
            use mod_system, only: sys_ca_mode
            integer :: sk, shp
            real(real64) :: a1, a2, a3, a4, a5
            limited = .false.
            do sk = 1, ldm%getLastSurf()
                call get_aperture_spec(sk, .false., shp, a1, a2, a3, a4, a5)
                if (shp > 0) limited = .true.
            end do
            if (.not. limited .or. sys_ca_mode == 0) then
                call zoa_emit("SET "//form//": no clear aperture limits the beam (CIR Sk r on the "// &
                &             "stop, or CA YES)", "red")
                return
            end if
        end block
        call kdp_silent_begin()
        call kdp_fob(0.0_real64, 0.0_real64)
        call kdp_silent_end()
        call build_trace_context(ctx, check_apertures=.true.)
        if (.not. ctx%supported) then
            call zoa_emit("SET "//form//": the ray trace does not support this lens ("// &
            &             trim(ctx%reason)//")", "red")
            return
        end if
        if (.not. passes(0.0_real64, 0.0_real64)) then
            call zoa_emit("SET "//form//": the axial chief ray is blocked by an aperture", "red"); return
        end if
        h = huge(1.0_real64)
        limited = .false.
        do d = 1, 4
            lo = 0.0_real64; hi = 1.0_real64
            do while (passes(hi*dirY(d), hi*dirX(d)))
                lo = hi; hi = 2.0_real64*hi
                if (hi > 1024.0_real64) exit
            end do
            if (hi > 1024.0_real64) cycle
            limited = .true.
            do it = 1, 40
                mid = 0.5_real64*(lo + hi)
                if (passes(mid*dirY(d), mid*dirX(d))) then
                    lo = mid
                else
                    hi = mid
                end if
            end do
            h = min(h, lo)
        end do
        if (.not. limited) then
            call zoa_emit("SET "//form//": no aperture limits the axial beam (set CIR on the stop?)", "red")
            return
        end if
        epd1 = h*epd0
        call setEPD('EPD '//trim(real2str(epd1, 10)))
        select case (form)
        case ('EPD')
            call zoa_emit("SET EPD: EPD "//trim(real2str(epd1, 6)), "black")
        case ('FNO')
            val = curr_par_ray_trace%FNUM
            call setFNO('FNO '//trim(real2str(val, 10)))
            call zoa_emit("SET FNO: FNO "//trim(real2str(val, 6)), "black")
        case ('NAO', 'NA')
            if (form == 'NAO') then
                if (abs(surf_thickness(0)) >= 1.0e10_real64) then
                    call zoa_emit("SET NAO: the object is at infinity; the pupil is set as EPD "// &
                    &             trim(real2str(epd1, 6)), "red")
                    return
                end if
                u0 = PXTRAY(2, 0)
                val = abs(ldm%getSurfIndex(0, iwl))*sin(atan(abs(u0)))
                call setNAO('NAO '//trim(real2str(val, 10)))
                call zoa_emit("SET NAO: NAO "//trim(real2str(val, 6)), "black")
            else
                val = 0.0_real64
                if (curr_par_ray_trace%FNUM /= 0.0_real64) val = 1.0_real64/(2.0_real64*abs(curr_par_ray_trace%FNUM))
                call zoa_emit("SET NA: image NA "//trim(real2str(val, 6))//" (paraxial); Zoa has no NA "// &
                &             "pupil form, so the pupil is set as EPD "//trim(real2str(epd1, 6)), "black")
            end if
        end select
    contains
        logical function passes(py, px)
            real(real64), intent(in) :: py, px
            type(ray_request) :: req
            type(ray_result) :: res
            req%py = py; req%px = px; req%iwl = iwl; req%for_optimization = .true.
            call trace_ray(ctx, req, res)
            passes = res%status == RAY_OK
        end function
    end subroutine setPupilFromApertures

    ! SET APE|AAP|SAP [Sk|Si..j] [EDG] [L'label'] [CIR|REC|ELL [oversize [rotation]]]
    ! (CODE V): apertures on the surfaces that have none, from the ray
    ! footprint -- the rim of every field's vignetted pupil (72 points), all
    ! wavelengths, apertures ignored.  APE: a centred circle through the
    ! farthest ray.  AAP: decentred to the footprint centre, a circle, or a
    ! rectangle when the footprint's aspect ratio is under 0.75 (or as asked),
    ! rotated by `rotation`.  SAP: like AAP decentred in Y only (X symmetric).
    ! EDG makes edge apertures (circular) instead of clear apertures.
    subroutine setAperturesFromRays(tokens, numTokens)
        use global_widgets, only: sysConfig
        use mod_lens_data_manager, only: ldm, get_aperture_spec
        use mod_ray_trace_engine, only: trace_context, ray_request, ray_result, trace_ray, RAY_OK
        use mod_ray_trace_builder, only: build_trace_context
        use mod_kdp_api, only: kdp_fob
        use zoa_ui_callbacks, only: notify_replot
        use command_utils, only: isInputNumber
        character(len=80), intent(in) :: tokens(:)
        integer, intent(in) :: numTokens
        integer, parameter :: NRIM = 72
        character(len=3) :: mode, shp
        logical :: edg, haveS, shpGiven
        integer :: k, s0, s1, sk, img, f, l, t, np, shape, nNum
        real(real64) :: over, rot, nums(2), vig(4), th, py, px, cx, cy, hx, hy, r, sc, c, sn
        real(real64) :: ys, xs, yd, xd, tilt
        real(real64), allocatable :: px_(:,:), py_(:,:)
        integer, allocatable :: cnt(:)
        type(trace_context) :: ctx
        type(ray_request) :: req
        type(ray_result) :: res

        mode = tokens(2)(1:3)
        edg = .false.; haveS = .false.; shp = ''; nNum = 0; shpGiven = .false.
        img = ldm%getLastSurf()
        s0 = 1; s1 = img - 1
        do k = 3, numTokens
            select case (trim(tokens(k)))
            case ('EDG'); edg = .true.
            case ('CIR', 'REC', 'ELL'); shp = tokens(k)(1:3); shpGiven = .true.
            case default
                if (tokens(k)(1:2) == "L'" .or. tokens(k)(1:2) == 'L"') cycle
                if (isInputNumber(trim(tokens(k))) .and. nNum < 2) then
                    nNum = nNum + 1; nums(nNum) = str2real8(trim(tokens(k)))
                else if (.not. haveS .and. tokens(k)(1:1) == 'S') then
                    if (.not. parseSurfaceSpec(trim(tokens(k)), s0, s1)) return
                    haveS = .true.
                else
                    call zoa_emit("Error:  expected SET "//mode//" [Sk|Si..j] [EDG] [CIR|REC|ELL "// &
                    &             "[oversize [rotation]]]", "red")
                    return
                end if
            end select
        end do
        if (mode == 'APE' .and. (len_trim(shp) > 0 .or. nNum > 0 .or. edg)) then
            call zoa_emit("Error:  SET APE takes only [Sk|Si..j]", "red"); return
        end if
        over = 0.0_real64; rot = 0.0_real64
        if (nNum >= 1) over = nums(1)
        if (nNum >= 2) rot = nums(2)
        if (mode == 'SAP' .and. nNum >= 2) then
            call zoa_emit("Error:  SET SAP takes no rotation", "red"); return
        end if
        if (edg .and. (shp == 'REC' .or. shp == 'ELL')) then
            call zoa_emit("SET "//mode//": edge apertures are circular here; making circles", "red")
            shp = 'CIR'
        end if
        s0 = max(s0, 1); s1 = min(s1, img)

        ! the footprint, in each surface's local coordinates
        allocate(px_(sysConfig%numFields*sysConfig%numWavelengths*NRIM, s0:s1), &
        &        py_(sysConfig%numFields*sysConfig%numWavelengths*NRIM, s0:s1), cnt(s0:s1))
        cnt = 0
        do f = 1, sysConfig%numFields
            call kdp_silent_begin()
            call kdp_fob(sysConfig%relativeFields(2,f), sysConfig%relativeFields(1,f))
            call kdp_silent_end()
            call build_trace_context(ctx, check_apertures=.false.)
            if (.not. ctx%supported) cycle
            vig = sysConfig%getVignetting(f)
            do l = 1, sysConfig%numWavelengths
                do t = 1, NRIM
                    th = 2.0_real64*acos(-1.0_real64)*(t - 1)/NRIM
                    py = sin(th)*merge(1.0_real64 - vig(1), 1.0_real64 - vig(2), sin(th) >= 0.0_real64)
                    px = cos(th)*merge(1.0_real64 - vig(3), 1.0_real64 - vig(4), cos(th) >= 0.0_real64)
                    req%py = py; req%px = px; req%iwl = l; req%for_optimization = .true.
                    call trace_ray(ctx, req, res)
                    if (res%status /= RAY_OK) cycle
                    do sk = s0, s1
                        cnt(sk) = cnt(sk) + 1
                        px_(cnt(sk), sk) = res%rr(1, sk)
                        py_(cnt(sk), sk) = res%rr(2, sk)
                    end do
                end do
            end do
        end do

        do sk = s0, s1
            np = cnt(sk)
            if (np == 0) cycle
            ! only surfaces without one
            if (edg) then
                if (ldm%getEdgeSemiAperture(sk) /= 0.0_real64) cycle
            else
                call get_aperture_spec(sk, .false., shape, ys, xs, yd, xd, tilt)
                if (shape /= 0) cycle
            end if
            if (mode == 'APE') then
                r = maxval(sqrt(px_(1:np, sk)**2 + py_(1:np, sk)**2))
                call put('CIR', r, 0.0_real64, 0.0_real64, 0.0_real64, 0.0_real64)
                cycle
            end if
            ! AAP/SAP: centre and half-widths, in the aperture's rotated frame
            c = cos(rot*acos(-1.0_real64)/180.0_real64); sn = sin(rot*acos(-1.0_real64)/180.0_real64)
            cx = 0.5_real64*(maxval(px_(1:np, sk)) + minval(px_(1:np, sk)))
            cy = 0.5_real64*(maxval(py_(1:np, sk)) + minval(py_(1:np, sk)))
            if (mode == 'SAP') cx = 0.0_real64
            hx = maxval(abs( c*(px_(1:np, sk) - cx) + sn*(py_(1:np, sk) - cy)))
            hy = maxval(abs(-sn*(px_(1:np, sk) - cx) + c*(py_(1:np, sk) - cy)))
            select case (shp)
            case ('CIR')
            case ('REC', 'ELL')
            case default
                shp = 'CIR'
                if (min(hx, hy) < 0.75_real64*max(hx, hy)) shp = 'REC'
            end select
            select case (shp)
            case ('CIR')
                r = maxval(sqrt((px_(1:np, sk) - cx)**2 + (py_(1:np, sk) - cy)**2))
                call put('CIR', r + over, r + over, cx, cy, 0.0_real64)
            case ('REC')
                call put('REC', hy + over, hx + over, cx, cy, rot)
            case ('ELL')
                ! scaled so the ellipse holds every footprint point
                sc = sqrt(maxval(((c*(px_(1:np, sk) - cx) + sn*(py_(1:np, sk) - cy))/max(hx, 1.0e-12_real64))**2 + &
                &                ((-sn*(px_(1:np, sk) - cx) + c*(py_(1:np, sk) - cy))/max(hy, 1.0e-12_real64))**2))
                call put('ELL', hy*sc + over, hx*sc + over, cx, cy, rot)
            end select
            ! shp stays as asked; reset the automatic choice per surface
            if (.not. shpGiven) shp = ''
        end do
        call notify_replot()

    contains

        ! the commands a user would type
        subroutine put(kind, a, b, dx, dy, ro)
            character(len=*), intent(in) :: kind
            real(real64), intent(in) :: a, b, dx, dy, ro
            character(len=8) :: sTxt
            sTxt = 'S'//trim(int2str(sk))
            if (edg) then
                call execCIR('CIR '//trim(sTxt)//' EDG '//trim(real2str(a, 8)))
                return
            end if
            select case (kind)
            case ('CIR'); call execCIR('CIR '//trim(sTxt)//' '//trim(real2str(a, 8)))
            case ('REC')
                call setApertureValue('REX '//trim(sTxt)//' '//trim(real2str(b, 8)))
                call setApertureValue('REY '//trim(sTxt)//' '//trim(real2str(a, 8)))
            case ('ELL')
                call setApertureValue('ELX '//trim(sTxt)//' '//trim(real2str(b, 8)))
                call setApertureValue('ELY '//trim(sTxt)//' '//trim(real2str(a, 8)))
            end select
            if (abs(dx) > 1.0e-9_real64) call setApertureValue('ADX '//trim(sTxt)//' '//trim(real2str(dx, 8)))
            if (abs(dy) > 1.0e-9_real64) call setApertureValue('ADY '//trim(sTxt)//' '//trim(real2str(dy, 8)))
            if (ro /= 0.0_real64) call setApertureValue('ARO '//trim(sTxt)//' '//trim(real2str(ro, 8)))
        end subroutine put

    end subroutine setAperturesFromRays

        ! Fk, Fi..j, FA (all), FL (last) -> f1..f2 within 1..nf
        logical function parseFieldRange(tok, nf, f1, f2) result(ok)
            character(len=*), intent(in) :: tok
            integer, intent(in) :: nf
            integer, intent(out) :: f1, f2
            integer :: d, ios
            ok = .false.
            f1 = 0; f2 = 0
            if (len(tok) < 2 .or. tok(1:1) /= 'F') return
            if (tok == 'FA') then
                f1 = 1; f2 = nf; ok = .true.; return
            end if
            d = index(tok, '..')
            if (d > 0) then
                f1 = fieldNum(tok(2:d-1)); f2 = fieldNum(tok(d+2:))
            else
                f1 = fieldNum(tok(2:)); f2 = f1
            end if
            ok = f1 >= 1 .and. f2 >= f1 .and. f2 <= nf
        contains
            integer function fieldNum(t)
                character(len=*), intent(in) :: t
                fieldNum = 0
                if (t == 'L') then
                    fieldNum = nf
                else
                    read(t, *, iostat=ios) fieldNum
                    if (ios /= 0) fieldNum = 0
                end if
            end function
        end function

        ! For each field: the largest fraction of each pupil edge (+Y, -Y,
        ! +X, -X) whose real ray, at the reference wavelength, gets past every
        ! clear aperture and obscuration; the vignetting factor is 1 minus it
        ! (bisection to 1e-5 of the pupil radius).
        subroutine setVignettingFromApertures(f1, f2)
            use mod_ray_trace_engine, only: trace_context, ray_request, ray_result, trace_ray, RAY_OK
            use mod_ray_trace_builder, only: build_trace_context
            use mod_system, only: sys_wl_ref
            use type_utils, only: int2str, real2str
            use global_widgets, only: sysConfig
            use mod_kdp_api, only: kdp_fob
            use zoa_ui_callbacks, only: notify_replot, notify_refresh_sysconfig
            integer, intent(in) :: f1, f2
            real(real64), parameter :: dirY(4) = [1d0, -1d0, 0d0, 0d0], dirX(4) = [0d0, 0d0, 1d0, -1d0]
            type(trace_context) :: ctx
            real(real64) :: v(4), lo, hi, mid
            integer :: f, d, it, iwl
            character(len=200) :: msg

            iwl = int(sys_wl_ref())
            do f = f1, f2
                ! the field's chief ray at nominal vignetting (it sets the aim)
                call sysConfig%setVignetting(f, 0d0, 0d0, 0d0, 0d0)
                call kdp_silent_begin()
                call kdp_fob(sysConfig%relativeFields(2,f), sysConfig%relativeFields(1,f))
                call kdp_silent_end()
                call build_trace_context(ctx, check_apertures=.true.)
                if (.not. ctx%supported) then
                    call zoa_emit("SET VIG: the ray trace does not support this lens ("// &
                    &             trim(ctx%reason)//"); field "//trim(int2str(f))//" left unvignetted", "red")
                    cycle
                end if
                if (.not. passes(0d0, 0d0)) then
                    call zoa_emit("SET VIG: the chief ray of field "//trim(int2str(f))// &
                    &             " is blocked by an aperture; field left unvignetted", "red")
                    cycle
                end if
                do d = 1, 4
                    if (passes(dirY(d), dirX(d))) then
                        v(d) = 0d0
                        cycle
                    end if
                    lo = 0d0; hi = 1d0
                    do it = 1, 17
                        mid = 0.5d0*(lo + hi)
                        if (passes(mid*dirY(d), mid*dirX(d))) then
                            lo = mid
                        else
                            hi = mid
                        end if
                    end do
                    v(d) = 1d0 - lo
                end do
                call sysConfig%setVignetting(f, v(1), v(2), v(3), v(4))
                write(msg, '(A,I0,A,4F9.5)') 'SET VIG: field ', f, '  VUY VLY VUX VLX =', v
                call zoa_emit(trim(msg), "black")
            end do
            call notify_replot()
            call notify_refresh_sysconfig()
        contains
            logical function passes(py, px)
                real(real64), intent(in) :: py, px
                type(ray_request) :: req
                type(ray_result) :: res
                req%py = py; req%px = px; req%iwl = iwl; req%weight = 1d0
                req%for_optimization = .true.
                call trace_ray(ctx, req, res)
                passes = res%status == RAY_OK
            end function
        end subroutine


end submodule mod_codev_editops
