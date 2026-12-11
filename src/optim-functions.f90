module optim_functions
    use GLOBALS, only: long
    use zoa_output, only: zoa_emit
    use type_utils
    use zoa_ui
    use global_widgets, only: ioConfig    
   use iso_fortran_env, only: real64
    implicit none

    ! The error function this run uses (ERR, resolved at GO) and, for ERR
    ! CON, the starting variables (the objective is the change from them).
    integer :: runErrMode = 0
    real(long), allocatable :: xStart(:)

contains

subroutine aut_go()
    use kdp_utils, only: OUTKDP
    use DATLEN, only: PFAC
    use DATMAI
    use optim_types
    use slsqp_module
    use slsqp_kinds

    real(kind=long) :: fmtOld, fmtTst, fmtLow, m, iDamp, fmtDamp
    integer, parameter :: maxIter = 500
    real(kind=long), dimension(maxIter) :: fmtArr
    logical :: autConverge
    integer :: i, endCode
    integer :: meq               !! number of equality constraints

    type(slsqp_solver)    :: solver      !! instantiate an slsqp solver
    integer                         :: max_iter               !! maximum number of cycles (MXC)
    real(long),dimension(nV) :: xl 
    real(long),dimension(nV) :: xu 
    real(long),dimension(nV,3) :: VARDATA
 
    !real(long),parameter              :: acc = 1.0e-2_long          !! tolerance
    real(long)              :: acc           !! tolerance
    real(long),parameter              :: gradient_delta = 1.0e-4_wp 
    integer,parameter               :: linesearch_mode = 1      !! use inexact linesearch.
    ! Central differences: the backward differences used before had a
    ! first-order error that stalled constrained runs a few thousandths
    ! from their targets (e.g. EFL = 50 with a spot-size objective).
    integer, parameter :: gradient_mode = 3
    real(long),dimension(nV) :: x           !! optimization variable vector
    integer               :: istat       !! for solver status check
    logical               :: status_ok   !! for initialization status check
    integer               :: iterations  !! number of iterations by the solver

    !integer, parameter :: nV = 1000
    !real(kind=long), dimension(nV) :: oldVars


    ! No variables -> nothing to optimize.  Bail out with a clear message
    ! instead of handing the solver an empty variable vector (slsqp init
    ! fails and the old code hit an ERROR STOP, killing the whole program).
    ! The count comes from the variable flags as they are now (the lens
    ! editor or CLI may have removed one since the last run).
    call recountOptimVars()
    if (nV < 1) then
        call zoa_emit("AUT: no variables are defined; nothing to optimize.", "red")
        call zoa_emit("Set at least one variable first (e.g. CCY S2 0, THC S3 0, "// &
        &  "KC S2 0), or use the lens editor's Set Variable menu.", "red")
        return
    end if

    ! Default merit: whenever the user defined no OBJECTIVE term, minimize
    ! spot size.  This also covers constraints-only setups ("AUT; EFL = 50;
    ! GO"): with a constant f = 0 the solver's |df| stopping test fired on
    ! the first iteration and the run ended before the constraints were even
    ! satisfied -- the user expectation is "minimize spot subject to the
    ! constraints".
    ! The error function (CODE V ERR).  Without an ERR command: the user's
    ! objective terms when there are any (Zoa's NAME targ weight lines),
    ! otherwise the CODE V error function CDV.  CDV / BTH add the CDV term
    ! when it is missing; ERR CON minimizes the change of the variables
    ! subject to the constraints (a constant objective would end the run
    ! before the constraints were met).
    runErrMode = optim%errMode
    if (runErrMode == ERR_AUTO) then
        runErrMode = ERR_USR
        if (numUserObjectives() == 0) runErrMode = ERR_CDV
    end if
    if (runErrMode == ERR_CDV .or. runErrMode == ERR_BTH) then
        if (.not. hasObjective('CDV')) then
            if (optim%errMode == ERR_AUTO) call zoa_emit( &
            &   "AUT: no operand defined; using the CODE V error function (CDV)", "black")
            call addMeritEntry('CDV', ID_ROLE_OBJECTIVE, 0.0_long)
        end if
    end if
    if (runErrMode == ERR_USR .and. numUserObjectives() == 0) then
        call zoa_emit("AUT: ERR USR but no objective terms are defined; using ERR CON", "red")
        runErrMode = ERR_CON
    end if


    ! This is the improvement factor during optimization
    acc = optim%imp
    conScale = max(1.0_long, acc/CON_TOL)
    ! Eventually add more vars to this.  For now use this interface to evaluate

    ! Move these to a type?  eg optimizer%getLowerBounds  Some type that does gathering.
    !xl = getLowerBounds()  !! lower bounds
    !x =  VARDATA(1:nV,1)
    VARDATA = optim%gatherVariableData()
    xl = VARDATA(1:nV,2)  !! lower bounds
    xu = VARDATA(1:nV,3)  !! upper bounds
    x =  VARDATA(1:nV,1)
    !x = [0.0_long, 0.00833_long, -0.02899_long] ! initial guess

    ! The reference rays for this run: the edge thicknesses (MNE/MAE, ET)
    ! are taken along them, at the heights traced here (held for the run;
    ! the sags follow the lens).
    block
        use mod_reference_rays, only: refRays
        use mod_edge_thickness, only: et_hold_rays
        call refRays%populate()
        et_hold_rays = .true.
    end block

    ! Expand the general constraints (MXT/MNT/MNE/MNA/MAE) over the variable
    ! thicknesses: center limits become slsqp variable bounds; edge limits
    ! become internal inequality constraints (genConstraints).
    call expandGeneralConstraints(x, xl, xu)

    ! Variable scaling: the solver works on x/s with s ~ each variable's own
    ! magnitude, so its finite-difference step (gradient_delta) and line
    ! search act relative to the variable.  Unscaled, a 1e-4 step was 4% of
    ! a typical curvature (0.003) yet negligible for a thickness, and the
    ! curvature derivatives were too poor to satisfy tight constraints.
    ! updateLensDuringOptimization applies x*s to the lens.
    call setVariableScales(x)
    x  = x/varScale
    xStart = x
    where (abs(xl) < 1.0e30_long) xl = xl/varScale
    where (abs(xu) < 1.0e30_long) xu = xu/varScale

    meq = getNumberofEqualityConstraints()
    max_iter = optim%mxc

    ! NOTE: an earlier version passed toldf=0.05 ("to limit search steps") --
    ! that stopped every run after one iteration once the frozen-typed-store
    ! bug was fixed (per-iteration |df| is naturally small), so it is gone.
    call solver%initialize(nV,numConstraints()+nGen,meq,max_iter,acc,optimizerFunc,dummy_grad,&
                           xl,xu,linesearch_mode=linesearch_mode,status_ok=status_ok,&
                           report=report_iteration,&
                           alphamin=0.1_long, alphamax=1.0_long, &
                           gradient_mode=gradient_mode, gradient_delta=gradient_delta, &
                           iprint=0)   ! (the result is reported below)

    if (status_ok) then
        ! Don't allow commands called during optimization to pollute output log

        call ioConfig%setTextView(ID_TERMINAL_KDPDUMP)
        block
            character(len=:), allocatable :: status_message
            optim%userStopped = .false.
            call solver%optimize(x,istat,iterations,status_message)
            ! MNC: a run that stopped before the minimum number of cycles
            ! is continued from where it stopped (at most MNC restarts).
            block
                integer :: total, more, restarts
                total = iterations
                restarts = 0
                do while (total < optim%mnc .and. total < optim%mxc .and. restarts < optim%mnc &
                &         .and. .not. optim%userStopped)
                    call solver%optimize(x,istat,more,status_message)
                    total = total + more
                    restarts = restarts + 1
                end do
                iterations = total
            end block
            ! Apply the RETURNED solution to the lens: the last merit
            ! evaluation inside the solver is typically a gradient-probe or
            ! line-search point, not the solution, so without this the lens
            ! was left at an arbitrary nearby state.
            call updateLensDuringOptimization(x)
            ! Restore the terminal EXPLICITLY: ioConfig's set/restore is a
            ! single-slot save (prev := current), and both report_iteration's
            ! per-cycle redirects and PROCESSILENT leave prev == KDPDUMP, so
            ! restoreTextView() here stranded the terminal on the hidden dump
            ! view (the user needed the TERM backdoor to get output back).
            call ioConfig%setTextView(ID_TERMINAL_DEFAULT)
            ! Report the solver's exit status to the user -- "silently
            ! stopped" is indistinguishable from "converged" otherwise.
            call zoa_emit("AUT: done after "//trim(int2str(iterations))// &
            &  " iterations, status: "//trim(status_message), "black")
        end block
        block
            use mod_edge_thickness, only: et_hold_rays
            et_hold_rays = .false.
        end block
    else
        ! Never ERROR STOP from a user command -- that terminates the whole
        ! program.  Report and return; the lens is untouched.
        call zoa_emit("AUT: optimizer initialization failed (slsqp); "// &
        &  "check variables and constraints.", "red")
        block
            use mod_edge_thickness, only: et_hold_rays
            et_hold_rays = .false.
        end block
    end if


end subroutine

! Expand the general-constraint settings over the variable thicknesses.
! For each THC variable at surface k:
!   glass gap: bounds [MNT, MXT] on the variable, plus edge >= MNE
!   air gap:   lower bound MNA, plus edge >= MAE
! The edge is CODE V's "worst case along the reference rays": the heights at
! which each reference ray (R1..R5, every field) crosses the two surfaces are
! captured here (rays traced once, at the start of the run) and the edge is
! the smallest thi - sag_k(rA) + sag_k+1(rB) over them, with live sags.  When
! no ray crosses both surfaces, the height falls back to the larger of the
! two surfaces' semi-diameters (the previous rule).  MNE-beats-MXT rule
! (CODE V): if even at MXT the edge cannot reach MNE (using start-of-run
! sags), raise that variable's upper bound and warn -- approximate when
! curvatures are also variables.  A start value outside its bounds is clamped
! (the constraint takes effect immediately) with a warning.
subroutine expandGeneralConstraints(x, xl, xu)
    use optim_types
    use mod_lens_data_manager, only: ldm
    use global_widgets, only: curr_lens_data
    use kdp_data_types, only: check_clear_apertures
    use type_utils, only: int2str, real2str
    use mod_edge_thickness, only: gap_ray_heights
    implicit none

    real(long), dimension(:), intent(inout) :: x, xl, xu
    integer :: i, k
    real(long) :: rho, dSag, xuNeeded
    logical :: isGlass

    nGen = 0

    ! GENCON NO: the user turned the general constraints off.
    if (.not. optim%genConOn) return

    ! Nothing to do without a thickness variable -- in particular, skip the
    ! aperture ray trace below (it can spam ray-failure messages on systems
    ! whose optimization has nothing to do with thicknesses).
    if (.not. any(VARS(1:nV,2) == VAR_THI)) return

    ! Fresh typed store + auto apertures for the evaluation heights (the
    ! reference rays were traced for this run by aut_go).
    call ldm%load_surfaces_from_alens()
    call check_clear_apertures(curr_lens_data, ldm%surfaces)

    do i = 1, nV
        if (VARS(i,2) /= VAR_THI) cycle
        k = VARS(i,1)
        if (k < 1 .or. k+1 > ldm%getLastSurf()) cycle
        ! CODE V: a CT or ET constraint (or IMD) on a surface removes the
        ! action of MXT, MNT, MNA, MNE and MAE on that surface
        if (hasSpecificThicknessConstraint(k)) cycle
        isGlass = ldm%isGlassSurf(k)

        if (isGlass) then
            xl(i) = optim%mnt
            xu(i) = optim%mxt
        else
            xl(i) = optim%mna
        end if

        ! Edge constraint for this gap.
        rho = max(ldm%getEvalSemiDia(k), ldm%getEvalSemiDia(k+1))
        nGen = nGen + 1
        genConstraints(nGen)%surf  = k
        genConstraints(nGen)%rho   = rho
        call gap_ray_heights(k, genConstraints(nGen)%rA, genConstraints(nGen)%rB, &
        &                    genConstraints(nGen)%nR)
        ! CODE V applies one limit per thickness, by shape: a gap that is
        ! thinnest on the axis (a negative element, a convex air space) is
        ! held by MNT / MNA alone; MNE / MAE apply where it is thinnest at
        ! the edge.  Decided from the start-of-run shape.
        if (genEdge(nGen) >= ldm%getSurfThi(k)) then
            nGen = nGen - 1
        else
        if (isGlass) then
            genConstraints(nGen)%name  = 'MNE'
            genConstraints(nGen)%limit = optim%mne
        else
            genConstraints(nGen)%name  = 'MAE'
            genConstraints(nGen)%limit = optim%mae
        end if

        ! MNE-beats-MXT: dSag = edge - center (fixed by the start-of-run
        ! sags at this rho).  If MXT + dSag < MNE the two conflict; relax MXT
        ! for this variable so MNE can be satisfied.
        if (isGlass) then
            dSag = genEdge(nGen) - ldm%getSurfThi(k)
            xuNeeded = optim%mne - dSag
            if (xu(i) < xuNeeded) then
                call zoa_emit("AUT: MXT relaxed to "//trim(real2str(xuNeeded))// &
                &  " on S"//trim(int2str(k))//" so MNE can be satisfied", "black")
                xu(i) = xuNeeded
            end if
        end if
        end if   ! edge limit applies

        ! Clamp the start value into its bounds (constraint applies now).
        if (x(i) < xl(i)) then
            call zoa_emit("AUT: variable thickness S"//trim(int2str(k))// &
            &  " raised to its lower limit "//trim(real2str(xl(i))), "black")
            x(i) = xl(i)
        else if (x(i) > xu(i)) then
            call zoa_emit("AUT: variable thickness S"//trim(int2str(k))// &
            &  " reduced to its upper limit "//trim(real2str(xu(i))), "black")
            x(i) = xu(i)
        end if
    end do

end subroutine

! A user CT Sk / ET Sk constraint on surface k, or IMD when k is the last
! gap before the image (the general constraints then leave k alone).
logical function hasSpecificThicknessConstraint(k) result(has)
    use optim_types, only: nM, meritInUse
    use mod_lens_data_manager, only: ldm
    integer, intent(in) :: k
    integer :: j
    has = .false.
    do j = 1, nM
        select case (trim(meritInUse(j)%name))
        case ('CT', 'ET')
            if (meritInUse(j)%iS == k) has = .true.
        case ('IMD')
            if (k == ldm%getLastSurf() - 1) has = .true.
        end select
        if (has) return
    end do
end function

! The edge of general constraint i for the current lens: the worst case
! along its reference-ray heights, else at its fallback height.
real(long) function genEdge(i) result(edge)
    use optim_types, only: genConstraints
    use mod_lens_data_manager, only: ldm
    use mod_edge_thickness, only: edge_at_heights
    integer, intent(in) :: i
    associate (g => genConstraints(i))
        if (g%nR > 0) then
            edge = edge_at_heights(g%surf, g%rA, g%rB, g%nR)
        else
            edge = ldm%edge_thickness(g%surf, g%rho)
        end if
    end associate
end function

! To not change solver interface, using info from optim_types directly
! It makes this code harder to read, but for now seems better than alternative
subroutine optimizerFunc(me, x,f,c)
    use optim_types
    use slsqp_module
    use mod_lens_data_manager, only: ldm
   use iso_fortran_env, only: real64
    implicit none

    class(slsqp_solver),intent(inout) :: me
    real(long),dimension(:),intent(in)  :: x   !! optimization variable vector
    real(long),intent(out)              :: f   !! value of the objective function
    real(long),dimension(:),intent(out) :: c   !! the constraint vector `dimension(m)`,

    integer :: i, ieq, ineq
    real(long), dimension(nM) :: ceq, cneq
    real(long) :: val

    call updateLensDuringOptimization(x)

    ! Objective: weighted residuals over the objective-role merit entries.
    !     f = sum  weight * (value - target)**2
    ! With the default entry (SPO, targ 0, weight 1) this minimizes SPO**2;
    ! a soft target like "EFL 50 0.5" pulls EFL toward 50 with weight 0.5,
    ! trading against the other objective terms (unlike a hard constraint,
    ! which must hold exactly / one-sidedly at the solution).
    f = 0
    do i=1,nM
        if (meritInUse(i)%role /= ID_ROLE_OBJECTIVE) cycle
        ! ERR: CDV uses only the CODE V error function, USR only the user's
        ! terms, CON none of them
        select case (runErrMode)
        case (ERR_CDV)
            if (trim(meritInUse(i)%name) /= 'CDV' .and. .not. meritInUse(i)%fromWTC) cycle
        case (ERR_USR)
            if (trim(meritInUse(i)%name) == 'CDV') cycle
        case (ERR_CON); cycle
        end select
        val = meritInUse(i)%func()
        meritInUse(i)%val = val
        f = f + meritInUse(i)%weight * (val - meritInUse(i)%targ)**2
    end do
    if (runErrMode == ERR_CON .and. allocated(xStart)) then
        if (size(xStart) == size(x)) f = sum((x - xStart)**2)
    end if

    ! Constraints: slsqp requires equality constraints first, then
    ! inequalities in the c(x) >= 0 convention.
    ieq  = 0
    ineq = 0
    do i=1,nM
        if (meritInUse(i)%role /= ID_ROLE_CONSTRAINT) cycle
        val = meritInUse(i)%func()
        meritInUse(i)%val = val
        select case (meritInUse(i)%conType)
        case (ID_CON_EXACT)
            ieq = ieq + 1
            ceq(ieq) = val - meritInUse(i)%targ
        case(ID_CON_GREATER_THAN)
            ineq = ineq + 1
            cneq(ineq) = val - meritInUse(i)%targ
        case(ID_CON_LESS_THAN)
            ineq = ineq + 1
            cneq(ineq) = -1*(val - meritInUse(i)%targ)
        end select
    end do

    c(1:ieq) = conScale*ceq(1:ieq)
    if (ineq.ne.0) c(ieq+1:ineq+ieq) = conScale*cneq(1:ineq)

    ! Internal edge-thickness constraints from the general-constraint
    ! expansion (all inequalities: edge - limit >= 0), appended after the
    ! user constraints.  refresh_typed_surf_geom brings the two surfaces'
    ! cv/thickness/conic current with the just-applied variables (the
    ! same-topology LNSEOS path deliberately does not rebuild the store).
    ! NOTE: asphere COEFFICIENT variables are not re-synced here, so an edge
    ! constraint on a gap whose asphere terms are being varied uses the
    ! start-of-run polynomial -- acceptable v1 approximation.
    block
        integer :: k
        do i = 1, nGen
            k = genConstraints(i)%surf
            call ldm%refresh_typed_surf_geom(k)
            call ldm%refresh_typed_surf_geom(k+1)
            val = genEdge(i)
            genConstraints(i)%val = val
            c(ieq+ineq+i) = conScale*(val - genConstraints(i)%limit)
        end do
    end block


end subroutine

subroutine report_iteration(me,iter,x,f,c)
    use slsqp_module
    use slsqp_kinds
    use kdp_utils, only: OUTKDP
    use optim_types

    !! report an iteration (print to the console).

    use, intrinsic :: iso_fortran_env, only: output_unit

   use iso_fortran_env, only: real64
    implicit none

    class(slsqp_solver),intent(inout) :: me
    integer,intent(in)                :: iter
    real(long),dimension(:),intent(in)  :: x
    real(long),intent(in)               :: f
    real(long),dimension(:),intent(in)  :: c
    character(len=1024) :: output_line
    integer :: i

    !write a header:
    call ioConfig%setTextView(ID_TERMINAL_DEFAULT)
    call OUTKDP("                                                          l")! Blank line 
    call OUTKDP("CYCLE NUMBER "//int2str(iter))
    call OUTKDP("   ERROR FUNCTION = "//real2str(f))
    call PROCESKDP("SUR SA")
    call OUTKDP("                                                          l")! Blank line 
     
    ! Per-cycle merit table: every entry (objective terms AND constraints)
    ! with its role.  Constraint values are reconstructed from the c(:) vector
    ! the solver reports at this iterate, using the eq-first packing order and
    ! the sign convention (fixes the historical row/packing mispairing, which
    ! also mis-signed '<' constraints).  Objective values use the entry's last
    ! evaluation (the scalar f is printed above).
    if (nM > 0) then
        call OUTKDP("Name  Role        Typ  Target              Value               diff")
        block
            integer :: meq_r, jeq, jineq, idx
            character(len=10) :: roleTxt
            character(len=1)  :: typTxt
            real(long) :: val

            meq_r = getNumberofEqualityConstraints()
            jeq   = 0
            jineq = 0
            do i=1,nM
                if (meritInUse(i)%role == ID_ROLE_CONSTRAINT) then
                    roleTxt = 'Constraint'
                    typTxt  = meritInUse(i)%getConstraintTypeAsText()
                    select case (meritInUse(i)%conType)
                    case (ID_CON_EXACT)
                        jeq = jeq + 1
                        idx = jeq
                        val = meritInUse(i)%targ + c(idx)/conScale
                    case (ID_CON_GREATER_THAN)
                        jineq = jineq + 1
                        idx = meq_r + jineq
                        val = meritInUse(i)%targ + c(idx)/conScale
                    case (ID_CON_LESS_THAN)
                        jineq = jineq + 1
                        idx = meq_r + jineq
                        val = meritInUse(i)%targ - c(idx)/conScale
                    end select
                else if (meritInUse(i)%role == ID_ROLE_DISPLAY) then
                    ! DSP: evaluated now, on the lens of this cycle
                    roleTxt = 'Display'
                    typTxt  = ' '
                    val = meritInUse(i)%func()
                    meritInUse(i)%val = val
                    write(output_line,'(A,2X,A10,2X,A1,2X,21X,F20.16)') &
                    &  meritNameField(meritInUse(i)), roleTxt, typTxt, val
                    call OUTKDP(trim(output_line))
                    cycle
                else
                    roleTxt = 'Operand'
                    typTxt  = ' '
                    val = meritInUse(i)%val
                end if
                ! Qualified entries (UMY S3 W2 ...) widen their own name field.
                write(output_line,'(A,2X,A10,2X,A1,2X,*(F20.16,1X))') &
                &  meritNameField(meritInUse(i)), roleTxt, typTxt, meritInUse(i)%targ, &
                &  val, val - meritInUse(i)%targ
                call OUTKDP(trim(output_line))
            end do

            ! Internal edge constraints from the general-constraint expansion
            ! (packed after the user inequalities in c(:)).
            do i = 1, nGen
                idx = meq_r + (numConstraints() - meq_r) + i
                val = genConstraints(i)%limit + c(idx)/conScale
                write(output_line,'(A4,2X,A10,2X,A1,2X,*(F20.16,1X))') &
                &  genConstraints(i)%name, 'S'//trim(int2str(genConstraints(i)%surf)), '>', &
                &  genConstraints(i)%limit, val, c(idx)/conScale
                call OUTKDP(trim(output_line))
            end do
        end block
    end if
    call ioConfig%restoreTextView()

    ! INT Y: ask whether to go on (the GUI's Yes/No; headless always yes)
    if (optim%interactive .and. iter >= 1) then
        block
            use zoa_ui_callbacks, only: query_yes_no
            logical :: goOn
            call query_yes_no("Cycle "//trim(int2str(iter))//": error function "// &
            &   trim(real2str(f))//".  Continue optimizing?", "AUT (INT)", goOn)
            if (.not. goOn) then
                call me%abort()
                optim%userStopped = .true.
                call zoa_emit("AUT: stopped at cycle "//trim(int2str(iter))//" (INT)", "black")
            end if
        end block
    end if
    ! CALL OUTKDP("Constraint   target    value     diff ")
    ! write(output_line,'(*(A20,1X))') 'EFL', &
    ! 'x(1)', 'x(2)', 'x(3)', &
    ! 'f(1)', 'c(1)', 'c(2)'   


end subroutine report_iteration


subroutine report_iteration_old(me,iter,x,f,c)
    use slsqp_module
    use slsqp_kinds
    use kdp_utils, only: OUTKDP

    !! report an iteration (print to the console).

    use, intrinsic :: iso_fortran_env, only: output_unit

   use iso_fortran_env, only: real64
    implicit none

    class(slsqp_solver),intent(inout) :: me
    integer,intent(in)                :: iter
    real(long),dimension(:),intent(in)  :: x
    real(long),intent(in)               :: f
    real(long),dimension(:),intent(in)  :: c
    character(len=1024) :: output_line

    !write a header:
                                                                            
    if (iter==0) then
        ! write(output_unit,'(*(A20,1X))') 'iteration', &
        !                                  'x(1)', 'x(2)', 'x(3)', &
        !                                  'f(1)', 'c(1)', 'c(2)'
        write(output_line,'(*(A20,1X))') 'iteration', &
                                         'x(1)', 'x(2)', 'x(3)', &
                                         'f(1)', 'c(1)', 'c(2)'   
        call OUTKDP(output_line)
    end if

    
    !write the iteration data:
    write(output_line,'(I20,1X,(*(F20.16,1X)))') iter,x,f,c
    call OUTKDP(output_line)


    !write(output_unit,'(I20,1X,(*(F20.16,1X)))') iter,x,f,c


end subroutine report_iteration_old

subroutine dummy_grad(me,x,g,a)
    use slsqp_module
    use slsqp_kinds

    !! compute the gradients.

   use iso_fortran_env, only: real64
    implicit none

    class(slsqp_solver),intent(inout)   :: me
    real(long),dimension(:),intent(in)    :: x    !! optimization variable vector
    real(long),dimension(:),intent(out)   :: g    !! objective function partials w.r.t x `dimension(n)`
    real(long),dimension(:,:),intent(out) :: a    !! gradient matrix of constraints w.r.t. x `dimension(m,n)`

    g(1) = 2.0_long*x(1)
    g(2) = 2.0_long*x(2)
    g(3) = 1.0_long

    a(1,1) = x(2)
    a(1,2) = x(1)
    a(1,3) = -1.0_long

    a(2,1) = 0.0_long
    a(2,2) = 0.0_long
    a(2,3) = 1.0_long

end subroutine dummy_grad

function testAutConvergence(fmtOld, fmtTst, i, endCode) result(autConverge)
    real(kind=long), intent(in) :: fmtOld, fmtTst
    integer, intent(in) :: i
    integer, intent(inout) :: endCode
    logical :: autConverge
    real(kind=long) :: tstVal, smallChange

    autConverge = .FALSE.
    smallChange = .0000001
    !tstVal = (fmtTst-fmtOld)/fmtOld
    tstVal = (fmtTst-fmtOld)/fmtOld

    ! For now force min 5 iterations.  will fix this with an inner loop after multi-var testing
    if (i <500) return

    !For now only support it being not too different.  Eventually add more options
    if (DABS(tstVal) < smallChange) then
        autConverge = .TRUE.
    end if

end function
end module