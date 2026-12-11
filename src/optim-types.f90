module optim_types
    use GLOBALS,only: long
    use zoa_ui

    implicit none

    ! Unified merit entry: ONE type for what used to be separate "operand" and
    ! "constraint" types.  Every evaluator (SPO, EFL, TCO, ...) is role-agnostic;
    ! each USE of one is either an objective term (minimized) or a constraint
    ! (must hold at the solution).  slsqp problem statement:
    !     minimize f(x)  subject to  c_eq(x)=0, c_ineq(x)>=0, xl<=x<=xu
    ! Objective terms feed f; constraint entries feed c.
    type :: merit_entry
        character(len=32) :: name   ! (32: user-defined @NAMEs)
        integer :: role = ID_ROLE_OBJECTIVE  ! ID_ROLE_OBJECTIVE / ID_ROLE_CONSTRAINT
        integer :: conType = ID_CON_EXACT    ! =, >, < (constraints only)
        real(long) :: targ = 0.0_long
        real(long) :: weight = 1.0_long      ! objective terms only
        real(long) :: val = 0.0_long         ! last computed value (display)
        ! Evaluator inputs (used by field/pupil-sampled evaluators like SPO)
        integer :: iW = 0, iF = 0, density = 0
        ! Surface / zoom qualifiers (paraxial ray operands UMY, HCX, ...):
        ! iS = -1 means the image surface (CODE V's default), iW = 0 the
        ! reference wavelength, iZ = 0 the active zoom position.
        integer :: iS = -1, iZ = 0
        ! Range end (Si..j: iS..iS2; -1 = none), second wavelength (AX/LAT
        ! Wj Wm), reference ray Ri (AOI/AOR: 1 = chief .. 5).
        integer :: iS2 = -1, iW2 = 0, iR = 0
        ! Pupil point Ei (CODE V ENT Ei x y; 0 = none) -- OPD at an entered
        ! point instead of a reference ray
        integer :: iE = 0
        real(long) :: px = 0.0_long, py = 0.0_long
        ! A relative field point Hx Hy (Zoa extension; -1..1 of the largest X
        ! and Y field, as RSI's thXR thYR) in place of a field number Fk --
        ! used when hasH.  For the ray operands (X..SRN, OPD, AOI/AOR).
        logical :: hasH = .false.
        real(long) :: hx = 0.0_long, hy = 0.0_long
        ! an = constraint WTC moved into the CODE V error function (it stays
        ! part of CDV, and is saved as "NAME = targ" + "WTC weight")
        logical :: fromWTC = .false.
        ! ET Sk MEC: the mechanical edge clearance (drawn element edges)
        ! instead of the edge along the reference rays
        logical :: mec = .false.
        procedure (meritFunc), pointer :: func
        contains
            procedure :: getConstraintTypeAsText
    end type

    ! General-constraint defaults (CODE V's): the reset values, and what the
    ! optimizer UI's General Constraints tab shows as "Default".
    real(kind=long), parameter :: GEN_MXT_DEFAULT = 12.0_long
    real(kind=long), parameter :: GEN_MNT_DEFAULT = 2.0_long
    real(kind=long), parameter :: GEN_MNE_DEFAULT = 2.0_long
    real(kind=long), parameter :: GEN_MNA_DEFAULT = 0.1_long
    real(kind=long), parameter :: GEN_MAE_DEFAULT = 0.0025_long
    ! Improvement goal (IMP): the solver's accuracy (acc).  Kept until changed
    ! or a lens is loaded; saved with the lens when not the default.
    real(kind=long), parameter :: IMP_DEFAULT = 0.01_long
    ! Exit controls (CODE V MXC / MNC): the maximum number of cycles, and the
    ! minimum (a run that stops sooner is restarted).
    integer, parameter :: MXC_DEFAULT = 25, MNC_DEFAULT = 2   ! CODE V defaults
    ! The error function (CODE V ERR): AUTO uses the user's objective terms
    ! when there are any and the CODE V error function (CDV) otherwise; CDV
    ! / USR / BTH / CON as CODE V (CON: constraints only, least change).
    integer, parameter :: ERR_AUTO = 0, ERR_CDV = 1, ERR_USR = 2, ERR_BTH = 3, ERR_CON = 4
    ! CODE V error function ray grid and weights (DEL, WTA, OBS, SAP|MER|SAG).
    ! DEL 0 = CODE V's default: 0.385, or 0.22 with aspheric surfaces.
    real(kind=long), parameter :: CDV_DEL_DEFAULT = 0.0_long, CDV_WTA_DEFAULT = 0.5_long, &
    &                             CDV_OBS_DEFAULT = 0.0_long
    integer, parameter :: CDV_GRID = 0, CDV_SAP = 1, CDV_MER = 2, CDV_SAG = 3
    ! Merit list capacity (a wavefront wizard grid is one entry per field x
    ! pupil point x wavelength) and the number of ENT pupil points.
    integer, parameter :: MAX_MERIT = 5000, MAX_ENT = 1000
    ! Constraint tolerance: a constraint is met when its residual (in its own
    ! units) is below this -- independent of IMP.  SLSQP has a single
    ! accuracy (acc = IMP) that also bounds the summed constraint violation,
    ! so the residuals it sees are scaled by conScale = acc/CON_TOL (>= 1);
    ! otherwise any constraint within IMP (0.01) of its target counted as met.
    real(kind=long), parameter :: CON_TOL = 1.0e-6_long
    real(kind=long) :: conScale = 1.0_long
    ! Per-variable scale (see setVariableScales): the solver's variables are
    ! the lens values divided by these.
    real(kind=long), allocatable :: varScale(:)

    type optimizer
        real(kind=long) :: imp = IMP_DEFAULT
        integer :: mxc = MXC_DEFAULT, mnc = MNC_DEFAULT
        ! INT Y: interactive -- ask after every cycle whether to go on
        logical :: interactive = .false.
        logical :: userStopped = .false.     ! this run was stopped at an INT prompt
        integer :: errMode = ERR_AUTO
        real(kind=long) :: cdvDel = CDV_DEL_DEFAULT, cdvWta = CDV_WTA_DEFAULT, &
        &                  cdvObs = CDV_OBS_DEFAULT
        integer :: cdvPattern = CDV_GRID
        ! WFR Y (CODE V): the CDV error function minimizes the wavefront
        ! variance instead of the transverse ray aberrations.  WTA then
        ! defaults to 0 (CODE V: "0.5; with OPD, 0.0") unless WTA was given.
        logical :: cdvWfr = .false.
        logical :: cdvWtaSet = .false.
        ! Pupil points E1..E(MAX_ENT) (CODE V ENT Ei [VIG] x y): relative
        ! pupil X, Y; VIG = fractions of the vignetted pupil.
        real(kind=long) :: entPupil(2, MAX_ENT) = 0.0_long
        logical :: entDefined(MAX_ENT) = .false.
        logical :: entVig(MAX_ENT) = .false.
        ! User reference rays R6..R9 (CODE V RAY Rk Fj x y): relative pupil
        ! X, Y per field; defined(k, f) once given.
        real(kind=long) :: userRayPupil(2, 6:9, 25) = 0.0_long
        logical :: userRayDefined(6:9, 25) = .false.
        ! General constraints (CODE V-style): global limits applied
        ! automatically to every VARIABLE thickness during AUT (set inside the
        ! loop, e.g. "AUT; MXT 14.0; GO").  Center-thickness limits become
        ! slsqp variable bounds; edge limits become internal inequality
        ! constraints evaluated via the typed surfaces' sag().
        real(kind=long) :: mxt = GEN_MXT_DEFAULT  ! max element center thickness
        real(kind=long) :: mnt = GEN_MNT_DEFAULT  ! min element center thickness
        real(kind=long) :: mne = GEN_MNE_DEFAULT  ! min element edge thickness
        real(kind=long) :: mna = GEN_MNA_DEFAULT  ! min axial air spacing
        real(kind=long) :: mae = GEN_MAE_DEFAULT  ! min air spacing at edge
        ! Master switch (GENCON YES/NO): off skips all five at AUT;GO.
        logical :: genConOn = .true.

    contains
        procedure ::  genSaveOutputText
        procedure ::  freezeAllSurfaces
        procedure ::  removeAllConstraints
        procedure ::  gatherVariableData

    end type

    abstract interface
    function meritFunc (self)
        import long
        import merit_entry
        class(merit_entry) :: self
        real(long) :: meritFunc
    end function meritFunc
    end interface

    interface
        module function getSPO(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getCodeVErrorFunction(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getEFLConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getTransverseComaConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getSphericalConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getPetzvalCurvatureConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getParaxialRayConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getSeidelAST3Constraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getThirdOrderConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getRayDataConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getRayOPDConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getUDCConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getSurfaceGeomConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getFirstOrderConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getColorConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getDistortionConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getRayAngleConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getCentroidConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getTransverseAstigmatismConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getPetzvalBlurConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function setDistanceToImagePlaneConstraint(self) result(res)
            class(merit_entry) :: self
            real(long) :: res
        end function
        module function getConstraintTypeAsText(self) result(strType)
            class(merit_entry) :: self
            character(len=1) :: strType
        end function
    end interface

    ! Internal edge-thickness constraints expanded from the general-constraint
    ! settings at AUT;GO (one per variable thickness: MNE for glass gaps, MAE
    ! for air gaps).  Deliberately NOT part of meritInUse: they are derived,
    ! not user entries, so LCON/AUTUI stay clean; the per-cycle report lists
    ! them separately.  rho is captured once at GO (fixed evaluation height
    ! keeps the constraint smooth for the SQP solver).
    type :: gen_constraint
        character(len=4) :: name = ' '   ! 'MNE' or 'MAE'
        integer :: surf = 0              ! gap between surf and surf+1
        real(long) :: limit = 0.0_long   ! minimum edge value
        real(long) :: rho = 0.0_long     ! evaluation height (no reference ray)
        real(long) :: val = 0.0_long     ! last computed edge (report)
        ! CODE V's rule: the worst case along the reference rays -- the
        ! radial heights each ray crosses surf (rA) and surf+1 (rB) at, traced
        ! at the start of the run (the sags are evaluated live)
        integer :: nR = 0
        real(long) :: rA(125) = 0.0_long, rB(125) = 0.0_long
    end type

    ! Paraxial ray operands (CODE V names).  U = exit angle (slope), H = height,
    ! I = incidence angle times the index before the surface; M = marginal,
    ! C = chief ray; X/Y = XZ/YZ plane.
    character(len=3), parameter :: PARAXIAL_OPERANDS(12) = &
    &   ['UMX', 'UMY', 'HMX', 'HMY', 'IMX', 'IMY', 'UCX', 'UCY', 'HCX', 'HCY', 'ICX', 'ICY']

    integer, parameter :: MERIT_NPAR = 5   ! parameter columns in the Merit table

    type(gen_constraint) :: genConstraints(100)
    integer :: nGen = 0

    ! Role-agnostic evaluator registry (templates; role/target set per use).
    ! Order matters for the UI name dropdowns: SPO first, then the six
    ! quantities historically usable as constraints.
    type(merit_entry), dimension(100) :: evaluators

    ! User-defined constraints (CODE V @NAME == expression): the expression
    ! text, evaluated each time through udcEvaluator (set by expr_eval,
    ! which this module cannot use).
    integer, parameter :: MAX_UDC = 40
    character(len=32) :: udcNames(MAX_UDC) = ''
    character(len=1024) :: udcText(MAX_UDC) = ''
    integer :: nUDC = 0
    abstract interface
        function udc_eval_iface(text, ok) result(v)
            import :: long
            character(len=*), intent(in) :: text
            logical, intent(out) :: ok
            real(long) :: v
        end function
    end interface
    procedure(udc_eval_iface), pointer :: udcEvaluator => null()
    ! The active merit function: objective terms + constraints, in the order
    ! the user defined them.
    type(merit_entry), dimension(MAX_MERIT) :: meritInUse

    type(optimizer) :: optim


    integer :: nV !Number of variables
    integer :: VARS(1000,2) ! Hard code number of vars for now!  index 1 is surface, index 2 is var type

    integer :: nM ! number of merit entries in use (objectives + constraints)
    ! the entry the last addMeritEntry set (WTC applies to it)
    integer :: lastMeritSet = 0

    integer :: idxConUpdate ! interface with CLI for updating merit entries (UPD CON; CHA n)


    contains

    subroutine initializeOptimizer()
        integer :: i

        nV = 0 ! Num variables is 0
        nM = 0 ! no merit entries in use
        lastMeritSet = 0

        !Initialize for checking later
        evaluators(1:size(evaluators))%name = ''
        nUDC = 0

        ! Role-agnostic evaluator registry.  Any of these can be used as an
        ! objective term (NAME targ [weight]) or a constraint (NAME = targ).
        ! Keep SPO first, then the historical constraint six, so the UI name
        ! lists preserve their ordering.
        evaluators(1)%name = 'SPO'
        evaluators(1)%func => getSPO
        evaluators(2)%name = 'EFL'
        evaluators(2)%func => getEFLConstraint
        ! Third-order transverse aberrations, as CODE V (and THO) define them
        evaluators(3)%name = 'TCO'
        evaluators(3)%func => getThirdOrderConstraint
        evaluators(4)%name = 'TAS'
        evaluators(4)%func => getThirdOrderConstraint
        evaluators(5)%name = 'PTB'
        evaluators(5)%func => getThirdOrderConstraint
        evaluators(6)%name = 'IMC'
        evaluators(6)%func => setDistanceToImagePlaneConstraint
        evaluators(7)%name = 'SAS'
        evaluators(7)%func => getThirdOrderConstraint
        evaluators(8)%name = 'PTZ'
        evaluators(8)%func => getPetzvalCurvatureConstraint
        ! Paraxial ray trace data at a surface: [Sk] [Wm] [Zn] qualifiers.
        do i = 1, size(PARAXIAL_OPERANDS)
            evaluators(8+i)%name = PARAXIAL_OPERANDS(i)
            evaluators(8+i)%func => getParaxialRayConstraint
        end do
        evaluators(9+size(PARAXIAL_OPERANDS))%name = 'AST3'
        evaluators(9+size(PARAXIAL_OPERANDS))%func => getSeidelAST3Constraint
        ! CODE V constraints: surface geometry (Sk / Si..j) and first order.
        i = 10 + size(PARAXIAL_OPERANDS)
        call reg('CT',  getSurfaceGeomConstraint)
        call reg('ET',  getSurfaceGeomConstraint)
        call reg('SD',  getSurfaceGeomConstraint)
        call reg('ATC', getSurfaceGeomConstraint)
        call reg('ATE', getSurfaceGeomConstraint)
        call reg('OAL', getSurfaceGeomConstraint)
        call reg('EFY', getFirstOrderConstraint)
        call reg('EFX', getFirstOrderConstraint)
        call reg('TT',  getFirstOrderConstraint)
        call reg('ENP', getFirstOrderConstraint)
        call reg('EXP', getFirstOrderConstraint)
        call reg('AX',  getColorConstraint)
        call reg('LAT', getColorConstraint)
        call reg('DIX', getDistortionConstraint)
        call reg('DIY', getDistortionConstraint)
        call reg('AOI', getRayAngleConstraint)
        call reg('AOR', getRayAngleConstraint)
        call reg('MXA', getRayAngleConstraint)
        call reg('XCN', getCentroidConstraint)
        call reg('YCN', getCentroidConstraint)
        call reg('IMD', getFirstOrderConstraint)
        ! reference-ray data at a surface (CODE V): X Y Z L M N SRL SRM SRN
        call reg('X',   getRayDataConstraint)
        call reg('Y',   getRayDataConstraint)
        call reg('Z',   getRayDataConstraint)
        call reg('L',   getRayDataConstraint)
        call reg('M',   getRayDataConstraint)
        call reg('N',   getRayDataConstraint)
        call reg('SRL', getRayDataConstraint)
        call reg('SRM', getRayDataConstraint)
        call reg('SRN', getRayDataConstraint)
        ! OPD of a reference ray (waves), as RIM WFR and the fans report it
        call reg('OPD', getRayOPDConstraint)
        call reg('SA',  getThirdOrderConstraint)
        call reg('DST', getThirdOrderConstraint)
        ! the CODE V error function (ERR CDV): weighted RMS transverse ray
        ! aberration over the DEL grid, all fields and wavelengths
        call reg('CDV', getCodeVErrorFunction)

    contains

        subroutine reg(nm, f)
            character(len=*), intent(in) :: nm
            procedure(meritFunc) :: f
            evaluators(i)%name = nm
            evaluators(i)%func => f
            i = i + 1
        end subroutine


    end subroutine

    ! True when any general-constraint setting differs from its default
    ! (drives whether the saved merit block needs a TAR section for them).
    function genSettingsModified() result(modified)
        logical :: modified
        modified = (optim%mxt /= GEN_MXT_DEFAULT) .OR. (optim%mnt /= GEN_MNT_DEFAULT) .OR. &
        &          (optim%mne /= GEN_MNE_DEFAULT) .OR. (optim%mna /= GEN_MNA_DEFAULT) .OR. &
        &          (optim%mae /= GEN_MAE_DEFAULT) .OR. (.not. optim%genConOn) .OR. &
        &          (optim%imp /= IMP_DEFAULT) .OR. (optim%mxc /= MXC_DEFAULT) .OR. &
        &          (optim%mnc /= MNC_DEFAULT) .OR. optim%interactive .OR. &
        &          (optim%errMode /= ERR_AUTO) .OR. (optim%cdvDel /= CDV_DEL_DEFAULT) .OR. &
        &          (optim%cdvWta /= CDV_WTA_DEFAULT) .OR. (optim%cdvObs /= CDV_OBS_DEFAULT) .OR. &
        &          (optim%cdvPattern /= CDV_GRID) .OR. optim%cdvWfr .OR. optim%cdvWtaSet .OR. &
        &          any(optim%entDefined)
    end function

    ! Objective terms the user wrote (not CDV, not WTC'd constraints).
    integer function numUserObjectives()
        integer :: i
        numUserObjectives = 0
        do i = 1, nM
            if (meritInUse(i)%role /= ID_ROLE_OBJECTIVE) cycle
            if (trim(meritInUse(i)%name) == 'CDV' .or. meritInUse(i)%fromWTC) cycle
            numUserObjectives = numUserObjectives + 1
        end do
    end function

    ! True when an objective term of this name is in the merit list.
    logical function hasObjective(name)
        character(len=*), intent(in) :: name
        integer :: i
        hasObjective = .false.
        do i = 1, nM
            if (meritInUse(i)%role == ID_ROLE_OBJECTIVE .and. trim(meritInUse(i)%name) == name) then
                hasObjective = .true.; return
            end if
        end do
    end function

    ! Counts by role, derived from the merit list (no separate counters to drift).
    function numObjectives() result(n)
        integer :: n, i
        n = 0
        do i=1,nM
            if (meritInUse(i)%role == ID_ROLE_OBJECTIVE) n = n + 1
        end do
    end function

    function numConstraints() result(n)
        integer :: n, i
        n = 0
        do i=1,nM
            if (meritInUse(i)%role == ID_ROLE_CONSTRAINT) n = n + 1
        end do
    end function

    function getTotalNumberOfOperands() result(nT)
        integer :: nT

        nT = nM

    end function

    ! function getSPO(iW, iF, px,py, hx,hy, density) result(res)
    !     integer, optional :: iW, iF, density
    !     real(long), optional :: px, py, hx, hy        
    !     real(long) :: res

    !     res = 0.1

    ! end function

    subroutine addOptimVariable(surf, int_code)

        implicit none
        integer :: surf, int_code

        ! The variable list is rebuilt from ldm%vars when it is used
        ! (gatherVariableData); nV is recounted from the same flags, so setting
        ! a variable twice does not count it twice.
        call recountOptimVars()

    end subroutine

    ! nV = the optimizer variables flagged in ldm%vars (0 = variable).  The
    ! single source of truth for the count: recounted whenever variables
    ! change and at AUT;GO.  Previously nV was only ever incremented, so a
    ! variable removed in the lens editor (THC S1 100) still counted and the
    ! next run reused its stale VARS entry.  GLC (VAR_GLA) is bookkeeping, not
    ! an optimizer variable (see updateOptimVarsNew).
    subroutine recountOptimVars()
        use mod_lens_data_manager, only: ldm
        integer :: j, last
        last = min(ldm%getLastSurf(), ubound(ldm%vars, 1))
        nV = 0
        if (last < 0) return
        do j = 1, ubound(ldm%vars, 2)
            if (j == VAR_GLA) cycle
            nV = nV + count(ldm%vars(0:last, j) == 0)
        end do
    end subroutine

    ! Add (or update, via idxToUpdate) a merit entry.  role selects objective
    ! term vs constraint; conType/weight apply to the matching role only.
    subroutine addMeritEntry(name, role, targ, conType, weight, idxToUpdate, iS, iW, iZ, &
    &                        iS2, iW2, iF, iR, mec, iE, hasH, hx, hy)
        character(len=*) :: name
        integer, intent(in) :: role
        real(long), intent(in) :: targ
        integer, intent(in), optional :: conType
        real(long), intent(in), optional :: weight
        integer, intent(in), optional :: idxToUpdate ! UPD CON; CHA n / UI edit path
        integer, intent(in), optional :: iS, iW, iZ  ! surface / wavelength / zoom
        integer, intent(in), optional :: iS2, iW2, iF, iR, iE
        logical, intent(in), optional :: mec
        logical, intent(in), optional :: hasH
        real(long), intent(in), optional :: hx, hy
        integer :: idx, ii, k
        type(merit_entry) :: e
        character(len=12) :: cap

        idx = isNameInEvaluatorList(name)
        if (idx == 0) then
            call LogTermUser("Error in addMeritEntry!  Could not find "//name//" as a valid option")
            return
        end if

        e = evaluators(idx)
        e%role = role
        e%targ = targ
        if (present(conType)) e%conType = conType
        if (present(weight))  e%weight  = weight
        if (present(iS)) e%iS = iS
        if (present(iW)) e%iW = iW
        if (present(iZ)) e%iZ = iZ
        if (present(iS2)) e%iS2 = iS2
        if (present(iW2)) e%iW2 = iW2
        if (present(iF))  e%iF  = iF
        if (present(iR))  e%iR  = iR
        if (present(iE))  e%iE  = iE
        if (present(mec)) e%mec = mec
        if (present(hasH)) e%hasH = hasH
        if (present(hx)) e%hx = hx
        if (present(hy)) e%hy = hy

        ii = 0
        if (present(idxToUpdate)) then
            if (idxToUpdate > 0 .AND. idxToUpdate <= nM) ii = idxToUpdate
            ! an edit of the row (the Merit table rebuilds it from its
            ! cells, which have no MEC) keeps the row's MEC
            if (ii > 0 .and. .not. present(mec)) then
                if (trim(meritInUse(ii)%name) == trim(e%name)) e%mec = meritInUse(ii)%mec
            end if
        else
            ! The same operand again (same name, qualifiers and role) replaces
            ! the one already entered -- re-entering "UCY S8 0" used to add a
            ! copy each time, counting it twice in the error function.
            do k = 1, nM
                if (sameMeritEntry(meritInUse(k), e)) then
                    ii = k
                    exit
                end if
            end do
        end if
        if (ii == 0) then
            if (nM >= size(meritInUse)) then
                write(cap, '(I0)') size(meritInUse)
                call LogTermUser("Error:  the merit function is full ("// &
                &  trim(cap)//" entries); "//trim(name)//" not added")
                return
            end if
            nM = nM + 1
            ii = nM
        end if
        meritInUse(ii) = e
        lastMeritSet = ii

    end subroutine

    ! Same operand: name, kind (objective term / constraint -- a constraint
    ! WTC moved into the error function still counts as a constraint) and
    ! every qualifier, and for a constraint its = / > / < (two-sided bounds
    ! are two constraints); target and weight may differ.
    logical function sameMeritEntry(a, b)
        type(merit_entry), intent(in) :: a, b
        sameMeritEntry = trim(a%name) == trim(b%name) .and. &
        &   ((a%role == ID_ROLE_CONSTRAINT .or. a%fromWTC) .eqv. &
        &    (b%role == ID_ROLE_CONSTRAINT .or. b%fromWTC)) .and. a%conType == b%conType .and. &
        &   ((a%role == ID_ROLE_DISPLAY) .eqv. (b%role == ID_ROLE_DISPLAY)) .and. &
        &   a%iS == b%iS .and. a%iW == b%iW .and. a%iZ == b%iZ .and. a%iS2 == b%iS2 .and. &
        &   a%iW2 == b%iW2 .and. a%iF == b%iF .and. a%iR == b%iR .and. a%iE == b%iE .and. &
        &   a%density == b%density .and. a%px == b%px .and. a%py == b%py .and. &
        &   (a%hasH .eqv. b%hasH) .and. a%hx == b%hx .and. a%hy == b%hy .and. (a%mec .eqv. b%mec)
    end function

    ! Name as shown in LCON / the optimization report: the 4-wide name column,
    ! or the name plus its qualifiers ("UMY S3 W2") when it has any.
    function meritNameField(e) result(f)
        type(merit_entry), intent(in) :: e
        character(len=:), allocatable :: f
        character(len=80) :: q
        q = meritQualText(e)
        if (len_trim(q) == 0) then
            ! padded to the old 4-character field, so listings line up as before
            f = e%name(1:max(4, len_trim(e%name)))
        else
            f = trim(e%name)//trim(q)
        end if
    end function

    ! Operand parameters as shown in the optimizer's Merit table (Par 1..5,
    ! headers named for the selected row's operand, like the lens editor's
    ! surface-type columns).  Blank name = parameter not used by this operand.
    function meritParamNames(name) result(names)
        character(len=*), intent(in) :: name
        character(len=16) :: names(MERIT_NPAR)
        character(len=MERIT_NPAR) :: lay
        integer :: j
        names = ''
        lay = meritQualLayout(name)
        do j = 1, len_trim(lay)
            select case (lay(j:j))
            case ('S'); names(j) = 'Surface'
            case ('G'); names(j) = 'Surfaces'
            case ('W'); names(j) = 'Wavelength'
            case ('V'); names(j) = 'Wavelength 2'
            case ('F'); names(j) = 'Field'
            case ('R'); names(j) = 'Ray'
            case ('Z'); names(j) = 'Zoom'
            case ('E'); names(j) = 'Pupil point'
            case ('M'); names(j) = 'MEC (Y/N)'
            end select
        end do
    end function

    ! Qualifier layout of an operand: one letter per Merit-table parameter
    ! column, in the order they are typed after the name.  S surface (Sk),
    ! G surface range (Si..j), W wavelength (Wm), V second wavelength (a
    ! second Wm), F field (Fk), R reference ray (Ri), Z zoom position (Zn).
    ! Blank: the operand takes no qualifiers.
    function meritQualLayout(name) result(lay)
        character(len=*), intent(in) :: name
        character(len=MERIT_NPAR) :: lay
        lay = ''
        if (isParaxialOperand(name)) then
            lay = 'SWZ'
            return
        end if
        select case (trim(name))
        case ('ET');                          lay = 'SM'   ! M: the MEC flag
        case ('CT', 'SD', 'ATC', 'ATE');      lay = 'S'
        case ('OAL', 'EFY', 'EFX');           lay = 'G'
        ! third order: one surface's contribution or a range's sum (at the
        ! reference wavelength only: the Seidel sums are of its paraxial
        ! trace, so Wm is refused rather than silently ignored)
        case ('SA', 'TCO', 'TAS', 'SAS', 'PTB', 'DST'); lay = 'G'
        case ('AX', 'LAT');                   lay = 'GWV'
        case ('DIX', 'DIY');                  lay = 'F'
        case ('XCN', 'YCN');                  lay = 'FW'
        case ('AOI', 'AOR');                  lay = 'SRFE'
        case ('X', 'Y', 'Z', 'L', 'M', 'N', 'SRL', 'SRM', 'SRN'); lay = 'SRFWE'
        case ('OPD');                         lay = 'RFWE'
        end select
    end function

    ! Qualifiers an operand cannot do without (letters as in the layout).
    function meritQualRequired(name) result(req)
        character(len=*), intent(in) :: name
        character(len=MERIT_NPAR) :: req
        req = ''
        select case (trim(name))
        case ('CT', 'ET', 'SD', 'ATC', 'ATE', 'AOI', 'AOR'); req = 'S'
        end select
    end function

    ! Cell text for parameter j of entry e: the value as set, or blank when it
    ! is the default (image surface, reference wavelength, active position).
    function meritParamText(e, j) result(t)
        use type_utils, only: int2str
        type(merit_entry), intent(in) :: e
        integer, intent(in) :: j
        character(len=48) :: t
        character(len=MERIT_NPAR) :: lay
        t = ''
        lay = meritQualLayout(trim(e%name))
        if (j < 1 .or. j > len_trim(lay)) return
        select case (lay(j:j))
        case ('S'); if (e%iS >= 0) t = int2str(e%iS)
        case ('G')
            if (e%iS >= 0) t = int2str(e%iS)
            if (e%iS >= 0 .and. e%iS2 >= 0) t = trim(t)//'..'//trim(int2str(e%iS2))
        case ('W'); if (e%iW > 0)  t = int2str(e%iW)
        case ('V'); if (e%iW2 > 0) t = int2str(e%iW2)
        case ('F')
            if (e%hasH) then
                t = trim(fieldPointText(e))
            else if (e%iF > 0) then
                t = int2str(e%iF)
            end if
        case ('R'); if (e%iR > 0)  t = int2str(e%iR)
        case ('Z'); if (e%iZ > 0)  t = int2str(e%iZ)
        case ('E'); if (e%iE > 0)  t = int2str(e%iE)
        case ('M'); if (e%mec) t = 'MEC'
        end select
    end function

    ! "Hx<v> Hy<v>" for a field-point qualifier (exact: it is saved)
    function fieldPointText(e) result(t)
        use type_utils, only: compactReal
        type(merit_entry), intent(in) :: e
        character(len=48) :: t
        t = 'Hx'//trim(compactReal(e%hx, 15))//' Hy'//trim(compactReal(e%hy, 15))
    end function

    ! Operands that take a field point (Hx Hy) in place of Fk: the ones that
    ! trace their ray at the field (the others read per-field stores)
    logical function meritTakesFieldPoint(name)
        character(len=*), intent(in) :: name
        select case (trim(name))
        case ('X', 'Y', 'Z', 'L', 'M', 'N', 'SRL', 'SRM', 'SRN', 'OPD', 'AOI', 'AOR')
            meritTakesFieldPoint = .true.
        case default
            meritTakesFieldPoint = .false.
        end select
    end function

    ! The qualifier text (" S5 W2") for the parameter cells pars(1..5) of an
    ! operand -- the inverse of meritParamText, used to build the UPD CON
    ! command when a Merit-table cell is edited.  A cell may be typed with or
    ! without its letter ("5" or "S5", "I" or "SI"); the command parser
    ! validates the values.
    function meritQualFromParams(name, pars) result(q)
        character(len=*), intent(in) :: name
        character(len=*), intent(in) :: pars(:)
        character(len=120) :: q
        character(len=MERIT_NPAR) :: lay
        character(len=40) :: p
        character(len=1) :: letter
        integer :: j
        q = ''
        lay = meritQualLayout(name)
        do j = 1, min(len_trim(lay), size(pars))
            p = adjustl(pars(j))
            if (len_trim(p) == 0) cycle
            ! the MEC flag cell: MEC / Y / YES sets it, anything else clears it
            if (lay(j:j) == 'M') then
                select case (trim(p))
                case ('MEC', 'mec', 'Mec', 'Y', 'y', 'YES', 'yes', 'Yes')
                    q = trim(q)//' MEC'
                end select
                cycle
            end if
            ! the field cell may hold a field point: "Hx0 Hy0.7"
            if (lay(j:j) == 'F' .and. (p(1:1) == 'H' .or. p(1:1) == 'h')) then
                q = trim(q)//' '//trim(p)
                cycle
            end if
            select case (lay(j:j))
            case ('G'); letter = 'S'
            case ('V'); letter = 'W'
            case default; letter = lay(j:j)
            end select
            if (p(1:1) == letter .or. p(1:1) == achar(iachar(letter)+32)) p = p(2:)
            q = trim(q)//' '//letter//trim(p)
        end do
    end function

    logical function isParaxialOperand(name)
        character(len=*), intent(in) :: name
        isParaxialOperand = any(PARAXIAL_OPERANDS == name)
    end function

    ! The qualifiers of a merit entry as typed (" S3 W2 Z1"), blank when it
    ! uses the defaults -- for LCON, the save file, the report and the UI.
    function meritQualText(e) result(q)
        use type_utils, only: int2str
        type(merit_entry), intent(in) :: e
        character(len=80) :: q
        character(len=MERIT_NPAR) :: lay
        integer :: j
        q = ''
        lay = meritQualLayout(trim(e%name))
        do j = 1, len_trim(lay)
            select case (lay(j:j))
            case ('S', 'G')
                if (e%iS >= 0) q = trim(q)//' S'//trim(int2str(e%iS))
                if (lay(j:j) == 'G' .and. e%iS >= 0 .and. e%iS2 >= 0) &
                &  q = trim(q)//'..'//trim(int2str(e%iS2))
            case ('W'); if (e%iW > 0)  q = trim(q)//' W'//trim(int2str(e%iW))
            case ('V'); if (e%iW2 > 0) q = trim(q)//' W'//trim(int2str(e%iW2))
            case ('F')
                if (e%hasH) then
                    q = trim(q)//' '//trim(fieldPointText(e))
                else if (e%iF > 0) then
                    q = trim(q)//' F'//trim(int2str(e%iF))
                end if
            case ('R'); if (e%iR > 0)  q = trim(q)//' R'//trim(int2str(e%iR))
            case ('Z'); if (e%iZ > 0)  q = trim(q)//' Z'//trim(int2str(e%iZ))
            case ('E'); if (e%iE > 0)  q = trim(q)//' E'//trim(int2str(e%iE))
            end select
        end do
        if (e%mec) q = trim(q)//' MEC'
    end function

    ! Back-compat wrapper: add an objective term (the old "operand").
    subroutine addOperand(name, targ)
        character(len=*) :: name
        real(long), optional :: targ
        real(long) :: t

        t = 0.0_long
        if (present(targ)) t = targ
        call addMeritEntry(name, ID_ROLE_OBJECTIVE, t)

    end subroutine

    ! Back-compat wrapper: add/update a constraint from its CLI spelling.
    subroutine addConstraint(name, val, strType, idxToUpdate, iS, iW, iZ, iS2, iW2, iF, iR, mec, iE, &
    &                        hasH, hx, hy)
        character(len=*) :: name
        real(long) :: val
        character(len=1) :: strType ! Either >, < =
        integer, optional :: idxToUpdate
        integer, intent(in), optional :: iS, iW, iZ, iS2, iW2, iF, iR, iE
        logical, intent(in), optional :: mec
        logical, intent(in), optional :: hasH
        real(long), intent(in), optional :: hx, hy
        integer :: conType

        select case (strType)
        case('=')
            conType = ID_CON_EXACT
        case('>')
            conType = ID_CON_GREATER_THAN
        case('<')
            conType = ID_CON_LESS_THAN
        case default
            call LogTermUser("Error in addConstraint type!  Only support =, >, < at this type")
            return
        end select

        call addMeritEntry(name, ID_ROLE_CONSTRAINT, val, conType=conType, &
        &                  idxToUpdate=idxToUpdate, iS=iS, iW=iW, iZ=iZ, &
        &                  iS2=iS2, iW2=iW2, iF=iF, iR=iR, mec=mec, iE=iE, hasH=hasH, hx=hx, hy=hy)

    end subroutine

    ! @NAME == text: store (or replace) a user-defined constraint and make
    ! @NAME an operand (AUT @NAME = v, EVA (@NAME)).
    subroutine defineUDC(name, text, ok)
        character(len=*), intent(in) :: name, text
        logical, intent(out) :: ok
        integer :: i, k
        ok = .false.
        k = 0
        do i = 1, nUDC
            if (udcNames(i) == name) k = i
        end do
        if (k == 0) then
            if (nUDC >= MAX_UDC) return
            nUDC = nUDC + 1
            k = nUDC
            udcNames(k) = name
            do i = 1, size(evaluators)
                if (len_trim(evaluators(i)%name) == 0) then
                    evaluators(i)%name = name
                    evaluators(i)%func => getUDCConstraint
                    exit
                end if
            end do
        end if
        udcText(k) = text
        ok = .true.
    end subroutine defineUDC

    function isNameInEvaluatorList(name) result(idx)
        character(len=*) :: name
        integer :: i
        integer :: idx

        idx = 0
        do i=1,size(evaluators)
            if (name == evaluators(i)%name) then
                ! Found value
                idx = i
                return
            end if
        end do
    end function


    subroutine updateLensDuringOptimization(x)
        use type_utils
        use mod_kdp_api, only: kdp_lens_begin, kdp_chg, kdp_lens_cmd, kdp_lens_end, &
                               kdp_silent_begin, kdp_silent_end
        real(long), dimension(:) :: x

        integer :: i

        ! Suppress trace chatter (TIR/ray-failure spam from the EOS
        ! auto-aperture trace on intermediate geometries) exactly as the old
        ! per-command PROCESSILENT wrappers did.  Single set/restore pair --
        ! nothing inside redirects output itself.
        call kdp_silent_begin()

        ! Variables are applied through mod_kdp_api: the exact real64 value
        ! lands in W1 with no text round-trip.  (The old PROCESSILENT path
        ! formatted through real2str; its default F9.5 quantized at 1e-5 and
        ! the lens never changed -- the frozen-lens bug.)
        call kdp_lens_begin()
        do i=1,nV
            call kdp_chg(VARS(i,1))
            call applyVariable(VARS(i,1), VARS(i,2), x(i)*varScaleOf(i))
        end do

        ! CRITICAL: refreshAll rebuilds the typed surface store from the
        ! just-updated ALENS before the finalizing EOS traces.  The paraxial
        ! trace (EFL etc.) and the real-ray trace (SPO) refract through
        ! ldm%surfaces geometry, and the same-topology LNSEOS path
        ! deliberately does not rebuild it -- without this refresh every
        ! merit evaluation saw the ORIGINAL lens and slsqp aborted with
        ! "positive directional derivative" (the optimizer never worked for
        ! curvature/thickness variables).
        call kdp_lens_end(refreshAll=.TRUE.)

        call kdp_silent_end()

    end subroutine

    ! Apply one variable's value at lens-update level (CHG already done).
    ! Tilt/decenter values use the KDP words XD/YD/ZD/ALPHA/BETA/GAMMA; a
    ! pivot coordinate re-sends the whole PIVOT (KDP takes all three) and
    ! puts back the decenters, which PIVOT clears.
    subroutine applyVariable(s, code, v)
        use mod_kdp_api, only: kdp_lens_cmd
        use mod_surface, only: surf_pivot_x, surf_pivot_y, surf_pivot_z, &
        &                      surf_focus_dx, surf_focus_dy, surf_focus_dz, surf_fict_n, surf_fict_v
        integer, intent(in) :: s, code
        real(long), intent(in) :: v
        real(long) :: p(3), d(3), nd, vd
        character(len=20) :: lbl
        select case (code)
        case (VAR_GLN, VAR_GLV)
            ! the model glass, with the other of nd/vd as it is
            nd = surf_fict_n(s); vd = surf_fict_v(s)
            if (code == VAR_GLN) nd = v
            if (code == VAR_GLV) vd = v
            write(lbl, '("D",I0,".",I0)') nint((nd - 1.0_long)*1000), nint(vd*10)
            call kdp_lens_cmd('MODEL', wq=trim(lbl), w1=nd, w2=vd)
        case (VAR_ADE); call kdp_lens_cmd('ALPHA', w1=v)
        case (VAR_CDE); call kdp_lens_cmd('GAMMA', w1=v)
        case (VAR_XOD:VAR_ZOD)
            p = [surf_pivot_x(s), surf_pivot_y(s), surf_pivot_z(s)]
            d = [surf_focus_dx(s), surf_focus_dy(s), surf_focus_dz(s)]
            p(code - VAR_XOD + 1) = v
            call kdp_lens_cmd('PIVOT', w1=p(1), w2=p(2), w3=p(3))
            if (d(1) /= 0.0_long) call kdp_lens_cmd('XD', w1=d(1))
            if (d(2) /= 0.0_long) call kdp_lens_cmd('YD', w1=d(2))
            if (d(3) /= 0.0_long) call kdp_lens_cmd('ZD', w1=d(3))
        case default
            call kdp_lens_cmd(trim(getVarKdpCmd(code)), w1=v)
        end select
    end subroutine

    ! Current value of a tilt/decenter/pivot variable on surface s.  The
    ! decenters are the entered ("focus") copies: on a pivoted surface the
    ! decenters in use are derived from the pivot.
    real(long) function tiltVarValue(s, code)
        use mod_surface, only: surf_focus_dx, surf_focus_dy, surf_focus_dz, &
        &                      surf_alpha, surf_beta, surf_gamma, &
        &                      surf_pivot_x, surf_pivot_y, surf_pivot_z
        integer, intent(in) :: s, code
        select case (code)
        case (VAR_XDE); tiltVarValue = surf_focus_dx(s)
        case (VAR_YDE); tiltVarValue = surf_focus_dy(s)
        case (VAR_ZDE); tiltVarValue = surf_focus_dz(s)
        case (VAR_ADE); tiltVarValue = surf_alpha(s)
        case (VAR_BDE); tiltVarValue = surf_beta(s)
        case (VAR_CDE); tiltVarValue = surf_gamma(s)
        case (VAR_XOD); tiltVarValue = surf_pivot_x(s)
        case (VAR_YOD); tiltVarValue = surf_pivot_y(s)
        case (VAR_ZOD); tiltVarValue = surf_pivot_z(s)
        case default;   tiltVarValue = 0.0_long
        end select
    end function

    ! Scale of each variable: its starting magnitude, but at least a typical
    ! size for its kind (curvature 1e-3 = a 1 m radius, thickness 1, conic
    ! 0.1, asphere term of order 2m: 1e-3**m).
    subroutine setVariableScales(x)
        use zoa_ui, only: VAR_CURV, VAR_THI, VAR_K, VAR_A4, VAR_A20, VAR_XDE, VAR_ZOD
        real(long), dimension(:), intent(in) :: x
        real(long) :: floorV
        integer :: i, m
        if (allocated(varScale)) deallocate(varScale)
        allocate(varScale(nV))
        do i = 1, nV
            select case (VARS(i,2))
            case (VAR_CURV); floorV = 1.0e-3_long
            case (VAR_THI);  floorV = 1.0_long
            case (VAR_K);    floorV = 0.1_long
            case (VAR_XDE:VAR_ZOD); floorV = 1.0_long   ! 1 lens unit / 1 degree
            case (VAR_A4:VAR_A20)
                m = VARS(i,2) - VAR_A4 + 2          ! A4 -> m=2 (order 4)
                floorV = (1.0e-3_long)**m
            case default;    floorV = 1.0_long
            end select
            varScale(i) = max(abs(x(i)), floorV)
        end do
    end subroutine

    real(long) function varScaleOf(i)
        integer, intent(in) :: i
        varScaleOf = 1.0_long
        if (allocated(varScale)) then
            if (i <= size(varScale)) varScaleOf = varScale(i)
        end if
    end function

    function getLowerBounds() result(lbArr)
        real(long), dimension(nV) :: lbArr
        integer :: i

        do i=1,nV
            lbArr(i) = -.1*huge(0.0_long)
        end do
        
    end function

    function getUpperBounds() result(ubArr)
        implicit none
        real(long), dimension(nV) :: ubArr
        integer :: i

        do i=1,nV
            ubArr(i) = 0.1*huge(0.0_long)
        end do
        
    end function  
    
    function getNumberofEqualityConstraints() result(neq)
        implicit none
        integer :: neq
        integer :: i

        neq = 0
        do i=1,nM
            if (meritInUse(i)%role == ID_ROLE_CONSTRAINT .and. &
            &   meritInUse(i)%conType == ID_CON_EXACT) neq = neq+1
        end do

    end function

    subroutine updateOptimVarsNew(varName, s0, sf, intCode)
        use type_utils
        character(len=*) :: varName
        integer, intent(in) :: s0, sf, intCode
        integer :: i, VAR_CODE

        select case (varName)
        case('THC')
            VAR_CODE = VAR_THI
        case('CCY')
            VAR_CODE = VAR_CURV
        case('KC')
            VAR_CODE = VAR_K
        case('AC')
            VAR_CODE = VAR_A4
        case('BC')
            VAR_CODE = VAR_A6
        case('CC')
            VAR_CODE = VAR_A8
        case('DC')
            VAR_CODE = VAR_A10
        case('EC')
            VAR_CODE = VAR_A12
        case('FC')
            VAR_CODE = VAR_A14
        case('GC')
            VAR_CODE = VAR_A16
        case('HC')
            VAR_CODE = VAR_A18
        case('XDC', 'YDC', 'ZDC', 'ADC', 'BDC', 'CDC', 'XOC', 'YOC', 'ZOC')
            VAR_CODE = VAR_XDE + findloc(TILT_VAR_NAMES, varName, dim=1) - 1
        case('IC')
            VAR_CODE = VAR_A20
        ! 'GLC' itself (VAR_GLA) is lens-editor bookkeeping; the glass
        ! variables are the model glass's nd and vd (GLC [IND|DLN]).
        case('GLCN')
            VAR_CODE = VAR_GLN
        case('GLCV')
            VAR_CODE = VAR_GLV
        case default
            return
        end select

        ! New Code
        select case (intCode)

        case(0) ! Make Variable
            if (s0==sf) then
                call addOptimVariable(s0,VAR_CODE)
            else
                do i=s0,sf
                    call addOptimVariable(i,VAR_CODE)
                end do
            end if

        end select
        ! Any code (0 = vary, 100 = remove): the count follows ldm%vars.
        call recountOptimVars()
    end subroutine


    subroutine updateThiOptimVarsNew(s0, sf, intCode)
        use type_utils
        integer, intent(in) :: s0, sf, intCode
        integer :: i

        ! New Code
        select case (intCode)

        case(0) ! Make Variable
            if (s0==sf) then
                call addOptimVariable(s0,VAR_THI)
                !CALL PROCESKDP('UPDATE VARIABLE ; TH, '//trim(int2str(s0))//'; EOS ')
            else
                !call PROCESKDP('UPDATE VARIABLE')
                do i=s0,sf
                    call addOptimVariable(i,VAR_THI)
                    !CALL PROCESKDP('TH, '//trim(int2str(i)))
                end do
                !call PROCESKDP('EOS')
            end if

        end select

    end subroutine

    !TODO:  Refactor with updateThiOptimVars
    subroutine updateCurvOptimVarsNew(s0, sf, intCode)
        use type_utils
        integer, intent(in) :: s0, sf, intCode
        integer :: i

        ! New Code
        select case (intCode)

        case(0) ! Make Variable
            if (s0==sf) then
                call addOptimVariable(s0,VAR_CURV)
                !CALL PROCESKDP('UPDATE VARIABLE ; TH, '//trim(int2str(s0))//'; EOS ')
            else
                !call PROCESKDP('UPDATE VARIABLE')
                do i=s0,sf
                    call addOptimVariable(i,VAR_CURV)
                    !CALL PROCESKDP('TH, '//trim(int2str(i)))
                end do
                !call PROCESKDP('EOS')
            end if

        end select


    end subroutine    

    ! function gatherInitialValues() result(x)
    !     use mod_lens_data_manager

    !     implicit none
    !     real(long), dimension(nV) :: x
    !     integer :: i

    !     do i=1,nV

    !         ! Store current values
    !         select case(VARS(i,2))
    !         case(VAR_CURV)
    !             VARDATA(i,1) = ldm%getSurfCurv(VARS(i,1))

    !         case(VAR_THI)
    !             VARDATA(i,1) = ldm%getSurfThi(VARS(i,1))
            
    !         end select
    !     end do

    !     x = VARDATA(1:nV,1)

        

    ! end function

    function getVarCmd(int_code) result(outCmd)
        integer :: int_code
        character(len=4) :: outCmd
        ! CODE V variable-code commands for the asphere coefficients A4..A20
        character(len=2), parameter :: asphVarCmds(9) = &
            ['AC','BC','CC','DC','EC','FC','GC','HC','IC']

        outCmd = ''
        select case (int_code)
        case(VAR_CURV)
            outCmd = 'CCY'
        case(VAR_THI)
            outCmd = 'THC'
        case(VAR_K)
            outCmd = 'KC'
        case(VAR_A4:VAR_A20)
            outCmd = asphVarCmds(int_code - VAR_A4 + 1)
        case(VAR_XDE:VAR_ZOD)
            outCmd = TILT_VAR_NAMES(int_code - VAR_XDE + 1)
        case(VAR_GLN, VAR_GLV)
            outCmd = 'GLC'
        end select

    end function

    ! KDP set-command used to apply a variable's value during optimization.
    function getVarKdpCmd(int_code) result(outCmd)
        integer :: int_code
        character(len=4) :: outCmd
        ! KDP asphere coefficient commands for A4..A20
        character(len=2), parameter :: asphKdpCmds(9) = &
            ['AD','AE','AF','AG','AH','AI','AJ','AK','AL']

        outCmd = ''
        select case (int_code)
        case(VAR_CURV)
            outCmd = 'CV'
        case(VAR_THI)
            outCmd = 'TH'
        case(VAR_K)
            outCmd = 'CCK'
        case(VAR_A4:VAR_A20)
            outCmd = asphKdpCmds(int_code - VAR_A4 + 1)
        case(VAR_XDE); outCmd = 'XD'
        case(VAR_YDE); outCmd = 'YD'
        case(VAR_ZDE); outCmd = 'ZD'
        case(VAR_ADE); outCmd = 'ALPH'      ! see applyVariable: ALPHA
        case(VAR_BDE); outCmd = 'BETA'
        case(VAR_CDE); outCmd = 'GAMM'      ! see applyVariable: GAMMA
        end select

    end function

    subroutine genSaveOutputText(self, fID)
        use type_utils

        implicit none
        class(optimizer) :: self
        integer :: fID
        integer :: i, f, r
        character(len=1) :: q
        real(long),dimension(nV,3) :: VARDATA

        if (nV > 0 .OR. nM > 0 .OR. genSettingsModified()) then
            write(fID, *) "! Merit"
        if (nV > 0) then
                ! No guarantee that var data has been gathered so do this first.  Don't need
                ! VARDATA but I am kinda stuck with it so receive it here

                VARDATA = optim%gatherVariableData()
                ! Once VARS is properly populated, spit it out
                do i=1,nV
                    select case (VARS(i,2))
                    case (VAR_GLN)
                        write(fID,*) "GLC S"//trim(int2str(VARS(i,1)))//" IND 0"
                    case (VAR_GLV)
                        write(fID,*) "GLC S"//trim(int2str(VARS(i,1)))//" DLN 0"
                    case default
                        write(fID,*) trim(getVarCmd(VARS(i,2)))//" S"//trim(int2str(VARS(i,1)))//" 0"
                    end select
                end do
            end if
            if (nM > 0 .OR. genSettingsModified()) then
                write(fID, *) "TAR"
            ! user reference rays first (RAY Rk Fj x y): the terms below may
            ! use them
            do f = 1, size(optim%userRayDefined, 2)
                do r = 6, 9
                    if (optim%userRayDefined(r, f)) write(fID, *) "RAY R"//trim(int2str(r))// &
                    &  " F"//trim(int2str(f))//" "//trim(compactReal(optim%userRayPupil(1, r, f), 15))// &
                    &  " "//trim(compactReal(optim%userRayPupil(2, r, f), 15))
                end do
            end do
            ! pupil points (ENT Ei [VIG] x y), for the OPD Ei terms below
            do r = 1, MAX_ENT
                if (.not. optim%entDefined(r)) cycle
                if (optim%entVig(r)) then
                    write(fID, *) "ENT E"//trim(int2str(r))//" VIG "// &
                    &  trim(compactReal(optim%entPupil(1, r), 15))//" "//trim(compactReal(optim%entPupil(2, r), 15))
                else
                    write(fID, *) "ENT E"//trim(int2str(r))//" "// &
                    &  trim(compactReal(optim%entPupil(1, r), 15))//" "//trim(compactReal(optim%entPupil(2, r), 15))
                end if
            end do
            ! Objective terms first, then constraints (preserves the historical
            ! file order).  Objective line: NAME targ weight; the loader treats
            ! a bare numeric second token as an objective add (weight optional,
            ! so pre-weight files still load).
            do i=1,nM
                if (meritInUse(i)%role == ID_ROLE_OBJECTIVE .and. .not. meritInUse(i)%fromWTC) then
                  write(fID, *) trim(meritInUse(i)%name)//trim(meritQualText(meritInUse(i)))// &
                  &  " "//real2str(meritInUse(i)%targ)//" "//trim(saveNum(meritInUse(i)%weight))
                end if
            end do
            do i=1,nM
                if (meritInUse(i)%fromWTC) then
                  write(fID, *) trim(meritInUse(i)%name)//trim(meritQualText(meritInUse(i)))// &
                  &  " = "//real2str(meritInUse(i)%targ)
                  write(fID, *) "WTC "//real2str(meritInUse(i)%weight)
                end if
            end do
            do i=1,nM
                if (meritInUse(i)%role == ID_ROLE_CONSTRAINT) then
                    q = meritInUse(i)%getConstraintTypeAsText()
                    write(fID,*) trim(meritInUse(i)%name)//trim(meritQualText(meritInUse(i)))// &
                    &  " "//q//" "//real2str(meritInUse(i)%targ)
                end if
            end do
            do i=1,nM
                if (meritInUse(i)%role == ID_ROLE_DISPLAY) then
                    write(fID,*) "DSP "//trim(meritInUse(i)%name)//trim(meritQualText(meritInUse(i)))
                end if
            end do
            ! Non-default general-constraint settings (loop commands).
            if (optim%mxt /= GEN_MXT_DEFAULT) write(fID,*) "MXT "//real2str(optim%mxt)
            if (optim%mnt /= GEN_MNT_DEFAULT) write(fID,*) "MNT "//real2str(optim%mnt)
            if (optim%mne /= GEN_MNE_DEFAULT) write(fID,*) "MNE "//real2str(optim%mne)
            if (optim%mna /= GEN_MNA_DEFAULT) write(fID,*) "MNA "//real2str(optim%mna)
            if (optim%mae /= GEN_MAE_DEFAULT) write(fID,*) "MAE "//real2str(optim%mae)
            if (.not. optim%genConOn)     write(fID,*) "GENCON NO"
            if (optim%imp /= IMP_DEFAULT) write(fID,'(A,ES15.8)') " IMP ", optim%imp
            if (optim%mxc /= MXC_DEFAULT) write(fID,'(A,I0)') " MXC ", optim%mxc
            if (optim%mnc /= MNC_DEFAULT) write(fID,'(A,I0)') " MNC ", optim%mnc
            if (optim%interactive) write(fID,'(A)') " INT Y"
            select case (optim%errMode)
            case (ERR_CDV); write(fID,'(A)') " ERR CDV"
            case (ERR_USR); write(fID,'(A)') " ERR USR"
            case (ERR_BTH); write(fID,'(A)') " ERR BTH"
            case (ERR_CON); write(fID,'(A)') " ERR CON"
            end select
            if (optim%cdvDel /= CDV_DEL_DEFAULT) write(fID,*) "DEL "//real2str(optim%cdvDel)
            if (optim%cdvWta /= CDV_WTA_DEFAULT .or. optim%cdvWtaSet) write(fID,*) "WTA "//real2str(optim%cdvWta)
            if (optim%cdvWfr) write(fID,'(A)') " WFR Y"
            if (optim%cdvObs /= CDV_OBS_DEFAULT) write(fID,*) "OBS "//real2str(optim%cdvObs)
            select case (optim%cdvPattern)
            case (CDV_SAP); write(fID,'(A)') " SAP Y"
            case (CDV_MER); write(fID,'(A)') " MER Y"
            case (CDV_SAG); write(fID,'(A)') " SAG Y"
            end select
            write(fID, *) "GO"
        end if
        end if


    end subroutine

    ! A number for the save file: real2str's fixed 5 decimals when they hold
    ! the value exactly (so existing files are unchanged), otherwise full
    ! precision (the wavefront wizard's quadrature weights).
    function saveNum(v) result(t)
        use type_utils, only: real2str, compactReal
        real(long), intent(in) :: v
        character(len=32) :: t
        real(long) :: back
        integer :: ios
        t = adjustl(real2str(v))
        read(t, *, iostat=ios) back
        if (ios /= 0 .or. abs(back - v) > 1.0e-12_long*max(1.0_long, abs(v))) t = compactReal(v, 15)
    end function

    subroutine freezeAllSurfaces(self)
        use mod_lens_data_manager
        implicit none
        class(optimizer) :: self
        integer :: i, j

        ! For now assume all variables are tied to surfaces.  Will need to revisit as more variables are supported

        nV = 0

        do i=0,ldm%getLastSurf()
            do j=1,ubound(ldm%vars, dim=2)
                if (ldm%vars(i,j) == 0 ) ldm%vars(i,j) = 100
            end do

        end do

        ! do i = nV,1,-1
        ! end do

    end subroutine freezeAllSurfaces

    ! Clears the WHOLE merit list (objective terms AND constraints).  Called by
    ! DCON ALL and therefore by the newlens.zoa lens-replacement reset -- this
    ! also fixes the historical stale-operand leak (nO was only ever reset in
    ! initializeOptimizer, so an old SPO target survived lens loads).
    ! The general-constraint settings also return to their defaults here so a
    ! modified MXT/MNE/... cannot leak across lens loads (a loaded lens's own
    ! values are re-applied by its saved merit block).
    subroutine removeAllConstraints(self)
        implicit none
        class(optimizer) :: self

        nM = 0
        lastMeritSet = 0
        self%mxt = GEN_MXT_DEFAULT
        self%mnt = GEN_MNT_DEFAULT
        self%mne = GEN_MNE_DEFAULT
        self%mna = GEN_MNA_DEFAULT
        self%mae = GEN_MAE_DEFAULT
        self%genConOn = .true.
        self%imp = IMP_DEFAULT
        self%mxc = MXC_DEFAULT
        self%mnc = MNC_DEFAULT
        self%interactive = .false.
        self%errMode = ERR_AUTO
        self%cdvDel = CDV_DEL_DEFAULT
        self%cdvWta = CDV_WTA_DEFAULT
        self%cdvObs = CDV_OBS_DEFAULT
        self%cdvPattern = CDV_GRID
        self%userRayDefined = .false.
        self%userRayPupil = 0.0_long
        self%cdvWfr = .false.
        self%cdvWtaSet = .false.
        self%entDefined = .false.
        self%entVig = .false.
        self%entPupil = 0.0_long

    end subroutine removeAllConstraints

    function gatherVariableData(self) result(VARDATA)
        use mod_lens_data_manager
        use mod_surface, only: surf_asphere_coeff, surf_fict_n, surf_fict_v
        implicit none
        class(optimizer) :: self
        real(long), dimension(nV,3) :: VARDATA
        integer :: i, j, ctr

        !nV = nV + 1
        !VARS(nV,1) = surf
        !VARS(nV,2) = int_code

        ! I don't like this but for live with it for now
        ctr = 0

        do i=0,ldm%getLastSurf()
            do j=1,ubound(ldm%vars,dim=2)
                if (j == VAR_GLA) cycle   ! not an optimizer variable (matches nV)
                if (ldm%vars(i,j) == 0) then
                    ctr = ctr + 1
                    VARS(ctr,1) = i
                    VARS(ctr,2) = j
        ! Store initial value and bounds
                    select case(j)
                    case(VAR_CURV)
                        VARDATA(ctr,1) = ldm%getSurfCurv(i)
                        VARDATA(ctr,2) = -0.1*huge(0.0_long)
                        VARDATA(ctr,3) = 0.1*huge(0.0_long)
                    case(VAR_THI)
                        VARDATA(ctr,1) = ldm%getSurfThi(i)
                        VARDATA(ctr,2) = -0.1*huge(0.0_long)
                        VARDATA(ctr,3) = 0.1*huge(0.0_long)
                    case(VAR_K)
                        VARDATA(ctr,1) = ldm%getConicConstant(i)
                        VARDATA(ctr,2) = -0.1*huge(0.0_long)
                        VARDATA(ctr,3) = 0.1*huge(0.0_long)
                    case(VAR_A4:VAR_A20)
                        ! Asphere coefficient A(2n): order = 4,6,..,20
                        VARDATA(ctr,1) = surf_asphere_coeff(i, 4 + 2*(j - VAR_A4))
                        VARDATA(ctr,2) = -0.1*huge(0.0_long)
                        VARDATA(ctr,3) = 0.1*huge(0.0_long)
                    case(VAR_XDE:VAR_ZOD)
                        VARDATA(ctr,1) = tiltVarValue(i, j)
                        VARDATA(ctr,2) = -0.1*huge(0.0_long)
                        VARDATA(ctr,3) = 0.1*huge(0.0_long)
                    ! glass: within a simple glass map (nd 1.4..2.1, vd 15..100)
                    case(VAR_GLN)
                        VARDATA(ctr,1) = surf_fict_n(i)
                        VARDATA(ctr,2) = 1.4_long
                        VARDATA(ctr,3) = 2.1_long
                    case(VAR_GLV)
                        VARDATA(ctr,1) = surf_fict_v(i)
                        VARDATA(ctr,2) = 15.0_long
                        VARDATA(ctr,3) = 100.0_long
                end select
                    
                end if
            end do
        end do

    end function

    ! All registered evaluator names (usable as either role).  The trailing
    ! blank entry is preserved for the UI dropdown convention (an empty final
    ! slot), matching the historical gatherConstraintNames behavior.
    function gatherEvaluatorNames() result(strNameList)
        character(len=4), dimension(:), allocatable :: strNameList
        integer :: ii, n_c

        do ii=1,size(evaluators)
           if (evaluators(ii)%name(1:2) == "") then
            n_c = ii
            exit
           end if
        end do

        allocate(character(len=4) :: strNameList(n_c))

        do ii=1,n_c
           strNameList(ii) = evaluators(ii)%name
        end do

    end function

    function gatherConstraintTypeNames() result(strNameList)
        character(len=1), dimension(3) :: strNameList

        strNameList(ID_CON_EXACT) = '='
        strNameList(ID_CON_GREATER_THAN) = '>'
        strNameList(ID_CON_LESS_THAN) = '<'

    end function    

    ! Delete merit entry idx (1-based position in the unified list) and shift
    ! the rest down.  Name kept for the DEL CON command path.
    subroutine deleteConstraint(idx)
        integer :: idx
        integer :: ii

        if(idx>0 .AND. idx<=nM) then
            do ii=idx,nM-1
                meritInUse(ii) = meritInUse(ii+1)
            end do
            nM = nM - 1
            lastMeritSet = 0
        end if

    end subroutine

end module
