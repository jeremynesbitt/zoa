!Notes:
!It should be true that surfaces start from 0.  curr_lens_data is not stored this way
!so this can lead to confusion

! Notes on longer term implementation.
! this holds a series of objects (surfaces)
! for zooms, then need and array of systems
! for saving, each object will have a genSavOutputText
! for ui, each object will have a get / set cmd stored for reading / writing
! things like solves, pickups, and apertures are separate objects?

module mod_lens_data_manager
    use iso_fortran_env, only: real64
    use global_widgets, only: curr_lens_data, curr_par_ray_trace, sysConfig
    use globals, only: long
    use zoa_ui
    use mod_surface_type, only: surface_type, sphere_surface, asphere_surface, surf_slot

    implicit none

    ! Requested surface type (CODE V SPH/CON/ASP), set by the type commands.
    ! AUTO derives the type from the surface data (see surfKind):  KDP marks a
    ! surface aspheric (ALENS(8)) for any conic, so the flag alone cannot tell
    ! a CON from an ASP.
    integer, parameter :: SURF_REQ_AUTO = 0, SURF_REQ_CON = 1, SURF_REQ_ASP = 2

    type lens_data_manager

    ! Per-surface variable codes, column = VAR_* code (see zoa-ui.f90):
    ! 1=CCY curvature, 2=THC thickness, 3=KC conic, 4..12=AC..IC asphere coeffs
    ! A4..A20.  Value 0 => variable, 100 => frozen (default).
    ! Hard code max of 500 surfaces.
    real(long), dimension(0:499,NUM_VAR_CODES) :: vars

    ! Persistent per-surface edge (physical) semi-aperture in Y.  0 => unset.
    ! Owned here (NOT ALENS) so it survives load_surfaces_from_alens() rebuilds;
    ! copied into surfaces(s)%s%clap%semi_edge_y after each rebuild.  Set via CIR EDG.
    real(real64), dimension(0:499) :: edge_semi_y = 0.0_real64

    ! Per-surface requested type (SURF_REQ_*).  Like edge_semi_y it is owned
    ! here (NOT ALENS) and survives load_surfaces_from_alens() rebuilds; it is
    ! shifted by typed_surface_inserted/deleted and cleared on a new lens.
    integer, dimension(0:499) :: surf_type_req = SURF_REQ_AUTO

    ! Array of surface type objects indexed 0:last_surf.
    ! Each slot holds an allocatable CLASS(surface_type) so surfaces can have
    ! different dynamic types (sphere_surface, asphere_surface, etc.).
    ! Populated by load_surfaces_from_alens(); accessed as surfaces(i)%s
    type(surf_slot), allocatable :: surfaces(:)

    contains
     procedure :: initialize => init_ldm
     procedure, public, pass(self) :: getSurfThi, setSurfThi
     procedure, public, pass(self) :: getSurfXDec, getSurfYDec
     procedure, public, pass(self) :: getSurfAutoSemiX, getSurfAutoSemiY
     procedure, public, pass(self) :: getEdgeSemiAperture, setEdgeSemiAperture
     procedure, public, pass(self) :: getEvalSemiDia, edge_thickness
     procedure, public, pass(self) :: getEdgeApertureScale, clearEdgeApertures
     procedure, public, pass(self) :: deleteAllApertures
     procedure, public, pass(self) :: getClearApertureForLensDraw
     procedure, public, pass(self) :: getSurfIdealEFL, getSurfSpecialType
     procedure, public, pass(self) :: isThiSolveOnSurf
     procedure, public, pass(self) :: isPIMSolveOnSurf
     procedure, public, pass(self) :: isYZCurvSolveOnSurf
     procedure, public, pass(self) :: getSurfCurv, getSurfRad
     procedure, public, pass(self) :: getConicConstant
     procedure, public, pass(self) :: getSurfIndex
     procedure, public, pass(self) :: getIndexRatio
     procedure, public, pass(self) :: getRefractionPowerFactor
     procedure, public, pass(self) :: getSurfDispersion
     procedure, public, pass(self) :: getLastSurf
     procedure, public, pass(self) :: getEFL
     procedure, public, pass(self) :: getTrackLength
     procedure :: getCurrentConfig
     procedure :: getSurfName, getSurfLabel
     procedure :: getStopSurf
     procedure :: isGlassSurf
     procedure :: getGlassName
     procedure :: updateOptimVars
     procedure :: refresh_typed_surf_asphere
     procedure :: surfKind, build_typed_surf, clearSurfaceTypes
     procedure :: setVarOnSurf
     procedure :: isSolveOnSurf, isPikupOnSurf, isPikupOnSurfJ, isVarOnSurf
     procedure :: getCCYCodeAsStr, getTHCCodeAsStr, getGLCCodeAsStr
     procedure :: getSurfacePointer, incrementSurfacePointer, setSurfacePointer
     procedure, public, pass(self) :: genSaveOutputText => genLDMSaveOutputText
     procedure :: outputPikupText, getSurfTypeName, getExtraParamCmd
     procedure :: getExtraParamKdpCmd, getExtraParamPikupQual, getExtraParamPikupIdx
     procedure, public, pass(self) :: removeAllSurfaceData
     procedure, public, pass(self) :: clearClearApertureData
     procedure, public, pass(self) :: clearObscurationData
     procedure, public, pass(self) :: clearGrtInitData
     procedure, public, pass(self) :: clearGratingData
     procedure, public, pass(self) :: clearToricData
     procedure, public, pass(self) :: clearTiltAngles
     procedure, public, pass(self) :: clearTiltDegAngles
     procedure, public, pass(self) :: clearGlobalCoordData
     procedure, public, pass(self) :: clearDecentData
     procedure, public, pass(self) :: clearPivotAndFocusData
     procedure, public, pass(self) :: initRefractiveIndices
     procedure, public, pass(self) :: clearCurvAndConic
     procedure, public, pass(self) :: clearAsphericCoeffs
     procedure, public, pass(self) :: clearAsphericData
     procedure, public, pass(self) :: clearClearApertureParams
     procedure, public, pass(self) :: clearObscurationShape
     procedure, public, pass(self) :: clearObscurationShapeParams
     procedure, public, pass(self) :: clearToricFlagAndCurv
     procedure, public, pass(self) :: clearTiltAlphaBetaGamma
     procedure, public, pass(self) :: clearTiltAnglesAndDecentValues
     procedure, public, pass(self) :: clearTiltAndDecentData
     procedure, public, pass(self) :: clearDecentFlagAndY
     procedure, public, pass(self) :: clearDecentValues
     procedure, public, pass(self) :: clearDecentAnamAndConfig
     procedure, public, pass(self) :: clearXDecentAnamAndConfig
     procedure, public, pass(self) :: clearSolvesAndSurfType
     procedure, public, pass(self) :: clearAnamorphicCoeffs
     procedure, public, pass(self) :: clearApertureRegion
     procedure, public, pass(self) :: clearPivotData
     procedure, public, pass(self) :: clearPivotXY
     procedure, public, pass(self) :: clearPivotAndHigherAspherics
     procedure, public, pass(self) :: clearHigherOrderAsphericCoeffs
     procedure, public, pass(self) :: clearDeformableData
     procedure, public, pass(self) :: clearFocusData
     procedure, public, pass(self) :: clearFocusAndTiltDegData
     procedure, public, pass(self) :: clearGlassColorData
     procedure, public, pass(self) :: clearMultiApertureData
     procedure, public, pass(self) :: clearArrayData
     procedure, public, pass(self) :: clearSpiderData
     procedure, public, pass(self) :: clearExtendedSurfaceData
     procedure, public, pass(self) :: clearAsphericCoeffsAndFlag
     procedure, public, pass(self) :: clearAnamorphicData
     procedure, public, pass(self) :: clearApertureTypeAndParams
     procedure, public, pass(self) :: clearApertureTypeAndAllParams
     procedure, public, pass(self) :: load_surfaces_from_alens
     procedure, public, pass(self) :: refresh_typed_surf_geom
     procedure, public, pass(self) :: setSurfaceType

    end type

    type(lens_data_manager) :: ldm

    

    contains
    subroutine init_ldm(self)
        class (lens_data_manager) :: self
        ! Set all vars to default
        ldm%vars(:,:) = 100
    
    end subroutine

    function getGlassName(self, idx) result(strGlassName)
        use DATLEN, only: GLANAM
        use type_utils, only: blankStr
        implicit none
        class(lens_data_manager) :: self
        integer :: idx
        character(len=15) :: strGlassName

        strGlassName = trim(GLANAM(idx,2))//'_'//trim(GLANAM(idx,1))

        ! Zero out if we get AIR or LAST SURFACE
        if (GLANAM(idx,2).EQ.'AIR') strGlassName = blankStr(len(strGlassName))
        if (GLANAM(idx,2).EQ.'LAST SURFACE') strGlassName = blankStr(len(strGlassName))        



    end function

    function isGlassSurf(self, idx) result(boolResult)
        use DATLEN, only: GLANAM
        class(lens_data_manager) :: self
        integer :: idx
        logical :: boolResult

        boolResult = .TRUE.
        if (GLANAM(idx,2) == 'AIR') boolResult = .FALSE.
        if (GLANAM(idx,2).EQ.'LAST SURFACE') boolResult = .FALSE.

    end function

    function getStopSurf(self) result(iStop)
        class(lens_data_manager) :: self
        integer :: iStop

        ! Since curr lens data is not a 0 indexed array, subtract 1
        iStop = curr_lens_data%ref_stop-1


    end function

    function getSurfName(self, idx) result(strName)
        class(lens_data_manager) :: self
        integer, intent(in) :: idx
        character(len=3) :: strName

        write(strName, '(I0.3)')  idx
        ! Handle Special surfaces
        if (idx==0) strName = 'OBJ'
        if (idx==self%getStopSurf()) strName = 'STO'
        if (idx==self%getLastSurf()) strName = 'IMG'

    end function
 
    function getSurfLabel(self, idx) result(strLabel)
        use DATLEN, only : LBL
        class(lens_data_manager) :: self
        integer, intent(in) :: idx
        character(len=80) :: strLabel

        strLabel = LBL(idx)(1:80)

    end function    

    !Sphere, Asphere, etc.  eventually need to compile a list of these
    !For UI selection
    function getSurfTypeName(self, idx) result(strName)
        use mod_surface, only: surf_is_asphere
        class(lens_data_manager) :: self
        integer, intent(in) :: idx
        character(len=20) :: strName

        ! Prefer the typed surface's name if available; fall back to ALENS flag.
        if (allocated(self%surfaces)) then
          if (idx >= lbound(self%surfaces,1) .and. idx <= ubound(self%surfaces,1)) then
            if (allocated(self%surfaces(idx)%s)) then
              strName = trim(self%surfaces(idx)%s%type_name)
              return
            end if
          end if
        end if
        select case (self%surfKind(idx))
        case ('ASP'); strName = 'Asphere'
        case ('CON'); strName = 'Conic'
        case default; strName = 'Sphere'
        end select

    end function

    function getExtraParamCmd(self, surfIdx, colIdx) result(cmd)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, colIdx
        character(len=4) :: cmd

        cmd = ' '
        ! Read from typed surface if available.
        if (allocated(self%surfaces)) then
          if (surfIdx >= lbound(self%surfaces,1) .and. surfIdx <= ubound(self%surfaces,1)) then
            if (allocated(self%surfaces(surfIdx)%s)) then
              if (colIdx >= 1 .and. colIdx <= self%surfaces(surfIdx)%s%num_params) then
                cmd = trim(self%surfaces(surfIdx)%s%param_cmds(colIdx))
              end if
              return
            end if
          end if
        end if
        ! Fallback: hardcoded asphere table.
        if (trim(self%getSurfTypeName(surfIdx)) == 'Asphere') then
          block
            character(len=4), dimension(10) :: t = ['K   ','A   ','B   ','C   ','D   ', &
                                                     'E   ','F   ','G   ','H   ','I   ']
            if (colIdx >= 1 .and. colIdx <= size(t)) cmd = t(colIdx)
          end block
        end if

    end function

    ! KDP set-command for extra param colIdx on surfIdx (e.g. CCK, AD..AL).
    ! Blank => the surface type defines no such param / no KDP command.
    function getExtraParamKdpCmd(self, surfIdx, colIdx) result(cmd)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, colIdx
        character(len=4) :: cmd

        cmd = ' '
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        if (colIdx >= 1 .and. colIdx <= self%surfaces(surfIdx)%s%num_params) &
            cmd = trim(self%surfaces(surfIdx)%s%param_cmds_kdp(colIdx))
    end function

    ! PIKUP/PIKD qualifier word for extra param colIdx (e.g. CC, AD..AL).
    function getExtraParamPikupQual(self, surfIdx, colIdx) result(qual)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, colIdx
        character(len=4) :: qual

        qual = ' '
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        if (colIdx >= 1 .and. colIdx <= self%surfaces(surfIdx)%s%num_params) &
            qual = trim(self%surfaces(surfIdx)%s%param_pikup_qual(colIdx))
    end function

    ! PIKUP array J index for extra param colIdx (0 => no pickup support).
    function getExtraParamPikupIdx(self, surfIdx, colIdx) result(jIdx)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, colIdx
        integer :: jIdx

        jIdx = 0
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        if (colIdx >= 1 .and. colIdx <= self%surfaces(surfIdx)%s%num_params) &
            jIdx = self%surfaces(surfIdx)%s%param_pikup_idx(colIdx)
    end function

    function getCurrentConfig(self) result(cfg)
        class(lens_data_manager) :: self
        integer :: cfg

        cfg = 1 ! TODO:  Update when configs are fully supported

    end function

    function getLastSurf(self) result(Sf)
        class(lens_data_manager) :: self
        integer :: Sf

        Sf = curr_lens_data%num_surfaces-1

    end function

    function getSurfacePointer(self) result(idx)
        use DATLEN, only: SURF
        implicit none
        class(lens_data_manager) :: self 
        integer :: idx

        idx = SURF

    end function

    subroutine incrementSurfacePointer(self)
        use DATLEN, only: SURF
        implicit none
        class(lens_data_manager) :: self

        SURF = SURF + 1

    end subroutine

    subroutine setSurfacePointer(self, idx)
        use DATLEN, only: SURF
        implicit none
        class(lens_data_manager) :: self
        integer, intent(in) :: idx

        SURF = idx

    end subroutine

    ! Ray-traced (display-only) clear-aperture semi-extent for a surface, filled by
    ! check_clear_apertures.  Returns 0 if not computed / surface out of range.
    function getSurfAutoSemiY(self, surfIdx) result(semi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64) :: semi
        semi = 0.0_real64
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        semi = self%surfaces(surfIdx)%s%clap%auto_semi_y
    end function

    ! Raw per-surface edge semi-aperture (Y).  0 => unset (caller applies the
    ! system default edge scale factor).  Reads the typed clear_aperture.
    function getEdgeSemiAperture(self, surfIdx) result(semi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64) :: semi
        semi = 0.0_real64
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        semi = self%surfaces(surfIdx)%s%clap%semi_edge_y
    end function

    ! Semi-diameter used for edge-thickness evaluation on surface surfIdx:
    ! the explicit edge aperture (CIR EDG) if set, else the ray-traced auto
    ! extent (caller must have run check_clear_apertures for that to be
    ! current).  0 => nothing known about this surface's aperture.
    function getEvalSemiDia(self, surfIdx) result(semi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64) :: semi
        semi = self%getEdgeSemiAperture(surfIdx)
        if (semi <= 0.0_real64) semi = self%getSurfAutoSemiY(surfIdx)
    end function

    ! Edge thickness of the gap between surfaces surfIdx and surfIdx+1,
    ! evaluated at radial height rho:
    !     edge = thi(surfIdx) - sag_k(rho^2) + sag_{k+1}(rho^2)
    ! (biconvex element => edge < center).  Sags come from the typed surface
    ! objects' sag() methods (sphere/asphere; the same kernels the ray
    ! intersection uses).  Returns the center thickness unchanged if the typed
    ! store is missing either surface.
    function edge_thickness(self, surfIdx, rho) result(edge)
        use mod_surface, only: surf_thickness
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64), intent(in) :: rho
        real(kind=real64) :: edge, rho2

        edge = surf_thickness(surfIdx)
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx+1 > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        if (.not. allocated(self%surfaces(surfIdx+1)%s)) return

        rho2 = rho*rho
        edge = edge - self%surfaces(surfIdx)%s%sag(rho2) &
        &           + self%surfaces(surfIdx+1)%s%sag(rho2)
    end function

    subroutine setEdgeSemiAperture(self, surfIdx, val)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64), intent(in) :: val
        if (surfIdx < 0 .or. surfIdx > ubound(self%edge_semi_y,1)) return
        ! Persistent owner (survives load_surfaces_from_alens rebuilds)...
        self%edge_semi_y(surfIdx) = val
        ! ...and mirror onto the live typed surface if present.
        if (allocated(self%surfaces)) then
          if (surfIdx >= lbound(self%surfaces,1) .and. surfIdx <= ubound(self%surfaces,1)) then
            if (allocated(self%surfaces(surfIdx)%s)) &
              self%surfaces(surfIdx)%s%clap%semi_edge_y = val
          end if
        end if
    end subroutine

    ! Per-surface edge-aperture scale factor for lens drawing.  If the surface has
    ! an explicit edge semi-aperture, convert it to a factor relative to the clear
    ! (clipping) aperture; otherwise use the supplied system default factor.
    function getEdgeApertureScale(self, surfIdx, defaultFactor) result(sfi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64), intent(in) :: defaultFactor
        real(kind=real64) :: sfi, edgeSemi, clipSemi
        sfi = defaultFactor
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        edgeSemi = self%surfaces(surfIdx)%s%clap%semi_edge_y
        if (edgeSemi <= 0.0_real64) return                 ! unset -> default factor
        clipSemi = self%surfaces(surfIdx)%s%clap%display_semi_y()
        if (clipSemi <= 0.0_real64) return                 ! no clip to scale from
        sfi = edgeSemi / clipSemi
    end function

    ! Semi-aperture to DRAW for a surface in the lens layout (typed replacement
    ! for the raw ALENS(10)/ALENS(11) reads in the drawing routines).
    !   axis = 1 -> Y semi (clap dim1),  axis = 2 -> X semi (clap dim2)
    ! Returns the physical (edge) size: the clear aperture scaled by the surface's
    ! edge factor -- an explicit CIR EDG value if set, else defaultFactor.  The Y
    ! axis therefore returns the explicit edge value exactly when one is set.
    function getClearApertureForLensDraw(self, surfIdx, axis, defaultFactor) result(semi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, axis
        real(kind=real64), intent(in) :: defaultFactor
        real(kind=real64) :: semi, clipAxis, clipY, edgeY, factor
        semi = 0.0_real64
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        clipY = self%surfaces(surfIdx)%s%clap%dim1      ! ALENS(10): Y semi
        edgeY = self%surfaces(surfIdx)%s%clap%semi_edge_y
        if (edgeY > 0.0_real64 .and. clipY > 0.0_real64) then
          factor = edgeY / clipY                        ! explicit edge -> exact Y
        else
          factor = defaultFactor
        end if
        if (axis == 1) then
          clipAxis = clipY
        else
          clipAxis = self%surfaces(surfIdx)%s%clap%dim2  ! ALENS(11): X semi
        end if
        semi = clipAxis * factor
    end function

    ! Reset all per-surface edge apertures.  Called wherever the lens is replaced
    ! (see the unified-reset TODO in test/KNOWN_ISSUES.md).
    subroutine clearEdgeApertures(self)
        class(lens_data_manager) :: self
        integer :: s
        self%edge_semi_y = 0.0_real64
        if (allocated(self%surfaces)) then
          do s = lbound(self%surfaces,1), ubound(self%surfaces,1)
            if (allocated(self%surfaces(s)%s)) &
              self%surfaces(s)%s%clap%semi_edge_y = 0.0_real64
          end do
        end if
    end subroutine

    ! Delete every clear aperture AND edge aperture on all surfaces (DEL APE SA).
    ! Mirrors the per-surface CLAPD delete (ldm8.f90) across all surfaces.
    subroutine deleteAllApertures(self)
        use mod_surface, only: set_surf_clap_type, set_surf_multi_clap_flag
        class(lens_data_manager) :: self
        integer :: s
        do s = 0, self%getLastSurf()
            call set_surf_clap_type(s, 0)
            call set_surf_multi_clap_flag(s, 0)
            call self%clearClearApertureParams(s)
            call self%clearClearApertureData(s)
        end do
        call self%clearEdgeApertures()
    end subroutine

    function getSurfAutoSemiX(self, surfIdx) result(semi)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx
        real(kind=real64) :: semi
        semi = 0.0_real64
        if (.not. allocated(self%surfaces)) return
        if (surfIdx < lbound(self%surfaces,1) .or. surfIdx > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(surfIdx)%s)) return
        semi = self%surfaces(surfIdx)%s%clap%auto_semi_x
    end function

    function getSurfThi(self, surfIdx) result(thi)
        use mod_surface, only: surf_thickness
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: thi

        thi = surf_thickness(surfIdx)
        !thi = curr_lens_data%thicknesses(surfIdx+1)

    end function

    function getSurfXDec(self, surfIdx) result(xdec)
        use mod_surface, only: surf_decenter_x
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: xdec
        xdec = surf_decenter_x(surfIdx)
    end function

    function getSurfYDec(self, surfIdx) result(ydec)
        use mod_surface, only: surf_decenter_y
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: ydec
        ydec = surf_decenter_y(surfIdx)
    end function

    function getSurfIdealEFL(self, surfIdx) result(efl)
        use mod_surface, only: surf_ideal_efl
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: efl
        efl = surf_ideal_efl(surfIdx)
    end function

    function getSurfSpecialType(self, surfIdx) result(stype)
        use mod_surface, only: surf_special_type
        class(lens_data_manager) :: self
        integer :: surfIdx
        integer :: stype
        stype = surf_special_type(surfIdx)
    end function

    function getConicConstant(self, surfIdx) result(k)
        use mod_surface, only: surf_conic
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: k

        k = surf_conic(surfIdx)

    end function


    subroutine setSurfThi(self, surfIdx, thi)
        use mod_surface, only: set_surf_thickness
        implicit none
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: thi

        call set_surf_thickness(surfIdx, thi)
   
    end subroutine    

    function isThiSolveOnSurf(self, surfIdx) result(boolResult)
        use solve_manager, only: solve_code, SLV_YZ_THI_SLOT
        class(lens_data_manager) :: self
        integer :: surfIdx
        logical :: boolResult

        boolResult = (solve_code(surfIdx, SLV_YZ_THI_SLOT) /= 0)

    end function

    function isPIMSolveOnSurf(self, surfIdx) result(boolResult)
        use solve_manager, only: solve_code, SLV_YZ_THI_SLOT
        class(lens_data_manager) :: self
        integer :: surfIdx
        logical :: boolResult

        boolResult = (solve_code(surfIdx, SLV_YZ_THI_SLOT) == 1)

    end function

    function isYZCurvSolveOnSurf(self, surfIdx) result(boolResult)
        use solve_manager, only: solve_code, SLV_YZ_CURV_SLOT
        class(lens_data_manager) :: self
        integer :: surfIdx
        logical :: boolResult

        boolResult = (solve_code(surfIdx, SLV_YZ_CURV_SLOT) /= 0)

    end function

    function getSurfRad(self, surfIdx) result (rad)
        implicit none
        class(lens_data_manager) :: self
        integer :: surfIdx
        real(kind=real64) :: rad

        rad = curr_lens_data%radii(surfIdx+1)

    end function

    function getSurfCurv(self, surfIdx, useXZPlane) result(curv)
        use mod_surface, only: surf_toric_flag, surf_toric_curvature, &
                               surf_curvature, surf_asphere_coeff
        class(lens_data_manager) :: self
        integer :: surfIdx
        logical, optional :: useXZPlane
        real(kind=real64) :: curv

        ! TODO: clean this up, add XZ logic

        ! X-toric surfaces store the toric curvature at index 24
        if (surf_toric_flag(surfIdx) == 2) then
            curv = surf_toric_curvature(surfIdx)
        else
            ! Plano surfaces with a 2nd-order aspheric term store effective curvature there
            if (surf_curvature(surfIdx) == 0.0_real64 .and. &
                surf_asphere_coeff(surfIdx, 2) /= 0.0_real64) then
                curv = surf_asphere_coeff(surfIdx, 2) * 2.0_real64
            else
                curv = surf_curvature(surfIdx)
            end if
        end if

    end function 

    function getEFL(self) result(EFL)
        implicit none
        class(lens_data_manager) :: self
        real(kind=real64) :: EFL

        EFL = curr_par_ray_trace%EFL

    end function

    function getTrackLength(self) result (OAL)
        implicit none
        class(lens_data_manager) :: self
        real(kind=real64) :: OAL

        OAL = curr_par_ray_trace%OAL


    end function


    
    function getSurfIndex(self, surfIdx, lambdaIdx) result(index)        
        use DATLEN, only: ALENS
        class(lens_data_manager) :: self
        integer :: surfIdx
        integer, optional :: lambdaIdx
        real(kind=real64) :: index

        INTEGER :: WWVN, wl

        ! The wavelength number (default: the reference wavelength) maps to
        ! its ALENS index slot: 1-5 -> 46-50, 6-10 -> 71-75.  (Without
        ! lambdaIdx the number itself was used as the slot -- slot 1 is the
        ! curvature, so the "index" came back as the curvature; every caller
        ! passed lambdaIdx until the Petzval sum did not.)
        if (present(lambdaIdx)) then
            wl = lambdaIdx
        else
            wl = sysConfig%refWavelengthIndex
        end if
        WWVN = 46
        if (wl.GT.0.AND.wl.LT.6) WWVN = wl+45 ! From 46-50
        if (wl.GT.5.AND.wl.LT.11) WWVN = wl+65 ! From 71-75

        index = ALENS(WWVN,surfIdx)

    end function

    function getIndexRatio(self, surfPrev, surfCurr, wlNum) result(ratio)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfPrev, surfCurr, wlNum
        real(kind=real64) :: ratio
        ratio = self%getSurfIndex(surfPrev, wlNum) / self%getSurfIndex(surfCurr, wlNum)
    end function

    function getRefractionPowerFactor(self, surfPrev, surfCurr, wlNum) result(factor)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfPrev, surfCurr, wlNum
        real(kind=real64) :: factor
        factor = (self%getSurfIndex(surfCurr, wlNum) - self%getSurfIndex(surfPrev, wlNum)) / &
                 self%getSurfIndex(surfCurr, wlNum)
    end function

    function getSurfDispersion(self, surfIdx, wl1Num, wl2Num) result(disp)
        class(lens_data_manager) :: self
        integer, intent(in) :: surfIdx, wl1Num, wl2Num
        real(kind=real64) :: disp
        disp = self%getSurfIndex(surfIdx, wl1Num) - self%getSurfIndex(surfIdx, wl2Num)
    end function

    subroutine updateOptimVars(self, varName, s0,sf,intCode)
        use type_utils
        !use optim_types
        class(lens_data_manager) :: self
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
        case('GLC')
            VAR_CODE = VAR_GLA
        case('GLCN')                ! internal: GLC IND (nd)
            VAR_CODE = VAR_GLN
        case('GLCV')                ! internal: GLC DLN (vd)
            VAR_CODE = VAR_GLV
        case default
            return
        end select

        if (s0==sf) then
            call self%setVarOnSurf(s0, VAR_CODE, intCode)                                
        else
            do i=s0,sf
                call self%setVarOnSurf(i, VAR_CODE, intCode)    
            end do
        end if

     end subroutine

    function isVarOnSurf(self, surf, var_code) result(boolResult)
        class(lens_data_manager) :: self
        integer, intent(in) :: surf, var_code
        logical :: boolResult


        ! Default is false
        boolResult = .FALSE.

        if (self%vars(surf,var_code) /= 100) then
            boolResult = .TRUE.
        end if


    end function


    function isSolveOnSurf(self, surf, var_code) result(boolResult)
        class(lens_data_manager) :: self
        integer, intent(in) :: surf, var_code
        logical :: boolResult

        ! Default is false
        boolResult = .FALSE.

        select case (var_code)
        case (VAR_CURV)
            boolResult = self%isYZCurvSolveOnSurf(surf)
        case (VAR_THI)
            boolResult = self%isThiSolveOnSurf(surf)
        end select

    end function

    ! PIKUP array J index for a VAR_* code (0 => no pickup type for that code).
    ! Qualifier names resolved through the pickup_manager kind table.
    function varCodeToPikupJ(var_code) result(jIdx)
        use pickup_manager, only: pickup_j_from_qual
        integer, intent(in) :: var_code
        integer :: jIdx
        ! KDP qualifiers for the asphere coefficient variables A4..A20
        character(len=2), parameter :: asphQual(9) = &
            ['AD','AE','AF','AG','AH','AI','AJ','AK','AL']

        select case (var_code)
        case (VAR_CURV)
            jIdx = pickup_j_from_qual('RD')
        case (VAR_THI)
            jIdx = pickup_j_from_qual('TH')
        case (VAR_K)
            jIdx = pickup_j_from_qual('CC')
        case (VAR_A4:VAR_A20)
            jIdx = pickup_j_from_qual(asphQual(var_code - VAR_A4 + 1))
        case default
            jIdx = 0
        end select
    end function

    ! Direct PIKUP-existence check by PIKUP array J index (delegates to the
    ! pickup manager; kept as a type-bound convenience for existing callers).
    function isPikupOnSurfJ(self, sur, jIdx) result(boolResult)
        use pickup_manager, only: pickup_on_surf
        implicit none
        class(lens_data_manager) :: self
        integer, intent(in) :: sur, jIdx
        logical :: boolResult

        boolResult = pickup_on_surf(sur, jIdx)
    end function

    ! TODO:  Refactor with solve?
    function isPikupOnSurf(self, sur, var_code) result(boolResult)
        use DATLEN
        implicit none
        class(lens_data_manager) :: self
        integer, intent(in) :: sur, var_code
        logical :: boolResult

        boolResult = self%isPikupOnSurfJ(sur, varCodeToPikupJ(var_code))

    end function


    subroutine setVarOnSurf(self, surf, var_code, val)
        use type_utils, only: int2str
        implicit none

        class(lens_data_manager) :: self
        integer, intent(in) :: surf, var_code, val

        ! Make sure there are no solves or pickups on the surface.  

        if (self%isSolveOnSurf(surf, var_code)) then
            call logtermFOR("Error!  Cannot add variable to surface "//int2str(surf)//" due to presence of solve.  Please remove it first")
            return
        end if
        if (self%isPikupOnSurf(surf, var_code)) then
            call logtermFOR("Error!  Cannot add variable to surface "//int2str(surf)//" due to presence of solve.  Please remove it first")
            return
        end if


        ! Code is 0.  Place it in if var_code is within range
        if (var_code > 0 .and. var_code <= ubound(self%vars,dim=2)) then 
        self%vars(surf,var_code) = val
        ! Add variable count so optmizer knows
        ! Want to do it here but need to resolve circular dependency
        !call addOptimVariable(surf, var_code)

        end if
                     

    end subroutine

  

    ! These funcs are interfaces for printing info in SUR 
    function getCCYCodeAsStr(self, si) result(outStr)
        use type_utils

        implicit none
        
        class(lens_data_manager) :: self
        character(len=3) :: outStr
        integer :: si

        integer :: optimCode

        outStr = '100'

        outStr = int2str(INT(self%vars(si,1)))


    end function

    function getTHCCodeAsStr(self, si) result(outStr)
        use type_utils

        implicit none

        class(lens_data_manager) :: self
        character(len=3) :: outStr
        integer :: si

        integer :: optimCode

        outStr = '100'

        outStr = int2str(INT(self%vars(si,2)))


    end function

    ! Glass variable code (GLC) for the SUR SA table -- fills the GLC column
    ! the header has always announced.  Bookkeeping only for now: the
    ! optimizer has no glass-variable support yet.
    function getGLCCodeAsStr(self, si) result(outStr)
        use type_utils
        implicit none
        class(lens_data_manager) :: self
        character(len=3) :: outStr
        integer :: si

        outStr = int2str(INT(self%vars(si, VAR_GLA)))
    end function    

    ! Pickup save lines now live in the pickup manager; kept as a thin
    ! delegate so genLDMSaveOutputText's call sequence is unchanged.
    subroutine outputPikupText(self, fID)
        use pickup_manager, only: pickup_genSaveOutputText
        class(lens_data_manager) :: self
        integer :: fID

        call pickup_genSaveOutputText(fID)

    end subroutine


    subroutine genLDMSaveOutputText(self, fID, skip_alens_refresh, forCodeV)
        use type_utils, only: real2str, blankStr, int2str
        use zoa_file_handler, only: genOutputLineWithSpacing
        use mod_surface, only: surf_curvature, surf_radius, surf_thickness, surf_conic
        use solve_manager, only: SLV_YZ_THI_SLOT, SLV_YZ_CURV_SLOT
        class(lens_data_manager) :: self
        integer :: fID
        ! skip_alens_refresh: when .TRUE., skip the load_surfaces_from_alens() call.
        ! Used by undo_manager's write_snapshot to avoid reallocating ldm%surfaces
        ! mid-execution, which can cause check_clear_apertures (called by the next EOS)
        ! to run with freshly-zeroed surfaces and produce a corrupted PIM solve.
        logical, optional, intent(in) :: skip_alens_refresh
        ! forCodeV: a CODE V file (ZOA2CV), which gets no Zoa-only settings
        logical, optional, intent(in) :: forCodeV
        integer :: ii, jj
        character(len=1024) :: strSurfLine, strTHI, strRdy
        character(len=4) :: surfStr
        !character(len=80) :: glassStr
        logical :: rdmFlag
        logical :: skipRefresh

        rdmFlag = .TRUE.

        ! Refresh the typed surfaces from current ALENS so the clap data read below
        ! reflects any CIR/CLAP commands issued since the last lens load.
        ! Skipped when called from write_snapshot (skip_alens_refresh=.TRUE.) to
        ! prevent mid-execution ALENS corruption via check_clear_apertures.
        ! NOTE: Fortran .and. does not short-circuit, so an absent optional must
        ! not appear in the same expression as its present() check.
        skipRefresh = .FALSE.
        if (present(skip_alens_refresh)) skipRefresh = skip_alens_refresh
        if (.not. skipRefresh) then
            call self%load_surfaces_from_alens()
        end if

        ! the lens's private glasses (PRV ... END), before any surface names one
        block
            use glass_catalog, only: gc_prv_write_save
            call gc_prv_write_save(fID)
        end block

        ! Do Object SUrface
        strSurfLine = 'SO'
        write(strTHI, '(D23.15)') surf_thickness(0)
        if (surf_curvature(0) == 0.0_real64) then
          write(strRdy, '(D23.15)') 0.0d0
        else
          write(strRdy, '(D23.15)') surf_radius(0)
        end if
      
        if (rdmFlag) then
          if (curr_lens_data%thicknesses(1) > 1e11) then
          strSurfLine = genOutputLineWithSpacing(blankStr(1), 'SO', trim(strRdy), &
          & trim(strTHI), trim(saveGlassName(1)))
          else 
            strSurfLine = genOutputLineWithSpacing(blankStr(1), 'SO', trim(strRdy), &
            & trim(strTHI), trim(saveGlassName(1)))  
          end if
          !strSurfLine = 'SO'//blankStr(1)//trim(real2str(self%radii(1),4))//blankStr(1)// &
          !& trim(real2str(self%thicknesses(1),sci=.TRUE.))//blankStr(1)//trim(self%glassnames(1))
        else
          strSurfLine = 'SO'//blankStr(3)//real2str(curr_lens_data%curvatures(1),4)//blankStr(5)//real2str(curr_lens_data%thicknesses(1))// &
          & blankStr(5)//saveGlassName(1)    
        end if
        write(fID, '(A)') trim(strSurfLine)
      
        do ii=2,curr_lens_data%num_surfaces-1
          surfStr = 'S' !//trim(int2str(ii-1))
          !if (ii==2) surfStr = 'S1'
      
          !glassStr = self%glassnames(ii)
          !if (isModelGlass(glassStr)) glassStr = set 
          write(strTHI, '(D23.15)') surf_thickness(ii-1)
          if (surf_curvature(ii-1) == 0.0_real64) then
            write(strRdy, '(D23.15)') 0.0d0
          else
            write(strRdy, '(D23.15)') surf_radius(ii-1)
          end if
          if(rdmFlag) then
            strSurfLine = genOutputLineWithSpacing(blankStr(1), trim(surfStr), & 
            & trim(strRdy), trim(strTHI), & 
            & trim(saveGlassName(ii)))      
            !strSurfLine = 'S'//int2str(ii-1)//blankStr(3)//real2str(self%radii(ii),4)// &
            !& blankStr(5)//real2str(self%thicknesses(ii),4)// &
            !& blankStr(5)//self%glassnames(ii)
          else
            strSurfLine = 'S'//int2str(ii-1)//blankStr(3)//real2str(curr_lens_data%curvatures(ii),9)// &
            & blankStr(5)//trim(strTHI)// &
            & blankStr(5)//saveGlassName(ii)    
          end if      
          write(fID, '(A)') trim(strSurfLine)
          ! Check for ref stop
          if (curr_lens_data%ref_stop == ii) then
            strSurfLine = blankStr(2)//'STO'
            write(fID, '(A)') trim(strSurfLine)
          end if
          if (trim(ldm%getSurfLabel(ii-1)) .NE. ' ') then
            strSurfLine = blankStr(2)//'SLB "'//trim(ldm%getSurfLabel(ii-1))//""""
            write(fID, '(A)') trim(strSurfLine)
          end if
          
          ! Save an assigned clear aperture from the typed clap (circular for now;
          ! shape>=2 geometries are a TODO). Only ALENS-backed apertures (is_set)
          ! are persisted; ray-traced auto extents are not real apertures.
          if (allocated(ldm%surfaces)) then
            if (ii-1 <= ubound(ldm%surfaces,1)) then
              if (allocated(ldm%surfaces(ii-1)%s)) then
                call writeApertureSaveLines(fID, ii-1)
                ! Explicit edge (physical) aperture, if set.  Emitted without a
                ! surface qualifier so it attaches to the current surface being
                ! built (the surface pointer), like the CIR clear aperture above.
                if (ldm%surfaces(ii-1)%s%clap%semi_edge_y /= 0.0_real64) then
                  strSurfLine = blankStr(2)//'CIR EDG '// &
                  & trim(real2str(ldm%surfaces(ii-1)%s%clap%semi_edge_y, 10))
                  write(fID, '(A)') trim(strSurfLine)
                end if
              end if
            end if
          end if
      
          ! Surface type.  A conic is written as CODE V does (CON, then K);
          ! an asphere writes its ASP coefficient block, or a bare ASP when
          ! every coefficient is zero (otherwise it would reload as a CON).
          select case (self%surfKind(ii-1))
          case ('CON')
            write(fID, '(A)') blankStr(2)//'CON'
          case ('ASP')
            strSurfLine = curr_lens_data%genAsphereSavOutputText(ii-1, fID)
            if (len_trim(strSurfLine) == 0) write(fID, '(A)') blankStr(2)//'ASP'
          end select
      
          ! Do not like directly acccessing ALENS here.  THink I should move this func to lens_Data_manager
          if (curr_lens_data%isConicConstantOnSurface(ii-1)) then
            strSurfLine = blankStr(2)//'K '//trim(real2str(surf_conic(ii-1), sci=.TRUE.))
            write(fID, '(A)') trim(strSurfLine)
          end if
      
            ! Thickness solves (slot 6) are emitted inline: they reload fine
            ! mid-build (PY -> the historical "PIM" line; PCY/etc. now too).
            ! Curvature solves are deferred to a post-"GO" pass (see below).
            call writeSolveSaveLine(fID, curr_lens_data, ii, SLV_YZ_THI_SLOT)
            call writeDecenterSaveLines(fID, ii-1)

        end do
      
        ! Do Image SUrface.  
        write(strTHI, '(D23.15)') curr_lens_data%thicknesses(curr_lens_data%num_surfaces)
        if (rdmFlag) then
          strSurfLine = 'SI'//blankStr(2)//trim(real2str(curr_lens_data%radii(curr_lens_data%num_surfaces),4))//blankStr(3)// &
          & trim(strTHI)//blankStr(3)//saveGlassName(curr_lens_data%num_surfaces)
        else
          strSurfLine = 'SI'//blankStr(2)//trim(real2str(curr_lens_data%curvatures(curr_lens_data%num_surfaces),4))//blankStr(3)// &
          & trim(strTHI)//blankStr(3)//saveGlassName(curr_lens_data%num_surfaces)  
        end if
        write(fID, '(A)') trim(strSurfLine)
        call writeApertureSaveLines(fID, curr_lens_data%num_surfaces-1)
        call writeDecenterSaveLines(fID, curr_lens_data%num_surfaces-1)
      
      
        ! Gen pickup data
        ! iterate surfaces
        ! for each surface
        ! if any pickup type (list of pickups)
        ! gen pickup text
        ! Now that we are done send GO cmd to leave lens update level
        call self%outputPikupText(fID)
        write(fID, '(A)') "GO"

        ! Curvature solves (slot 8), emitted AFTER "GO" so they apply to the
        ! fully built & traced lens: an aplanatic curvature solve needs a
        ! marginal-ray trace of the complete system to establish and cannot be
        ! set mid-build.  Each line carries an explicit Sk (from
        ! solve_save_line), so order does not matter.  Kinds with no CODE V
        ! spelling (COCY/COCX) are skipped.
        do ii = 2, curr_lens_data%num_surfaces-1
          call writeSolveSaveLine(fID, curr_lens_data, ii, SLV_YZ_CURV_SLOT)
        end do

        ! bulk absorption in the ray energy (a Zoa setting, at CMD level)
        block
            use bulk_absorption, only: abs_on
            logical :: cv
            cv = .false.
            if (present(forCodeV)) cv = forCodeV
            if (abs_on .and. .not. cv) write(fID, '(A)') 'SET ABS Y'
        end block

        ! lens modules (CODE V syntax, so the same lines suit ZOA2CV)
        block
            use lens_module, only: lm_store, LM_FIELD_IMG
            use lens_module_math, only: lm_params
            type(lm_params) :: dflt
            integer :: s, j
            character(len=8) :: sk
            do s = 0, curr_lens_data%num_surfaces
                if (.not. lm_store(s)%active) cycle
                associate (p => lm_store(s))
                write(sk, '(A,I0)') 'S', s
                write(fID, '(A)') 'MOD '//trim(sk)
                if (p%efl /= 0.0d0) write(fID, '(A)') 'MFL '//trim(sk)//' '//num(p%efl)
                if (p%mff_set) write(fID, '(A)') 'MFF '//trim(sk)//' '//num(p%mff)
                if (p%mbf_set) write(fID, '(A)') 'MBF '//trim(sk)//' '//num(p%mbf)
                if (p%men /= 0.0d0) write(fID, '(A)') 'MEN '//trim(sk)//' '//num(p%men)
                if (p%mfd /= 0.0d0) then
                    if (p%mfd_kind == LM_FIELD_IMG) then
                        write(fID, '(A)') 'MFD '//trim(sk)//' IMG '//num(p%mfd)
                    else
                        write(fID, '(A)') 'MFD '//trim(sk)//' '//num(p%mfd)
                    end if
                end if
                if (p%med /= 0.0d0) write(fID, '(A)') 'MED '//trim(sk)//' '//num(p%med)
                if (any(p%mwl /= dflt%mwl)) write(fID, '(A)') 'MWL '//trim(sk)//' '// &
                    num(p%mwl(1))//' '//num(p%mwl(2))//' '//num(p%mwl(3))
                do j = 1, 15
                    if (p%c(j) /= 0.0d0) write(fID, '(A,I0,A)') 'MCO '//trim(sk)//' C', j, &
                        ' '//num(p%c(j))
                end do
                end associate
            end do
        end block

      contains

        ! x as the shortest fixed-point number that reads back exactly
        ! (50, 2.5, -200), else in full scientific notation
        function num(x) result(str)
            real(real64), intent(in) :: x
            character(len=:), allocatable :: str
            character(len=40) :: buf
            real(real64) :: back
            integer :: d, ios, n
            logical :: exact
            exact = .false.
            do d = 0, 15
                write(buf, '(F0.'//achar(48 + d/10)//achar(48 + mod(d, 10))//')') x
                read(buf, *, iostat=ios) back
                if (ios == 0 .and. back == x) then
                    exact = .true.
                    exit
                end if
            end do
            if (.not. exact) write(buf, '(ES24.16)') x
            buf = adjustl(buf)
            n = len_trim(buf)
            if (buf(n:n) == '.') n = n - 1
            str = buf(1:n)
        end function

        ! The glass of surface entry k (curr_lens_data numbering) as saved:
        ! name_CATALOG for a catalog glass, so a reload finds the same
        ! catalog rather than the first one in search order holding the name
        function saveGlassName(k) result(nm)
            use DATLEN, only: GLANAM
            use glass_manager, only: gdb
            integer, intent(in) :: k
            character(len=64) :: nm
            nm = curr_lens_data%glassnames(k)
            if (len_trim(nm) == 0) return
            ! a model glass as its exact nd:vd (its D-code label rounds them:
            ! a varied or converted glass came back changed)
            if (GLANAM(k-1,1)(1:5) == 'MODEL') then
                block
                    use mod_surface, only: surf_fict_n, surf_fict_v
                    use type_utils, only: compactReal
                    nm = trim(compactReal(surf_fict_n(k-1), 12))//':'// &
                    &    trim(compactReal(surf_fict_v(k-1), 12))
                end block
                return
            end if
            ! (a private glass is named bare, as CODE V does)
            if (gdb%isNameInCatalog(trim(GLANAM(k-1,1))) .and. GLANAM(k-1,1) /= 'PRV') &
                nm = trim(nm)//'_'//trim(GLANAM(k-1,1))
        end function saveGlassName

      end subroutine

      ! Surface s's clear aperture (obs = .false.) or obscuration (.true.)
      ! as KDP stores it: shape 0 none, 1 circle, 2 rectangle, 3 ellipse
      ! (4+ racetrack/polygons); Y and X semi-widths (a circle's radius in
      ! ys), Y and X decenters, rotation in degrees.
      subroutine get_aperture_spec(s, obs, shape, ys, xs, yd, xd, tilt)
        use mod_surface, only: surf_clap_type, surf_clap_dim, surf_clap_tilt, &
        &                      surf_coat_type, surf_cobs_poly
        integer, intent(in) :: s
        logical, intent(in) :: obs
        integer, intent(out) :: shape
        real(real64), intent(out) :: ys, xs, yd, xd, tilt
        if (obs) then
          ! COBS: type in ALENS 16 (accessor named for coatings), data 17..22
          shape = surf_coat_type(s)
          ys = surf_cobs_poly(s, 1); xs = surf_cobs_poly(s, 2)
          yd = surf_cobs_poly(s, 3); xd = surf_cobs_poly(s, 4)
          tilt = surf_cobs_poly(s, 6)
        else
          shape = surf_clap_type(s)
          ys = surf_clap_dim(s, 1); xs = surf_clap_dim(s, 2)
          yd = surf_clap_dim(s, 3); xd = surf_clap_dim(s, 4)
          tilt = surf_clap_tilt(s)
        end if
      end subroutine

      ! Surface s's clear aperture and obscuration as CODE V lines (no
      ! surface qualifier: they attach to the surface being built).
      ! Racetrack and polygon apertures have no CODE V form here and are not
      ! written.
      subroutine writeApertureSaveLines(fID, s)
        use type_utils, only: compactReal
        integer, intent(in) :: fID, s
        integer :: shape, k
        real(real64) :: ys, xs, yd, xd, tilt
        character(len=5) :: q

        do k = 1, 2
          call get_aperture_spec(s, k == 2, shape, ys, xs, yd, xd, tilt)
          q = ''
          if (k == 2) q = ' OBS'
          select case (shape)
          case (1)
            call line('CIR'//trim(q), ys)
          case (2)
            call line('REX'//trim(q), xs)
            call line('REY'//trim(q), ys)
          case (3)
            call line('ELX'//trim(q), xs)
            call line('ELY'//trim(q), ys)
          case default
            cycle
          end select
          if (xd /= 0.0_real64) call line('ADX'//trim(q), xd)
          if (yd /= 0.0_real64) call line('ADY'//trim(q), yd)
          if (tilt /= 0.0_real64) call line('ARO'//trim(q), tilt)
        end do

      contains

        subroutine line(nm, v)
          character(len=*), intent(in) :: nm
          real(real64), intent(in) :: v
          write(fID, '(A)') '  '//nm//' '//trim(compactReal(v, 15))
        end subroutine
      end subroutine

      ! Write surface s's decenter/tilt as CODE V lines with no surface
      ! qualifier (they attach to the surface being built): the decenter
      ! type first (DAR/BEN/REV/RET Sj -- KDP's TILT keeps any angles), then
      ! XDE/YDE/ZDE, then ADE/BDE/CDE.  KDP-only tilt kinds (RTILT, TILT
      ! AUTO/AUTOM) are written as their KDP command.
      subroutine writeDecenterSaveLines(fID, s)
        use mod_surface, only: surf_tilt_flag, surf_decenter_flag, surf_ret_surf_num, &
        &                      surf_tilt_return_flag, surf_global_dx, surf_global_dy, &
        &                      surf_global_dz, surf_global_alpha, surf_global_beta, &
        &                      surf_global_gamma, surf_pivot_flag, surf_pivot_axis, &
        &                      surf_pivot_x, surf_pivot_y, surf_pivot_z, &
        &                      surf_focus_dx, surf_focus_dy, surf_focus_dz, &
        &                      surf_decenter_x, surf_decenter_y, surf_decenter_z, &
        &                      surf_alpha, surf_beta, surf_gamma
        use type_utils, only: compactReal, int2str
        integer, intent(in) :: fID, s
        integer :: tf
        logical :: hasGlobal

        tf = surf_tilt_flag(s)
        ! A TILT RET is held resolved (tilt 1 + return flag, with the angles
        ! and decenters computed from surface Sj): save it as RET Sj alone.
        if (tf == 6 .or. (tf == 1 .and. surf_tilt_return_flag(s) == 1)) then
          write(fID, '(A)') '  RET S'//trim(int2str(surf_ret_surf_num(s)))
          return
        end if
        select case (tf)
        case (-1); write(fID, '(A)') '  RTILT'
        case (2);  write(fID, '(A)') '  TILT AUTO'
        case (3);  write(fID, '(A)') '  TILT AUTOM'
        case (4);  write(fID, '(A)') '  BEN'
        case (5);  write(fID, '(A)') '  DAR'
        case (7);  write(fID, '(A)') '  REV'
        end select
        if (surf_pivot_flag(s) == 1) then
          ! Tilt pivot point (KDP PIVOT = CODE V XOD/YOD/ZOD).  It goes
          ! before the decenters: setting it clears them.  On a pivoted
          ! surface the decenters in use are derived from the pivot; the
          ! entered ones are the "focus" copies.
          call valueLine('XOD', surf_pivot_x(s))
          call valueLine('YOD', surf_pivot_y(s))
          call valueLine('ZOD', surf_pivot_z(s))
          if (surf_pivot_axis(s) == 1) write(fID, '(A)') '  PIVAXIS NORMAL'
          call valueLine('XDE', surf_focus_dx(s))
          call valueLine('YDE', surf_focus_dy(s))
          call valueLine('ZDE', surf_focus_dz(s))
        else if (surf_decenter_flag(s) /= 0) then
          call valueLine('XDE', surf_decenter_x(s))
          call valueLine('YDE', surf_decenter_y(s))
          call valueLine('ZDE', surf_decenter_z(s))
        end if
        hasGlobal = surf_global_dx(s) /= 0.0_real64 .or. surf_global_dy(s) /= 0.0_real64 .or. &
        &           surf_global_dz(s) /= 0.0_real64 .or. surf_global_alpha(s) /= 0.0_real64 .or. &
        &           surf_global_beta(s) /= 0.0_real64 .or. surf_global_gamma(s) /= 0.0_real64
        if (tf /= 0 .and. tf /= 2 .and. tf /= 3) then
          ! (TILT AUTO/AUTOM compute their own angles.)
          call valueLine('ADE', surf_alpha(s))
          call valueLine('BDE', surf_beta(s))
          call valueLine('CDE', surf_gamma(s))
          ! KDP accepts global data only on a tilted surface: make sure the
          ! tilt is restored even when every angle is zero.
          if (hasGlobal .and. surf_alpha(s) == 0.0_real64 .and. surf_beta(s) == 0.0_real64 &
          &   .and. surf_gamma(s) == 0.0_real64) write(fID, '(A)') '  ADE 0'
          ! Global offsets (KDP; no CODE V equivalent -- CODE V's GLB differs).
          call valueLine('GDX', surf_global_dx(s))
          call valueLine('GDY', surf_global_dy(s))
          call valueLine('GDZ', surf_global_dz(s))
          call valueLine('GALPHA', surf_global_alpha(s))
          call valueLine('GBETA', surf_global_beta(s))
          call valueLine('GGAMMA', surf_global_gamma(s))
        end if

      contains

        subroutine valueLine(nm, v)
          character(len=*), intent(in) :: nm
          real(real64), intent(in) :: v
          if (v /= 0.0_real64) write(fID, '(A)') '  '//nm//' '//trim(compactReal(v, 15))
        end subroutine
      end subroutine

      ! Write the CODE V save line for the solve (if any) held in type-slot
      ! typeSlot of surface-record index recIdx (self%solves(:,recIdx), which
      ! describes CODE V surface recIdx-1).  Emits nothing when the slot has no
      ! solve or the kind has no CODE V spelling.
      subroutine writeSolveSaveLine(fID, lData, recIdx, typeSlot)
        use kdp_data_types, only: lens_data
        use solve_manager, only: solve_kind_at, solve_save_line, SOLVE_KINDS
        integer, intent(in) :: fID
        type(lens_data), intent(in) :: lData
        integer, intent(in) :: recIdx, typeSlot
        integer :: code, kidx
        character(len=280) :: line

        code = nint(lData%solves(typeSlot, recIdx))
        kidx = solve_kind_at(typeSlot, code)
        if (kidx == 0) return
        line = solve_save_line(recIdx-1, kidx, dble(lData%solves(SOLVE_KINDS(kidx)%tgt_slot, recIdx)))
        if (len_trim(line) > 0) write(fID, '(A)') trim(line)
      end subroutine

      subroutine removeAllSurfaceData(self, surfIdx)
        use DATLEN, only: ALENS, LSIZ
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(1:LSIZ, surfIdx) = 0.0D0
      end subroutine

      subroutine clearClearApertureData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(51:57, surfIdx) = 0.0D0
      end subroutine

      subroutine clearObscurationData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(61:67, surfIdx) = 0.0D0
      end subroutine

      subroutine clearGrtInitData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(97:99, surfIdx) = 0.0D0
      end subroutine

      subroutine clearGratingData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(96:101, surfIdx) = 0.0D0
      end subroutine

      subroutine clearToricData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(23:24, surfIdx) = 0.0D0
        ALENS(36:41, surfIdx) = 0.0D0
      end subroutine

      subroutine clearTiltAngles(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(25:28, surfIdx) = 0.0D0
      end subroutine

      subroutine clearTiltDegAngles(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(118:120, surfIdx) = 0.0D0
      end subroutine

      subroutine clearGlobalCoordData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(90:95, surfIdx) = 0.0D0
      end subroutine

      subroutine clearDecentData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(29:31, surfIdx) = 0.0D0
      end subroutine

      subroutine clearPivotAndFocusData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(113:116, surfIdx) = 0.0D0
      end subroutine

      subroutine initRefractiveIndices(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(46:50, surfIdx) = 1.0D0
        ALENS(71:75, surfIdx) = 1.0D0
      end subroutine

      subroutine clearCurvAndConic(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(1:2, surfIdx) = 0.0D0
      end subroutine

      subroutine clearAsphericCoeffs(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(4:7, surfIdx) = 0.0D0
      end subroutine

      subroutine clearAsphericData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(4:9, surfIdx) = 0.0D0
      end subroutine

      subroutine clearClearApertureParams(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(10:15, surfIdx) = 0.0D0
      end subroutine

      subroutine clearObscurationShape(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(16:22, surfIdx) = 0.0D0
      end subroutine

      subroutine clearObscurationShapeParams(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(19:22, surfIdx) = 0.0D0
      end subroutine

      subroutine clearToricFlagAndCurv(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(23:24, surfIdx) = 0.0D0
      end subroutine

      subroutine clearTiltAlphaBetaGamma(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(26:28, surfIdx) = 0.0D0
      end subroutine

      subroutine clearTiltAnglesAndDecentValues(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(26:31, surfIdx) = 0.0D0
      end subroutine

      subroutine clearTiltAndDecentData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(25:31, surfIdx) = 0.0D0
      end subroutine

      subroutine clearDecentFlagAndY(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(29:30, surfIdx) = 0.0D0
      end subroutine

      subroutine clearDecentValues(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(30:31, surfIdx) = 0.0D0
      end subroutine

      subroutine clearDecentAnamAndConfig(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(30:43, surfIdx) = 0.0D0
      end subroutine

      subroutine clearXDecentAnamAndConfig(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(31:43, surfIdx) = 0.0D0
      end subroutine

      ! Remove the surface's solves (the SOLVE codes and targets -- clearing
      ! only the old ALENS(33) solve counter left the solves active) and its
      ! special-surface count (ALENS(34)).
      subroutine clearSolvesAndSurfType(self, surfIdx)
        use DATLEN, only: ALENS, SOLVE
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        SOLVE(0:9, surfIdx) = 0.0D0
        ALENS(34, surfIdx) = 0.0D0
      end subroutine

      subroutine clearAnamorphicCoeffs(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(36:40, surfIdx) = 0.0D0
      end subroutine

      subroutine clearApertureRegion(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(51:70, surfIdx) = 0.0D0
      end subroutine

      subroutine clearPivotData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(77:80, surfIdx) = 0.0D0
      end subroutine

      subroutine clearPivotXY(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(78:79, surfIdx) = 0.0D0
      end subroutine

      subroutine clearPivotAndHigherAspherics(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(76:85, surfIdx) = 0.0D0
      end subroutine

      subroutine clearHigherOrderAsphericCoeffs(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(81:85, surfIdx) = 0.0D0
      end subroutine

      subroutine clearDeformableData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(103:106, surfIdx) = 0.0D0
      end subroutine

      subroutine clearFocusData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(114:116, surfIdx) = 0.0D0
      end subroutine

      subroutine clearFocusAndTiltDegData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(114:120, surfIdx) = 0.0D0
      end subroutine

      subroutine clearGlassColorData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(122:123, surfIdx) = 0.0D0
      end subroutine

      subroutine clearMultiApertureData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(127:128, surfIdx) = 0.0D0
      end subroutine

      subroutine clearArrayData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(131:133, surfIdx) = 0.0D0
      end subroutine

      subroutine clearSpiderData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(134:137, surfIdx) = 0.0D0
      end subroutine

      subroutine clearExtendedSurfaceData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(77:110, surfIdx) = 0.0D0
      end subroutine

      subroutine clearAsphericCoeffsAndFlag(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(4:8, surfIdx) = 0.0D0
      end subroutine

      subroutine clearAnamorphicData(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(36:41, surfIdx) = 0.0D0
      end subroutine

      subroutine clearApertureTypeAndParams(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(9:14, surfIdx) = 0.0D0
      end subroutine

      subroutine clearApertureTypeAndAllParams(self, surfIdx)
        use DATLEN, only: ALENS
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: surfIdx
        ALENS(9:15, surfIdx) = 0.0D0
      end subroutine

      ! Build self%surfaces(0:last_surf) from current ALENS data.
      ! Called after every lens load so typed objects reflect the live system.
      subroutine load_surfaces_from_alens(self)
        use mod_surface, only: surf_refractive_index, surf_curvature
        class(lens_data_manager), intent(inout) :: self
        integer :: s, last, w

        last = self%getLastSurf()
        if (allocated(self%surfaces)) deallocate(self%surfaces)
        allocate(self%surfaces(0:last))

        do s = 0, last
          call self%build_typed_surf(s)

          ! Authoritative curvature straight from ALENS (exact), overwriting the
          ! 1/radius the factory derived -- avoids the 1/(1/curvature) round-trip.
          self%surfaces(s)%s%cv = surf_curvature(s)

          do w = 1, 10
            self%surfaces(s)%s%n_post(w) = surf_refractive_index(s, w)
            if (s > 0) self%surfaces(s)%s%n_pre(w) = surf_refractive_index(s-1, w)
          end do
          call self%surfaces(s)%s%clap%from_alens(s)
          ! Edge aperture is not an ALENS quantity; restore it from the ldm's
          ! persistent store so a rebuild does not drop a CIR EDG setting.
          self%surfaces(s)%s%clap%semi_edge_y = self%edge_semi_y(s)
        end do
      end subroutine load_surfaces_from_alens

      ! Refresh only the geometry (cv/thickness/conic) of ONE existing typed
      ! surface slot from live ALENS -- no reallocation, no topology change.
      ! The typed store is a frozen copy that load_surfaces_from_alens rebuilds
      ! only on load/editor/replot; an in-place edit (RDY/CUY) or a mid-trace
      ! pickup/solve updates ALENS but not this copy, so the paraxial/real trace
      ! (which refracts through surfaces(k)%s%cv) goes stale.  This copies the
      ! same surf_curvature/surf_thickness/surf_conic values the full rebuild
      ! uses, so for an unchanged surface it reproduces the identical bits; for a
      ! just-edited/just-resolved surface it brings the frozen copy current.
      ! Cheap enough to call per surface at the exact point geometry changes.
      subroutine refresh_typed_surf_geom(self, s)
        use mod_surface, only: surf_thickness, surf_conic, surf_curvature
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: s

        if (.not. allocated(self%surfaces)) return
        if (s < lbound(self%surfaces,1) .or. s > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(s)%s)) return

        self%surfaces(s)%s%cv        = surf_curvature(s)   ! exact, authoritative
        self%surfaces(s)%s%thickness = surf_thickness(s)
        self%surfaces(s)%s%conic     = surf_conic(s)
        call self%refresh_typed_surf_asphere(s)
      end subroutine refresh_typed_surf_geom

      ! Bring surface s's typed asphere data current: coefficients updated in
      ! place, and the slot swapped between sphere and asphere when the
      ! asphere flag changed.  (Without this, A..H or ASP on a surface left the
      ! tracer on the stale copy -- the term was ignored until a full
      ! rebuild, e.g. a K command or a save/restore.)  Indices and the
      ! aperture are carried over, not recomputed.
      subroutine refresh_typed_surf_asphere(self, s)
        use mod_surface, only: surf_conic, surf_asphere_coeff, surf_curvature
        use clear_apertures, only: clear_aperture
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: s
        real(real64) :: npre(10), npost(10)
        type(clear_aperture) :: clap
        character(len=20) :: want
        integer :: i

        if (.not. allocated(self%surfaces)) return
        if (s < lbound(self%surfaces,1) .or. s > ubound(self%surfaces,1)) return
        if (.not. allocated(self%surfaces(s)%s)) return

        select case (self%surfKind(s))
        case ('ASP'); want = 'Asphere'
        case ('CON'); want = 'Conic'
        case default; want = 'Sphere'
        end select
        if (trim(self%surfaces(s)%s%type_name) == trim(want)) then
          ! Same type: update the extra-param values in place.
          select type (item => self%surfaces(s)%s)
          type is (asphere_surface)
            item%data(1) = surf_conic(s)
            do i = 1, 9
              item%data(i+1) = surf_asphere_coeff(s, 2*i + 2)   ! A4..A20
            end do
            item%data(11) = surf_asphere_coeff(s, 2)
          class default
            if (item%num_params >= 1) item%data(1) = surf_conic(s)
          end select
          return
        end if

        npre  = self%surfaces(s)%s%n_pre
        npost = self%surfaces(s)%s%n_post
        clap  = self%surfaces(s)%s%clap
        deallocate(self%surfaces(s)%s)
        call self%build_typed_surf(s)
        self%surfaces(s)%s%cv     = surf_curvature(s)
        self%surfaces(s)%s%n_pre  = npre
        self%surfaces(s)%s%n_post = npost
        self%surfaces(s)%s%clap   = clap
      end subroutine refresh_typed_surf_asphere


      ! Set surface s to the named type and rebuild surfaces(:).
      ! surStr: 'SPH' = sphere (K and coefficients dropped), 'CON' = conic
      ! (keeps K, drops the A..J coefficients), 'ASP' = asphere.
      subroutine setSurfaceType(self, s, surStr)
        use mod_surface, only: set_surf_asphere_flag, set_surf_conic, &
                               set_surf_asphere_coeff, surf_conic
        class(lens_data_manager), intent(inout) :: self
        integer,          intent(in) :: s
        character(len=*), intent(in) :: surStr
        integer :: order

        if (s < 0 .or. s > ubound(self%surf_type_req,1)) return
        select case (trim(surStr))
        case ('ASP')
          self%surf_type_req(s) = SURF_REQ_ASP
          call set_surf_asphere_flag(s, .true.)
        case ('CON')
          self%surf_type_req(s) = SURF_REQ_CON
          do order = 2, 20, 2
            call set_surf_asphere_coeff(s, order, 0.0_real64)
          end do
          ! KDP's convention: the aspheric flag marks any conic
          call set_surf_asphere_flag(s, surf_conic(s) /= 0.0_real64)
        case ('SPH')
          self%surf_type_req(s) = SURF_REQ_AUTO
          do order = 2, 20, 2
            call set_surf_asphere_coeff(s, order, 0.0_real64)
          end do
          call set_surf_asphere_flag(s, .false.)
          call set_surf_conic(s, 0.0_real64)
        case default
          return
        end select

        call self%load_surfaces_from_alens()
      end subroutine setSurfaceType

      ! Effective type of surface s: 'SPH', 'CON' or 'ASP'.  An explicit
      ! CON/ASP command wins; otherwise it is derived from the data: no
      ! aspheric flag -> SPH, a conic with no A..J coefficients -> CON
      ! (CODE V's conic surface; this is also what K on a sphere gives and
      ! what a CODE V/Zemax import of a conic-only surface becomes), any
      ! coefficient -> ASP.
      function surfKind(self, s) result(kind)
        use mod_surface, only: surf_is_asphere, surf_asphere_coeff
        class(lens_data_manager), intent(in) :: self
        integer, intent(in) :: s
        character(len=3) :: kind
        integer :: order

        kind = 'SPH'
        if (s >= 0 .and. s <= ubound(self%surf_type_req,1)) then
          select case (self%surf_type_req(s))
          case (SURF_REQ_CON); kind = 'CON'; return
          case (SURF_REQ_ASP); kind = 'ASP'; return
          end select
        end if
        if (.not. surf_is_asphere(s)) return
        kind = 'CON'
        do order = 2, 20, 2
          if (surf_asphere_coeff(s, order) /= 0.0_real64) then
            kind = 'ASP'
            return
          end if
        end do
      end function surfKind

      ! Allocate and fill typed slot s (unallocated on entry) from ALENS for
      ! its effective type.  Callers set cv, indices and aperture afterwards.
      subroutine build_typed_surf(self, s)
        use mod_surface_type, only: make_sphere, make_conic, make_asphere
        use mod_surface, only: surf_radius, surf_conic, surf_thickness, &
                               surf_asphere_coeff
        use DATLEN, only: GLANAM
        class(lens_data_manager), intent(inout) :: self
        integer, intent(in) :: s
        real(real64) :: coeffs(10)
        integer :: i

        select case (self%surfKind(s))
        case ('ASP')
          do i = 1, 9
            coeffs(i) = surf_asphere_coeff(s, 2*i + 2)     ! A4..A20
          end do
          coeffs(10) = surf_asphere_coeff(s, 2)
          allocate(asphere_surface :: self%surfaces(s)%s)
          select type (item => self%surfaces(s)%s)
          type is (asphere_surface)
            item = make_asphere(surf_radius(s), surf_thickness(s), surf_conic(s), &
                                trim(GLANAM(s,2)), trim(GLANAM(s,1)), coeffs)
          end select
        case ('CON')
          allocate(sphere_surface :: self%surfaces(s)%s)
          select type (item => self%surfaces(s)%s)
          type is (sphere_surface)
            item = make_conic(surf_radius(s), surf_thickness(s), surf_conic(s), &
                              trim(GLANAM(s,2)), trim(GLANAM(s,1)))
          end select
        case default
          allocate(sphere_surface :: self%surfaces(s)%s)
          select type (item => self%surfaces(s)%s)
          type is (sphere_surface)
            item = make_sphere(surf_radius(s), surf_thickness(s), surf_conic(s), &
                               trim(GLANAM(s,2)), trim(GLANAM(s,1)))
          end select
        end select
      end subroutine build_typed_surf

      ! A new lens: every surface back to deriving its type from its data.
      subroutine clearSurfaceTypes(self)
        class(lens_data_manager), intent(inout) :: self
        self%surf_type_req = SURF_REQ_AUTO
      end subroutine clearSurfaceTypes


end module
