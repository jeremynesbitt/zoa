submodule (optim_types) optim_types_callbacks

contains

    module function getSPO(self) result(res)
        use DATSPD, only: RMSX, RMSY
        use plot_command_utils, only: runKDPSpot
        use mod_kdp_api, only: kdp_silent_begin, kdp_silent_end
        use global_widgets, only: sysConfig
        implicit none
        class(merit_entry) :: self
        real(long), dimension(2,sysConfig%numFields) :: rmsxyData
        real(long), dimension(sysConfig%numFields) :: wt
        real(long) :: res
        integer :: i
        integer :: nRect , iLambda

        iLambda = sysConfig%refWavelengthIndex
        nRect = 20

        ! Field weights (WTF), relative: scaled so the largest is 1, which
        ! keeps equal weights exactly the plain average.  A weight-0 field is
        ! not traced.  No positive weight at all -> equal weights.
        wt = max(sysConfig%fieldWeights(1:sysConfig%numFields), 0.0_long)
        if (maxval(wt) > 0.0_long) then
           wt = wt/maxval(wt)
        else
           wt = 1.0_long
        end if

        rmsxyData = 0.0_long
        do i=1,sysConfig%numFields
           if (wt(i) == 0.0_long) cycle
           call kdp_silent_begin(); call runKDPSpot(i, iLambda, ID_SPOT_RECT, nRect, -1, -1); call kdp_silent_end()
           rmsxyData(1,i) = wt(i)*RMSX
           rmsxyData(2,i) = wt(i)*RMSY
        end do

        res = sum(rmsxyData)/(2.0_long*sum(wt))
    end function

    ! CDV, the CODE V default error function: the weighted RMS of the
    ! transverse ray aberrations (dx, dy at the image, from the reference
    ! wavelength's chief ray of each field) over a grid of rays in the
    ! vignetted pupil, every field (WTF weights) and wavelength (spectral
    ! weights) traced.  The grid (DEL, OBS, SAP/MER/SAG):
    !   * default: points (i+1/2)*DEL, (j+1/2)*DEL inside the unit circle --
    !     all skew rays, none on the meridional or sagittal planes (CODE V:
    !     DEL 0.385 gives 12 rays in the half pupil), DEL 0.22 when the lens
    !     has aspheric surfaces;
    !   * SAP Y: the square of grid points, unclipped;
    !   * MER Y / SAG Y: the Y / X fan only, at multiples of DEL;
    !   * OBS f: rays with relative radius below f are left out.
    ! Aperture weight (WTA, default 0.5): w = 1 - WTA*rho^2, so the centre
    ! counts fully and the rim (1 - WTA) -- Zoa's reading of CODE V's "weight
    ! on aperture center", which is not published as a formula.
    ! As an objective (target 0, weight 1) the error function is the
    ! weighted mean square.  The pupil is the vignetted one (VUY.. -- SET
    ! VIG derives them from the apertures); the rays are not clipped at each
    ! clear aperture, which would make the error function jump as rays come
    ! and go.  A ray that does not trace counts with an aberration as large as
    ! the entrance-pupil radius (all of a field's rays when its chief ray
    ! fails): left out, a lens on which nothing traced scored 0, and the
    ! optimizer could run into one.
    module function getCodeVErrorFunction(self) result(res)
        use global_widgets, only: sysConfig, curr_par_ray_trace
        use mod_kdp_api, only: kdp_fob, kdp_silent_begin, kdp_silent_end
        use mod_ray_trace_engine, only: trace_context, ray_request, ray_result, trace_ray, RAY_OK
        use mod_ray_trace_builder, only: build_trace_context
        use mod_lens_data_manager, only: ldm
        use mod_surface, only: surf_is_asphere, surf_conic
        class(merit_entry) :: self
        real(long) :: res
        type(trace_context) :: ctx
        type(ray_request) :: req
        type(ray_result) :: rr
        real(long), allocatable :: gx(:), gy(:)
        real(long) :: del, wt(10), ww(10), vig(4), xc, yc, px, py, w, sw, swe, rho2, pen
        integer :: f, l, k, n, iref, img, nwl, i, j, m
        logical :: chiefOk

        res = 0.0_long
        nwl = sysConfig%numWavelengths
        iref = sysConfig%refWavelengthIndex
        img = ldm%getLastSurf()

        ! the grid on the unit pupil
        del = optim%cdvDel
        if (del <= 0.0_long) then
            del = 0.385_long
            do k = 1, img
                if (surf_is_asphere(k) .or. surf_conic(k) /= 0.0_long) then
                    del = 0.22_long; exit
                end if
            end do
        end if
        m = int(1.0_long/del) + 1
        allocate(gx(4*(m+1)**2), gy(4*(m+1)**2))
        n = 0
        select case (optim%cdvPattern)
        case (CDV_MER, CDV_SAG)
            do i = -m, m
                if (abs(i*del) > 1.0_long + 1.0e-9_long) cycle
                n = n + 1
                if (optim%cdvPattern == CDV_MER) then
                    gx(n) = 0.0_long; gy(n) = i*del
                else
                    gx(n) = i*del; gy(n) = 0.0_long
                end if
            end do
        case default
            do i = -m, m - 1
                do j = -m, m - 1
                    px = (i + 0.5_long)*del; py = (j + 0.5_long)*del
                    if (abs(px) > 1.0_long .or. abs(py) > 1.0_long) cycle
                    if (optim%cdvPattern /= CDV_SAP .and. px*px + py*py > 1.0_long + 1.0e-9_long) cycle
                    n = n + 1
                    gx(n) = px; gy(n) = py
                end do
            end do
        end select

        wt = 0.0_long
        wt(1:sysConfig%numFields) = max(sysConfig%fieldWeights(1:sysConfig%numFields), 0.0_long)
        if (maxval(wt) <= 0.0_long) wt(1:sysConfig%numFields) = 1.0_long
        ww = 0.0_long
        ww(1:nwl) = max(sysConfig%spectralWeights(1:nwl), 0.0_long)
        if (maxval(ww) <= 0.0_long) ww(1:nwl) = 1.0_long

        ! the aberration a failed ray counts with
        pen = 0.5_long*abs(curr_par_ray_trace%ENPUPDIA)
        if (pen <= 0.0_long) pen = 1.0_long

        sw = 0.0_long; swe = 0.0_long
        do f = 1, sysConfig%numFields
            if (wt(f) == 0.0_long) cycle
            call kdp_silent_begin()
            call kdp_fob(sysConfig%relativeFields(2,f), sysConfig%relativeFields(1,f))
            call kdp_silent_end()
            call build_trace_context(ctx, check_apertures=.false.)
            if (.not. ctx%supported) cycle
            ! the reference wavelength's chief ray
            req%px = 0.0_long; req%py = 0.0_long; req%iwl = iref
            req%for_optimization = .true.
            call trace_ray(ctx, req, rr)
            chiefOk = (rr%status == RAY_OK)
            if (chiefOk) then
                xc = rr%rr(1, img); yc = rr%rr(2, img)
            end if
            vig = sysConfig%getVignetting(f)
            if (optim%cdvWfr) then
                call wfrField(f)
                cycle
            end if
            do l = 1, nwl
                if (ww(l) == 0.0_long) cycle
                do k = 1, n
                    rho2 = gx(k)**2 + gy(k)**2
                    if (optim%cdvObs > 0.0_long .and. rho2 < optim%cdvObs**2) cycle
                    w = wt(f)*ww(l)*max(0.0_long, 1.0_long - optim%cdvWta*min(rho2, 1.0_long))
                    sw = sw + w
                    if (.not. chiefOk) then
                        swe = swe + w*pen**2
                        cycle
                    end if
                    ! onto the vignetted pupil
                    py = gy(k)*merge(1.0_long - vig(1), 1.0_long - vig(2), gy(k) >= 0.0_long)
                    px = gx(k)*merge(1.0_long - vig(3), 1.0_long - vig(4), gx(k) >= 0.0_long)
                    req%px = px; req%py = py; req%iwl = l
                    call trace_ray(ctx, req, rr)
                    if (rr%status /= RAY_OK) then
                        swe = swe + w*pen**2
                    else
                        swe = swe + w*((rr%rr(1, img) - xc)**2 + (rr%rr(2, img) - yc)**2)
                    end if
                end do
            end do
        end do
        if (sw > 0.0_long) res = sqrt(swe/sw)

    contains

        ! WFR Y: field f's share of the wavefront variance, in waves^2.  Per
        ! wavelength, the OPD of every grid ray (against the field's chief ray
        ! and the RSL reference sphere, as OPD and RIM WFR give it), minus
        ! the weighted mean (piston).  A ray that does not trace counts with a
        ! deviation of 10 waves, or twice the field's largest traced
        ! deviation if that is more (all of them when the chief ray fails).
        subroutine wfrField(f)
            use DATLEN, only: RAYRAY, RAYEXT
            integer, intent(in) :: f
            interface
                subroutine RAY_OPD(IWRAY, IWWAV, OOPD, OPDW, OK)
                    import :: long
                    integer, intent(in) :: IWRAY, IWWAV
                    real(long), intent(out) :: OOPD, OPDW
                    logical, intent(out) :: OK
                end subroutine
            end interface
            real(long) :: opd(n), wk(n), oopd, opdw, wta, mean, sws, dmax, penW
            logical :: good(n), okr
            integer :: kk, nGood

            wta = optim%cdvWta
            if (.not. optim%cdvWtaSet) wta = 0.0_long
            do l = 1, nwl
                if (ww(l) == 0.0_long) cycle
                nGood = 0
                do kk = 1, n
                    rho2 = gx(kk)**2 + gy(kk)**2
                    wk(kk) = 0.0_long
                    good(kk) = .false.
                    if (optim%cdvObs > 0.0_long .and. rho2 < optim%cdvObs**2) cycle
                    wk(kk) = wt(f)*ww(l)*max(0.0_long, 1.0_long - wta*min(rho2, 1.0_long))
                    if (.not. chiefOk) cycle
                    py = gy(kk)*merge(1.0_long - vig(1), 1.0_long - vig(2), gy(kk) >= 0.0_long)
                    px = gx(kk)*merge(1.0_long - vig(3), 1.0_long - vig(4), gx(kk) >= 0.0_long)
                    req%px = px; req%py = py; req%iwl = l
                    call trace_ray(ctx, req, rr)
                    if (rr%status /= RAY_OK) cycle
                    ! the legacy OPD routine reads the ray from RAYRAY
                    RAYRAY(1:50, ctx%obj:ctx%img) = rr%rr(1:50, ctx%obj:ctx%img)
                    RAYEXT = .true.
                    call RAY_OPD(l, l, oopd, opdw, okr)
                    if (.not. okr) cycle
                    opd(kk) = opdw
                    good(kk) = .true.
                    nGood = nGood + 1
                end do
                mean = 0.0_long; sws = 0.0_long
                do kk = 1, n
                    if (good(kk)) then
                        mean = mean + wk(kk)*opd(kk); sws = sws + wk(kk)
                    end if
                end do
                if (sws > 0.0_long) mean = mean/sws
                dmax = 0.0_long
                do kk = 1, n
                    if (good(kk)) dmax = max(dmax, abs(opd(kk) - mean))
                end do
                penW = max(10.0_long, 2.0_long*dmax)
                do kk = 1, n
                    if (wk(kk) == 0.0_long) cycle
                    sw = sw + wk(kk)
                    if (good(kk)) then
                        swe = swe + wk(kk)*(opd(kk) - mean)**2
                    else
                        swe = swe + wk(kk)*penW**2
                    end if
                end do
            end do
        end subroutine
    end function

    module function getEFLConstraint(self) result(res)
        use mod_lens_data_manager
        class(merit_entry) :: self
        real(long) :: res

        res = ldm%getEFL()
    end function

    module function getTransverseComaConstraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getTransverseComa()
    end function

    module function getSphericalConstraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getTransverseSpherical()
    end function

    ! PTZ: Petzval curvature, 1/R of the Petzval surface (lens units^-1).
    module function getPetzvalCurvatureConstraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getPetzvalCurvature()
    end function

    ! Paraxial ray trace data (UMY, HCX, IMY, ...) at surface iS (default the
    ! image), wavelength iW (default the reference wavelength).  At the
    ! reference wavelength the values are the lens's own paraxial trace
    ! (PXTRAY / PXTRAX); at another wavelength the same object-space rays are
    ! retraced with that wavelength's indices.
    module function getParaxialRayConstraint(self) result(res)
        use DATLEN, only: PXTRAY, PXTRAX
        use mod_lens_data_manager
        use mod_system, only: sys_wl_ref
        class(merit_entry) :: self
        real(long) :: res
        real(long) :: ray(8)
        integer :: k, lam
        logical :: useX

        k = self%iS
        if (k < 0) k = ldm%getLastSurf()
        lam = self%iW
        if (lam <= 0) lam = int(sys_wl_ref())
        useX = (self%name(3:3) == 'X')

        call paraxialRayAt(k, lam, useX, ray)

        select case (self%name(1:2))
        case ('UM'); res = ray(2)
        case ('HM'); res = ray(1)
        case ('IM'); res = incidentIndex(k, lam)*ray(3)
        case ('UC'); res = ray(6)
        case ('HC'); res = ray(5)
        case ('IC'); res = incidentIndex(k, lam)*ray(7)
        case default; res = 0.0_long
        end select

    contains

        ! Index of the medium the ray arrives from (before surface k).
        real(long) function incidentIndex(k, lam)
            integer, intent(in) :: k, lam
            if (k <= 0) then
                incidentIndex = ldm%getSurfIndex(0, lam)
            else
                incidentIndex = ldm%getSurfIndex(k-1, lam)
            end if
        end function



    end function

    ! SA TCO TAS SAS PTB DST [Sk|Si..j]: the third-order transverse
    ! aberrations exactly as THO lists them (CODE V's definitions) -- summed
    ! over all surfaces, or the contribution of Sk / the sum over Si..j, at
    ! the reference wavelength (MMAB3_NEW's Seidel sums are of its paraxial
    ! trace; CODE V's Wm is not supported yet).  From the Seidel sums c:
    !   SA = c1, TCO = 3 c2, TAS = 3 c3 + c5, SAS = c3 + c5, PTB = c5,
    !   DST = c4.
    ! (TCO used to return c2 -- a third of it -- TAS another quantity, and
    ! SAS the spherical aberration.)
    module function getThirdOrderConstraint(self) result(res)
        use global_widgets, only: curr_par_ray_trace, curr_lens_data, sysConfig
        class(merit_entry) :: self
        real(long) :: res
        interface
            subroutine MMAB3_NEW(YFLAG, idxWV, printTable)
                logical, intent(in) :: YFLAG
                integer, intent(in) :: idxWV
                logical, optional, intent(in) :: printTable
            end subroutine
        end interface
        real(long) :: c(7)
        integer :: wl, ns, s1, s2

        res = 0.0_long
        wl = self%iW
        if (wl <= 0) wl = sysConfig%refWavelengthIndex
        call MMAB3_NEW(.TRUE., wl, .FALSE.)
        if (.not. allocated(curr_par_ray_trace%CSeidel)) return
        ns = curr_lens_data%num_surfaces              ! column ns: the sum
        if (self%iS >= 0) then
            s1 = self%iS
            s2 = self%iS
            if (self%iS2 >= 0) s2 = self%iS2
            s1 = max(s1, lbound(curr_par_ray_trace%CSeidel, 2))
            s2 = min(s2, ns - 1)
            c = sum(curr_par_ray_trace%CSeidel(1:7, s1:s2), dim=2)
        else
            c = curr_par_ray_trace%CSeidel(1:7, ns)
        end if
        select case (trim(self%name))
        case ('SA');  res = c(1)
        case ('TCO'); res = 3.0_long*c(2)
        case ('TAS'); res = 3.0_long*c(3) + c(5)
        case ('SAS'); res = c(3) + c(5)
        case ('PTB'); res = c(5)
        case ('DST'); res = c(4)
        end select
    end function

    ! X Y Z L M N SRL SRM SRN [Sk] [Ri] [Fj] [Wm] (CODE V): reference ray Ri
    ! (default R1) of field Fj (default F1) at surface Sk (default the image),
    ! wavelength Wm (default the reference) -- position, direction cosines,
    ! surface normal, in the surface's local coordinates.  Traced on the
    ! current lens every time (never a cached store: it is evaluated while
    ! the optimizer changes the lens).
    module function getRayDataConstraint(self) result(res)
        use global_widgets, only: sysConfig
        use mod_kdp_api, only: kdp_fob, kdp_ray, kdp_silent_begin, kdp_silent_end
        use DATLEN, only: RAYRAY, RAYEXT, NEWOBJ, NEWIMG
        use mod_lens_data_manager, only: ldm
        class(merit_entry) :: self
        real(long) :: res
        integer :: f, r, w, s, row
        real(long) :: py, px, fy, fx, vig(4)

        res = 0.0_long
        f = merge(self%iF, 1, self%iF > 0)
        r = merge(self%iR, 1, self%iR > 0)
        w = merge(self%iW, sysConfig%refWavelengthIndex, self%iW > 0)
        s = merge(self%iS, ldm%getLastSurf(), self%iS >= 0)
        select case (trim(self%name))
        case ('X');   row = 1
        case ('Y');   row = 2
        case ('Z');   row = 3
        case ('L');   row = 4
        case ('M');   row = 5
        case ('N');   row = 6
        case ('SRL'); row = 13
        case ('SRM'); row = 14
        case default; row = 15
        end select
        call fieldOf(self, f, fy, fx, vig)
        if (self%iE > 0) then
            if (.not. entPupilPoint(self%iE, px, py, vig)) return
        else
            if (.not. refRayPupil(r, f, px, py, vig, self%hasH)) return
        end if
        call kdp_silent_begin()
        call kdp_fob(fy, fx)
        call kdp_ray(py, px, real(w, long))
        call kdp_silent_end()
        if (.not. RAYEXT .or. s < NEWOBJ .or. s > NEWIMG) return
        res = RAYRAY(row, s)
    end function

    ! The relative field (fy, fx) an entry traces at, and the vignetting
    ! factors there: field Fk's, or for a field point Hx Hy (Zoa extension)
    ! the point itself with VUY/VLY/VUX/VLX interpolated linearly in radial
    ! field between the defined fields, as Zemax interpolates vignetting.
    subroutine fieldOf(e, f, fy, fx, vig)
        use global_widgets, only: sysConfig
        class(merit_entry), intent(in) :: e
        integer, intent(in) :: f
        real(long), intent(out) :: fy, fx, vig(4)
        integer :: k, lo, hi, nf
        real(long) :: r, rk, rlo, rhi, t
        if (.not. e%hasH) then
            fy = sysConfig%relativeFields(2, f)
            fx = sysConfig%relativeFields(1, f)
            vig = sysConfig%getVignetting(f)
            return
        end if
        fy = e%hy; fx = e%hx
        r = sqrt(fx**2 + fy**2)
        nf = sysConfig%numFields
        ! the nearest defined fields below and above r (radially)
        lo = 0; hi = 0; rlo = -1.0_long; rhi = huge(1.0_long)
        do k = 1, nf
            rk = sqrt(sysConfig%relativeFields(1, k)**2 + sysConfig%relativeFields(2, k)**2)
            if (rk <= r .and. rk > rlo) then
                lo = k; rlo = rk
            end if
            if (rk >= r .and. rk < rhi) then
                hi = k; rhi = rk
            end if
        end do
        if (lo == 0) lo = hi
        if (hi == 0) hi = lo
        if (lo == 0) then
            vig = 0.0_long
        else if (lo == hi .or. rhi <= rlo) then
            vig = sysConfig%getVignetting(lo)
        else
            t = (r - rlo)/(rhi - rlo)
            vig = (1.0_long - t)*sysConfig%getVignetting(lo) + t*sysConfig%getVignetting(hi)
        end if
    end subroutine

    ! Relative pupil coordinates of reference ray r of field f: R1 the chief
    ! ray, R2..R5 the vignetted pupil edges (+Y, -Y, +X, -X), R6..R9 the
    ! user rays (RAY Rk Fj x y).  False for an undefined user ray.  vig: the
    ! vignetting at the field; atPoint: a field point (Hx Hy), where the
    ! per-field user rays R6..R9 do not exist.
    logical function refRayPupil(r, f, px, py, vig, atPoint) result(ok)
        integer, intent(in) :: r, f
        real(long), intent(out) :: px, py
        real(long), intent(in) :: vig(4)
        logical, intent(in) :: atPoint
        ok = .false.
        py = 0.0_long; px = 0.0_long
        select case (r)
        case (2); py =  (1.0_long - vig(1))
        case (3); py = -(1.0_long - vig(2))
        case (4); px =  (1.0_long - vig(3))
        case (5); px = -(1.0_long - vig(4))
        case (6:9)
            if (atPoint) return
            if (f > size(optim%userRayDefined, 2)) return
            if (.not. optim%userRayDefined(r, f)) return
            px = optim%userRayPupil(1, r, f)
            py = optim%userRayPupil(2, r, f)
        end select
        ok = .true.
    end function

    ! OPD [Ri] [Fk] [Wm] (CODE V): the optical path difference of reference
    ! ray Ri (default R1, the chief ray, so 0) of field Fk (default F1) at
    ! wavelength Wm (default the reference), in waves of Wm -- against that
    ! field's chief ray and the RSL reference sphere, the same value RIM WFR
    ! and the YFAN/XFAN OPD qualifier report.  0 when the ray fails.
    module function getRayOPDConstraint(self) result(res)
        use global_widgets, only: sysConfig
        use mod_kdp_api, only: kdp_fob, kdp_ray, kdp_silent_begin, kdp_silent_end
        class(merit_entry) :: self
        real(long) :: res
        interface
            subroutine RAY_OPD(IWRAY, IWWAV, OOPD, OPDW, OK)
                import :: long
                integer, intent(in) :: IWRAY, IWWAV
                real(long), intent(out) :: OOPD, OPDW
                logical, intent(out) :: OK
            end subroutine
        end interface
        integer :: f, r, w
        real(long) :: py, px, oopd, opdw, fy, fx, vig(4)
        logical :: ok

        res = 0.0_long
        f = merge(self%iF, 1, self%iF > 0)
        r = merge(self%iR, 1, self%iR > 0)
        w = merge(self%iW, sysConfig%refWavelengthIndex, self%iW > 0)
        call fieldOf(self, f, fy, fx, vig)
        if (self%iE > 0) then
            if (.not. entPupilPoint(self%iE, px, py, vig)) return
        else
            if (.not. refRayPupil(r, f, px, py, vig, self%hasH)) return
        end if
        call kdp_silent_begin()
        call kdp_fob(fy, fx)
        call kdp_ray(py, px, real(w, long))
        call kdp_silent_end()
        call RAY_OPD(w, w, oopd, opdw, ok)
        if (ok) res = opdw
    end function

    ! Relative pupil coordinates of pupil point Ei (ENT Ei [VIG] x y) for
    ! field f.  VIG: x, y are fractions of the vignetted pupil (VUY VLY VUX
    ! VLX), scaled as the CDV grid is -- +y by 1-VUY, -y by 1-VLY, +x by
    ! 1-VUX, -x by 1-VLX -- so 0 stays the chief ray and +-1 reach the
    ! vignetted edges (the R2..R5 rays).  False for an undefined point.
    logical function entPupilPoint(e, px, py, vig) result(ok)
        integer, intent(in) :: e
        real(long), intent(out) :: px, py
        real(long), intent(in) :: vig(4)
        ok = .false.
        px = 0.0_long; py = 0.0_long
        if (e < 1 .or. e > MAX_ENT) return
        if (.not. optim%entDefined(e)) return
        px = optim%entPupil(1, e)
        py = optim%entPupil(2, e)
        if (optim%entVig(e)) then
            py = py*merge(1.0_long - vig(1), 1.0_long - vig(2), py >= 0.0_long)
            px = px*merge(1.0_long - vig(3), 1.0_long - vig(4), px >= 0.0_long)
        end if
        ok = .true.
    end function

    ! @NAME: a user-defined constraint -- its expression, evaluated now.
    module function getUDCConstraint(self) result(res)
        use zoa_output, only: zoa_emit
        class(merit_entry) :: self
        real(long) :: res
        integer :: i
        logical :: ok
        res = 0.0_long
        if (.not. associated(udcEvaluator)) return
        do i = 1, nUDC
            if (udcNames(i) == self%name) then
                res = udcEvaluator(trim(udcText(i)), ok)
                if (.not. ok) call zoa_emit("Error:  "//trim(self%name)//" cannot be evaluated", "red")
                return
            end if
        end do
    end function

    ! AST3: third-order astigmatism sum, the AST3 SUM that THO prints.
    module function getSeidelAST3Constraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getSeidelAST3()
    end function

    module function getTransverseAstigmatismConstraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getTransverseAstigmatism()
    end function

    module function getPetzvalBlurConstraint(self) result(res)
        use mod_analysis_manager
        class(merit_entry) :: self
        real(long) :: res

        res = am%getPetzvalBlur()
    end function

    ! IMC: distance from the last real surface to the image plane.  Returns
    ! the RAW distance -- the residual/constraint math subtracts the target
    ! centrally.  (Historically this evaluator subtracted self%targ itself,
    ! and optimizerFunc subtracted it AGAIN, so "IMC > 2" actually enforced
    ! distance >= 2*targ.  Fixed with the weighted-residual rework.)
    module function setDistanceToImagePlaneConstraint(self) result(res)
        use mod_lens_data_manager
        class(merit_entry) :: self
        real(long) :: res

        res = ldm%getSurfThi(ldm%getLastSurf()-1)
    end function

    module function getConstraintTypeAsText(self) result (strType)
        class(merit_entry) :: self
        character(len=1) :: strType

        select case (self%conType)
            case(ID_CON_EXACT)
                strType = '='
            case(ID_CON_GREATER_THAN)
                strType = '>'
            case(ID_CON_LESS_THAN)
                strType = '<'
        end select
    end function

    ! CT / ET / SD / ATC / ATE Sk, OAL [Si..j] (CODE V).
    !   CT  center thickness after Sk;  ET  edge thickness of that gap: the
    !   worst case along the reference rays (as MNE/MAE), or with MEC the
    !   mechanical clearance of the drawn element edges (mod_edge_thickness);
    !   ATC / ATE use the larger of the two semi-diameters;  SD  semi-diameter of
    !   Sk (clear aperture if set, else the ray-traced extent);  ATC / ATE
    !   center / edge thickness divided by the diameter;  OAL  distance from
    !   Si to Sj, the thicknesses Si..j-1 (default S1 to the last surface
    !   before the image, so the image distance is not included).
    module function getSurfaceGeomConstraint(self) result(res)
        use mod_lens_data_manager
        use mod_surface, only: surf_thickness
        class(merit_entry) :: self
        real(long) :: res
        integer :: k, s0, s1, s
        real(long) :: semi

        res = 0.0_long
        k = self%iS
        ! The ray-traced semi-diameters must be current for the current lens.
        select case (trim(self%name))
        case ('SD', 'ET', 'ATC', 'ATE')
            block
                use kdp_data_types, only: check_clear_apertures
                use global_widgets, only: curr_lens_data
                call check_clear_apertures(curr_lens_data, ldm%surfaces)
            end block
        end select
        select case (trim(self%name))
        case ('OAL')
            ! Thicknesses Si .. Sj-1 (Sj's own thickness not included).
            s0 = merge(self%iS, 1, self%iS >= 0)
            s1 = merge(self%iS2, ldm%getLastSurf() - 1, self%iS2 >= 0)
            do s = s0, s1 - 1
                res = res + surf_thickness(s)
            end do
        case ('CT')
            res = surf_thickness(k)
        case ('SD')
            res = semiDia(k)
        case ('ET')
            block
                use mod_edge_thickness, only: ray_edge_thickness, mec_edge_thickness, &
                &                             et_refresh_rays
                logical :: ok
                call ldm%refresh_typed_surf_geom(k)
                call ldm%refresh_typed_surf_geom(k+1)
                if (self%mec) then
                    res = mec_edge_thickness(k)
                else
                    call et_refresh_rays()
                    res = ray_edge_thickness(k, ok)
                    ! no reference ray crosses both surfaces: the aperture height
                    if (.not. ok) res = ldm%edge_thickness(k, max(semiDia(k), semiDia(k+1)))
                end if
            end block
        case ('ATC', 'ATE')
            semi = max(semiDia(k), semiDia(k+1))
            if (trim(self%name) == 'ATC') then
                res = surf_thickness(k)
            else
                res = ldm%edge_thickness(k, semi)
            end if
            if (semi > 0.0_long) then
                res = res/(2.0_long*semi)
            else
                res = 0.0_long
            end if
        end select

    contains

        ! An assigned clear aperture (its Y semi-width, read live: the typed
        ! copy is not refreshed after CIR/REX/...), else the ray-traced extent.
        real(long) function semiDia(s)
            use mod_surface, only: surf_clap_type, surf_clap_dim
            integer, intent(in) :: s
            semiDia = 0.0_long
            if (surf_clap_type(s) >= 1 .and. surf_clap_type(s) <= 3) then
                semiDia = surf_clap_dim(s, 1)
                return
            end if
            if (.not. allocated(ldm%surfaces)) return
            if (s < lbound(ldm%surfaces,1) .or. s > ubound(ldm%surfaces,1)) return
            if (.not. allocated(ldm%surfaces(s)%s)) return
            semiDia = ldm%surfaces(s)%s%clap%display_semi_y()
        end function
    end function

    ! EFY / EFX [Si..j], TT, ENP, EXP (CODE V, paraxial).
    !   EFY  effective focal length of the whole system, or of surfaces
    !        Si..j (an axial ray traced through the group alone, reference
    !        wavelength: -1/(n'u') for unit height); EFX the same in X-Z
    !        (equal to EFY: torics are not traced);
    !   TT   total track, object to image;  ENP  entrance pupil position from
    !   S1;  EXP  exit pupil position from the last surface before the image.
    module function getFirstOrderConstraint(self) result(res)
        use global_widgets, only: curr_par_ray_trace
        use mod_lens_data_manager
        use mod_surface, only: surf_curvature, surf_thickness
        use mod_system, only: sys_wl_ref
        class(merit_entry) :: self
        real(long) :: res
        integer :: s, s0, s1, lam
        real(long) :: y, nu, n, np

        res = 0.0_long
        select case (trim(self%name))
        case ('TT');  res = curr_par_ray_trace%TT
        case ('ENP'); res = curr_par_ray_trace%ENPUPPOS
        case ('EXP'); res = curr_par_ray_trace%EXPUPPOS
        ! IMD (CODE V): image distance plus defocus -- the thickness of the
        ! surface before the image plus the image surface's own (THI SI)
        case ('IMD'); res = surf_thickness(ldm%getLastSurf() - 1) + surf_thickness(ldm%getLastSurf())
        case ('EFY', 'EFX')
            if (self%iS < 0) then
                res = curr_par_ray_trace%EFL
                return
            end if
            s0 = self%iS
            s1 = merge(self%iS2, ldm%getLastSurf() - 1, self%iS2 >= 0)
            lam = int(sys_wl_ref())
            y = 1.0_long
            nu = 0.0_long
            do s = s0, s1
                n  = ldm%getSurfIndex(s-1, lam)
                np = ldm%getSurfIndex(s, lam)
                nu = nu - y*surf_curvature(s)*(np - n)
                if (s < s1) y = y + surf_thickness(s)*nu/np
            end do
            if (nu /= 0.0_long) then
                res = -1.0_long/nu
            else
                res = 1.0e20_long        ! afocal group
            end if
        end select
    end function

    ! Marginal (1:4) and chief (5:8) ray at surface k: height, slope,
    ! incidence slope, refracted incidence slope.
    subroutine paraxialRayAt(k, lam, useX, ray)
        use paraxial_ray_trace_test, only: traNextSurf
        use DATLEN, only: PXTRAY, PXTRAX
        use mod_system, only: sys_wl_ref
        integer, intent(in) :: k, lam
        logical, intent(in) :: useX
        real(long), intent(out) :: ray(8)
        real(long) :: p0(8), p1(8)
        integer :: L

        if (useX) then
            p0 = PXTRAX(1:8, 0); p1 = PXTRAX(1:8, 1)
            if (lam == int(sys_wl_ref())) then
                ray = PXTRAX(1:8, k); return
            end if
        else
            p0 = PXTRAY(1:8, 0); p1 = PXTRAY(1:8, 1)
            if (lam == int(sys_wl_ref())) then
                ray = PXTRAY(1:8, k); return
            end if
        end if

        if (k == 0) then
            ray = p0; return
        end if
        ! Surface 1: same height as the reference trace (object space is
        ! wavelength independent), refracted at this wavelength.
        ray(1:4) = traNextSurf(p0(1:4), 1, lam, useX, overridePos=p1(1))
        ray(5:8) = traNextSurf(p0(5:8), 1, lam, useX, overridePos=p1(5))
        do L = 2, k
            ray(1:4) = traNextSurf(ray(1:4), L, lam, useX)
            ray(5:8) = traNextSurf(ray(5:8), L, lam, useX)
        end do
    end subroutine

    ! AX / LAT [Sk|Si..j] [Wj..m] (CODE V): primary transverse axial and
    ! lateral colour between Wj and Wm (default W1 and the last wavelength),
    ! as THO lists them (2 AC3, 2 LC3) -- summed over all surfaces, or the
    ! contribution of Sk / the sum over Si..j.  (Until 2026-11-19 AX was the
    ! longitudinal image-distance difference and LAT the paraxial chief-ray
    ! height difference.)
    module function getColorConstraint(self) result(res)
        use global_widgets, only: curr_par_ray_trace, curr_lens_data, sysConfig
        use seidel_calcs, only: colourPair
        class(merit_entry) :: self
        real(long) :: res
        interface
            subroutine MMAB3_NEW(YFLAG, idxWV, printTable)
                logical, intent(in) :: YFLAG
                integer, intent(in) :: idxWV
                logical, optional, intent(in) :: printTable
            end subroutine
        end interface
        integer :: w1, w2, ns, s1, s2, row

        res = 0.0_long
        w1 = merge(self%iW, 1, self%iW > 0)
        w2 = merge(self%iW2, sysConfig%numWavelengths, self%iW2 > 0)
        if (w1 == w2) return
        colourPair = [w1, w2]
        call MMAB3_NEW(.TRUE., sysConfig%refWavelengthIndex, .FALSE.)
        colourPair = 0
        if (.not. allocated(curr_par_ray_trace%CSeidel)) return
        row = merge(6, 7, trim(self%name) == 'AX')
        ns = curr_lens_data%num_surfaces              ! column ns: the sum
        if (self%iS >= 0) then
            s1 = max(self%iS, lbound(curr_par_ray_trace%CSeidel, 2))
            s2 = self%iS
            if (self%iS2 >= 0) s2 = self%iS2
            s2 = min(s2, ns - 1)
            res = 2.0_long*sum(curr_par_ray_trace%CSeidel(row, s1:s2))
        else
            res = 2.0_long*curr_par_ray_trace%CSeidel(row, ns)
        end if
    end function

    ! DIX / DIY [Fk] (CODE V): distortion fraction of field k (default the
    ! last field) -- (real chief ray image height - ideal) / ideal, ideal =
    ! EFL*tan(object-space chief ray angle) for an infinite object, or
    ! magnification * object height for a finite one.  0.05 is 5%.
    module function getDistortionConstraint(self) result(res)
        use mod_reference_rays, only: refRays, R1_CHIEF
        use global_widgets, only: curr_par_ray_trace, sysConfig
        use mod_surface, only: surf_thickness
        class(merit_entry) :: self
        real(long) :: res
        integer :: f, c, o, im
        real(long) :: real_h, ideal

        res = 0.0_long
        f = merge(self%iF, sysConfig%numFields, self%iF > 0)
        call refRays%populate()
        if (.not. refRays%valid .or. f > refRays%getNumFields()) return
        if (.not. refRays%fields(f)%ray(R1_CHIEF)%traced_ok) return
        o  = refRays%fields(f)%ray(R1_CHIEF)%obj_surf
        im = refRays%fields(f)%ray(R1_CHIEF)%img_surf
        c = merge(1, 2, trim(self%name) == 'DIX')      ! X or Y coordinate
        associate (d => refRays%fields(f)%ray(R1_CHIEF)%data)
            real_h = d(c, im)
            if (abs(surf_thickness(o)) >= 1.0e10_long) then
                if (d(6, o) == 0.0_long) return
                ideal = curr_par_ray_trace%EFL*d(3+c, o)/d(6, o)
            else
                ideal = curr_par_ray_trace%t_mag*d(c, o)
            end if
        end associate
        if (ideal /= 0.0_long) res = (real_h - ideal)/ideal
    end function

    ! AOI / AOR Sk [Ri] [Fk], MXA (CODE V), in degrees, from the reference
    ! rays (refreshed here, as the optimizer changes the lens):
    !   AOI / AOR  angle of incidence / refraction of ray Ri (default R1, the
    !              chief ray) of field k (default F1) at surface Sk;
    !   MXA        the largest angle of incidence of any reference ray of any
    !              field at any surface.
    module function getRayAngleConstraint(self) result(res)
        use mod_reference_rays, only: refRays, NUM_REF_RAYS
        use global_widgets, only: sysConfig
        use mod_kdp_api, only: kdp_fob, kdp_ray, kdp_silent_begin, kdp_silent_end
        use DATLEN, only: RAYRAY, RAYEXT, NEWOBJ, NEWIMG
        class(merit_entry) :: self
        real(long) :: res
        real(long), parameter :: r2d = 57.29577951308232_long
        integer :: f, r, s, row

        res = 0.0_long
        call refRays%populate()
        if (.not. refRays%valid) return
        if (trim(self%name) == 'MXA') then
            do f = 1, refRays%getNumFields()
                do r = 1, NUM_REF_RAYS
                    if (.not. refRays%fields(f)%ray(r)%traced_ok) cycle
                    associate (rec => refRays%fields(f)%ray(r))
                        do s = rec%obj_surf + 1, rec%img_surf
                            res = max(res, r2d*acos(min(1.0_long, abs(rec%data(9, s)))))
                        end do
                    end associate
                end do
            end do
            return
        end if
        f = merge(self%iF, 1, self%iF > 0)
        r = merge(self%iR, 1, self%iR > 0)
        row = merge(9, 10, trim(self%name) == 'AOI')
        ! a field point (Hx Hy) or a pupil point (Ei): no stored reference
        ! ray -- trace it (at the reference wavelength, as the stored ones are)
        if (self%hasH .or. self%iE > 0) then
            block
                real(long) :: fy, fx, vig(4), px, py
                call fieldOf(self, f, fy, fx, vig)
                if (self%iE > 0) then
                    if (.not. entPupilPoint(self%iE, px, py, vig)) return
                else
                    if (.not. refRayPupil(r, f, px, py, vig, self%hasH)) return
                end if
                call kdp_silent_begin()
                call kdp_fob(fy, fx)
                call kdp_ray(py, px, real(sysConfig%refWavelengthIndex, long))
                call kdp_silent_end()
                s = self%iS
                if (.not. RAYEXT .or. s <= NEWOBJ .or. s > NEWIMG) return
                res = r2d*acos(min(1.0_long, abs(RAYRAY(row, s))))
            end block
            return
        end if
        if (f > refRays%getNumFields()) return
        if (.not. refRays%fields(f)%ray(r)%traced_ok) return
        associate (rec => refRays%fields(f)%ray(r))
            s = self%iS
            if (s < rec%obj_surf .or. s > rec%img_surf) return
            res = r2d*acos(min(1.0_long, abs(rec%data(row, s))))
        end associate
    end function

    ! XCN / YCN [Fk] [Wm] (CODE V): X / Y centroid of the spot of field k
    ! (default F1) at wavelength m (default the reference wavelength) on the
    ! image surface -- the same rectangular-grid spot SPO uses.
    module function getCentroidConstraint(self) result(res)
        use DATSPD, only: CENTX, CENTY
        use plot_command_utils, only: runKDPSpot
        use mod_kdp_api, only: kdp_silent_begin, kdp_silent_end
        use mod_system, only: sys_wl_ref
        class(merit_entry) :: self
        real(long) :: res
        integer :: f, lam

        f = merge(self%iF, 1, self%iF > 0)
        lam = merge(self%iW, int(sys_wl_ref()), self%iW > 0)
        call kdp_silent_begin(); call runKDPSpot(f, lam, ID_SPOT_RECT, 20, -1, -1); call kdp_silent_end()
        res = merge(CENTX, CENTY, trim(self%name) == 'XCN')
    end function

end submodule optim_types_callbacks
