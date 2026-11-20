module mod_surface_type
  use iso_fortran_env, only: real64
  use clear_apertures, only: clear_aperture
  implicit none

  integer, parameter :: SURF_DATA_SIZE      = 21
  integer, parameter :: SURF_PARAM_NAME_LEN = 24
  integer, parameter :: SURF_CMD_LEN        = 4   ! max KDP command length per extra param

  ! Registry of all surface types known to the application.
  ! Index into this array is the 1-based type number; the GTK dropdown uses
  ! 0-based indexing so subtract 1 when setting gtk_drop_down_set_selected.
  integer, parameter :: NUM_SURFACE_TYPES = 3
  character(len=SURF_PARAM_NAME_LEN), parameter :: SURFACE_TYPE_NAMES(NUM_SURFACE_TYPES) = &
    [character(len=SURF_PARAM_NAME_LEN) :: "Sphere", "Conic", "Asphere"]

  ! Ray state at one surface — passed into/out of intersect and refract methods.
  ! Replaces the RAYRAY(1:50, surf) rows used by the legacy ray tracers.
  type :: surf_ray_data
    real(real64) :: x = 0.0_real64, y = 0.0_real64, z = 0.0_real64
    real(real64) :: l = 0.0_real64, m = 0.0_real64, n = 1.0_real64
    real(real64) :: ln = 0.0_real64, mn = 0.0_real64, nn = 1.0_real64
    real(real64) :: path = 0.0_real64, opl = 0.0_real64
    real(real64) :: n_in = 1.0_real64, n_out = 1.0_real64
    integer      :: surf_num = 0, wav_num = 1
    real(real64) :: wavelength = 0.55_real64
    real(real64) :: data(8) = 0.0_real64  ! extensibility: polarization, grating phase, etc.
  end type

  ! Abstract base type — every surface has these common fields.
  ! Surface-type-specific extra parameters live in data(1:num_params);
  ! param_names(i) gives the UI label for data(i).
  !
  ! Interfaces for the deferred procedures are declared below the concrete types
  ! (gfortran requires the type to be defined before the abstract interface
  ! body that references it via 'import').
  type, abstract :: surface_type
    ! Base curvature (1/radius), the AUTHORITATIVE geometry the traces use.  Kept
    ! exact from ALENS (surf_curvature) by load_surfaces_from_alens /
    ! refresh_typed_surf_geom so the paraxial/real refraction never round-trips
    ! through 1/(1/curvature).  0 => flat.  (Radius is not stored; derive 1/cv if
    ! ever needed.)
    real(real64)        :: cv        = 0.0_real64
    real(real64)        :: thickness = 0.0_real64
    real(real64)        :: conic     = 0.0_real64        ! conic constant K
    type(clear_aperture) :: clap
    real(real64)        :: n_pre(10)  = 1.0_real64       ! index before, per wavelength
    real(real64)        :: n_post(10) = 1.0_real64       ! index after, per wavelength
    character(len=SURF_PARAM_NAME_LEN) :: glass_name    = ' '
    character(len=SURF_PARAM_NAME_LEN) :: glass_catalog = ' '
    ! Display name of this surface type — must match an entry in SURFACE_TYPE_NAMES.
    character(len=SURF_PARAM_NAME_LEN) :: type_name = ' '
    ! Surface-type-specific extra parameters (asphere coeffs, toric cv, etc.).
    ! data(1:num_params) are the values shown in the lens editor extra-param columns.
    ! param_names(i) is the column header; param_cmds(i) is the KDP command used to
    ! set data(i) (e.g. "K" for conic, "A" for 4th-order asphere coeff).
    real(real64)        :: data(SURF_DATA_SIZE)          = 0.0_real64
    character(len=SURF_PARAM_NAME_LEN) :: param_names(SURF_DATA_SIZE) = ' '
    character(len=SURF_CMD_LEN)        :: param_cmds(SURF_DATA_SIZE)  = ' '
    ! Modifier plumbing per extra param (blank/0 => not supported for that param):
    !   param_cmds_kdp(i)   — KDP set-command for data(i) (e.g. CCK, AD..AL),
    !                         used e.g. by the optimizer to apply a variable value.
    !   param_pikup_qual(i) — PIKUP/PIKD qualifier word (e.g. CC, AD..AL; note the
    !                         conic qualifier stays CC while its command is CCK).
    !   param_pikup_idx(i)  — PIKUP array J index (CC=4, AD..AG=5..8, AH..AL=27..31).
    ! The CODE V variable-code command for data(i) is param_cmds(i)//'C'
    ! (K->KC, A->AC, ...), so it needs no separate array.
    character(len=SURF_CMD_LEN)        :: param_cmds_kdp(SURF_DATA_SIZE)   = ' '
    character(len=SURF_CMD_LEN)        :: param_pikup_qual(SURF_DATA_SIZE) = ' '
    integer                            :: param_pikup_idx(SURF_DATA_SIZE)  = 0
    integer             :: num_params = 0
  contains
    procedure(intersect_iface),   deferred :: intersect
    procedure(real_trace_iface),  deferred :: real_trace
    procedure(paraxial_iface),    deferred :: paraxial_trace
    procedure(sag_iface),         deferred :: sag
  end type

  ! Sphere (or conic, or flat when radius=inf).
  ! No extra data() slots beyond radius/conic on the base type.
  ! A CODE V CON surface is a sphere_surface built by make_conic: same trace
  ! kernels (they already honour the conic), type_name "Conic", and the conic
  ! K exposed as its one extra parameter.
  type, extends(surface_type) :: sphere_surface
  contains
    procedure :: intersect      => sphere_intersect
    procedure :: real_trace     => sphere_real_trace
    procedure :: paraxial_trace => sphere_paraxial
    procedure :: sag            => sphere_sag
  end type

  ! Even asphere: base conic + polynomial terms in rho^2.
  ! data slot convention (set by make_asphere):
  !   data(1)=A4   data(2)=A6   data(3)=A8   data(4)=A10
  !   data(5)=A12  data(6)=A14  data(7)=A16  data(8)=A18
  !   data(9)=A20  data(10)=A2  (A2 for plano-asphere correction)
  type, extends(surface_type) :: asphere_surface
  contains
    procedure :: intersect      => asphere_intersect
    procedure :: real_trace     => asphere_real_trace
    procedure :: paraxial_trace => asphere_paraxial
    procedure :: sag            => asphere_sag
  end type

  ! Container wrapper required for heterogeneous polymorphic arrays.
  ! Fortran does not allow allocating CLASS arrays with mixed dynamic types;
  ! each element must be allocated individually with a concrete type.
  ! Usage: ldm%surfaces(i)%s%intersect(ray, tol)
  type :: surf_slot
    class(surface_type), allocatable :: s
  end type

  ! Abstract interfaces for the deferred procedures.
  ! These appear AFTER surface_type so that 'import :: surface_type' resolves.
  abstract interface
    pure subroutine intersect_iface(self, ray, tol)
      import :: surface_type, surf_ray_data, real64
      class(surface_type), intent(in)    :: self
      type(surf_ray_data), intent(inout) :: ray
      real(real64),        intent(in)    :: tol
    end subroutine
    ! Full surface interaction: intersection + whatever the surface does
    ! (refraction, reflection, diffraction, etc.).  This is the generic
    ! interface that HITSUR dispatches to; it replaces both HITASP and INTERACK.
    pure subroutine real_trace_iface(self, ray, tol)
      import :: surface_type, surf_ray_data, real64
      class(surface_type), intent(in)    :: self
      type(surf_ray_data), intent(inout) :: ray
      real(real64),        intent(in)    :: tol
    end subroutine
    ! Paraxial refraction at a surface (surface refraction only; transfer is
    ! handled by the caller).  n_in and n_out are provided explicitly so the
    ! method works both with ALENS-backed data and self%n_pre/n_post.
    pure subroutine paraxial_iface(self, h_in, u_in, n_in, n_out, h_out, u_out)
      import :: surface_type, real64
      class(surface_type), intent(in)  :: self
      real(real64), intent(in)  :: h_in, u_in, n_in, n_out
      real(real64), intent(out) :: h_out, u_out
    end subroutine
    ! Surface sag z(rho^2): axial depth of the surface at radial height
    ! rho = sqrt(x^2+y^2), positive toward +z for positive curvature.  Used by
    ! edge-thickness calculations (ETH, optimizer general constraints); shares
    ! its kernels with the ray-intersection code so the two cannot drift.
    pure function sag_iface(self, rho2) result(z)
      import :: surface_type, real64
      class(surface_type), intent(in) :: self
      real(real64), intent(in) :: rho2
      real(real64) :: z
    end function
  end interface

contains

  ! ---------------------------------------------------------------------------
  ! Registry utilities
  ! ---------------------------------------------------------------------------

  ! Returns 0-based dropdown index for a type name, or 0 (Sphere) if not found.
  pure function surface_type_index(name) result(idx)
    character(len=*), intent(in) :: name
    integer :: idx, i
    idx = 0
    do i = 1, NUM_SURFACE_TYPES
      if (trim(SURFACE_TYPE_NAMES(i)) == trim(name)) then
        idx = i - 1
        return
      end if
    end do
  end function surface_type_index

  ! ---------------------------------------------------------------------------
  ! Factories
  ! ---------------------------------------------------------------------------

  function make_sphere(radius, thickness, conic, glass_name, glass_catalog) result(s)
    real(real64),     intent(in)           :: radius, thickness, conic
    character(len=*), intent(in), optional :: glass_name, glass_catalog
    type(sphere_surface) :: s
    s%type_name  = "Sphere"
    s%cv         = merge(0.0_real64, 1.0_real64/radius, abs(radius) > 1.0e15_real64)
    s%thickness  = thickness
    s%conic      = conic
    s%num_params = 0
    if (present(glass_name))    s%glass_name    = glass_name
    if (present(glass_catalog)) s%glass_catalog = glass_catalog
  end function make_sphere

  ! CODE V conic (CON) surface: the sphere kernels with K as the single
  ! extra parameter (data(1) mirrors self%conic, like the asphere's slot 1).
  function make_conic(radius, thickness, conic, glass_name, glass_catalog) result(s)
    use pickup_manager, only: pickup_j_from_cli, pickup_qual_from_j
    real(real64),     intent(in)           :: radius, thickness, conic
    character(len=*), intent(in), optional :: glass_name, glass_catalog
    type(sphere_surface) :: s
    s = make_sphere(radius, thickness, conic, glass_name, glass_catalog)
    s%type_name  = "Conic"
    s%num_params = 1
    s%data(1)    = conic
    s%param_names(1)    = "Conic (K)"
    s%param_cmds(1)     = "K"
    s%param_cmds_kdp(1) = "CCK"
    s%param_pikup_idx(1)  = pickup_j_from_cli("K")
    s%param_pikup_qual(1) = pickup_qual_from_j(s%param_pikup_idx(1))
  end function make_conic

  ! Asphere extra-param data slot convention (matches current lens-editor display):
  !   data(1)  = conic K          param_cmds(1)  = "K"
  !   data(2)  = A4  (4th order)  param_cmds(2)  = "A"
  !   data(3)  = A6  (6th order)  param_cmds(3)  = "B"
  !   data(4)  = A8  (8th order)  param_cmds(4)  = "C"
  !   data(5)  = A10 (10th order) param_cmds(5)  = "D"
  !   data(6)  = A12 (12th order) param_cmds(6)  = "E"
  !   data(7)  = A14 (14th order) param_cmds(7)  = "F"
  !   data(8)  = A16 (16th order) param_cmds(8)  = "G"
  !   data(9)  = A18 (18th order) param_cmds(9)  = "H"
  !   data(10) = A20 (20th order) param_cmds(10) = "I"
  !   data(11) = A2  (plano term, internal — excluded from num_params)
  ! coeffs argument: coeffs(1:9)=A4..A20, coeffs(10)=A2 (unchanged from ALENS loading)
  function make_asphere(radius, thickness, conic, glass_name, glass_catalog, coeffs) result(s)
    use pickup_manager, only: pickup_j_from_cli, pickup_qual_from_j
    real(real64),     intent(in)           :: radius, thickness, conic
    character(len=*), intent(in), optional :: glass_name, glass_catalog
    real(real64),     intent(in), optional :: coeffs(10)
    type(asphere_surface) :: s
    integer :: i
    s%type_name  = "Asphere"
    s%cv         = merge(0.0_real64, 1.0_real64/radius, abs(radius) > 1.0e15_real64)
    s%thickness  = thickness
    s%conic      = conic
    s%num_params = 10
    s%data(1)    = conic        ! display/edit slot — mirrors self%conic
    s%param_names(1)  = "Conic (K)";        s%param_cmds(1)  = "K"
    s%param_names(2)  = "4th order (A)";    s%param_cmds(2)  = "A"
    s%param_names(3)  = "6th order (B)";    s%param_cmds(3)  = "B"
    s%param_names(4)  = "8th order (C)";    s%param_cmds(4)  = "C"
    s%param_names(5)  = "10th order (D)";   s%param_cmds(5)  = "D"
    s%param_names(6)  = "12th order (E)";   s%param_cmds(6)  = "E"
    s%param_names(7)  = "14th order (F)";   s%param_cmds(7)  = "F"
    s%param_names(8)  = "16th order (G)";   s%param_cmds(8)  = "G"
    s%param_names(9)  = "18th order (H)";   s%param_cmds(9)  = "H"
    s%param_names(10) = "20th order (I)";   s%param_cmds(10) = "I"
    ! KDP set-commands and PIKUP qualifiers/J-indexes.  The pickup J index
    ! comes from the pickup_manager kind table via the param's CLI name
    ! (K -> CC=4, A..I -> AD..AL = 5..8,27..31); the set-command differs from
    ! the qualifier only for the conic (CCK vs CC, after the CC rename).
    s%param_cmds_kdp(1:10)   = [character(len=SURF_CMD_LEN) :: &
      "CCK", "AD", "AE", "AF", "AG", "AH", "AI", "AJ", "AK", "AL"]
    do i = 1, 10
      s%param_pikup_idx(i)  = pickup_j_from_cli(trim(s%param_cmds(i)))
      s%param_pikup_qual(i) = pickup_qual_from_j(s%param_pikup_idx(i))
    end do
    if (present(coeffs)) then
      s%data(2:10) = coeffs(1:9)   ! A4..A20
      s%data(11)   = coeffs(10)    ! A2 (plano/internal)
    end if
    if (present(glass_name))    s%glass_name    = glass_name
    if (present(glass_catalog)) s%glass_catalog = glass_catalog
  end function make_asphere

  ! ---------------------------------------------------------------------------
  ! Shared computational kernels (not type-bound)
  ! ---------------------------------------------------------------------------

  ! Evaluate conic surface sag and its derivative with respect to rho^2.
  ! sag(rho^2) = cv * rho^2 / (1 + sqrt(1 - (K+1) * cv^2 * rho^2))
  pure subroutine compute_conic_sag(cv, conic, rho2, sag, dsag_drho2)
    real(real64), intent(in)  :: cv, conic, rho2
    real(real64), intent(out) :: sag, dsag_drho2
    real(real64) :: q
    q = sqrt(max(1.0_real64 - (conic + 1.0_real64)*cv*cv*rho2, 1.0e-30_real64))
    sag = cv * rho2 / (1.0_real64 + q)
    dsag_drho2 = cv / (1.0_real64 + q)**2 * &
                 ((1.0_real64 + q) + (conic + 1.0_real64)*cv*cv*rho2 / (2.0_real64*q))
  end subroutine

  ! Newton-Raphson intersection with a conic surface.
  pure subroutine intersect_conic(cv, conic, ray, tol)
    real(real64),        intent(in)    :: cv, conic
    type(surf_ray_data), intent(inout) :: ray
    real(real64),        intent(in)    :: tol
    real(real64) :: rho2, sag, ds, ft, dft, t, xi, yi, mag
    integer :: iter
    integer, parameter :: MAXITER = 50

    if (abs(cv) < 1.0e-15_real64) then
      if (abs(ray%n) > 1.0e-15_real64) then
        t = -ray%z / ray%n
        ray%x = ray%x + ray%l*t;  ray%y = ray%y + ray%m*t;  ray%z = 0.0_real64
        ray%path = ray%path + abs(t)
        ray%ln = 0.0_real64;  ray%mn = 0.0_real64;  ray%nn = 1.0_real64
      end if
      return
    end if

    t  = -ray%z / ray%n

    do iter = 1, MAXITER
      xi = ray%x + ray%l*t;  yi = ray%y + ray%m*t
      rho2 = xi*xi + yi*yi
      call compute_conic_sag(cv, conic, rho2, sag, ds)
      ft = ray%z + ray%n*t - sag
      if (abs(ft) <= tol) exit
      dft = ray%n - 2.0_real64*ds*(xi*ray%l + yi*ray%m)
      if (abs(dft) < 1.0e-30_real64) exit
      t = t - ft/dft
    end do

    ray%x = ray%x + ray%l*t;  ray%y = ray%y + ray%m*t;  ray%z = ray%z + ray%n*t
    ray%path = ray%path + abs(t)

    rho2 = ray%x*ray%x + ray%y*ray%y
    call compute_conic_sag(cv, conic, rho2, sag, ds)
    ray%ln = -2.0_real64*ds*ray%x;  ray%mn = -2.0_real64*ds*ray%y;  ray%nn = 1.0_real64
    mag = sqrt(ray%ln**2 + ray%mn**2 + ray%nn**2)
    ray%ln = ray%ln/mag;  ray%mn = ray%mn/mag;  ray%nn = ray%nn/mag
  end subroutine intersect_conic

  ! Even-asphere polynomial terms and their derivative with respect to rho^2.
  ! coeffs(1:9)=A4,A6,A8,A10,A12,A14,A16,A18,A20;  coeffs(10)=A2 (plano term).
  ! Shared by ray intersection and the sag() methods so they cannot drift.
  pure subroutine compute_asphere_poly(coeffs, rho2, poly, dpoly_drho2)
    real(real64), intent(in)  :: coeffs(10), rho2
    real(real64), intent(out) :: poly, dpoly_drho2
    real(real64) :: rho4, rho6, rho8, rho10

    rho4  = rho2*rho2;  rho6 = rho4*rho2;  rho8 = rho6*rho2;  rho10 = rho8*rho2

    poly  = coeffs(10)*rho2 + coeffs(1)*rho4 + coeffs(2)*rho6 + &
            coeffs(3)*rho8 + coeffs(4)*rho10 + coeffs(5)*rho2*rho10 + &
            coeffs(6)*rho4*rho10 + coeffs(7)*rho6*rho10 + &
            coeffs(8)*rho8*rho10 + coeffs(9)*rho10*rho10

    dpoly_drho2 = coeffs(10) + 2.0_real64*coeffs(1)*rho2  + 3.0_real64*coeffs(2)*rho4  + &
            4.0_real64*coeffs(3)*rho6  + 5.0_real64*coeffs(4)*rho8  + &
            6.0_real64*coeffs(5)*rho10 + 7.0_real64*coeffs(6)*rho2*rho10 + &
            8.0_real64*coeffs(7)*rho4*rho10 + 9.0_real64*coeffs(8)*rho6*rho10 + &
            10.0_real64*coeffs(9)*rho8*rho10
  end subroutine compute_asphere_poly

  ! Newton-Raphson intersection with an even asphere.
  ! coeffs(1:9)=A4,A6,A8,A10,A12,A14,A16,A18,A20;  coeffs(10)=A2 (plano term)
  pure subroutine intersect_asphere(cv, conic, coeffs, ray, tol)
    real(real64),        intent(in)    :: cv, conic, coeffs(10)
    type(surf_ray_data), intent(inout) :: ray
    real(real64),        intent(in)    :: tol
    real(real64) :: rho2
    real(real64) :: sag, ds, poly, dpoly, ft, dft, t, xi, yi, mag
    integer :: iter
    integer, parameter :: MAXITER = 50

    t  = merge(0.0_real64, -ray%z/ray%n, abs(ray%n) < 1.0e-15_real64)

    do iter = 1, MAXITER
      xi = ray%x + ray%l*t;  yi = ray%y + ray%m*t
      rho2  = xi*xi + yi*yi

      call compute_conic_sag(cv, conic, rho2, sag, ds)
      call compute_asphere_poly(coeffs, rho2, poly, dpoly)

      ft = ray%z + ray%n*t - (sag + poly)
      if (abs(ft) <= tol) exit
      dft = ray%n - 2.0_real64*(ds + dpoly)*(xi*ray%l + yi*ray%m)
      if (abs(dft) < 1.0e-30_real64) exit
      t = t - ft/dft
    end do

    ray%x = ray%x + ray%l*t;  ray%y = ray%y + ray%m*t;  ray%z = ray%z + ray%n*t
    ray%path = ray%path + abs(t)

    rho2  = ray%x*ray%x + ray%y*ray%y
    call compute_conic_sag(cv, conic, rho2, sag, ds)
    call compute_asphere_poly(coeffs, rho2, poly, dpoly)

    ray%ln = -2.0_real64*(ds + dpoly)*ray%x
    ray%mn = -2.0_real64*(ds + dpoly)*ray%y
    ray%nn = 1.0_real64
    mag = sqrt(ray%ln**2 + ray%mn**2 + ray%nn**2)
    ray%ln = ray%ln/mag;  ray%mn = ray%mn/mag;  ray%nn = ray%nn/mag
  end subroutine intersect_asphere

  ! Vector Snell's law: updates ray direction cosines using surface normal and
  ! n_in/n_out stored in the ray record.
  ! Normal convention: ln/mn/nn point from medium 1 to medium 2 (same general
  ! direction as propagation), matching the HITASP/INTERACK convention where
  ! cos_i = d · n̂ > 0 for a forward-going ray.
  ! Flags TIR by negating n_out.
  pure subroutine apply_snell(ray)
    type(surf_ray_data), intent(inout) :: ray
    real(real64) :: mu, cos_i, cos_t, disc
    mu    = ray%n_in / ray%n_out
    cos_i = ray%l*ray%ln + ray%m*ray%mn + ray%n*ray%nn   ! d · n̂  (> 0 for forward ray)
    disc  = 1.0_real64 - mu*mu*(1.0_real64 - cos_i*cos_i)
    if (disc < 0.0_real64) then
      ray%n_out = -abs(ray%n_out)
      return
    end if
    cos_t = sqrt(disc)
    ray%l = mu*ray%l + (cos_t - mu*cos_i)*ray%ln
    ray%m = mu*ray%m + (cos_t - mu*cos_i)*ray%mn
    ray%n = mu*ray%n + (cos_t - mu*cos_i)*ray%nn
    ray%opl = ray%opl + ray%path * ray%n_in
  end subroutine apply_snell

  ! Standard paraxial refraction: n'u' = nu - y(n'-n)c
  pure subroutine paraxial_refract(cv, h_in, u_in, n_in, n_out, h_out, u_out)
    real(real64), intent(in)  :: cv, h_in, u_in, n_in, n_out
    real(real64), intent(out) :: h_out, u_out
    h_out = h_in
    u_out = (n_in*u_in - h_in*(n_out - n_in)*cv) / n_out
  end subroutine paraxial_refract

  ! ---------------------------------------------------------------------------
  ! sphere_surface methods
  ! ---------------------------------------------------------------------------

  pure subroutine sphere_intersect(self, ray, tol)
    class(sphere_surface), intent(in)    :: self
    type(surf_ray_data),   intent(inout) :: ray
    real(real64),          intent(in)    :: tol
    call intersect_conic(self%cv, self%conic, ray, tol)
  end subroutine

  pure subroutine sphere_real_trace(self, ray, tol)
    class(sphere_surface), intent(in)    :: self
    type(surf_ray_data),   intent(inout) :: ray
    real(real64),          intent(in)    :: tol
    call intersect_conic(self%cv, self%conic, ray, tol)
    call apply_snell(ray)
  end subroutine

  pure subroutine sphere_paraxial(self, h_in, u_in, n_in, n_out, h_out, u_out)
    class(sphere_surface), intent(in) :: self
    real(real64), intent(in)  :: h_in, u_in, n_in, n_out
    real(real64), intent(out) :: h_out, u_out
    call paraxial_refract(self%cv, h_in, u_in, n_in, n_out, h_out, u_out)
  end subroutine

  ! Conic sag at radial height rho = sqrt(rho2).
  pure function sphere_sag(self, rho2) result(z)
    class(sphere_surface), intent(in) :: self
    real(real64), intent(in) :: rho2
    real(real64) :: z
    real(real64) :: ds
    call compute_conic_sag(self%cv, self%conic, rho2, z, ds)
  end function

  ! ---------------------------------------------------------------------------
  ! asphere_surface methods
  ! ---------------------------------------------------------------------------

  pure subroutine asphere_intersect(self, ray, tol)
    class(asphere_surface), intent(in)    :: self
    type(surf_ray_data),    intent(inout) :: ray
    real(real64),           intent(in)    :: tol
    ! data(2:10)=A4..A20, data(11)=A2 — matches intersect_asphere coeffs(1:9)+coeffs(10)
    call intersect_asphere(self%cv, self%conic, self%data(2:11), ray, tol)
  end subroutine

  pure subroutine asphere_real_trace(self, ray, tol)
    class(asphere_surface), intent(in)    :: self
    type(surf_ray_data),    intent(inout) :: ray
    real(real64),           intent(in)    :: tol
    call intersect_asphere(self%cv, self%conic, self%data(2:11), ray, tol)
    call apply_snell(ray)
  end subroutine

  pure subroutine asphere_paraxial(self, h_in, u_in, n_in, n_out, h_out, u_out)
    class(asphere_surface), intent(in) :: self
    real(real64), intent(in)  :: h_in, u_in, n_in, n_out
    real(real64), intent(out) :: h_out, u_out
    ! A2 (data(11)) gives an effective curvature correction for plano-aspheres
    real(real64) :: cv_eff
    cv_eff = self%cv + 2.0_real64*self%data(11)
    call paraxial_refract(cv_eff, h_in, u_in, n_in, n_out, h_out, u_out)
  end subroutine

  ! Full even-asphere sag: conic base + polynomial terms (A2, A4..A20), the
  ! same expression the ray intersection solves against.
  pure function asphere_sag(self, rho2) result(z)
    class(asphere_surface), intent(in) :: self
    real(real64), intent(in) :: rho2
    real(real64) :: z
    real(real64) :: ds, poly, dpoly
    call compute_conic_sag(self%cv, self%conic, rho2, z, ds)
    call compute_asphere_poly(self%data(2:11), rho2, poly, dpoly)
    z = z + poly
  end function

end module mod_surface_type
