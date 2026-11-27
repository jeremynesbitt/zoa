! Edge thickness of a gap (surface k to k+1), two ways:
!
!  * Along the reference rays (CODE V's rule for the general constraints MNE
!    and MAE, and for ET Sk): "the worst case (along axis and reference
!    rays)".  Each stored reference ray R1..R5 of every field hits surface k
!    at radial height rA and surface k+1 at rB; its edge thickness is
!        thi(k) - sag_k(rA) + sag_k+1(rB)
!    and the gap's value is the smallest over the rays.  The axis (center
!    thickness, the on-axis chief ray) is held by MNT / MNA / CT and is left
!    out.
!
!  * Mechanical (ET Sk MEC): the smallest gap between the two surfaces as the
!    lens drawing shows them, from the axis out to the smaller of the two
!    element edges.  Each surface follows its own curve out to its own drawn
!    aperture and then continues flat to its element's edge (the largest
!    drawn aperture over the piece of glass it bounds) -- lens_draw_apertures,
!    which VIE uses, so the check and the drawing agree.  (CODE V's own MEC
!    definition -- IDS, overage factor/constant -- is not documented in the
!    references available; this is Zoa's definition.)
!
! Sags come from the typed surfaces, so the caller keeps them current
! (ldm%refresh_typed_surf_geom) when the lens is changing.
module mod_edge_thickness
  use iso_fortran_env, only: real64
  implicit none
  private
  public :: gap_ray_heights, edge_at_heights, ray_edge_thickness, mec_edge_thickness, &
            et_refresh_rays
  public :: et_hold_rays

  ! .true. while AUT runs: the reference rays traced at the start of the run
  ! give the heights (as the general constraints' fixed heights); the sags
  ! are evaluated live.  Outside a run each evaluation retraces the rays.
  logical :: et_hold_rays = .false.

  integer, parameter :: MAX_HEIGHTS = 5*25

contains

  ! Retrace the reference rays for the current lens (not while AUT holds
  ! them).
  subroutine et_refresh_rays()
    use mod_reference_rays, only: refRays
    if (et_hold_rays .and. refRays%valid) return
    call refRays%populate()
  end subroutine

  ! The radial heights at which each traced reference ray crosses surfaces k
  ! and k+1 (rA, rB; n pairs).  Rays that failed are skipped.
  subroutine gap_ray_heights(k, rA, rB, n)
    use mod_reference_rays, only: refRays, NUM_REF_RAYS
    integer, intent(in) :: k
    real(real64), intent(out) :: rA(MAX_HEIGHTS), rB(MAX_HEIGHTS)
    integer, intent(out) :: n
    integer :: f, j
    real(real64) :: xa, ya, za, xb, yb, zb
    logical :: okA, okB

    n = 0
    if (.not. refRays%valid) return
    do f = 1, refRays%getNumFields()
      do j = 1, NUM_REF_RAYS
        if (refRays%isVignetted(f, j)) cycle
        call refRays%getSurfXYZ(f, j, k, xa, ya, za, okA)
        call refRays%getSurfXYZ(f, j, k+1, xb, yb, zb, okB)
        if (.not. (okA .and. okB)) cycle
        ! the axial ray (on-axis chief) measures the center thickness, which
        ! MNT / MNA / CT hold: not an edge
        if (max(sqrt(xa*xa + ya*ya), sqrt(xb*xb + yb*yb)) < 1.0e-6_real64) cycle
        if (n >= MAX_HEIGHTS) return
        n = n + 1
        rA(n) = sqrt(xa*xa + ya*ya)
        rB(n) = sqrt(xb*xb + yb*yb)
      end do
    end do
  end subroutine

  ! The smallest  thi(k) - sag_k(rA) + sag_k+1(rB)  over the n height pairs.
  real(real64) function edge_at_heights(k, rA, rB, n) result(edge)
    use mod_lens_data_manager, only: ldm
    use mod_surface, only: surf_thickness
    integer, intent(in) :: k, n
    real(real64), intent(in) :: rA(:), rB(:)
    integer :: i
    real(real64) :: e

    edge = surf_thickness(k)
    if (.not. haveSurfaces(k)) return
    do i = 1, n
      e = surf_thickness(k) - ldm%surfaces(k)%s%sag(rA(i)**2) &
      &                     + ldm%surfaces(k+1)%s%sag(rB(i)**2)
      if (e /= e) cycle                        ! beyond a sphere's edge
      if (i == 1) then
        edge = e
      else
        edge = min(edge, e)
      end if
    end do
  end function

  ! Worst case along the current reference rays; ok = .false. when no ray
  ! crosses both surfaces (the caller falls back to the aperture height).
  real(real64) function ray_edge_thickness(k, ok) result(edge)
    integer, intent(in) :: k
    logical, intent(out) :: ok
    real(real64) :: rA(MAX_HEIGHTS), rB(MAX_HEIGHTS)
    integer :: n

    call gap_ray_heights(k, rA, rB, n)
    ok = n > 0
    edge = edge_at_heights(k, rA, rB, n)
  end function

  ! Mechanical edge clearance of the gap: the smallest separation of the two
  ! drawn profiles out to the smaller element edge.
  real(real64) function mec_edge_thickness(k) result(edge)
    use mod_lens_data_manager, only: ldm
    use mod_surface, only: surf_thickness
    integer, intent(in) :: k
    integer, parameter :: NS = 200
    real(real64) :: ownA, ownB, elemA, elemB, rMax, r, e, pts(NS+4)
    integer :: i, np

    edge = surf_thickness(k)
    if (.not. haveSurfaces(k)) return
    call drawnSemis(k, ownA, elemA)
    call drawnSemis(k+1, ownB, elemB)
    rMax = min(elemA, elemB)
    if (rMax <= 0.0_real64) return

    np = 0
    do i = 0, NS
      np = np + 1
      pts(np) = rMax*real(i, real64)/real(NS, real64)
    end do
    ! the corners where a surface turns flat
    if (ownA < rMax) then; np = np + 1; pts(np) = ownA; end if
    if (ownB < rMax) then; np = np + 1; pts(np) = ownB; end if

    edge = huge(1.0_real64)
    do i = 1, np
      r = pts(i)
      e = surf_thickness(k) - ldm%surfaces(k)%s%sag(min(r, ownA)**2) &
      &                     + ldm%surfaces(k+1)%s%sag(min(r, ownB)**2)
      if (e /= e) cycle
      edge = min(edge, e)
    end do
    if (edge == huge(1.0_real64)) edge = surf_thickness(k)
  end function

  ! A surface's drawn aperture (curve) and its element's edge, as the lens
  ! drawing has them; a surface that does not take part in the drawing's
  ! element sizing (non-circular, decentred aperture) uses its clear
  ! aperture for both.
  subroutine drawnSemis(i, own, elem)
    use lens_draw_apertures, only: lensDrawOwnSemi, lensDrawElementSemi
    use mod_lens_data_manager, only: ldm
    integer, intent(in) :: i
    real(real64), intent(out) :: own, elem
    own = lensDrawOwnSemi(i, 1)
    if (own < 0.0_real64) then
      own = ldm%getEvalSemiDia(i)
      elem = own
      return
    end if
    elem = max(own, lensDrawElementSemi(i, 1))
  end subroutine

  logical function haveSurfaces(k)
    use mod_lens_data_manager, only: ldm
    integer, intent(in) :: k
    haveSurfaces = .false.
    if (.not. allocated(ldm%surfaces)) return
    if (k < lbound(ldm%surfaces,1) .or. k+1 > ubound(ldm%surfaces,1)) return
    if (.not. allocated(ldm%surfaces(k)%s)) return
    if (.not. allocated(ldm%surfaces(k+1)%s)) return
    haveSurfaces = .true.
  end function

end module mod_edge_thickness
