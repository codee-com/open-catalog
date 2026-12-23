! PWR090: Avoid using compiler-specific Fortran libraries
!
! `dbesj0` and `dbesj1` are provided by Intel Fortran's `ifport` library. The
! standard-conforming alternatives `bessel_j0` and `bessel_j1` were introduced
! in Fortran 2008.

! NOT-PWR070: Explicit-shape arrays used for C-interoperability
subroutine compute_bessel_improved_f(n, radius, result) bind(c)
  use iso_c_binding, only : c_double, c_int

  implicit none
  integer(kind=c_int), intent(in), value :: n
  real(kind=c_double), dimension(n), intent(in) :: radius
  real(kind=c_double), dimension(n), intent(out) :: result

  integer(kind=c_int) :: i
  real(kind=c_double) :: j0, j1

  ! Based on: https://en.wikipedia.org/wiki/Airy_disk#Mathematical_formulation
  do i = 1, n
    j0 = bessel_j0(radius(i))
    j1 = bessel_j1(radius(i))
    result(i) = 1.0_c_double - j0 * j0 - j1 * j1
  end do
end subroutine compute_bessel_improved_f
