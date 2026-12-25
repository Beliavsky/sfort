! As mod_files, with -Werror=unused-dummy-argument and
! -Werror=unused-private: a module read from its .mod file (interfaces, no
! bodies) gets no warnings. sfort calls its procedures in geometry_lib.o.
module geometry_lib
implicit none
private
public :: dp, pi, pt, norm, scaled, area, axpy, count_positive
integer, parameter :: dp = kind(1d0)
real(dp), parameter :: pi = 3.141592653589793d0
type :: pt
   real(dp) :: x = 0, y = 0
end type pt
interface norm
   module procedure norm_v, norm_m
end interface norm
contains
pure function norm_v(v) result(r)
   real(dp), intent(in) :: v(:)
   real(dp) :: r
   r = sqrt(sum(v**2))
end function norm_v
pure function norm_m(m) result(r)
   real(dp), intent(in) :: m(:, :)
   real(dp) :: r
   r = sqrt(sum(m**2))
end function norm_m
pure function scaled(v, s) result(r)
   real(dp), intent(in) :: v(:)
   real(dp), intent(in), optional :: s
   real(dp) :: r(size(v))
   r = v
   if (present(s)) r = v * s
end function scaled
elemental function area(radius) result(a)
   real(dp), intent(in) :: radius
   real(dp) :: a
   a = pi * radius**2
end function area
subroutine axpy(a, x, y)
   real(dp), intent(in) :: a, x(:)
   real(dp), intent(inout) :: y(:)
   y = y + a * x
end subroutine axpy
integer function count_positive(n, v)
   integer, intent(in) :: n
   integer, intent(in) :: v(n)
   count_positive = count(v > 0)
end function count_positive
end module geometry_lib
