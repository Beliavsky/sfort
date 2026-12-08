! BIND(C) on a derived type, module variables (with and without NAME=)
! and procedures (after RESULT too), with VALUE dummies, C_CHAR strings
! ending in C_NULL_CHAR, C_SIZEOF of structures and array sections.
module iso_c_binding_bind_m
use, intrinsic :: iso_c_binding, only: c_int, c_double, c_char, c_null_char, c_sizeof, c_size_t, c_long
implicit none
type, bind(c) :: point
   real(c_double) :: x = 0, y = 0
   integer(c_int) :: tag = 0
end type point
integer(c_int), bind(c, name='sf_counter') :: counter = 0
real(c_double), bind(c) :: scale = 2
contains
function norm1(p) bind(c, name="norm1") result(r)
   type(point), intent(in) :: p
   real(c_double) :: r
   r = abs(p%x) + abs(p%y)
end function norm1
subroutine bump(n) bind(c)
   integer(c_int), value :: n
   counter = counter + n
end subroutine bump
pure function c_string(s) result(r)
   character(*), intent(in) :: s
   character(kind=c_char, len=len_trim(s) + 1) :: r
   r = trim(s) // c_null_char
end function c_string
end module iso_c_binding_bind_m
program iso_c_binding_bind
use iso_c_binding_bind_m
use iso_c_binding, only: c_sizeof, c_int
implicit none
type(point) :: p(3)
integer(c_int) :: k(5)
character(len=:), allocatable :: cs
p(2) = point(3.0_c_double, -4.0_c_double, 7)
call bump(5)
call bump(counter)
cs = c_string('abc  ')
print *, norm1(p(2)) * scale, counter, len(cs), iachar(cs(4:4))
print *, c_sizeof(p), c_sizeof(p(1)), c_sizeof(k), c_sizeof(k(2:3)), c_sizeof(1.0_c_double * 2)
print *, kind(counter), kind(scale), kind(c_sizeof(k)), c_long
end program iso_c_binding_bind
