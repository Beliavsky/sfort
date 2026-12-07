! SIMPLE procedures (F2023): pure, using only their arguments, locals and
! named constants, and calling only simple procedures (intrinsics, SPLIT
! included). gfortran 17 does not have the prefix (sfort --compile writes
! PURE); rfortran gives the same values as simple_procedures.out.
module simple_procedures_m
implicit none
integer, parameter :: base = 10
contains
simple integer function digits_of(n) result(d)
   integer, intent(in) :: n
   integer :: m
   m = abs(n)
   d = 1
   do while (m >= base)
      m = m / base
      d = d + 1
   end do
end function digits_of
simple subroutine widen(v, w)
   integer, intent(in) :: v(:)
   integer, intent(out) :: w
   integer :: i
   w = maxval([(digits_of(v(i)), i = 1, size(v))])
end subroutine widen
elemental simple real function half(x)
   real, intent(in) :: x
   half = x / 2
end function half
simple function first_word(line) result(w)
   character(*), intent(in) :: line
   character(len=:), allocatable :: w
   integer :: p
   p = 0
   call split(line, ' ', p)
   w = line(1:p - 1)
end function first_word
end module simple_procedures_m
program simple_procedures
use simple_procedures_m
implicit none
integer :: w
print *, digits_of(7), digits_of(-12345), digits_of(1000000)
call widen([3, 4567, 89], w)
print *, w, half([1.0, 3.0])
print *, '[', first_word('hello simple world'), ']'
end program simple_procedures
