! Title: Conditional expressions on arrays, and conditional arguments
! Standard: Fortran 2023
! A conditional expression ( cond ? a : b ) chooses between whole arrays,
! and a conditional argument can pass .NIL. to leave an OPTIONAL dummy
! absent.
program conditional
implicit none
real :: x(4) = [1.0, -2.0, 3.0, -4.0], y(4)
logical :: verbose
y = ( sum(x) > 0 ? x : -x )
print '(4f6.1)', y
verbose = .false.
call report('quiet', ( verbose ? 3 : .nil. ))
verbose = .true.
call report('loud', ( verbose ? 3 : .nil. ))
contains
subroutine report(label, level)
   character(*), intent(in) :: label
   integer, intent(in), optional :: level
   if (present(level)) then
      print '(a, " at level ", i0)', label, level
   else
      print '(a, " without a level")', label
   end if
end subroutine report
end program conditional
