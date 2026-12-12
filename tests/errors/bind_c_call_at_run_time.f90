module m
use, intrinsic :: iso_c_binding, only : c_int
implicit none
interface
   integer(kind=c_int) function system_putchar(ichar) bind (C,name="putchar")
      import c_int
      integer(kind=c_int),intent(in),value :: ichar
   end function system_putchar
end interface
contains
function putchar(ch)
character(len=1),intent(in) :: ch
integer :: putchar
   putchar=system_putchar(ichar(ch,kind=c_int))
end function putchar
end module
program bind_c_call_at_run_time
use m
print *, 'before'
if (command_argument_count() > 5) print *, putchar('a')
print *, 'after'
print *, putchar('b')
end program
! EXPECT-EXIT: 2
! EXPECT-STDERR: bind_c_call_at_run_time.f90:14:12: error: "system_putchar" is a C function (BIND(C)), which sfort cannot call
