module m
type :: t
  integer :: v = 3
  procedure(f_i), pointer, pass(self) :: f => null()
end type t
abstract interface
  function f_i(self) result(r)
    import :: t
    class(t), intent(in) :: self
    integer :: r
  end function f_i
end interface
contains
function g(self) result(r)
  class(t), intent(in) :: self
  integer :: r
  r = self%v
end function g
end module m
program p
use m
type(t) :: x
x%f => g
print *, x%f()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_ppc_pass_name.f90:4:32: error: PASS(name) for procedure pointer components is not supported yet
