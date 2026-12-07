module m
interface
  module function f(x) result(y)
    real, intent(in) :: x
    real :: y
  end function f
end interface
end module m
submodule (m) impl
contains
  module procedure g
  end procedure g
end submodule impl
program p
print *, 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: submodule_no_interface.f90:11:3: error: separate module procedure "g" has no interface body (MODULE FUNCTION or MODULE SUBROUTINE) in module "m"
