module m
interface
  module function sq(x) result(r)
    real, intent(in) :: x
    real :: r
  end function sq
end interface
end module m
submodule (m) m_impl
contains
  module function sq(x) result(r)
    real, intent(in) :: x
    real :: r
    r = x*x
  end function sq
end submodule m_impl
program p
use m
print *, sq(3.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_submodule.f90:3:3: error: separate module procedures (MODULE FUNCTION and MODULE SUBROUTINE, for submodules) are not supported yet
