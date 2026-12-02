module m
contains
real function apply(f, x)
  interface
    real function f(y)
      real, intent(in) :: y
    end function f
  end interface
  real, intent(in) :: x
  apply = f(x)
end function apply
end module m
program p
use m
intrinsic :: sin
print *, apply(sin, 0.5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_intrinsic_actual.f90:16:16: error: intrinsic procedures, such as "sin", cannot be passed as arguments yet
