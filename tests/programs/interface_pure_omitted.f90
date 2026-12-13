! An interface body may leave out PURE for a pure procedure (F2018
! 15.4.3.2); one that says PURE must describe a pure procedure
! (tests/errors/interface_pure_mismatch.f90).
pure subroutine s(x)
  real, intent(out) :: x
  x = 1
end subroutine s
pure function g(x)
  real, intent(in) :: x
  real :: g
  g = 3*x
end function g
module m
  interface
    subroutine s(x)
      real, intent(out) :: x
    end subroutine s
    pure function g(x)
      real, intent(in) :: x
      real :: g
    end function g
  end interface
end module m
program p
  use m
  real :: y
  call s(y)
  print *, y, g(y)
end program p
