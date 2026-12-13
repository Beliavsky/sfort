function f(x)
  real, intent(in) :: x
  real :: f
  f = 2*x
end function f
program p
  interface
    elemental function f(x)
      real, intent(in) :: x
      real :: f
    end function f
  end interface
  print *, f(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: interface_pure_mismatch2.f90:8:5: error: the interface of function "f" says it is pure, but the function is not
