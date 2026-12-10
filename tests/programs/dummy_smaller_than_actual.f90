! An explicit-shape dummy array with fewer elements than its actual
! argument, as Numerical Recipes' selip passes sel(66) to shell(3, a): after
! the call the actual's elements are all still defined.
program dummy_smaller_than_actual
  implicit none
  real :: sel(5) = [5., 4., 3., 2., 1.]
  real :: w(6)
  call sub(3, sel)
  print *, sel
  w = 1
  call sub(2, w)
  print *, sum(w)
end program

subroutine sub(n, a)
  integer n
  real a(n)
  a(1) = a(n)
end subroutine
