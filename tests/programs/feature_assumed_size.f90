program p
real :: a(6) = [1, 2, 3, 4, 5, 6]
call show(a, 6)
call show(a(4), 3)
contains
subroutine show(x, n)
  integer, intent(in) :: n
  real, intent(in) :: x(*)
  print *, x(1:n)
end subroutine show
end program p
