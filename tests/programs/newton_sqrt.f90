program newton_sqrt
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp) :: x, guess, prev
  integer :: iter
  x = 2.0_dp
  guess = 1.0_dp
  iter = 0
  do
     prev = guess
     guess = 0.5_dp * (guess + x / guess)
     iter = iter + 1
     print *, iter, guess, abs(guess - sqrt(x))
     if (abs(guess - prev) < 1.0e-15_dp .or. iter >= 10) exit
  end do
end program newton_sqrt
