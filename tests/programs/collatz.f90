program collatz
  implicit none
  integer :: n, steps, best, best_start, i
  best = 0
  best_start = 0
  do i = 1, 3000
     n = i
     steps = 0
     do while (n /= 1)
        if (mod(n, 2) == 0) then
           n = n / 2
        else
           n = 3 * n + 1
        end if
        steps = steps + 1
     end do
     if (steps > best) then
        best = steps
        best_start = i
     end if
  end do
  print *, 'longest chain below 3000 starts at', best_start, 'with', best, 'steps'
end program collatz
