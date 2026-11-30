program primes
  implicit none
  integer :: n, d, count
  logical :: is_prime
  count = 0
  do n = 2, 200
     is_prime = .true.
     d = 2
     do while (d * d <= n)
        if (mod(n, d) == 0) then
           is_prime = .false.
           exit
        end if
        d = d + 1
     end do
     if (is_prime) then
        count = count + 1
        if (count <= 10 .or. n > 190) print *, count, n
     end if
  end do
  print *, 'primes up to 200:', count
end program primes
