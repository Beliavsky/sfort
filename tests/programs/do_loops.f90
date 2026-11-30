program do_loops
  implicit none
  integer :: i, j, k, count
  integer(8) :: m
  do i = 10, 1
     print *, 'never'
  end do
  print *, 'after zero-trip loop', i
  do i = 1, 10, 3
  end do
  print *, 'final value', i
  do i = 5, -5, -4
     print *, 'down', i
  end do
  print *, 'final value', i
  count = 0
  outer: do i = 1, 10
     inner: do j = 1, 10
        if (j > i) cycle outer
        if (i * j > 30) exit outer
        count = count + 1
     end do inner
  end do outer
  print *, 'count', count, i, j
  k = 0
  do while (k < 5)
     k = k + 2
  end do
  print *, 'while ended at', k
  k = 0
  do
     k = k + 1
     if (mod(k, 2) == 0) cycle
     if (k > 7) exit
     print *, 'odd', k
  end do
  m = 0
  do m = 3000000000_8, 3000000002_8
     print *, m
  end do
  do, i = 1, 2
     print *, 'legacy comma', i
  enddo
end program do_loops
