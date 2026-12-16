! gfortran's extensions IRAND, RAND and SRAND: the same numbers as
! libgfortran's generator (Park and Miller's), for its default seed, a FLAG
! that restarts (1) or seeds, SRAND (0 selects the default seed), and a
! negative seed (libgfortran's state is a 64-bit unsigned number). RAND's
! bits are printed through TRANSFER.
program gnu_rand
  implicit none
  integer :: i, counts(0:9)
  real :: x
  do i = 1, 3
    print '(i12)', irand()
  end do
  print '(i12)', irand(0)
  print '(i12)', irand(1)
  print '(i12)', irand(5)
  call srand(0)
  print '(i12)', irand()
  call srand(2147483646)
  print '(i12)', irand()
  print '(i12)', irand(-5)
  x = rand(512)
  print '(es16.8, z10)', x, transfer(x, 0)
  x = rand(-5)
  print '(es16.8, z10)', x, transfer(x, 0)
  call srand(123456789)
  counts = 0
  do i = 1, 10000
    x = rand()
    if (x < 0 .or. x >= 1) print *, 'out of range', x
    counts(int(10*x)) = counts(int(10*x)) + 1
  end do
  print '(10i6)', counts
  print '(i12)', irand()
end program gnu_rand
