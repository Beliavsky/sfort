! MATMUL of REAL(8) and REAL(4) matrices gives gfortran's results to the last
! bit (its library sums in blocks, in an order of its own), compared as bit
! patterns. (Not yet with TRANSPOSE of an argument, which compiled code passes
! without a copy, so that the library sums in another order.)
program matmul_bits
implicit none
integer, parameter :: dp = kind(1.0d0)
real(dp) :: a(7, 5), b(5, 6), v(5)
real :: a4(6, 9), b4(9, 4)
integer :: i
call random_seed(put=[(12345 + 17*i, i = 1, 8)])
call random_number(a)
call random_number(b)
call random_number(v)
call random_number(a4)
call random_number(b4)
a = 10*a - 3
b = 7*b - 2
write (*, '(6(i0,1x))') transfer(matmul(a, b), [0_8])
write (*, '(7(i0,1x))') transfer(matmul(a, v), [0_8])
write (*, '(4(i0,1x))') transfer(matmul(a4, b4), [0])
write (*, '(6(i0,1x))') transfer(matmul(v, b), [0_8])
end program matmul_bits
