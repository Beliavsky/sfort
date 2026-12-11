! MATMUL with TRANSPOSE of a variable as an argument: gfortran passes the
! transpose to its library as a view of the variable, and the library then
! sums in another order than for a transposed copy, so the last bits
! differ (as in Changepoint-Library's RuLSIF code). TRANSPOSE of an
! expression, or converted to the other argument's kind, is a copy.
program matmul_transpose_bits
implicit none
integer, parameter :: dp = kind(1d0)
real(dp) :: a(37, 41), b(41, 29), t(41, 37), u(37), w(41)
real :: a4(37, 41), u4(37)
integer :: i
call random_seed(put=[(i, i = 1, 8)])
call random_number(a)
call random_number(b)
call random_number(u)
call random_number(w)
a4 = real(a)
u4 = real(u)
t = transpose(a)
print *, count(matmul(a, transpose(a)) /= matmul(a, t))
print *, count(matmul(transpose(a), u) /= matmul(t, u))
print *, count(matmul(w, transpose(a)) /= matmul(w, t))
print *, count(matmul(transpose(b), transpose(a)) /= matmul(transpose(b), t))
print *, count(matmul(transpose(a4), u4) /= matmul(real(t), u4))
print *, count(matmul(transpose(a4), u) /= matmul(t, u))
print *, count(matmul(transpose(2*a), u) /= matmul(2*t, u))
print "(4es25.17)", matmul(transpose(a), u)
print "(4es16.8)", matmul(transpose(matrix=a4), u4)
end program matmul_transpose_bits
