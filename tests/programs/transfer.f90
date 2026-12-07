! TRANSFER: the bit patterns of REAL, INTEGER, COMPLEX, LOGICAL and CHARACTER
! values of each kind reinterpreted as another type, scalar and array molds,
! SIZE, and round trips.
program transfer_bits
use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
implicit none
integer(int32) :: i, iv(2)
integer(int64) :: j
real(real32) :: r, rs(2)
real(real64) :: d
complex :: z
character(len=4) :: c
character(len=2) :: cc(3)
character(len=1) :: bytes(8)
logical :: l
i = transfer(1.0, 0)
print *, i
print '(z8)', transfer(-2.5_real32, 0_int32)
r = transfer(1078530011, 1.0)
print *, r
j = transfer(1.0_real64, 0_int64)
print *, j
d = transfer(4607182418800017408_int64, 1.0_real64)
print *, d
c = transfer(1684234849, c)
print *, c
print *, transfer('abcd', 0_int32)
cc = transfer('abcdef', cc)
print *, cc
print *, size(transfer('abcdefg', ['xy'])), transfer('abcdefg', 'xy', 3)
rs = transfer((1.5, -2.0), rs)
print *, rs
z = transfer([3.0, 4.0], z)
print *, z
iv = transfer(1.0_real64, [0_int32])
print *, iv
bytes = transfer(258_int64, bytes)
print *, ichar(bytes)
print *, transfer(transfer(0.1_real64, 0_int64), 0.0_real64)
l = transfer(1, .true.)
print *, l, transfer(.true., 0), transfer(.false., 0)
print *, transfer([1, 2, 3], 0_int64, 1)
print *, size(transfer([1, 2, 3], ['a']))
print *, transfer(transfer('hello world', [0_int32]), 'x', 11)
end program transfer_bits
