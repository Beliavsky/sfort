! BOZ literal constants as arguments of the F2008 bit intrinsics, scalar and elemental
program t
implicit none
integer(8) :: k8 = 5
integer :: a(3) = [1,2,3]
integer, parameter :: p = iand(z'ff', 15)
print *, iand(z'ff', 15), ior(7, b'1000'), ieor(o'17', 1), iand(k8, z'ffffffffff'), p
print *, bge(z'ff', 1), blt(z'ff', z'100'), bgt(-1, z'ffffffff'), ble(z'ffffffffff', -1)
print *, blt(z'100000000', z'1'), bge(z'ffffffffffffffff', z'1'), blt(z'10000000000000000', z'1'), bge(o'7', b'111')
print *, merge_bits(z'ff', 0, z'f0'), merge_bits(1, z'ff', 255), merge_bits(1,2,z'1'), merge_bits(1_8, 2_8, z'ffffffffff')
print *, dshiftl(z'80000001', 1, 1), dshiftr(1, z'2', 1), dshiftl(1_8, z'8000000000000000', 1)
print *, iand(z'1ff', 1_8), ior(z'fffffffff', 0), kind(iand(z'ff', 1_8))
print *, iand(a, z'2'), bge(a, z'2'), merge_bits(a, z'ff', 1), ior(z'10', a), merge_bits(a, 0, z'1')
end program
