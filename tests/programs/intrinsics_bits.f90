! Bit intrinsics on INTEGER(4) and INTEGER(8), scalars and arrays.
program intrinsics_bits
    implicit none
    integer :: i, j, n, a(4)
    integer(8) :: p, q
    i = 12
    j = 10
    n = 3
    p = 123456789012_8
    q = -1_8
    print *, iand(i, j), ior(i, j), ieor(i, j), not(i), not(-1)
    print *, ishft(i, 2), ishft(i, -2), ishft(-1, -28), ishft(1, 31), ishft(i, 32)
    print *, ibset(i, 0), ibclr(i, 2), btest(i, 2), btest(i, 0), ibits(i, 2, 2)
    print *, ishftc(i, 2), ishftc(i, -1, 4), ishftc(1, -1), ishftc(i, n, 5)
    print *, iand(p, q), ior(p, 1_8), ieor(p, p), not(p), ishft(p, -n), ibits(p, 30, 10)
    print *, popcnt(i), popcnt(-1), popcnt(q), poppar(i), poppar(7), leadz(i), leadz(p), trailz(i), trailz(0)
    print *, shiftl(i, n), shiftr(-16, 2), shifta(-16, 2), maskl(n), maskr(n), maskl(n, 8), maskr(64, kind=8)
    print *, bge(-1, 1), bgt(1, -1), ble(i, j), blt(j, i), bge(p, q)
    print *, merge_bits(i, j, 6), merge_bits(p, q, 255_8), bit_size(i), bit_size(p)
    a = [1, 2, 4, 8]
    print *, ior(a, 1), iand(a, [3, 3, 3, 3]), ishft(a, 1), btest(a, 1), popcnt(a - 1)
    print *, dim(i, j), dim(j, i), dim(p, 0_8)
    print *, dshiftl(i, j, n), dshiftr(i, j, n), dshiftl(p, q, 60), dshiftr(p, q, 4), dshiftl(i, j, 0), dshiftr(i, j, 32)
end program intrinsics_bits
