! gfortran's SIZEOF(x): the bytes of x, an INTEGER(8), rewritten as
! STORAGE_SIZE(x, 8)/8 * PRODUCT(SHAPE(x, KIND=8)).
program gnu_sizeof
    implicit none
    integer(8) :: r(1000)
    real(4) :: r1(10, 10, 3)
    real(8) :: r2(4, 5)
    complex :: z
    character(len=7) :: s(3)
    integer(2) :: h
    print *, sizeof(r(1)), sizeof(r), sizeof(r1), sizeof(r2(2:3, :))
    print *, sizeof(z), sizeof(s), sizeof(s(1)(2:4)), sizeof(h), kind(sizeof(h))
end program gnu_sizeof
! EMIT-CONTAINS: storage_size(r, 8)
! EMIT-LACKS: sizeof(
