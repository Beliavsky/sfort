! SIGN with INTEGER arguments of different kinds, which gfortran rejects
! too: the standard requires the same type and kind (F2018 16.9.176).
program sign_integer_kinds
    implicit none
    integer(2) :: b
    integer :: a
    a = 5
    b = -1
    print *, sign(a, b)
end program sign_integer_kinds
! EXPECT-EXIT: 1
! EXPECT-STDERR: sign_integer_kinds.f90:9:14: error: the arguments of SIGN must have the same kind
