program p
    implicit none
    real :: a(2, 3), b(2, 3)
    a = 1
    b = 2
    print *, matmul(a, b)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: array_matmul.f90:6:14: error: MATMUL arguments have shapes (2,3) and (2,3), which do not match
