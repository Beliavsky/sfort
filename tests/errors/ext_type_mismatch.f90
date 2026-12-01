integer function f()
    f = 1
end function f
program p
    implicit none
    real :: f
    print *, f()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_type_mismatch.f90:6:13: error: external function "f" returns INTEGER(4), not REAL(4)
