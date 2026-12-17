! Two objects of COMMON blocks cannot be in one EQUIVALENCE group: each
! block's storage is its own (F2018 8.10.3.3).
program equivalence_common_object
    implicit none
    real :: a, b
    common /c1/ a
    common /c2/ b
    equivalence (a, b)
    a = 1.0
    print *, b
end program equivalence_common_object
! EXPECT-EXIT: 1
! EXPECT-STDERR: equivalence_common_object.f90:8:21: error: EQUIVALENCE of two objects of COMMON blocks is not allowed
