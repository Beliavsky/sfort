program p
    implicit none (kind)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_none_bad_spec.f90:2:20: error: expected TYPE or EXTERNAL in IMPLICIT NONE (...), found "kind"
