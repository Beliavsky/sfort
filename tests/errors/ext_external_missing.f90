program p
    implicit none
    real, external :: g
    print *, g(1.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: ext_external_missing.f90:3:23: error: "g" is declared EXTERNAL, but there is no such external function in this file
