program p
    implicit none
    logical :: b
    b = .true.
    write (*, '(z8.8)') b
end program p
! SFORT-OPTIONS: -std=f2023
! EXPECT-EXIT: 2
! EXPECT-STDERR: std_z_logical.f90:5:25: error: the format gives Z8.8 for output item 1, which is LOGICAL: B, O and Z editing of LOGICAL is not standard Fortran, not allowed with -std=f2023
