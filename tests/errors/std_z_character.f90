program p
    implicit none
    character(len=1) :: c
    c = '['
    write (*, '(z2.2)') c
end program p
! SFORT-OPTIONS: -std=f2023
! EXPECT-EXIT: 2
! EXPECT-STDERR: std_z_character.f90:5:25: error: the format gives Z2.2 for output item 1, which is CHARACTER: B, O and Z editing of CHARACTER is not standard Fortran, not allowed with -std=f2023
