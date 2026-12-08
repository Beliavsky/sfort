program p
integer :: k
call split('a b', ' ', k)
end program p
! SFORT-OPTIONS: -std=f2018
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_intrinsic_split.f90:3:1: error: intrinsic "split" is Fortran 2023, not allowed with -std=f2018
