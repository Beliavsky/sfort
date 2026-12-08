program p
integer :: u
open (newunit=u, file='x.txt')
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_newunit.f90:3:7: error: NEWUNIT= is Fortran 2008, not allowed with -std=f2003
