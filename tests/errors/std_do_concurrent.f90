program p
integer :: i, a(3)
do concurrent (i = 1:3)
   a(i) = i
end do
print *, a
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_do_concurrent.f90:3:1: error: DO CONCURRENT is Fortran 2008, not allowed with -std=f2003
