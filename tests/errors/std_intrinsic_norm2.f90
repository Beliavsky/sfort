program p
print *, norm2([3.0, 4.0])
end program p
! SFORT-OPTIONS: -std=f2003
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_intrinsic_norm2.f90:2:10: error: intrinsic "norm2" is Fortran 2008, not allowed with -std=f2003
