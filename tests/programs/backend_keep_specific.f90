! SFORT-OPTIONS: --keep-specific-names
! --keep-specific-names: specific names of intrinsics kept as written
! (backend_generic_names shows the default).
program backend_keep_specific
  implicit none
  double precision :: d
  d = dsqrt(2d0) + dabs(-1d0) + float(3)
  print *, d, amax1(1.0, 2.0)
end program backend_keep_specific
! EMIT-CONTAINS: d = dsqrt(2.0_dp) + dabs(-1.0_dp) + float(3)
! EMIT-CONTAINS: amax1(1.0, 2.0)
