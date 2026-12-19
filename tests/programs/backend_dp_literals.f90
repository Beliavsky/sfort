! DOUBLE PRECISION literals written with the kind dp: 1.5d-3 as
! 1.5e-3_dp, 2d0 as 2.0_dp, d+00 left out; KIND(1d0) as dp. Not in a
! character literal.
program backend_dp_literals
  implicit none
  double precision :: lnb, x(4)
  complex(kind(1d0)) :: z
  lnb = 0.693147180559945309417232121458d+00
  x = [1.5d-3, 2d0, .5D0, 3.d+12]
  z = (1d0, -2.5d-1)
  print *, lnb, x, z, 'a 1d0 string'
end program backend_dp_literals
! EMIT-CONTAINS: lnb = 0.693147180559945309417232121458_dp
! EMIT-CONTAINS: x = [1.5e-3_dp, 2.0_dp, 0.5_dp, 3.0e12_dp]
! EMIT-CONTAINS: z = (1.0_dp, -2.5e-1_dp)
! EMIT-CONTAINS: complex(dp) :: z
! EMIT-CONTAINS: 'a 1d0 string'
