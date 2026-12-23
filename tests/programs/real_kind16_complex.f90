! A COMPLEX(8) value times a REAL(16) one is COMPLEX(16).
program p
  implicit none
  real(16) :: q = 1
  complex(8) :: z = (1d0, 2d0)
  print *, z * q
end program p
