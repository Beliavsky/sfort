! B, O and Z editing of REAL and COMPLEX output items (F2008 10.7.2.4): the
! bits of the value (Fujitsu 0060).
program boz_real_output
  implicit none
  real :: x = -1.5
  real(8) :: y = 0.1d0
  real(16) :: q = -2.0_16
  complex :: z = (1.0, -1.0)
  print '(z8.8)', x
  print '(z16.16)', y
  print '(z32.32)', q
  print '(z0)', y
  print '(b32.32)', x
  print '(o22)', y
  print '(2z9)', z
  print '(z16.16)', -0.0d0
end program boz_real_output
