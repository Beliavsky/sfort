! B, O and Z editing of LOGICAL output items (a gfortran extension, an error
! with -std=): 1 for .TRUE., 0 for .FALSE. (Fujitsu 0060).
program boz_logical_output
  implicit none
  logical :: t = .true., f = .false.
  logical(8) :: t8 = .true.
  real :: am = -0.0, ap = 0.0
  print '(z8.8)', t
  print '(z8.8)', f
  print '(z16.16)', t8
  print '(b4, o4, z4)', t, f, t
  print '(z8.8)', am == ap
end program boz_logical_output
