! OPEN of a preconnected unit with only changeable modes (as M_io's
! open(unit=stdin, pad='yes')): the modes given change, the others are kept.
program reopen_preconnected
  use, intrinsic :: iso_fortran_env, only: input_unit, output_unit
  implicit none
  character(len=10) :: s
  integer :: ios
  open (unit=output_unit, decimal='comma')
  print '(f6.2)', 1.5
  open (unit=output_unit, sign='plus')
  print '(f6.2)', 2.5
  open (unit=output_unit, decimal='point')
  print '(f6.2)', 3.5
  open (unit=input_unit, pad='no')
  read (input_unit, '(a10)', iostat=ios) s
  print *, ios /= 0
  open (unit=input_unit, pad='yes')
  read (input_unit, '(a10)', iostat=ios) s
  print *, ios, '[', s, ']'
end program
