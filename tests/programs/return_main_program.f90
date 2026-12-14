! RETURN in a main program (an extension of gfortran and ifx, as
! VectorClass has): the program ends, as at END.
program return_main_program
  implicit none
  integer :: i
  do i = 1, 5
    print *, i
    if (i == 2) return
  end do
  print *, 'not reached'
end program return_main_program
