! John Burkardt's mm_io.f90:383: in "if ( .true. ) then ... else ... call
! mm_size_read ( ... )", a branch never taken, a subroutine the library
! does not have (it has mm_size_read_file). (spaeth_test calls data_d_print,
! of spaeth2, under "if ( debug )", debug a constant .false.;
! ps_gg_align_test references the function i_to_a, defined nowhere.)
! gfortran leaves out the branch, so the program links; a program must
! define every procedure it references (F2018 15.5.1).
program burkardt_undefined_dead_call
  implicit none
  if ( .true. ) then
    print *, 'taken'
  else
    call no_such_routine ( 1 )
  end if
end program burkardt_undefined_dead_call
