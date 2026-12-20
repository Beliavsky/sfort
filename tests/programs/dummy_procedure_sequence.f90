! A procedure passed as an argument and called with a rank-1 array for its
! explicit-shape dummy of rank 2, x(dim_num,n) with n = 1 (sequence
! association), as John Burkardt's quality calls SAMPLE_ROUTINE.
program dummy_procedure_sequence
  implicit none
  external fill
  print *, chi ( 2, fill )
contains
  real function chi ( dim_num, sample_routine )
    integer dim_num
    external sample_routine
    real x(dim_num)
    call sample_routine ( dim_num, 1, x )
    chi = sum ( x )
  end function chi
end program dummy_procedure_sequence
subroutine fill ( dim_num, n, x )
  implicit none
  integer dim_num, n
  real x(dim_num,n)
  x(1:dim_num,1:n) = 1.5
end subroutine fill
