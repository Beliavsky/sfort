! M_orderpack example/package.f90 (lines 101-104): RINPAR ranks the N lowest
! values and assigns only the first N elements of its INTENT(OUT) argument;
! the program then prints the whole array, expecting the -99 it stored
! before the call in the others. They are undefined after the call.
program m_orderpack_intent_out_partial
  implicit none
  integer :: indx(5)
  indx = -99
  call first_two(indx)
  print *, indx
contains
  subroutine first_two(irngt)
    integer, intent(out) :: irngt(:)
    irngt(1:2) = [3, 1]
  end subroutine
end program
