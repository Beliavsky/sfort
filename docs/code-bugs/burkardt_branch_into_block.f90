! John Burkardt's laupack.f90:186 (and lau_np.f90:5908): "if ( middle ) go
! to 20", with label 20 inside a DO WHILE and an IF (a routine that returns
! from inside the loop and resumes there on the next call). A branch must
! not go into a block from outside it (F2018 11.1.2.1, 11.2.1).
program burkardt_branch_into_block
  implicit none
  integer :: i = 0
  logical :: middle = .true.
  if ( middle ) go to 20
  do while ( i < 3 )
    i = i + 1
    if ( i > 0 ) then
20    continue
      print *, 'i =', i
    end if
  end do
end program burkardt_branch_into_block
