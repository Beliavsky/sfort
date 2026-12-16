! Fortran-Linked-List (commit 8d1165f), Simple_List/Test_Program.f90:53:
! j = rand()*length is 0 whenever RAND returns less than 1/length, and
! L%get(j) then references element 0 of a node's array, whose lower bound
! is 1. A subscript must be within the bounds of its dimension. gfortran
! reads outside the array (in the program it crashes; here it prints
! "done"), gfortran -fcheck=all stops with "Index '0' of dimension 1 of
! array ... below lower bound of 1", and sfort stops with "index 0 is
! outside the bounds 1:12".
program fortran_linked_list_rand_index
  implicit none
  integer :: items(12), i, j
  items = [(i, i = 1, 12)]
  call srand(123456789)
  do i = 1, 100
    j = rand()*size(items)
    if (items(j) == 0) exit
  end do
  print *, 'done'
end program fortran_linked_list_rand_index
