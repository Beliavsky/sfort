! John Burkardt's codepack_test.f90:778: the test declares adj1(10,10),
! cg_example_cube receives it as adj(8,8) and fills its 64 elements (with
! leading dimension 8), and the test then reads the diagonal adj1(i,i),
! i = 1 to 8, with leading dimension 10: adj1(7,7) is element 67, never
! set. A reference to a variable that is not defined is not allowed
! (F2018 19.6.6); the values read are not those the routine set.
program burkardt_leading_dimension
  implicit none
  integer adj1(10,10)
  integer i, ncolor
  call fill ( adj1 )
  ncolor = 0
  do i = 1, 8
    ncolor = max ( ncolor, adj1(i,i) )
  end do
  print *, ncolor
end program burkardt_leading_dimension
subroutine fill ( adj )
  implicit none
  integer adj(8,8)
  integer i
  adj(1:8,1:8) = 0
  do i = 1, 8
    adj(i,i) = i
  end do
end subroutine fill
