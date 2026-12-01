program p
    implicit none
    integer :: i
    go to 10
    do i = 1, 3
10      print *, i
    end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_goto_into_loop.f90:4:5: error: the branch to label 10 goes into a block (DO, IF, SELECT CASE, BLOCK or ASSOCIATE) from outside it
