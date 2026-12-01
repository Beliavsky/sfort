program p
    implicit none
    go to 10
    block
10      continue
    end block
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: block_goto_into.f90:3:5: error: the branch to label 10 goes into a block (DO, IF, SELECT CASE, BLOCK or ASSOCIATE) from outside it
