program p
    implicit none
    if (.true.) then
        go to 10
    else
10      continue
    end if
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_into_other_arm.f90:4:9: error: the branch to label 10 goes into a block (DO, IF, SELECT CASE, BLOCK or ASSOCIATE) from outside it
