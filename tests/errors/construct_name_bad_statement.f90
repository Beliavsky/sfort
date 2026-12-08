program p
    implicit none
    integer :: i = 1
    a: print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: construct_name_bad_statement.f90:4:8: error: a construct name must be on IF, DO, SELECT CASE, SELECT TYPE, SELECT RANK, BLOCK, ASSOCIATE, CRITICAL or FORALL, found "print"
