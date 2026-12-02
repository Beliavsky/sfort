program p
    implicit none
    integer :: i = 1
    a: if (i > 0) print *, i
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: if_name_logical_if.f90:4:19: error: only an IF construct (IF (...) THEN) can have a construct name
