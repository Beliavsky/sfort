program p
    implicit none
    if (.true.) then
10  else
    end if
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_on_else.f90:4:5: error: a label on this statement is not supported
