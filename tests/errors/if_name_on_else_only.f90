program p
    implicit none
    integer :: i = 1
    if (i > 0) then
        print *, i
    else c
        print *, -i
    end if
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: if_name_on_else_only.f90:6:10: error: ELSE has a name, but its IF construct has none
