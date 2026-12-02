program p
    implicit none
    integer :: i = 1
    a: if (i > 0) then
        print *, i
    end if a
    exit a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: exit_named_if_outside.f90:7:5: error: no enclosing construct is named "a"
