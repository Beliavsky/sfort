program p
    implicit none
    integer :: i = 1
    a: if (i > 0) then
        print *, i
    end if
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: if_name_missing_end.f90:6:11: error: END IF for construct "a" requires its name
