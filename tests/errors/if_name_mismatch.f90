program p
    implicit none
    integer :: i = 1
    a: if (i > 0) then
        print *, i
    end if b
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: if_name_mismatch.f90:6:12: error: END IF name "b" does not match "a"
