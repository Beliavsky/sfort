program p
    implicit none
    integer :: i, a(3)
    f: forall (i = 1:3)
        a(i) = i
    end forall g
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_end_name.f90:6:16: error: END FORALL name "g" does not match "f"
