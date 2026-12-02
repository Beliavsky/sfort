program p
    implicit none
    integer :: i, a(3)
    forall (i = 1:3)
        i = 2
    end forall
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_assign_index.f90:5:9: error: cannot assign to DO variable "i" inside its loop
