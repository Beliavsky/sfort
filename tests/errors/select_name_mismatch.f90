program p
    implicit none
    integer :: k
    k = 1
    s1: select case (k)
    case (1)
    end select s2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_name_mismatch.f90:7:16: error: END SELECT name "s2" does not match "s1"
