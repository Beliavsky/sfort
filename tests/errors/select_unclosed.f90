program p
    implicit none
    integer :: k
    k = 1
    select case (k)
    case (1)
        k = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_unclosed.f90:5:5: error: this SELECT has no matching END SELECT
