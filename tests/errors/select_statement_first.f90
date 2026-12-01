program p
    implicit none
    integer :: k
    k = 1
    select case (k)
    k = 2
    case (1)
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: select_statement_first.f90:6:5: error: only CASE statements can follow SELECT CASE
