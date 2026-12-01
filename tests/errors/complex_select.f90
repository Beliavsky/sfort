program p
    implicit none
    complex :: z = (1.0, 2.0)
    select case (z)
    case default
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_select.f90:4:18: error: SELECT CASE needs an INTEGER, CHARACTER or LOGICAL expression, not COMPLEX(4)
