program p
    implicit none
    integer :: i, a(3) = 1
    forall (i = 1:3)
        where (a > 0) a = 0
    end forall
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: forall_where_inside.f90:5:9: error: a WHERE in a FORALL whose masks or values use the arrays it assigns is not supported yet
