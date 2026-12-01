program p
    implicit none
    integer :: i = 1
    associate (j => i + 1)
        j = 5
    end associate
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assoc_change_expression.f90:5:9: error: cannot change associate name "j": its selector is an expression or cannot be changed
