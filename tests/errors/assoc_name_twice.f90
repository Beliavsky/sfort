program p
    implicit none
    integer :: i = 1
    associate (j => i, j => i)
    end associate
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: assoc_name_twice.f90:4:24: error: associate name "j" is given twice
