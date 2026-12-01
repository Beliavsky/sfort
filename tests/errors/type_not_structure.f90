program p
    implicit none
    real :: r
    r = 1
    print *, r%x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_not_structure.f90:5:16: error: only a variable of derived type has components, such as "%x"
