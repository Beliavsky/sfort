program p
    implicit none
    class(*), allocatable :: x
    x = 1
    select type (x)
    class is (integer)
        print *, 'int'
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_class_is_intrinsic.f90:6:5: error: CLASS IS needs a derived type
