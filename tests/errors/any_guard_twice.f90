program p
    implicit none
    class(*), allocatable :: x
    x = 1.0
    select type (x)
    type is (real)
        print *, 'a'
    type is (real(kind(1.0)))
        print *, 'b'
    end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_guard_twice.f90:8:5: error: this type guard is given twice
