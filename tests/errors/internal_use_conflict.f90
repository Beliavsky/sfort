module m
contains
    integer function f()
        f = 1
    end function f
end module m
program p
    use m
    implicit none
    print *, f()
contains
    integer function f()
        f = 2
    end function f
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_use_conflict.f90:12:5: error: internal procedure "f" has the name of an entity of its host, declared there or made accessible by USE
