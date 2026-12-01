program p
    implicit none
contains
    subroutine s()
    contains
        subroutine t()
        end subroutine t
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_nested_contains.f90:5:5: error: an internal procedure cannot contain procedures of its own
