module m
    implicit none
    type :: t
        integer :: v
    end type t
contains
    subroutine s(x)
        class(t), intent(in) :: x
        select type (x)
        type is (integer)
            print *, 'int'
        end select
    end subroutine s
end module m
program p
    use m
    implicit none
    call s(t(1))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_guard_needs_any.f90:10:9: error: an intrinsic type in a type guard needs a CLASS(*) selector
