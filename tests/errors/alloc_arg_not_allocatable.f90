module m
contains
    subroutine s(v)
        integer, allocatable, intent(inout) :: v(:)
        v = [1]
    end subroutine s
end module m
program p
    use m
    implicit none
    integer :: w(3)
    call s(w)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_arg_not_allocatable.f90:12:12: error: argument "v" of subroutine "s" is ALLOCATABLE, so it must be an ALLOCATABLE array variable
