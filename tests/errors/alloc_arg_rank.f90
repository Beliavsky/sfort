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
    integer, allocatable :: w(:, :)
    call s(w)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_arg_rank.f90:12:12: error: argument "v" of subroutine "s" must be an array of rank 1
