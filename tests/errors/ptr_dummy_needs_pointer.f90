module m
contains
    subroutine s(p)
        real, pointer, intent(inout) :: p(:)
    end subroutine s
end module m
program q
    use m
    implicit none
    real :: a(3)
    call s(a)
end program q
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_dummy_needs_pointer.f90:11:12: error: argument "p" of subroutine "s" is a POINTER, so it must be a pointer
