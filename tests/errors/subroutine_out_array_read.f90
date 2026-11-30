module m
    implicit none
contains
    subroutine s(v)
        integer, intent(out) :: v(:)
        v(2) = v(1)
    end subroutine s
end module m
program p
    use m
    integer :: a(3)
    a = 0
    call s(a)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: subroutine_out_array_read.f90:6:16: error: array element "v(1)" is used before it is defined
