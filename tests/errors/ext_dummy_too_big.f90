subroutine s(v, n)
    integer, intent(in) :: n
    real, intent(in) :: v(n)
    print *, sum(v)
end subroutine s
program p
    implicit none
    real :: w(3) = 1.0
    call s(w, 5)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: ext_dummy_too_big.f90:3:27: error: dummy array "v" has 5 elements, more than the 3 of its actual argument
