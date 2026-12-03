program p
    integer :: a(2) = [1, 2]
    call s(a)
contains
    subroutine s(v)
        integer, value :: v(*)
        print *, v(1)
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: value_array.f90:6:27: error: VALUE argument "v" cannot be an assumed-size array
