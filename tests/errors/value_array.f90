program p
    call s([1, 2])
contains
    subroutine s(v)
        integer, value :: v(2)
        print *, v
    end subroutine s
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: value_array.f90:5:27: error: VALUE arrays, such as "v", are not supported yet
