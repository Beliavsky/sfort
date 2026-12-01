module m
contains
    pure integer function f(n)
        integer, intent(in) :: n
        open (10, file="x.txt")
        f = n
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: io_open_in_pure.f90:5:9: error: OPEN is not allowed in pure function "f"
