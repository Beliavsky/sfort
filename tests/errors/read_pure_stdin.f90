module m
contains
    pure integer function f()
        read *, f
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: read_pure_stdin.f90:4:9: error: READ from standard input is not allowed in pure function "f"
