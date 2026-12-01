module m
contains
    function f() result(r)
        real, pointer :: r(:)
        r => null()
    end function f
end module m
program q
end program q
! EXPECT-EXIT: 1
! EXPECT-STDERR: ptr_function_result.f90:4:26: error: pointer function results are not supported yet
