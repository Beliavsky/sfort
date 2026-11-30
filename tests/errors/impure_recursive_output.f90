module m
contains
    function noisy(x) result(y)
        real(8), intent(in) :: x
        real(8) :: y
        print *, x
        y = x
    end function noisy
end module m
program p
    use m
    print *, noisy(1d0)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: impure_recursive_output.f90:6:9: error: an output statement was started while another one was in progress (a function called in an output list cannot itself produce output)
