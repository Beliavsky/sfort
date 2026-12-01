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
! EXPECT-STDERR: impure_recursive_output.f90:6:9: error: an I/O statement on unit 6 was started while another one on that unit was in progress (by a function called in its list)
