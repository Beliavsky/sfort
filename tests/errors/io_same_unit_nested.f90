module m
contains
    integer function f(u)
        integer, intent(in) :: u
        write (u, *) "inner"
        f = 1
    end function f
end module m
program p
    use m
    implicit none
    integer :: u
    open (newunit=u, status="scratch")
    write (u, *) f(u)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: io_same_unit_nested.f90:5:9: error: an I/O statement on unit -10 was started while another one on that unit was in progress (by a function called in its list)
