! A program in three files, given in compilation order.
program main
    use kinds, only: dp
    use stats, only: mean, describe
    implicit none
    real(dp) :: x(4) = [1.0_dp, 2.5_dp, 4.0_dp, -3.0_dp]
    print *, mean(x)
    call describe(x)
    call twice(x)
    print *, x
end program main

! An external subroutine after the main program.
subroutine twice(x)
    real(8), intent(inout) :: x(4)
    x = 2*x
end subroutine twice
