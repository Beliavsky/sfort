! CALL of intrinsic subroutines. The random values differ from run to run, so
! only their properties are printed.
program intrinsic_subroutines
    implicit none
    real :: x, xsum, xmin, xmax
    double precision :: d, t0, t1
    integer :: i, count4, rate4, max4
    integer(8) :: count8, rate8
    integer, parameter :: n = 100000

    xsum = 0.0
    xmin = 1.0
    xmax = 0.0
    do i = 1, n
        call random_number(x)
        xsum = xsum + x
        xmin = min(xmin, x)
        xmax = max(xmax, x)
    end do
    print *, xmin >= 0.0, xmax < 1.0, abs(xsum/n - 0.5) < 0.01

    call random_number(harvest=d)
    print *, d >= 0.0d0 .and. d < 1.0d0
    call random_seed()
    call random_number(d)
    print *, d >= 0.0d0 .and. d < 1.0d0

    call cpu_time(t0)
    call cpu_time(time=t1)
    print *, t1 >= t0

    call system_clock(count4, rate4, max4)
    print *, count4 >= 0, rate4 > 0, max4 == huge(max4)
    call system_clock(count_rate=rate8, count=count8)
    print *, count8 >= 0, rate8 > 0
    call system_clock()
end program intrinsic_subroutines
