! RANDOM_SEED with SIZE=, PUT= and GET=, DATE_AND_TIME, and MVBITS.
program intrinsic_subroutines2
    implicit none
    integer :: n, i, values(8), to, a(3), b(3)
    integer, allocatable :: seed(:), back(:)
    integer(8) :: big
    real :: r(4)
    character(8) :: date
    character(10) :: time
    character(5) :: zone
    character(4) :: short
    call random_seed(size=n)
    print *, 'seed size', n
    allocate (seed(n), back(n))
    seed = [(1234567 * i, i = 1, n)]
    call random_seed(put=seed)
    call random_number(r)
    print *, r
    call random_seed(put=seed)
    call random_number(r)
    print *, 'again', r
    call random_seed(get=back)
    call random_seed(put=back)
    call random_number(r(1))
    print *, 'from get', r(1)

    call date_and_time(date, time, zone, values)
    print *, len_trim(date), len_trim(time), len_trim(zone)
    print *, values(1) > 2000, values(2) >= 1 .and. values(2) <= 12, values(3) >= 1 .and. values(3) <= 31
    print *, date(1:4) == char(48 + values(1)/1000) // char(48 + mod(values(1)/100, 10)) // &
                          char(48 + mod(values(1)/10, 10)) // char(48 + mod(values(1), 10))
    call date_and_time(values=values)
    call date_and_time(date=short)
    print *, len(short), values(5) >= 0 .and. values(5) <= 23

    to = 0
    call mvbits(255, 2, 4, to, 8)
    print *, to
    to = -1
    call mvbits(0, 0, 8, to, 4)
    print *, to
    a = [1, 2, 3]
    b = 0
    call mvbits(a, 0, 2, b, 3)
    print *, b
    call mvbits(7, 0, 3, b(2), 0)
    print *, b
    big = 0
    call mvbits(-1_8, 0, 40, big, 10)
    print *, big
end program intrinsic_subroutines2
