module tables
    implicit none
    integer :: primes(6)
    character(len=3) :: months(4)
    data primes /2, 3, 5, 7, 11, 13/
    data months /'jan', 'feb', 'mar', 'apr'/
end module tables

program data_statements
    use tables
    implicit none
    integer, parameter :: n = 5
    integer :: i, j, k, counts(n), m(2, 3)
    real :: x, y, z, grid(3, 3)
    real(8) :: big
    logical :: flag
    character(len=8) :: word
    complex :: c
    data i, j /1, 2/, k /-3/
    data x, y, z /3*0.5/
    data counts /n*0/
    data m /1, 2, 3, 4, 5, 6/
    data (grid(k, k), k = 1, 3) /3*1.0/
    data big /1.0d300/, flag /.true./, word /'data'/, c /(1.0, -2.0)/
    print *, i, j, k, x, y, z
    print *, counts
    print *, m
    print *, grid
    print *, big, flag, '[', word, ']', c
    print *, primes(4), months(3)
    print *, tally(), tally(), tally()
contains
    integer function tally()
        integer :: hits
        data hits /10/
        hits = hits + 1
        tally = hits
    end function tally
end program data_statements
