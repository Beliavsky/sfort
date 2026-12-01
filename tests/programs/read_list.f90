program read_list
    implicit none
    integer :: i, j, n, ios, total, count
    real :: x
    double precision :: d
    logical :: flag
    character(len=8) :: word
    character(len=20) :: quoted
    integer :: v(5), m(2, 3)
    real(8) :: a(4)
    read *, i, j
    print *, 'i, j =', i, j
    read (*, *) x, d, flag
    print *, x, d, flag
    read *, word, quoted
    print *, '[', word, '][', quoted, ']'
    read *, v
    print *, v
    v = -1
    read *, v(2), v(4)
    print *, v
    read *, n, (a(i), i = 1, n)
    print *, n, a(1:n)
    read *, m
    print *, m
    v = 0
    read *, v(1:3)
    print *, v
    i = 7
    j = 8
    read *, i, j
    print *, 'null keeps:', i, j
    v = 9
    read *, v
    print *, 'repeat:', v
    i = 1
    j = 2
    read *, i, j
    print *, 'slash:', i, j
    read (*, *)
    total = 0
    count = 0
    do
        read (*, *, iostat=ios) n
        if (ios /= 0) exit
        total = total + n
        count = count + 1
    end do
    print *, 'read', count, 'numbers, total', total, ios < 0
end program read_list
