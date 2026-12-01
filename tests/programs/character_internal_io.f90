module conv
    implicit none
contains
    pure function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=20) :: buf
        write (buf, '(i0)') n
        s = trim(buf)
    end function itoa

    pure function ftoa(x) result(s)
        real(8), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=30) :: buf
        write (buf, '(f0.3)') x
        s = trim(buf)
    end function ftoa
end module conv

program nested_io
    use conv
    implicit none
    integer :: i
    print *, 'n=', itoa(5), ' m=', itoa(-123)
    print '(a, i4, 2a)', 'start', 7, ' then ', itoa(99)
    print '(3(a, 1x))', (itoa(i*i), i = 1, 3)
    print '(a, f6.2, a)', 'x is ', 2.5d0, ' or ' // ftoa(2.5d0)
    write (*, '(a)') 'sum = ' // itoa(1 + 2 + 3)
    write (0, '(a)') 'to standard error'
end program nested_io
