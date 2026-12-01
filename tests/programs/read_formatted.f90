program read_formatted
    implicit none
    integer :: i, j, k, ios, n
    real :: x, y
    character(len=6) :: name
    character(len=3) :: short
    character(len=40) :: line
    logical :: ok
    integer :: v(4)
    read (*, '(i3, i4, 1x, f6.2)') i, j, x
    print *, i, j, x
    read (*, '(a6, 2x, a)') name, short
    print *, '[', name, '][', short, ']'
    read (*, '(f5.0, t10, i2, l3)') y, k, ok
    print *, y, k, ok
    read (*, '(4i2)') v
    print *, v
    read (*, '(i3 / i3)') i, j
    print *, i, j
    read (*, '(2i3)') i, j, k
    print *, i, j, k
    read (*, '(f6.3)') x
    print *, x
    read (*, '(bz, i5)') i
    print *, i
    line = '  12  3.5  hello  T'
    read (line, *) i, x, name, ok
    print *, i, x, name, ok
    read (line(1:4), '(i4)') j
    print *, j
    line = '7,8,9'
    read (line, *) v(1:3)
    print *, v
    line = '12 abc'
    read (line, *, iostat=ios) i, j
    print *, 'bad value:', ios > 0, i
    short = ''
    read (short, *, iostat=ios) i
    print *, 'empty:', ios < 0
    line = '100'
    read (line, '(i2)') n
    print *, n
end program read_formatted
