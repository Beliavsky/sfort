program strings
    implicit none
    character(len=10) :: a, b
    character(len=*), parameter :: greeting = 'Hello'
    character(len=3), parameter :: short = 'abcdef'
    character :: c
    character(5) :: five
    character*4 :: old
    character(len=:), allocatable :: s
    character(len=20) :: buf
    integer :: i, n
    real(8) :: x
    a = 'abc'
    b = 'abcdefghijklmno'
    c = 'z'
    print *, a, '|', b, '|', c, '|'
    print *, len(a), len_trim(a), len(greeting), len(short), short, len(c)
    print *, trim(a) // '-' // trim(b), '[', greeting // ', world', ']'
    s = 'dynamic'
    print *, s, len(s)
    s = s // ' length string'
    print *, s, len(s)
    s = trim(a)
    print *, '[', s, ']', len(s)
    print *, a == 'abc', a == 'abc   ', 'abc' < 'abd', 'b' > 'abc', a /= b, lge('b', 'a'), llt('a', 'b')
    print *, b(2:4), b(:3), b(8:), b(5:4), len(b(3:7))
    a(2:3) = 'XY'
    print *, a
    a(9:) = '1234'
    print *, a
    five = 'one two three'
    old = 'abcdefg'
    print *, five, '|', old, '|'
    print *, index('hello world', 'o'), index('hello world', 'o', back=.true.), index('abc', 'z')
    print *, scan('hello', 'lo'), scan('hello', 'lo', .true.), verify('aabbc', 'ab'), verify('abc', 'abc')
    print *, '[', adjustl('   left'), ']', '[', adjustr('right   '), ']'
    print *, repeat('ab', 3), '[', repeat('x', 0), ']'
    print *, iachar('A'), ichar('a'), achar(66), char(67), iachar(achar(100))
    n = 42
    x = 3.14159d0
    write (buf, '(i0)') n
    print *, '[', trim(buf), ']'
    write (buf, '(a, f6.2, a)') 'x=', x, ';'
    print *, '[', buf, ']'
    write (buf, *) n
    print *, '[', buf, ']'
    write (buf(1:5), '(i5.5)') 7
    print *, '[', buf, ']'
    s = ''
    do i = 1, 5
        s = s // achar(iachar('a') + i - 1)
    end do
    print *, s
    print '(a)', 'formatted ' // greeting
    print '(a8, "|", a2, "|", a)', 'right', 'truncated', 'whole'
    print '(3a)', 'x', 'y', 'z'
    print '(a, i0)', 'n = ', n
    buf = '(a, i4)'
    print buf, 'via variable:', n
    print '(' // 'f8.3' // ')', x
    if (greeting(1:1) == 'H') print *, 'starts with H'
    print *, new_line('a') == achar(10), len(new_line('a'))
end program strings
