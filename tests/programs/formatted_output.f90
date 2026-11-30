program formats
    implicit none
    integer :: i, v(6)
    integer(8) :: big
    real :: x
    double precision :: d, m(2, 3)
    logical :: ok
    x = 3.14159
    d = -2.718281828459045d0
    big = 9000000000_8
    ok = .true.
    v = [(i*i, i = 1, 6)]
    print '(i5)', 42
    print '(i0, 1x, i0)', -7, 123
    print '(i5.3, i3)', 7, 12345
    print '(i0)', big
    print '(f8.3, f10.5, f0.2)', x, d, d
    print '(e12.4, es12.4, en12.4)', d, d, d
    print '(e15.5e3, d12.4, g12.5, g0)', d, d, d, d
    print '(g12.5, g12.5, g12.5)', 1.0d-5, 123456.0d0, 1.0d10
    print '(g0, 1x, g0, 1x, g0)', 42, x, ok
    print '(l2, l5, 1x, g0)', ok, .false., .false.
    print '(a, i0, a)', 'x = ', 5, '!'
    print '(a10, "|", a3, "|")', 'abc', 'abcdef'
    print '("value: ", f6.2)', x
    print '(3i4)', v
    print '(3i4, " end")', v(1:4)
    print '(2(i3, ":"), " /")', v
    print '(i3, /, i3)', 1, 2
    print '(i3 / i3 // i3)', 1, 2, 3
    print '(5x, i3, t2, "a", tr2, "b", tl1, "c")', 9
    print '(i3, :, " never")', 1
    print '(i3, " sep")', 1
    print '(sp, i4, f7.2, ss, i4)', 5, 1.5, 6
    print '(1p, e12.4, 0p, f8.3, -1p, f8.3)', d, d, d
    print '(2pe12.4)', d
    print '(f6.1)', 1.0d10
    print '(i2)', 1234
    print '(*(i0, 1x))', v
    print '(*(i0, :, ", "))', v
    print '(3f6.2)', [(real(i)/3, i = 1, 7)]
    print '((i3, 2(1x, f5.1)))', (i, real(i), real(i)**2, i = 1, 3)
    m = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [2, 3])
    print '(3f5.1)', transpose(m)
    print '()'
    print '(a)'
    print '("only text")'
    print '(rz, f6.2, rn, f6.2, ru, f6.2)', 1.005, 1.005, 1.001
    print '(dc, f8.3)', 2.5
    print '(b10, o5, z5, b0, z0)', 10, 64, 255, 5, 255
    print '(f5.2)', -0.0
    print '(e10.3e1)', 1.0d100
    write (*, '(a, f7.3)') 'pi ~', 4*atan(1.0d0)
    write (*, fmt='(i0)') 77
    write (unit=*, fmt="(2('[', i0, ']'))") 1, 2, 3
end program formats
