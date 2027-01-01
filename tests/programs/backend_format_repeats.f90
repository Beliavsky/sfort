! Constant formats of WRITE, PRINT and READ written with adjacent alike
! data edit descriptors under one repeat count; for output whose items are
! scalars of one descriptor each (not COMPLEX, no implied DO), without the
! descriptors after the last one an item reaches (output stops at the first
! left without an item, before the string after it): not a format with a
! scale factor or a parenthesized group; a blank after each comma. An IF construct of one statement
! is written as an IF statement by default.
program format_repeats
    implicit none
    integer :: it, i
    real :: x, y, z
    complex :: c
    character(len=3) :: s
    it = 3; x = 1.5; y = -2.25; z = 3.0; c = (1.0, 2.0); s = 'abc'
    write (*, '(i6,f20.10,f20.10,f20.10,f20.10)') it, x, abs(y), abs(z)
    write (*, '(i6, F8.3, f8.3, 2f8.3, " end", f8.3)') it, x, y, z
    write (*, '(i6,f8.3,f8.3," mid",f8.3,f8.3)') it, x, y
    write (*, '(f8.3,f8.3,f8.3)') c, x
    write (*, '(a,a,1x,a/a,a)') s, s, s, s, s
    write (*, '(2i4,i4,3x,i4)') (i, i = 1, 4)
    write (*, '(1p,e12.4,e12.4)') x, y
    write (*, '(f8.3,f8.3,(f8.3))') x, y, z
    write (*, '(i3,i3,i3)') it
    if (x > 1.0) then
        print '(a)', 'big'
    end if
    read (*, '(i4,i4)', iostat=i) it, i
    print *, i /= 0
end program format_repeats
! EMIT-CONTAINS: write (*, '(i6, 3f20.10)') it, x, abs(y), abs(z)
! EMIT-CONTAINS: write (*, '(i6, 3f8.3)') it, x, y, z
! EMIT-CONTAINS: write (*, '(i6, 2f8.3, " mid")') it, x, y
! EMIT-CONTAINS: write (*, '(3f8.3)') c, x
! EMIT-CONTAINS: write (*, '(2a, 1x, a/2a)') s, s, s, s, s
! EMIT-CONTAINS: write (*, '(3i4, 3x, i4)') (i, i = 1, 4)
! EMIT-CONTAINS: write (*, '(1p, e12.4, e12.4)') x, y
! EMIT-CONTAINS: write (*, '(f8.3, f8.3, (f8.3))') x, y, z
! EMIT-CONTAINS: write (*, '(i3)') it
! EMIT-CONTAINS: '(2i4)'
! EMIT-CONTAINS: if (x > 1.0) print '(a)', 'big'
