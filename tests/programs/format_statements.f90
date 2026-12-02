! FORMAT statements, referred to by label from PRINT, WRITE and READ, in the
! main program, a module procedure, an external procedure and an internal
! procedure (each with its own labels).
module report
    implicit none
contains
    subroutine table(x)
        real(8), intent(in) :: x(:)
        integer :: i
100     format (' i', 6x, 'x(i)')
        write (*, 100)
        do 20 i = 1, size(x)
            write (*, 110) i, x(i)
110         format (i2, 1x, f10.4)
20      continue
    end subroutine table
end module report

program format_statements
    use report
    implicit none
    integer :: n, k, m
    real :: y
10  format ('n = ', i0, ', y = ', f8.3)
    character(len=40) :: line
    real(8) :: v(3) = [1.5d0, -2.25d0, 1.0d3]
    n = 42
    y = 3.14159
    print 10, n, y
    write (*, 10) n + 1, -y
    write (*, fmt=10) n + 2, y*2
    write (*, 30) 'it''s', "say ""hi""", v
30  format (a, 1x, a / 3(1pe12.4))
    write (*, 40) (k, k*k, k = 1, 5)
40  format ('pairs:', 3(1x, '(', i0, ',', i0, ')'))
    write (*, 50) .true., 255, 255, 255
50  format (l2, 1x, b0, 1x, o0, 1x, z4.4)
    write (*, 60) 1.0d-5, 12345.678d0
60  format (es12.4e3, 1x, g0, &
            1x, 'end')
    write (line, 70) 7, 8
70  format (i3, '|', i3)
    print '(a)', trim(line)
    read (line, 80) k, m
80  format (i3, 1x, i3)
    print 10, k + m, real(k*m)
    call table(v)
    call external_report(5)
    call inner()
contains
    subroutine inner()
10      format ('inner: ', i0)
        print 10, 99
    end subroutine inner
end program format_statements

subroutine external_report(n)
    integer, intent(in) :: n
    write (*, 10) n, n*n
10  format ('external: ', i0, ' squared is ', i0)
end subroutine external_report
