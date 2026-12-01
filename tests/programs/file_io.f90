module table_io
    implicit none
contains
    subroutine write_table(file, n)
        character(len=*), intent(in) :: file
        integer, intent(in) :: n
        integer :: u, i
        open (newunit=u, file=file, status='replace', action='write')
        write (u, '(a)') '# i  square  root'
        do i = 1, n
            write (u, '(i3, i7, f9.4)') i, i*i, sqrt(real(i, 8))
        end do
        close (u)
    end subroutine write_table

    integer function count_lines(file) result(n)
        character(len=*), intent(in) :: file
        integer :: u, ios
        character(len=200) :: line
        n = 0
        open (newunit=u, file=file, status='old', action='read')
        do
            read (u, '(a)', iostat=ios) line
            if (is_iostat_end(ios)) exit
            n = n + 1
        end do
        close (u)
    end function count_lines

    ! Called in an output list: I/O on another unit is allowed.
    integer function logged(log, k) result(r)
        integer, intent(in) :: log, k
        write (log, '(a, i0)') 'logged ', k
        r = 10 * k
    end function logged
end module table_io

program file_io
    use table_io
    use, intrinsic :: iso_fortran_env, only: iostat_end
    implicit none
    integer :: u, i, j, ios, isq, total, num
    real(8) :: r, x(5), y(5)
    character(len=40) :: header, msg, nm
    character(len=:), allocatable :: dmsg
    logical :: ex, op
    call write_table('sfort_fio_1.txt', 6)
    print *, 'lines:', count_lines('sfort_fio_1.txt')
    open (10, file='sfort_fio_1.txt', status='old')
    read (10, '(a)') header
    print '(a)', trim(header)
    total = 0
    do
        read (10, *, iostat=ios) i, isq, r
        if (ios == iostat_end) exit
        total = total + isq
        print '(i0, 1x, i0, 1x, f0.4)', i, isq, r
    end do
    print *, 'total', total, ios
    rewind (10)
    read (10, *)
    read (10, *) i, j
    print *, 'after rewind', i, j
    backspace 10
    read (10, *) i
    print *, 'after backspace', i
    inquire (unit=10, opened=op, number=num)
    print *, 'opened', op, num
    close (10)
    inquire (unit=10, opened=op)
    print *, 'opened after close', op
    ! list-directed output to a file, then read it back
    x = [1.5d0, -2.25d0, 3d0, 4.125d0, 1d10]
    open (11, file='sfort_fio_2.txt', status='replace')
    write (11, *) x
    write (11, *) 'text', 42, .true.
    close (11)
    open (11, file='sfort_fio_2.txt', status='old', position='rewind')
    read (11, *) y
    print *, y
    read (11, *) header, i, op
    print *, trim(header), i, op
    close (11, status='delete')
    inquire (file='sfort_fio_2.txt', exist=ex)
    print *, 'exists after delete', ex
    inquire (file='sfort_fio_1.txt', exist=ex)
    print *, 'exists', ex
    ! append
    open (12, file='sfort_fio_1.txt', status='old', position='append')
    write (12, '(a)') 'appended'
    close (12)
    print *, 'lines now', count_lines('sfort_fio_1.txt')
    ! errors with IOSTAT= and IOMSG=
    open (13, file='sfort_no_such_file.txt', status='old', iostat=ios, iomsg=msg)
    print *, ios /= 0
    print '(a)', trim(msg)
    dmsg = 'unchanged'
    open (14, file='sfort_no_such_file.txt', status='old', iostat=ios, iomsg=dmsg)
    print '(a)', dmsg
    ! non-advancing output
    write (*, '(a)', advance='no') 'no newline, '
    write (*, '(i0)', advance='no') 7
    write (*, '(a)') ' then the rest'
    ! a scratch file
    open (newunit=u, status='scratch')
    do i = 1, 3
        write (u, '(i4)') i * 11
    end do
    rewind (u)
    total = 0
    do
        read (u, *, iostat=ios) i
        if (ios /= 0) exit
        total = total + i
    end do
    print *, 'scratch total', total, is_iostat_end(ios)
    close (u)
    ! reading past the end with IOSTAT=
    open (15, file='sfort_fio_1.txt', status='old')
    inquire (unit=15, name=nm)
    print '(a)', trim(nm)
    do i = 1, 100
        read (15, '(a)', iostat=ios) header
        if (ios /= 0) exit
    end do
    print *, i, ios
    close (15, status='delete')
    write (*, '(a, i0)', iostat=ios) 'iostat on success: ', 0
    print *, ios
    flush (6)
    open (16, file='sfort_fio_3.txt', status='replace')
    print *, 'values', logged(16, 1), logged(16, 2)
    print '(2i4)', logged(16, 3), 4
    close (16)
    open (16, file='sfort_fio_3.txt', status='old')
    do
        read (16, '(a)', iostat=ios) header
        if (ios /= 0) exit
        print '(a)', trim(header)
    end do
    close (16, status='delete')
end program file_io
