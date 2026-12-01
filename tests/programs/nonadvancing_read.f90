program p
    implicit none
    character(len=4) :: buf
    character :: c
    integer :: ios, n, i, k, j
    real :: x
    ! chunks of a line
    do
        read (*, '(a)', advance='no', iostat=ios, size=n) buf
        print '(a, i0, a, i0, a)', '[', ios, '] size ', n, ' "'//buf//'"'
        if (ios == -1) exit
        if (ios == -2) then
            print *, 'eor'
            exit
        end if
    end do
    ! one character at a time
    k = 0
    do
        read (*, '(a1)', advance='no', iostat=ios) c
        if (ios /= 0) exit
        k = k + 1
        write (*, '(a)', advance='no') c // '.'
    end do
    print *, ' chars', k, ios, '"'//c//'"'
    ! numbers non-advancing then advancing finishing the record
    read (*, '(i3)', advance='no') i
    read (*, '(i3)', advance='no') j
    read (*, '(f5.1)') x
    print *, i, j, x
    ! eor in the middle of a list: remaining items
    i = -7; j = -7
    read (*, '(2i4)', advance='no', iostat=ios, size=n) i, j
    print *, 'list', i, j, ios, n
    read (*, '(i2)', advance='no', iostat=ios) i
    print *, 'next record', i, ios
    read (*, '(a)', iostat=ios) buf
    print *, 'rest', '"'//buf//'"', ios
    ! exact fit
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'exact', '"'//buf//'"', ios, n
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'after exact', '"'//buf//'"', ios, n
    ! empty line
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'empty', '"'//buf//'"', ios, n
    ! x edit and t
    read (*, '(2x, a2)', advance='no', iostat=ios, size=n) buf
    print *, 'x', '"'//buf//'"', ios, n
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'x2', '"'//buf//'"', ios, n
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'eof', '"'//buf//'"', ios, n
end program p
