program p
    implicit none
    character(len=4) :: buf
    character(len=3) :: w
    character :: c
    integer :: ios, n, i, j, u, nwords
    real(8) :: x
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'exact', '"'//buf//'"', ios, n
    read (*, '(a)', advance='no', iostat=ios, size=n) buf
    print *, 'after exact', '"'//buf//'"', ios, n
    read (*, '(2x, a2)', advance='no', iostat=ios, size=n) buf
    print *, 'x', '"'//buf//'"', ios, n
    read (*, '(a1)', advance='no', iostat=ios, size=n) c
    print *, 'x2', '"'//c//'"', ios, n
    read (*, '(a)') buf
    ! list-directed READ continues the record
    read (*, '(i2)', advance='no') i
    read (*, *) j, x
    print *, 'list after', i, j, x
    ! tokenize lines from a file
    open (newunit=u, status='scratch')
    write (u, '(a)') 'the cat sat'
    write (u, '(a)') 'on a mat'
    write (u, '(a)') ''
    write (u, '(a)') 'end'
    rewind (u)
    nwords = 0
    do
        read (u, '(a1)', advance='no', iostat=ios) c
        if (is_iostat_end(ios)) exit
        if (is_iostat_eor(ios)) then
            write (*, '(a)') '|'
            cycle
        end if
        write (*, '(a)', advance='no') c
        if (c == ' ') nwords = nwords + 1
    end do
    print *, 'blanks', nwords
    ! rewind drops the rest of a record
    rewind (u)
    read (u, '(a3)', advance='no') w
    rewind (u)
    read (u, '(a)') buf
    print *, w, ' ', buf
    ! a read error ends the record
    read (u, '(i3)', advance='no', iostat=ios) i
    print *, 'bad', ios
    read (u, '(a)') buf
    print *, buf
    close (u)
    ! no iostat at end of record stops: not tested here
    read (*, '(a)', advance='yes') buf
    print *, 'yes', buf
end program p
