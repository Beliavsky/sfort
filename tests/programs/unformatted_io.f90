! Unformatted I/O: stream files written and read item by item, and
! sequential files of records (also reopened as a stream to show their
! layout: each record has its length before and after it, as gfortran writes
! them), with REWIND, BACKSPACE, IOSTAT= at the end of a record and file.
program unformatted_io
    implicit none
    type :: pair
        integer :: id
        real(8) :: x
    end type pair
    integer :: u, i, n, m, ios, raw(12)
    integer(8) :: big
    real :: r4(3)
    real(8) :: xx(2, 3), yy(2, 3)
    complex :: z
    logical :: flag
    character(len=5) :: word
    type(pair) :: p, q
    xx = reshape([(real(i, 8) / 4, i = 1, 6)], [2, 3])
    ! A stream file.
    open (newunit=u, file='unf_stream.bin', access='stream', form='unformatted', status='replace')
    write (u) shape(xx), xx
    write (u) 7_8, 2.5, (1.0, -2.0), .true., 'hello'
    write (u) pair(3, 0.5d0)
    close (u)
    open (newunit=u, file='unf_stream.bin', access='stream', status='old', action='read')
    read (u) n, m
    read (u) yy
    print *, n, m, all(yy == xx)
    read (u) big, r4(1), z, flag, word
    print *, big, r4(1), z, flag, word
    read (u) q
    print *, q
    read (u, iostat=ios) i
    print *, 'end of stream', ios
    close (u, status='delete')
    ! A sequential file of records.
    open (newunit=u, file='unf_seq.bin', form='unformatted', status='replace')
    write (u) 1, 2, 3
    write (u) [4.0, 5.0, 6.0]
    write (u) 'abc', 9
    close (u)
    open (newunit=u, file='unf_seq.bin', form='unformatted', status='old')
    read (u) i
    print *, 'first item of record 1:', i
    read (u) r4
    print *, r4
    read (u, iostat=ios) word
    print *, 'past the end of a record', ios > 0
    read (u, iostat=ios) i
    print *, 'end of file', ios
    rewind (u)
    read (u) n, m, i
    print *, n, m, i
    read (u) r4(1)
    backspace (u)
    read (u) r4
    print *, r4
    ! Overwriting a record makes it the last.
    rewind (u)
    read (u) n
    write (u) 100, 200
    rewind (u)
    read (u) n
    read (u) n, m
    print *, n, m
    read (u, iostat=ios) i
    print *, 'end after rewrite', ios
    close (u)
    open (newunit=u, file='unf_seq.bin', access='stream', status='old')
    raw = 0
    read (u, iostat=ios) raw
    print *, raw
    close (u, status='delete')
    p = pair(1, 2d0)
    print *, p
end program unformatted_io
