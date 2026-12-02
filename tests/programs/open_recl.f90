program t32
    implicit none
    integer :: u, ios, rl
    character(len=20) :: text
    open (newunit=u, file='t32.txt', status='replace', recl=12)
    write (u, '(a)', iostat=ios) 'abcdefghij'
    print *, ios
    write (u, '(a)', iostat=ios) 'abcdefghijklmnopqrstuvwxyz'
    print *, ios
    inquire (unit=u, recl=rl)
    print *, rl
    close (u)
    open (unit=10, file='t32.txt', status='old', action='read', recl=100)
    read (10, '(a)') text
    print *, text
    close (10, status='delete')
end program t32
