program t12
    implicit none
    integer :: u, ios
    open (newunit=u, file='no_such_dir_xyz/x.txt', status='old', err=10)
    print *, 'opened'
    stop
10  print *, 'could not open'
    open (newunit=u, file='t12_ok.txt', status='replace', err=20)
    print *, 'second open worked'
    close (u, status='delete', err=20)
    open (newunit=u, file='no_such_dir_xyz/y.txt', status='old', iostat=ios, err=20)
    print *, 'not here'
20  print *, 'done', ios > 0
end program t12
