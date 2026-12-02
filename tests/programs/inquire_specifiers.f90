program t17
    implicit none
    integer :: u, v, iu, sz, ps
    character(len=12) :: act, frm, acc, pos, rd, wr, sq, st
    open (newunit=u, file='t17_a.txt', status='replace', action='write')
    write (u, '(a)') 'hello'
    inquire (file='t17_a.txt', number=iu, action=act, form=frm, access=acc)
    print *, iu == u, trim(act), ' ', trim(frm), ' ', trim(acc)
    inquire (unit=u, position=pos, read=rd, write=wr, sequential=sq, stream=st)
    print *, trim(pos), ' ', trim(rd), ' ', trim(wr), ' ', trim(sq), ' ', trim(st)
    close (u)
    inquire (file='t17_a.txt', size=sz, action=act)
    print *, sz, trim(act)
    open (newunit=v, file='t17_b.bin', form='unformatted', status='replace')
    write (v) 1, 2
    inquire (unit=v, access=acc, form=frm, sequential=sq, stream=st)
    print *, trim(acc), ' ', trim(frm), ' ', trim(sq), ' ', trim(st)
    close (v, status='delete')
    open (newunit=v, file='t17_c.bin', access='stream', status='replace')
    write (v) 1, 2, 3
    inquire (unit=v, pos=ps, access=acc)
    print *, ps, trim(acc)
    close (v, status='delete')
    open (newunit=u, file='t17_a.txt', status='old')
    close (u, status='delete')
end program t17
