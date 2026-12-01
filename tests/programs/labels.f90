program labels
    implicit none
    integer :: i, j, k, n, total, ios, v(5)
    real :: x
    character(len=20) :: line
    ! labeled DO with CONTINUE, and shared termination
    total = 0
    do 10 i = 1, 3
        do 10 j = 1, 4
            total = total + i * j
10  continue
    print *, 'total', total
    ! labeled DO ending on an action statement
    k = 0
    do 20, i = 1, 5
20  k = k + i
    print *, 'k', k
    ! GO TO out of loops, and a backward GO TO
    n = 0
30  n = n + 1
    if (n < 3) go to 30
    do i = 1, 10
        if (i * i > 30) goto 40
    end do
40  print *, 'n', n, 'first i with i*i > 30:', i
    ! branch to END DO continues the loop
    total = 0
    do 50 i = 1, 6
        if (mod(i, 2) == 0) go to 50
        total = total + i
50  end do
    print *, 'odd sum', total
    ! computed GO TO
    do i = 0, 4
        go to (61, 62, 63) i
        print *, i, 'out of range'
        go to 69
61      print *, i, 'one'
        go to 69
62      print *, i, 'two'
        go to 69
63      print *, i, 'three'
69      continue
    end do
    ! arithmetic IF
    do i = -1, 1
        x = real(i)
        if (x) 71, 72, 73
71      print *, i, 'negative'
        goto 79
72      print *, i, 'zero'
        goto 79
73      print *, i, 'positive'
79  end do
    ! label on END IF
    if (total > 0) then
        if (total > 5) go to 80
        print *, 'not reached'
80  end if
    ! READ with END= and ERR=
    v = 0
    i = 0
    open (11, status='scratch')
    write (11, '(a)') '1', '2', 'x', '4'
    rewind (11)
90  read (11, *, end=95, err=92) n
    i = i + 1
    v(i) = n
    go to 90
92  print *, 'bad value after', i, 'values'
    i = i + 1
    go to 90
95  print *, 'end of file:', v
    close (11)
    line = '3.5'
    read (line, *, err=99) x
    print *, 'x', x
    stop
99  print *, 'not reached'
end program labels
