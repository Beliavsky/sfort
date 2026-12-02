program t31
    implicit none
    type :: date
        integer :: m = 0, d = 0, y = 0
    end type date
    type(date) :: dates(2, 2), v(5)
    character(len=40) :: text
    integer :: i, ierr
    text = '1,2,2001,3,4,2002'
    do i = 1, 2
        read (text, *, iostat=ierr) dates(i, :)
        print *, ierr, dates(i, :)
    end do
    text = '7,8,9,10,11,12'
    read (text, *) v(2:5:3)
    print *, v
end program t31
