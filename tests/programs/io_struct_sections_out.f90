program t27
    implicit none
    type :: date
        integer :: m = 0, d = 0, y = 0
    end type date
    type(date) :: dates(4)
    integer :: n
    dates(1) = date(1, 2, 2001)
    dates(2) = date(3, 4, 2002)
    dates(3) = date(5, 6, 2003)
    dates(4) = date(7, 8, 2004)
    n = size(dates)
    write (*, "('date range',2(',',2(i2.2,'/'),i4.4),',#obs,',i0)") dates([1, n]), n
    print *, dates(2:3)
    print *, dates(n:1:-2)
end program t27
