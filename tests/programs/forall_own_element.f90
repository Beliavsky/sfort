module m
    implicit none
    type :: opt
        integer :: exp_date = 0
    end type opt
    type :: quote
        type(opt) :: option
        integer :: date = 0
    end type quote
contains
    pure integer function nearest(x, v)
        integer, intent(in) :: x, v(:)
        nearest = v(minloc(abs(v - x), dim=1))
    end function nearest
end module m

program t33
    use m
    implicit none
    type(quote) :: q(4)
    integer :: i, a(5), b(3, 3), j
    q%option%exp_date = [3, 8, 14, 20]
    forall (i = 1:size(q)) q(i)%option%exp_date = nearest(q(i)%option%exp_date, [5, 10, 15])
    print *, q%option%exp_date
    a = [1, 2, 3, 4, 5]
    forall (i = 1:5, a(i) > 2) a(i) = a(i) * 10 + i
    print *, a
    b = reshape([(i, i = 1, 9)], [3, 3])
    forall (i = 1:3, j = 1:3) b(i, j) = b(i, j) + b(j, i)
    print *, b
    forall (i = 2:5) a(i) = a(i - 1)
    print *, a
end program t33
