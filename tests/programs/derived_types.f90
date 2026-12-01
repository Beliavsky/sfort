module geom
    implicit none
    type :: point
        real(8) :: x = 0, y = 0
    end type point
    type :: poly
        character(len=8) :: name = 'none'
        type(point) :: v(3)
        integer :: n = 3
    end type poly
contains
    pure real(8) function dist(a, b)
        type(point), intent(in) :: a, b
        dist = sqrt((a%x - b%x)**2 + (a%y - b%y)**2)
    end function dist
    pure function mid(a, b) result(m)
        type(point), intent(in) :: a, b
        type(point) :: m
        m = point((a%x + b%x)/2, (a%y + b%y)/2)
    end function mid
    subroutine shift(p, dx)
        type(point), intent(inout) :: p
        real(8), intent(in) :: dx
        p%x = p%x + dx
    end subroutine shift
end module geom
program dt
    use geom
    implicit none
    type(point) :: p, q, pts(4)
    type(poly) :: tri
    integer :: i
    p = point(3d0, 4d0)
    q = point(y=1d0, x=0d0)
    print *, p, q, dist(p, q)
    print *, mid(p, q)
    call shift(p, 1d0)
    print *, p%x, p%y
    do i = 1, 4
        pts(i) = point(real(i, 8), 2d0*i)
    end do
    print *, pts%x, sum(pts%y), size(pts)
    pts(2:3) = pts(1:2)
    print *, pts(3)%x, pts(4)
    tri%v(2) = point(5d0, 6d0)
    tri%name = 'triangle'
    print *, tri%name, tri%n, tri%v(2)%x, tri%v%y
    print *, tri
end program dt
