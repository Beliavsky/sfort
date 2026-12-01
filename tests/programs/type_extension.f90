module shapes
    implicit none
    type :: shape
        real :: x = 0, y = 0
        character(len=8) :: tag = 'shape'
    contains
        procedure :: describe
        procedure :: move
    end type shape
    type, extends(shape) :: circle
        real :: r = 1
    contains
        procedure :: describe => describe_circle
    end type circle
    type, extends(circle) :: ring
        real :: inner = 0.5
    end type ring
contains
    subroutine describe(s)
        class(shape), intent(in) :: s
        print '(a, " at ", 2f6.2)', trim(s%tag), s%x, s%y
    end subroutine describe
    subroutine describe_circle(s)
        class(circle), intent(in) :: s
        print '(a, " at ", 2f6.2, " radius ", f6.2)', trim(s%tag), s%x, s%y, s%r
    end subroutine describe_circle
    subroutine move(s, dx, dy)
        class(shape), intent(inout) :: s
        real, intent(in) :: dx, dy
        s%x = s%x + dx
        s%y = s%y + dy
    end subroutine move
end module shapes

program extension
    use shapes
    implicit none
    type(shape) :: s
    type(circle) :: c
    type(ring) :: g
    s = shape(1.0, 2.0, 'square')
    c = circle(3.0, 4.0, 'disk', 2.5)
    g = ring(r=3.0, inner=1.0, x=-1.0, tag='ring')
    print *, c%x, c%r, c%shape%y, c%shape%tag
    print *, g%x, g%y, g%r, g%inner, g%circle%r, g%circle%shape%x, g%shape%tag
    call s%describe()
    call c%describe()
    call g%describe()
    call c%move(1.0, 1.0)
    call g%move(0.5, 0.5)
    call c%describe()
    print *, g%x, g%y
    s = c%shape
    call s%describe()
    c%shape = shape(9.0, 9.0, 'reset')
    print *, c
    print *, g
    c = circle(shape=shape(7.0, 8.0, 'whole'), r=0.25)
    print *, c
end program extension
