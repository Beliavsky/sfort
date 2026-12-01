module shapes
    implicit none
    type :: shape
        character(len=8) :: name = 'shape'
    contains
        procedure :: area
        procedure :: describe
        procedure :: scale
    end type shape
    type, extends(shape) :: circle
        real :: r = 1
    contains
        procedure :: area => circle_area
        procedure :: scale => circle_scale
    end type circle
    type, extends(shape) :: rect
        real :: w = 1, h = 1
    contains
        procedure :: area => rect_area
    end type rect
    type, extends(rect) :: square
    contains
        procedure :: describe => square_describe
    end type square
contains
    real function area(s)
        class(shape), intent(in) :: s
        area = 0
    end function area
    real function circle_area(s)
        class(circle), intent(in) :: s
        circle_area = 3.0 * s%r**2
    end function circle_area
    real function rect_area(s)
        class(rect), intent(in) :: s
        rect_area = s%w * s%h
    end function rect_area
    subroutine describe(s)
        class(shape), intent(in) :: s
        print '(a, ": area ", f8.3)', trim(s%name), s%area()
    end subroutine describe
    subroutine square_describe(s)
        class(square), intent(in) :: s
        print '(a, ": a square of side ", f6.2, ", area ", f8.3)', trim(s%name), s%w, s%area()
    end subroutine square_describe
    subroutine scale(s, f)
        class(shape), intent(inout) :: s
        real, intent(in) :: f
        s%name = 'scaled'
    end subroutine scale
    subroutine circle_scale(s, f)
        class(circle), intent(inout) :: s
        real, intent(in) :: f
        s%r = s%r * f
        s%name = 'bigger'
    end subroutine circle_scale

    real function total_area(a, b, c)
        class(shape), intent(in) :: a, b, c
        total_area = a%area() + b%area() + c%area()
    end function total_area

    subroutine show(s)
        class(shape), intent(in) :: s
        call s%describe()
    end subroutine show

    subroutine grow(s)
        class(shape), intent(inout) :: s
        call s%scale(2.0)
    end subroutine grow
end module shapes

program dispatch
    use shapes
    implicit none
    type(shape) :: s
    type(circle) :: c
    type(rect) :: r
    type(square) :: q
    s = shape('blob')
    c = circle('disk', 2.0)
    r = rect('plank', 3.0, 0.5)
    q = square('tile', 1.5, 1.5)
    call show(s)
    call show(c)
    call show(r)
    call show(q)
    print *, total_area(c, r, q), total_area(s, s, c)
    call grow(c)
    call grow(r)
    print *, c%name, c%r, r%name, r%w
    call c%describe()
    call q%describe()
end program dispatch
