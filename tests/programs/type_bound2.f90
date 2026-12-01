module vectors
    implicit none
    type :: vec2
        real :: x = 0, y = 0
    contains
        procedure :: norm
        procedure :: dot
        procedure :: add
        procedure :: scaled
        procedure :: show
    end type vec2
contains
    real function norm(v)
        class(vec2), intent(in) :: v
        norm = sqrt(v%dot(v))
    end function norm
    real function dot(a, b)
        class(vec2), intent(in) :: a
        type(vec2), intent(in) :: b
        dot = a%x * b%x + a%y * b%y
    end function dot
    type(vec2) function add(a, b)
        class(vec2), intent(in) :: a
        type(vec2), intent(in) :: b
        add = vec2(a%x + b%x, a%y + b%y)
    end function add
    function scaled(v, factor) result(w)
        class(vec2), intent(in) :: v
        real, intent(in) :: factor
        type(vec2) :: w
        w%x = v%x * factor
        w%y = v%y * factor
    end function scaled
    subroutine show(v, prefix)
        class(vec2), intent(in) :: v
        character(len=*), intent(in), optional :: prefix
        if (present(prefix)) then
            print '(a, 2f8.3)', prefix, v%x, v%y
        else
            print '(2f8.3)', v%x, v%y
        end if
    end subroutine show
end module vectors

module bodies
    use vectors
    implicit none
    type :: body
        type(vec2) :: pos, vel
        real :: mass = 1
    contains
        procedure :: step
        procedure :: energy
    end type body
contains
    subroutine step(b, dt)
        class(body), intent(inout) :: b
        real, intent(in) :: dt
        b%pos = b%pos%add(b%vel%scaled(dt))
    end subroutine step
    real function energy(b)
        class(body), intent(in) :: b
        energy = 0.5 * b%mass * b%vel%dot(b%vel)
    end function energy
end module bodies

program tbp_more
    use bodies
    implicit none
    type(vec2) :: u, w(3)
    type(body) :: ball
    integer :: i
    u = vec2(3.0, 4.0)
    print *, u%norm(), u%dot(vec2(1.0, 1.0))
    call u%show()
    call u%show(prefix='u =')
    w(1) = vec2(1.0, 0.0)
    w(2) = vec2(0.0, 2.0)
    w(3) = vec2(1.0, 1.0)
    do i = 1, 3
        print *, i, w(i)%norm()
    end do
    u = w(2)%scaled(0.5)
    call u%show('half w2:')
    ball%vel = vec2(1.0, 2.0)
    ball%mass = 2.0
    do i = 1, 3
        call ball%step(0.5)
    end do
    call ball%pos%show('pos:')
    print *, ball%energy(), ball%pos%norm()
contains
    subroutine report(b)
        type(body), intent(in) :: b
        print *, 'report', b%energy()
    end subroutine report
end program tbp_more
