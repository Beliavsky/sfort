! A period as a component selector, p.x for p%x (an extension of Intel
! Fortran and DEC; gfortran needs -fdec-structure, so the output is in the
! .out file, checked with ifx): after a name or ")", and not an intrinsic
! operator (.eq., .and., ...), a logical constant or a defined operator of
! the program, which keep their meaning. The backend writes %.
module geom
    implicit none
    type :: point
        real :: x = 0, y = 0
    end type point
    type :: segment
        type(point) :: a, b
        integer :: n1 = 0, n_2 = 0
    end type segment
    interface operator(.dist.)
        module procedure dist
    end interface
contains
    real function dist(p, q)
        type(point), intent(in) :: p, q
        dist = sqrt((p.x - q.x)**2 + (p.y - q.y)**2)
    end function dist
end module geom

program dot_component
    use geom
    implicit none
    type(point) :: p, q, ps(3)
    type(segment) :: s
    integer :: i
    p.x = 3
    p.y = 4
    q = point(0, 0)
    print *, p.x, p.y, p.x + p.y
    print *, p.x.eq.3.0, p.x.gt.q.x .and. p.y.ge.4.0
    print *, p .dist. q, p.dist.q
    s.a = p
    s.b.x = 1
    s.b.y = 2
    s.n1 = 5
    s.n_2 = 6
    print *, s.a.x, s.b.y, s.n1 + s.n_2
    do i = 1, 3
        ps(i).x = i
        ps(i).y = 10*i
    end do
    print *, ps.x, sum(ps(:).y)
    print *, ps(2).x.ne.2.0, .not. (s.a.x.lt.0.0)
end program dot_component
! EMIT-CONTAINS: s%b%x = 1
! EMIT-LACKS: s.b.x
