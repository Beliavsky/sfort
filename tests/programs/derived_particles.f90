module particles
    implicit none
    private
    public :: particle, stats_t, init, step, centroid, kinetic, describe
    type :: particle
        real(8) :: pos(2) = 0, vel(2) = 0
        real(8) :: mass = 1
        character(len=6) :: tag = 'p'
    end type particle
    type :: stats_t
        integer :: n = 0
        real(8) :: mean(2)
    end type stats_t
contains
    subroutine init(ps)
        type(particle), intent(out) :: ps(:)
        integer :: i
        do i = 1, size(ps)
            ps(i)%pos = [real(i, 8), real(-i, 8)]
            ps(i)%vel = [1d0, 0.5d0 * i]
            ps(i)%mass = i
            write (ps(i)%tag, '(a, i0)') 'p', i
        end do
    end subroutine init

    pure subroutine step(ps, dt)
        type(particle), intent(inout) :: ps(:)
        real(8), intent(in) :: dt
        integer :: i
        do i = 1, size(ps)
            ps(i)%pos = ps(i)%pos + dt * ps(i)%vel
        end do
    end subroutine step

    pure function centroid(ps) result(s)
        type(particle), intent(in) :: ps(:)
        type(stats_t) :: s
        s%n = size(ps)
        s%mean(1) = sum(ps%mass * ps%pos(1)) / sum(ps%mass)
        s%mean(2) = sum(ps%mass * ps%pos(2)) / sum(ps%mass)
    end function centroid

    pure real(8) function kinetic(p)
        type(particle), intent(in) :: p
        kinetic = 0.5d0 * p%mass * sum(p%vel**2)
    end function kinetic

    function describe(p) result(text)
        type(particle), intent(in) :: p
        character(len=:), allocatable :: text
        character(len=40) :: buf
        write (buf, '(a, ": m=", f4.1)') trim(p%tag), p%mass
        text = trim(buf)
    end function describe
end module particles

program dt2
    use particles
    implicit none
    type(particle), allocatable :: ps(:)
    type(particle) :: one
    type(stats_t) :: s
    integer :: i, n
    n = 3
    print *, allocated(ps)
    allocate (ps(n))
    print *, allocated(ps), size(ps), lbound(ps), ubound(ps), ps(2)%mass, ps(3)%tag
    call init(ps)
    print *, ps(2)
    call step(ps, 0.5d0)
    print *, ps%pos(1), ps(3)%pos
    s = centroid(ps)
    print *, s
    print *, (kinetic(ps(i)), i = 1, n), describe(ps(2))
    ps(:)%mass = 2
    ps(1)%tag(2:3) = 'XY'
    print *, ps%mass, ps(1)%tag, ps(1)%tag(1:2)
    one = ps(3)
    one%vel(2) = -1
    print *, one%vel, ps(3)%vel
    read *, one
    print *, one
    deallocate (ps)
    print *, allocated(ps)
end program dt2
