! Derived-type PARAMETERs and variables with initial values: in a module, the
! main program and a procedure (where the value implies SAVE), with keyword
! components, defaults, nested types and CHARACTER components.
module geometry
    implicit none
    type :: point
        real :: x = 0, y = 0
    end type point
    type :: label
        character(len=6) :: text = 'none'
        integer :: n
        logical :: on = .false.
        complex :: z = (0.0, 0.0)
    end type label
    type :: segment
        type(point) :: a, b
        integer :: id = -1
    end type segment
    type(point), parameter :: origin = point(0.0, 0.0)
    type(point), parameter :: unit_x = point(x=1.0)
    type(segment), parameter :: diagonal = segment(point(0.0, 0.0), point(1.0, 1.0), 7)
    type(label), save :: tag = label('start', 1, z=(1.5, -2.0))
end module geometry

program derived_initial_values
    use geometry
    implicit none
    type(point) :: p = point(3.0, 4.0)
    type(label) :: l2 = label(n=2, on=.true.)
    type(segment) :: s = segment(b=point(2.0, 0.5), a=point(y=9.0))
    integer :: i
    print *, origin, unit_x
    print *, diagonal
    print *, tag
    print *, p, l2
    print *, s
    p = origin
    print *, p, diagonal%b%y + unit_x%x
    do i = 1, 3
        call count_calls()
    end do
contains
    subroutine count_calls()
        type(label) :: calls = label('calls', 0)
        calls%n = calls%n + 1
        print *, calls%text, calls%n
    end subroutine count_calls
end program derived_initial_values
