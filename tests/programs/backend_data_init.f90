! The Fortran backend writes a variable that DATA gives its whole value as a
! named constant when nothing can change it (no assignment, READ, argument
! to a procedure, DO variable, ... in its unit or the unit's internal
! procedures), else with the value as its initializer; in a module always
! the latter. DATA stays for part of an array, an implied DO, or a value
! that is not a literal.
module data_init_tables
    implicit none
    integer :: tab(3)
    real :: rate
    data tab / 1, 2, 3 /, rate / 0.25 /
contains
    integer function doubled(i)
        integer, intent(in) :: i
        doubled = tab(i)*2
    end function doubled
end module data_init_tables

program backend_data_init
    use data_init_tables
    implicit none
    integer, parameter :: two = 2
    integer :: i, n, counter, part(4), m, looped
    real :: a(2, 3), b(3), w(100), s, changed(2), unread
    character(len=4) :: names(3)
    character(len=5) :: words(2)
    character(len=2) :: short(3)
    double precision :: pi
    logical :: flag
    complex :: z
    integer :: by_two(2), viahost
    data a / 1., 2., 3., 4., 5., 6. /, b / 3*0.5 /
    data w / 10*1.0, 80*0.0, 10*2.0 /
    data names / 'ab', 'cd', 'ef' /, words / 'one', 'three' /
    data short / 'abc', 'd''e', 'f' /
    data pi / 3.14159265358979d0 /, flag / .true. /, z / (1.0, -2.0) /
    data counter / 0 /, changed / 1.0, 2.0 /, n / 5 /, unread / 1.5 /
    data part(1), part(2) / 7, 8 /, m / 4 /, looped / 0 /
    data by_two / two, two /, viahost / 10 /
    part(3:4) = 0
    s = sum(a) + sum(b) + sum(w)
    counter = counter + 1
    call bump(changed)
    read (*, *, iostat=i) unread
    do looped = 1, m
    end do
    call host_change()
    print *, s, names, words, short
    print *, pi, flag, z, counter, changed, n, unread
    print *, part, m, looped, by_two, viahost, doubled(2), rate
contains
    subroutine bump(x)
        real, intent(inout) :: x(:)
        x = x + 1
    end subroutine bump
    subroutine host_change()
        viahost = viahost + 1
    end subroutine host_change
end program backend_data_init
! EMIT-CONTAINS: integer, save :: tab(3) = [1, 2, 3]
! EMIT-CONTAINS: real, save :: rate = 0.25
! EMIT-CONTAINS: real, parameter :: a(2, 3) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
! EMIT-CONTAINS: [2, 3]), b(3) = 0.5
! EMIT-CONTAINS: real, parameter :: w(100) = [spread(1.0, dim=1, ncopies=10), spread(0.0, dim=1, ncopies=80), &
! EMIT-CONTAINS: spread(2.0, dim=1, ncopies=10)]
! EMIT-CONTAINS: character(len=4), parameter :: names(3) = ['ab', 'cd', 'ef']
! EMIT-CONTAINS: character(len=5), parameter :: words(2) = [character(len=5) :: 'one', 'three']
! EMIT-CONTAINS: character(len=2), parameter :: short(3) = [character(len=3) :: 'abc', "d'e", 'f']
! EMIT-CONTAINS: real(kind=dp), parameter :: pi = 3.14159265358979_dp
! EMIT-CONTAINS: complex, parameter :: z = (1.0, -2.0)
! EMIT-CONTAINS: integer, save :: counter = 0
! EMIT-CONTAINS: real, save :: changed(2) = [1.0, 2.0]
! EMIT-CONTAINS: integer, parameter :: two = 2, n = 5, m = 4
! EMIT-CONTAINS: real, save :: changed(2) = [1.0, 2.0], unread = 1.5
! EMIT-CONTAINS: data part(1), part(2) /7, 8/
! EMIT-CONTAINS: data by_two /two, two/
! EMIT-CONTAINS: integer, save :: counter = 0, part(4), looped = 0
! EMIT-CONTAINS: integer, save :: by_two(2), viahost = 10
