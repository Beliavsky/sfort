! A CHARACTER scalar (a constant, variable or expression) for an
! assumed-length CHARACTER array dummy of a function with an explicit
! interface, by sequence association (F2018 15.5.2.4): the array of one
! element, as for a subroutine.
program char_scalar_array_dummy_function
    implicit none
    character(len=5) :: s = 'hello'
    print *, nlen('abcdefg'), nlen(s), nlen(s//s)
    print *, first(s(2:4)//'!')
contains
    integer function nlen(text)
        character(*), intent(in) :: text(*)
        nlen = len(text(1))
    end function nlen
    function first(text) result(r)
        character(*), intent(in) :: text(*)
        character(len=len(text)) :: r
        r = text(1)
    end function first
end program char_scalar_array_dummy_function
