module shapes
    implicit none
    type :: vec
        real :: x, y
    end type vec
contains
    type(vec) function add(a, b)
        type(vec), intent(in) :: a, b
        add = vec(a%x + b%x, a%y + b%y)
    end function add

    character(len=5) function label(n)
        integer, intent(in) :: n
        write (label, '(a, i0)') 'v', n
    end function label

    pure character(len=len(s)) function upper(s)
        character(len=*), intent(in) :: s
        integer :: i, c
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 97 .and. c <= 122) c = c - 32
            upper(i:i) = achar(c)
        end do
    end function upper

    character function first(s)
        character(len=*), intent(in) :: s
        first = s(1:1)
    end function first
end module shapes

program prefixes
    use shapes
    implicit none
    type(vec) :: u
    u = add(vec(1.0, 2.0), vec(0.5, 0.25))
    print *, u
    print *, '[', label(42), '] [', upper('Hello, World'), '] ', first('xyz')
    print *, double(u), '[', pad('ab'), ']'
contains
    type(vec) function double(v)
        type(vec), intent(in) :: v
        double = add(v, v)
    end function double

    character(8) function pad(s)
        character(len=*), intent(in) :: s
        pad = '<' // s // '>'
    end function pad
end program prefixes
