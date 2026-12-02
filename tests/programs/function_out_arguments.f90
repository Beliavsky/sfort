! Functions with INTENT(OUT) and INTENT(INOUT) arguments: scalars, array
! elements, whole arrays, sections, derived types, CHARACTER and OPTIONAL
! arguments, in module, internal and external functions.
module counters
    implicit none
    type :: stats
        integer :: n = 0
        real :: total = 0
    end type stats
contains
    integer function next_id(counter)
        integer, intent(inout) :: counter
        counter = counter + 1
        next_id = 100 + counter
    end function next_id

    real function pop(stack, top)
        real, intent(inout) :: stack(:)
        integer, intent(inout) :: top
        pop = stack(top)
        stack(top) = -1
        top = top - 1
    end function pop

    logical function split(x, whole, frac)
        real, intent(in) :: x
        integer, intent(out) :: whole
        real, intent(out) :: frac
        whole = int(x)
        frac = x - whole
        split = frac > 0.25
    end function split

    real function add(s, x)
        type(stats), intent(inout) :: s
        real, intent(in) :: x
        s%n = s%n + 1
        s%total = s%total + x
        add = s%total / s%n
    end function add

    integer function shout(text, count)
        character(*), intent(inout) :: text
        integer, intent(out), optional :: count
        integer :: i
        shout = 0
        do i = 1, len_trim(text)
            if (text(i:i) >= 'a' .and. text(i:i) <= 'z') then
                text(i:i) = achar(iachar(text(i:i)) - 32)
                shout = shout + 1
            end if
        end do
        if (present(count)) count = len_trim(text)
    end function shout
end module counters

program function_out_arguments
    use counters
    implicit none
    integer :: c, ids(3), top, w, k, nl
    real :: st(4), f, avg
    type(stats) :: s
    character(len=12) :: word
    logical :: big
    integer, external :: bump
    c = 0
    ids(1) = next_id(c)
    ids(2) = next_id(c)
    ids(3) = next_id(ids(1))
    print *, c, ids
    st = [1.0, 2.0, 3.0, 4.0]
    top = 4
    print *, pop(st, top), pop(st, top), top, st
    big = split(3.75, w, f)
    print *, big, w, f
    print *, split(2.1, ids(2), st(1)), ids(2), st(1)
    avg = add(s, 2.0)
    avg = add(s, 4.0)
    print *, avg, s%n, s%total
    word = 'hello there'
    k = shout(word, nl)
    print *, k, nl, word
    word = 'quiet'
    print *, shout(word), word
    st = 0
    k = 2
    print *, pop(st(2:4), k), st
    k = bump(c)
    print *, k, c
    k = twice(c)
    print *, k, c
contains
    integer function twice(x)
        integer, intent(inout) :: x
        x = 2 * x
        twice = x
    end function twice
end program function_out_arguments

integer function bump(x)
    integer, intent(inout) :: x
    x = x + 10
    bump = x
end function bump
