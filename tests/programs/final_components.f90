module m
    implicit none
    type :: t
        integer :: id = 0
    contains
        final :: fin_t, fin_t1
    end type t
    type :: holder
        integer :: k = 0
        type(t) :: inner
    contains
        final :: fin_h
    end type holder
    type :: plain
        type(t) :: inner
    end type plain
contains
    subroutine fin_t(x)
        type(t), intent(inout) :: x
        print *, 'fin_t', x%id
    end subroutine fin_t
    subroutine fin_t1(x)
        type(t), intent(inout) :: x(:)
        print *, 'fin_t1', size(x), x%id
    end subroutine fin_t1
    subroutine fin_h(x)
        type(holder), intent(inout) :: x
        print *, 'fin_h', x%k, x%inner%id
    end subroutine fin_h
    type(t) function make(i)
        integer, intent(in) :: i
        make%id = i
    end function make
    subroutine two()
        type(t) :: a, b
        a%id = 1
        b%id = 2
    end subroutine two
    subroutine comp()
        type(holder) :: h
        type(plain) :: q
        h%k = 3
        h%inner%id = 4
        q%inner%id = 5
    end subroutine comp
    subroutine arr()
        type(t) :: v(3)
        v%id = [6, 7, 8]
    end subroutine arr
    subroutine take(x)
        type(t), intent(in) :: x
        print *, 'take', x%id
    end subroutine take
end module m
program q
    use m
    implicit none
    type(t) :: a
    print *, 'two'; call two()
    print *, 'comp'; call comp()
    print *, 'arr'; call arr()
    a%id = 10
    print *, 'func'; a = make(11)
    print *, 'func arg'; call take(make(12))
    print *, 'ctor arg'; call take(t(13))
    print *, 'block'
    block
        type(t) :: z
        z%id = 14
    end block
    print *, 'end'
end program q
