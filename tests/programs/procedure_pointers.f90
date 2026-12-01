module ops
    implicit none
    abstract interface
        integer function binop(a, b)
            integer, intent(in) :: a, b
        end function binop
        subroutine action(x)
            real, intent(inout) :: x
        end subroutine action
    end interface
    procedure(binop), pointer :: current => null()
contains
    integer function add(a, b)
        integer, intent(in) :: a, b
        add = a + b
    end function add
    integer function mul(a, b)
        integer, intent(in) :: a, b
        mul = a * b
    end function mul
    integer function fold(f, v)
        procedure(binop) :: f
        integer, intent(in) :: v(:)
        integer :: i
        fold = v(1)
        do i = 2, size(v)
            fold = f(fold, v(i))
        end do
    end function fold
    integer function apply_opt(a, b, f)
        integer, intent(in) :: a, b
        procedure(binop), optional :: f
        if (present(f)) then
            apply_opt = f(a, b)
        else
            apply_opt = a - b
        end if
    end function apply_opt
    subroutine choose(name, p)
        character(*), intent(in) :: name
        procedure(binop), pointer, intent(out) :: p
        if (name == 'add') then
            p => add
        else
            p => mul
        end if
    end subroutine choose
    subroutine halve(x)
        real, intent(inout) :: x
        x = x / 2
    end subroutine halve
    subroutine repeat_action(act, x, n)
        procedure(action) :: act
        real, intent(inout) :: x
        integer, intent(in) :: n
        integer :: i
        do i = 1, n
            call act(x)
        end do
    end subroutine repeat_action
    integer function via(f, a, b)
        procedure(binop) :: f
        integer, intent(in) :: a, b
        via = fold(f, [a, b, a])
    end function via
end module ops

program more_procs
    use ops
    implicit none
    procedure(binop), pointer :: p, q
    procedure(action), pointer :: act
    real :: x
    print *, fold(add, [1, 2, 3, 4]), fold(mul, [1, 2, 3, 4])
    print *, apply_opt(7, 2), apply_opt(7, 2, mul)
    call choose('mul', p)
    print *, p(6, 7), associated(p, mul), associated(p, add)
    q => p
    print *, q(2, 5), via(q, 2, 3), associated(q, p)
    current => add
    print *, current(40, 2)
    x = 80
    act => halve
    call act(x)
    call repeat_action(halve, x, 3)
    call repeat_action(act, x, 1)
    print *, x
    print *, fold(local_max, [3, 9, 2])
contains
    integer function local_max(a, b)
        integer, intent(in) :: a, b
        local_max = max(a, b)
    end function local_max
end program more_procs
