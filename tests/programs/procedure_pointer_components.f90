module solver
    implicit none
    abstract interface
        real function fx(x)
            real, intent(in) :: x
        end function fx
        subroutine hook(msg)
            character(*), intent(in) :: msg
        end subroutine hook
    end interface
    type :: problem
        character(len=8) :: name = ''
        procedure(fx), pointer, nopass :: f => null()
        procedure(hook), pointer, nopass :: log => null()
        procedure(eval_iface), pointer :: eval => null()
        real :: scale = 1
    end type problem
    abstract interface
        real function eval_iface(self, x)
            import :: problem
            class(problem), intent(in) :: self
            real, intent(in) :: x
        end function eval_iface
    end interface
contains
    real function line(x)
        real, intent(in) :: x
        line = 2 * x + 1
    end function line
    real function parab(x)
        real, intent(in) :: x
        parab = x * x
    end function parab
    subroutine shout(msg)
        character(*), intent(in) :: msg
        print *, 'LOG: ', msg
    end subroutine shout
    real function scaled(self, x)
        class(problem), intent(in) :: self
        real, intent(in) :: x
        scaled = self%scale * self%f(x)
    end function scaled
    real function count_calls()
        count_calls = 42
    end function count_calls
end module solver

program ppc
    use solver
    implicit none
    type(problem) :: a, b
    type(problem), allocatable :: c
    a%name = 'line'
    a%f => line
    print *, associated(a%f), associated(a%log), a%f(3.0)
    a%log => shout
    call a%log('hello')
    a%eval => scaled
    a%scale = 10
    print *, a%eval(2.0)
    b = a
    b%f => parab
    print *, b%f(3.0), b%eval(3.0), a%eval(3.0), associated(b%f, parab), associated(b%f, line)
    nullify (b%log)
    print *, associated(b%log)
    allocate (c)
    c%f => parab
    c%scale = 0.5
    c%eval => scaled
    print *, c%f(4.0), c%eval(4.0)
end program ppc
