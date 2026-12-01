module queue_mod
    implicit none
    type :: item
        character(len=10) :: name = ''
        integer :: priority = 0
        type(item), pointer :: next => null(), prev => null()
    end type item
    type :: queue
        type(item), pointer :: first => null(), last => null()
        integer :: n = 0
    contains
        procedure :: add
        procedure :: show
    end type queue
contains
    subroutine add(q, name, pr)
        class(queue), intent(inout) :: q
        character(len=*), intent(in) :: name
        integer, intent(in) :: pr
        type(item), pointer :: it
        allocate (it)
        it%name = name
        it%priority = pr
        if (associated(q%last)) then
            q%last%next => it
            it%prev => q%last
        else
            q%first => it
        end if
        q%last => it
        q%n = q%n + 1
    end subroutine add

    subroutine show(q)
        class(queue), intent(in) :: q
        type(item), pointer :: p
        p => q%first
        do while (associated(p))
            write (*, '(a, "(", i0, ") ")', advance='no') trim(p%name), p%priority
            p => p%next
        end do
        print *
    end subroutine show

    subroutine bump(it)
        type(item), intent(inout) :: it
        it%priority = it%priority + 100
    end subroutine bump
end module queue_mod

program queue_demo
    use queue_mod
    implicit none
    type(queue) :: q, copy
    type(item), pointer :: p, tail
    type(item) :: snapshot
    call q%add('alpha', 3)
    call q%add('beta', 1)
    call q%add('gamma', 2)
    call q%show()
    print *, q%n, q%first%name, q%last%name, q%last%prev%name
    call bump(q%first%next)
    snapshot = q%first%next
    print *, snapshot%name, snapshot%priority, associated(snapshot%next, q%last)
    copy = q
    call copy%add('delta', 9)
    call q%show()
    print *, q%n, copy%n
    tail => q%last
    do while (associated(tail))
        write (*, '(a, 1x)', advance='no') trim(tail%name)
        tail => tail%prev
    end do
    print *
    p => q%first
    p = q%last
    print *, q%first%name, q%first%priority, associated(q%first%next)
    deallocate (p)
    print *, associated(p)
end program queue_demo
