module lists
    implicit none
    type :: node
        integer :: value = 0
        type(node), pointer :: next => null()
    end type node
    type :: tree
        real :: key
        type(tree), pointer :: left => null(), right => null()
    end type tree
contains
    subroutine push_front(head, v)
        type(node), pointer, intent(inout) :: head
        integer, intent(in) :: v
        type(node), pointer :: n
        allocate (n)
        n%value = v
        n%next => head
        head => n
    end subroutine push_front

    integer function length(head) result(k)
        type(node), pointer, intent(in) :: head
        type(node), pointer :: p
        k = 0
        p => head
        do while (associated(p))
            k = k + 1
            p => p%next
        end do
    end function length

    subroutine reverse(head)
        type(node), pointer, intent(inout) :: head
        type(node), pointer :: prev, cur, nxt
        nullify (prev)
        cur => head
        do while (associated(cur))
            nxt => cur%next
            cur%next => prev
            prev => cur
            cur => nxt
        end do
        head => prev
    end subroutine reverse

    recursive subroutine insert(t, key)
        type(tree), pointer, intent(inout) :: t
        real, intent(in) :: key
        if (.not. associated(t)) then
            allocate (t)
            t%key = key
        else if (key < t%key) then
            call insert(t%left, key)
        else
            call insert(t%right, key)
        end if
    end subroutine insert

    recursive subroutine in_order(t)
        type(tree), pointer, intent(in) :: t
        if (.not. associated(t)) return
        call in_order(t%left)
        write (*, '(f6.1)', advance='no') t%key
        call in_order(t%right)
    end subroutine in_order

    recursive integer function depth(t) result(d)
        type(tree), pointer, intent(in) :: t
        if (.not. associated(t)) then
            d = 0
        else
            d = 1 + max(depth(t%left), depth(t%right))
        end if
    end function depth
end module lists

program linked
    use lists
    implicit none
    type(node), pointer :: head => null(), p
    type(tree), pointer :: root => null()
    integer :: i
    real :: keys(7) = [5.0, 3.0, 8.0, 1.0, 4.0, 9.0, 7.0]
    do i = 1, 5
        call push_front(head, i * 10)
    end do
    print *, 'length', length(head)
    p => head
    do while (associated(p))
        write (*, '(i4)', advance='no') p%value
        p => p%next
    end do
    print *
    call reverse(head)
    print *, head%value, head%next%value, head%next%next%value
    head%next%value = -1
    p => head%next
    print *, p%value, associated(p, head%next), associated(p, head)
    do i = 1, size(keys)
        call insert(root, keys(i))
    end do
    call in_order(root)
    print *
    print *, 'depth', depth(root), root%key, root%left%key, root%right%left%key
end program linked
