! The expected output is in final_recursive.out (from gfortran 17): gfortran 14 and 15 crash compiling this (internal compiler error).
module lists
    implicit none
    type :: node
        integer :: v = 0
        type(node), allocatable :: next
    contains
        final :: bye
    end type node
    type :: base
        integer :: id = 0
    contains
        final :: base_fin
        procedure :: show
    end type base
    type, extends(base) :: child
        real :: w = 0
    contains
        final :: child_fin
    end type child
    type :: box
        class(base), allocatable :: item
    end type box
    type :: vec
        integer :: k = 0
    contains
        final :: vec_elem
    end type vec
contains
    subroutine bye(x)
        type(node), intent(inout) :: x
        print *, 'bye', x%v
    end subroutine bye
    subroutine base_fin(x)
        type(base), intent(inout) :: x
        print *, 'base_fin', x%id
    end subroutine base_fin
    subroutine child_fin(x)
        type(child), intent(inout) :: x
        print *, 'child_fin', x%id, x%w
    end subroutine child_fin
    elemental subroutine vec_elem(x)
        type(vec), intent(inout) :: x
        x%k = -1
    end subroutine vec_elem
    subroutine show(self)
        class(base), intent(in) :: self
        print *, 'show', self%id
    end subroutine show
    subroutine build()
        type(node) :: head
        integer :: i
        head%v = 1
        allocate (head%next)
        head%next%v = 2
        allocate (head%next%next)
        head%next%next%v = 3
        print *, 'built'
    end subroutine build
    subroutine boxes()
        type(box) :: b1, b2
        allocate (child :: b1%item)
        b1%item%id = 10
        allocate (b2%item, source=base(20))
        call b1%item%show()
    end subroutine boxes
    subroutine early(flag)
        logical, intent(in) :: flag
        type(base) :: t
        t%id = 30
        if (flag) then
            print *, 'early return'
            return
        end if
        print *, 'normal end'
    end subroutine early
    subroutine arrays()
        class(base), allocatable :: many(:)
        allocate (child :: many(2))
        many(1)%id = 41
        many(2)%id = 42
        deallocate (many)
        print *, 'after dealloc'
    end subroutine arrays
end module lists

program fin2
    use lists
    implicit none
    type(vec) :: vs(3)
    call build()
    call boxes()
    call early(.true.)
    call early(.false.)
    call arrays()
    block
        type(child) :: c
        c%id = 50
        c%w = 1.5
    end block
    vs%k = 5
    vs = vec(7)
    print *, vs%k
end program fin2
