module m
    implicit none
    type :: param
        real(8) :: x1, x2 = 1
        character(len=8) :: name
    end type param
contains
    subroutine make(par, n)
        type(param), intent(out), allocatable :: par(:)
        integer, intent(in) :: n
        integer :: i
        if (n < 1) then
            allocate (par(0))
            return
        end if
        allocate (par(n))
        do i = 1, n
            par(i)%x1 = i
            par(i)%name = 'p'
        end do
    end subroutine make
    subroutine grow(par)
        type(param), intent(inout), allocatable :: par(:)
        par = [par, param(9d0, 9d0, 'last')]
    end subroutine grow
end module m

program t16
    use m
    implicit none
    type(param), allocatable :: p(:)
    call make(p, 3)
    print *, size(p), p%x1, p%x2
    call grow(p)
    print *, size(p), p(4)%name, allocated(p)
    call make(p, 0)
    print *, size(p)
end program t16
