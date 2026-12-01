module buffers
    implicit none
    type :: view
        character(len=8) :: label = ''
        real, pointer :: data(:) => null()
        integer, pointer :: count => null()
    end type view
contains
    subroutine attach(v, a, n)
        type(view), intent(inout) :: v
        real, target, intent(in) :: a(:)
        integer, target, intent(in) :: n
        v%data => a
        v%count => n
    end subroutine attach

    subroutine grow(p, extra)
        real, pointer, intent(inout) :: p(:)
        integer, intent(in) :: extra
        real, pointer :: bigger(:)
        integer :: n
        n = 0
        if (associated(p)) n = size(p)
        allocate (bigger(n + extra))
        bigger = 0
        if (n > 0) bigger(1:n) = p
        p => bigger
    end subroutine grow

    subroutine point_at_max(a, pm)
        real, target, intent(in) :: a(:)
        real, pointer, intent(out) :: pm
        pm => a(maxloc(a, 1))
    end subroutine point_at_max

    real function total(p)
        real, pointer, intent(in) :: p(:)
        total = 0
        if (associated(p)) total = sum(p)
    end function total
end module buffers

program pointer_args
    use buffers
    implicit none
    real, target :: samples(5) = [3.0, 9.0, 4.0, 1.0, 5.0]
    integer, target :: k = 5
    type(view) :: v, w
    real, pointer :: p(:) => null(), top => null()
    print *, associated(v%data), associated(v%count)
    call attach(v, samples, k)
    v%label = 'samples'
    print *, trim(v%label), v%count, v%data
    v%data(2) = 90.0
    print *, samples(2)
    w = v
    w%label = 'copy'
    print *, associated(w%data, samples), w%data(2), w%count
    print *, total(p)
    call grow(p, 3)
    p(3) = 2.5
    call grow(p, 2)
    print *, size(p), p, total(p)
    call point_at_max(samples, top)
    top = -top
    print *, samples
    v = view('fresh')
    print *, trim(v%label), associated(v%data)
    v = view('both', samples(2:4), k)
    print *, size(v%data), v%data, v%count
end program pointer_args
