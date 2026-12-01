module geom
    implicit none
    type :: point
        real :: x = 0, y = 0
    end type point
contains
    subroutine normalize(v)
        real, intent(inout) :: v(:)
        block
            real :: s
            s = sqrt(sum(v**2))
            if (s > 0) v = v / s
        end block
    end subroutine normalize

    real function work(n) result(r)
        integer, intent(in) :: n
        integer :: i
        r = 0
        do i = 1, n
            block
                real :: t
                integer, allocatable :: buf(:)
                allocate (buf(i))
                buf = i
                t = real(sum(buf))
                r = r + t
            end block
        end do
    end function work
end module geom

program constructs
    use geom
    implicit none
    integer :: i, j, k, a(3, 4), total
    real :: v(3), w(5)
    type(point) :: p, pts(3)
    character(len=12) :: word
    a = reshape([(i, i = 1, 12)], [3, 4])
    ! BLOCK with its own variables, shadowing an outer one
    k = 100
    block
        integer :: k
        real :: scale
        k = 5
        scale = 2.5
        print *, 'inner k', k, scale * k
    end block
    print *, 'outer k', k
    v = [3.0, 4.0, 0.0]
    call normalize(v)
    print *, v
    print *, work(4)
    ! a named BLOCK left with EXIT
    total = 0
    search: block
        do i = 1, 3
            do j = 1, 4
                if (a(i, j) == 8) then
                    total = i * 10 + j
                    exit search
                end if
            end do
        end do
        total = -1
    end block search
    print *, 'found at', total
    ! unnamed EXIT in a BLOCK inside a loop leaves the loop
    do i = 1, 10
        block
            if (i > 3) exit
            k = i
        end block
    end do
    print *, 'k after loop', k
    ! ASSOCIATE with a component, an expression, an element and a section
    p = point(1.0, 2.0)
    associate (px => p%x, r => sqrt(p%x**2 + p%y**2))
        px = px * 10
        print *, 'px', px, 'r', r
    end associate
    print *, 'p', p
    associate (row => a(2, :), corner => a(3, 4))
        print *, 'row', row, 'corner', corner
        row = -row
        corner = 0
    end associate
    print *, a(2, :), a(3, 4)
    i = 1
    associate (cell => a(i, i + 1))
        i = 3
        cell = 999
    end associate
    print *, a(1, 2), a(3, 4)
    pts(2) = point(5.0, 6.0)
    associate (q => pts(2), arr => w)
        q%y = q%y + 100
        arr = 1.5
        print *, q, size(arr)
    end associate
    print *, pts(2), w(5)
    word = 'hello world'
    associate (head => word(1:5), n => len_trim(word))
        head = 'HELLO'
        print *, n, head
    end associate
    print *, word
    nested: associate (x => v(1))
        associate (y => x * 2)
            print *, x, y
        end associate
    end associate nested
end program constructs
