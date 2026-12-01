module vectors
    implicit none
    private
    public :: vec, norm, operator(+), operator(*), operator(.dot.), operator(-), assignment(=), operator(==), swap
    type :: vec
        real :: x = 0, y = 0
    end type vec
    interface norm
        module procedure norm_vec, norm_real
    end interface norm
    interface operator(+)
        module procedure add_vec
    end interface
    interface operator(-)
        module procedure sub_vec, neg_vec
    end interface
    interface operator(*)
        module procedure scale_left, scale_right, scale_int
    end interface
    interface operator(.dot.)
        module procedure dot_vec
    end interface
    interface operator(==)
        module procedure eq_vec
    end interface
    interface assignment(=)
        module procedure from_real
    end interface
    interface swap
        module procedure swap_int, swap_vec
    end interface
contains
    real function norm_vec(v)
        type(vec), intent(in) :: v
        norm_vec = sqrt(v%x**2 + v%y**2)
    end function norm_vec
    real function norm_real(a)
        real, intent(in) :: a(:)
        norm_real = sqrt(sum(a**2))
    end function norm_real
    type(vec) function add_vec(a, b)
        type(vec), intent(in) :: a, b
        add_vec = vec(a%x + b%x, a%y + b%y)
    end function add_vec
    type(vec) function sub_vec(a, b)
        type(vec), intent(in) :: a, b
        sub_vec = vec(a%x - b%x, a%y - b%y)
    end function sub_vec
    type(vec) function neg_vec(a)
        type(vec), intent(in) :: a
        neg_vec = vec(-a%x, -a%y)
    end function neg_vec
    type(vec) function scale_left(s, v)
        real, intent(in) :: s
        type(vec), intent(in) :: v
        scale_left = vec(s * v%x, s * v%y)
    end function scale_left
    type(vec) function scale_right(v, s)
        type(vec), intent(in) :: v
        real, intent(in) :: s
        scale_right = vec(s * v%x, s * v%y)
    end function scale_right
    type(vec) function scale_int(k, v)
        integer, intent(in) :: k
        type(vec), intent(in) :: v
        scale_int = vec(k * v%x, k * v%y)
    end function scale_int
    real function dot_vec(a, b)
        type(vec), intent(in) :: a, b
        dot_vec = a%x * b%x + a%y * b%y
    end function dot_vec
    logical function eq_vec(a, b)
        type(vec), intent(in) :: a, b
        eq_vec = a%x == b%x .and. a%y == b%y
    end function eq_vec
    subroutine from_real(v, r)
        type(vec), intent(out) :: v
        real, intent(in) :: r
        v = vec(r, r)
    end subroutine from_real
    subroutine swap_int(a, b)
        integer, intent(inout) :: a, b
        integer :: t
        t = a; a = b; b = t
    end subroutine swap_int
    subroutine swap_vec(a, b)
        type(vec), intent(inout) :: a, b
        type(vec) :: t
        t = a; a = b; b = t
    end subroutine swap_vec
end module vectors

module stats
    implicit none
    interface mean
        module procedure mean_r4, mean_r8, mean_i
    end interface mean
contains
    real function mean_r4(x)
        real, intent(in) :: x(:)
        mean_r4 = sum(x) / size(x)
    end function mean_r4
    real(8) function mean_r8(x)
        real(8), intent(in) :: x(:)
        mean_r8 = sum(x) / size(x)
    end function mean_r8
    real function mean_i(k)
        integer, intent(in) :: k(:)
        mean_i = real(sum(k)) / size(k)
    end function mean_i
end module stats

program generics
    use vectors
    use stats
    implicit none
    type(vec) :: a, b, c
    integer :: i, j
    a = vec(3.0, 4.0)
    b = vec(1.0, 2.0)
    print *, norm(a), norm([3.0, 4.0, 12.0])
    c = a + b
    print *, c
    c = a - b
    print *, c, -a
    print *, 2.0 * a, a * 0.5, 3 * b
    print *, a .dot. b, (a + b) .dot. (a - b)
    print *, a == vec(3.0, 4.0), a == b
    c = 7.5
    print *, c
    c = a + 2.0 * b - vec(1.0, 1.0)
    print *, c, norm(c)
    i = 1; j = 2
    call swap(i, j)
    call swap(a, b)
    print *, i, j, a, b
    print *, mean([1.0, 2.0, 4.0]), mean([1d0, 2d0]), mean([1, 2, 3, 4])
end program generics
