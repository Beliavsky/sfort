program arrays_constructors
    implicit none
    integer :: i, j
    integer, parameter :: p(3) = [2, 3, 5]
    integer, parameter :: sq(*) = [(i*i, i = 1, 5)]
    integer, parameter :: k = size(sq), third = p(3), total = sum(p)
    real, parameter :: half(4) = 0.5
    integer :: tab(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    integer :: z(4) = 0
    real(kind=8) :: w(3)
    print *, p, sq, k, third, total, half
    print *, tab, z
    print *, [integer ::], size([integer ::]), [real(8) :: 1, 2], [real :: 1, 2.5]
    print *, (/ 1, 2, 3 /), (/ (i, i = 1, 3) /), [p, p * 10], [[1, 2], [3]]
    print *, [((i*10 + j, j = 1, 2), i = 1, 3)]
    print *, [(i, i = 10, 1, -3)], [(i, i = 1, 0)]
    w = [(1.0d0 / i, i = 1, 3)]
    print *, w
    print *, [logical :: .true., .false.], [.false., .true.]
    print *, sum([(i, i = 1, 100)]), [(p(i) * 2, i = 1, 3)]
    print *, [(sq(i) - sq(i - 1), i = 2, k)]
    j = 2
    print *, [j, j + 1] * 3, [(j, j = 1, 3)], j
end program arrays_constructors
