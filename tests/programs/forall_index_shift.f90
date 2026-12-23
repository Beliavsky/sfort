! A FORALL assignment whose target has a FORALL index in a subscript that is
! not the index by itself, b(j, i + 1) = b(j, i): the iterations do not each
! assign their own elements, so all the values come first (Fujitsu suite
! 0073_0007).
module forall_index_shift_m
    implicit none
    type x
        integer, allocatable :: a(:, :, :)
    end type
    type(x) :: z
end module forall_index_shift_m

program forall_index_shift
    use forall_index_shift_m
    implicit none
    integer :: c(5), b(2, 4), w(2, 3, 4), i, j, n
    c = [1, 2, 3, 4, 5]
    forall (i=1:4) c(i + 1) = c(i) + 10
    print *, c
    b = reshape([(n, n=1, 8)], [2, 4])
    forall (j=1:2, i=1:3) b(j, i + 1) = b(j, i) + 10
    print *, b
    b = reshape([(n, n=1, 8)], [2, 4])
    forall (j=1:2, i=2:4) b(j, i) = b(j, i - 1)*2
    print *, b
    allocate (z%a(2, 3, 4))
    z%a = reshape([(n, n=1, 24)], [2, 3, 4])
    w = z%a
    forall (j=1:2, i=1:3) z%a(j, :, i + 1) = z%a(j, :, i) + 1
    forall (j=1:2, i=1:3) w(j, :, i + 1) = w(j, :, i) + 1
    print *, z%a
    print *, all(w == z%a)
    ! (Each iteration its own elements: still as DO loops.)
    forall (j=1:2, i=1:4) b(j, i) = b(j, i) + j*i
    print *, b
end program forall_index_shift
