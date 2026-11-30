program arrays_rank3
    implicit none
    integer :: a(2, 3, 4), i, j, k
    real :: s(3, 3)
    do k = 1, 4
        do j = 1, 3
            do i = 1, 2
                a(i, j, k) = 100*i + 10*j + k
            end do
        end do
    end do
    print *, a(2, 3, 4), a(:, 2, 3), a(1, :, 4), a(2, 1, :)
    print *, sum(a), shape(a), size(a, 3), shape(a(:, 2:3, ::2))
    print *, a(1, 2:3, 2:3)
    print *, sum(a, dim=3)
    print *, maxval(a, dim=2)
    print *, maxloc(a), minloc(a)
    s = 0
    do i = 1, 3
        s(i, i) = 1
    end do
    s(1, :) = s(1, :) + [1, 2, 3]
    print *, s
    print *, transpose(s)
    print *, matmul(s, s)
    print *, s(:, 1) * s(1, :)
end program arrays_rank3
