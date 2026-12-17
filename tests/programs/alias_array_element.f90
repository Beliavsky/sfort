! A whole array and an element of it passed to one subroutine (LINPACK
! style, as MATH77's DHFTI calls DHTGEN(..., A(I,1), ..., A, ...)): the
! elements each dummy defines are apart, which the standard allows.
program alias_array_element
    implicit none
    double precision :: a(3, 4)
    integer :: i, j
    a = reshape([(dble(i), i=1, 12)], [3, 4])
    call scale_rest(a, 3, 3, a(1, 4), 4)
    print '(4f8.2)', ((a(i, j), j=1, 4), i=1, 3)
    call add_column(a, a(1, 4))
    print '(4f8.2)', ((a(i, j), j=1, 4), i=1, 3)
contains
    ! Columns 1 to n of c scaled by s(1), which is c(1, n + 1).
    subroutine scale_rest(c, ldc, n, s, m)
        integer, intent(in) :: ldc, n, m
        double precision :: c(ldc, *), s(*)
        integer :: j
        do j = 1, n
            c(:, j) = c(:, j)*s(1)
        end do
        s(2) = s(2) + m
    end subroutine scale_rest
    ! Column 4 (b) set to the sum of the first three of c.
    subroutine add_column(c, b)
        double precision :: c(3, *), b(3)
        b = c(:, 1) + c(:, 2) + c(:, 3)
    end subroutine add_column
end program alias_array_element
