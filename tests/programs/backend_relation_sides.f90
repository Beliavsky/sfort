! A relation with a literal constant on the left and a variable on the
! right, 0.0d+00 < m (as in Burkardt's zero_rc), written by the backend
! with the sides and the operator turned round, m > 0.0d+00: the same
! test, also for a NaN. Not a range, 0.0 < t .and. t < 1.0, nor a
! relation of two constants or of two variables.
program relation_sides
    implicit none
    double precision :: m
    real :: t
    integer :: n, k
    m = 2.0d+00
    t = 0.5
    n = 3
    k = 4
    if (0.0d+00 < m) print *, 'positive'
    if (1 <= n) print *, 'at least one'
    if (-1 >= n) print *, 'negative'
    if (0 == n) print *, 'zero'
    if (0.0 < t .and. t < 1.0) print *, 'inside'
    if (n < k) print *, 'less'
    if (0 < n .and. 0 < k) print *, 'both'
end program relation_sides
! EMIT-CONTAINS: if (m > 0.0
! EMIT-CONTAINS: if (n >= 1) print
! EMIT-CONTAINS: if (n <= -1) print
! EMIT-CONTAINS: if (n == 0) print
! EMIT-CONTAINS: if (0.0 < t .and. t < 1.0) print
! EMIT-CONTAINS: if (n < k) print
! EMIT-CONTAINS: if (n > 0 .and. k > 0) print
