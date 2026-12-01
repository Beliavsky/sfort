program old_style
    parameter (n = 3, scale = 2.5)
    dimension a(n), k(2 * n)
    do i = 1, n
        a(i) = i * scale
    end do
    do i = 1, 2 * n
        k(i) = i * i
    end do
    print *, a, k
    print *, total(a, n)
contains
    real function total(v, m)
        dimension v(:)
        intent(in) :: v, m
        total = sum(v(1:m))
    end function total
end program old_style
! SFORT-OPTIONS: --implicit-typing
