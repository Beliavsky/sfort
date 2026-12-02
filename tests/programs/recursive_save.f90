module m
    implicit none
contains
    recursive subroutine gen(m, n_max, m_max, comb, comb_mat, zero_icomb)
        integer, intent(in) :: m, n_max, m_max
        integer, intent(inout) :: comb(m_max)
        integer, intent(inout) :: comb_mat(:, :)
        logical, intent(in), optional :: zero_icomb
        integer :: n
        integer, save :: icomb = 0
        if (present(zero_icomb)) then
            if (zero_icomb) icomb = 0
        end if
        if (m > m_max) then
            icomb = icomb + 1
            if (icomb <= size(comb_mat, 1)) comb_mat(icomb, :) = comb
        else
            do n = 1, n_max
                if (m == 1) then
                    comb(m) = n
                    call gen(m + 1, n_max, m_max, comb, comb_mat)
                else if (n > comb(m - 1)) then
                    comb(m) = n
                    call gen(m + 1, n_max, m_max, comb, comb_mat)
                end if
            end do
        end if
    end subroutine gen
    recursive integer function depth_count(n) result(r)
        integer, intent(in) :: n
        integer :: calls = 0
        real, save :: trail(5) = 0
        calls = calls + 1
        if (n <= 5) trail(n) = real(calls)
        if (n <= 1) then
            r = calls
        else
            r = depth_count(n - 1)
        end if
    end function depth_count
    function trail_sum() result(s)
        real :: s
        s = 0
    end function trail_sum
end module m

program t14
    use m
    implicit none
    integer :: comb(2), mat(10, 2), i
    mat = 0
    call gen(1, 4, 2, comb, mat, .true.)
    do i = 1, 6
        print *, mat(i, :)
    end do
    print *, depth_count(3), depth_count(2)
end program t14
