! INTEGER values with Iw, Iw.m and I0, and list-directed INTEGER and REAL
! values, which sfort lays out itself (taking only the digits of a REAL
! from the run-time library): widths, minimum digits, signs, fields too
! narrow, the extreme values, the boundaries of F and E form in
! list-directed output, the ROUND=, SIGN= and DECIMAL= modes, and a
! pseudo-random sweep.
program output_edits_own_digits
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    integer(int64) :: big(8), seed, k
    integer :: i, j
    real(8) :: x, edges(16)
    real :: y
    character(len=12) :: fmts(9)
    big = [0_int64, 1_int64, -1_int64, 42_int64, -9876_int64, huge(1_int64), -huge(1_int64) - 1, 1000000_int64]
    fmts = [character(len=12) :: '(i0)', '(i5)', '(i5.3)', '(i3)', '(i1)', '(i4.0)', '(sp,i6)', '(sp,i0.0)', '(i0.4)']
    do j = 1, size(fmts)
        do i = 1, size(big)
            write (*, fmts(j), advance='no') big(i)
            write (*, '(a)', advance='no') '|'
        end do
        write (*, *)
    end do
    print '(i4, i4, i4)', -127_int8 - 1_int8, -32767_int16 - 1_int16, -huge(1_int32) - 1
    print '(3i3.2)', 5, -5, 0
    print '(sp, i3, ss, i3, s, i3)', 7, 7, 7
    print *, 0, -1, huge(1), -huge(1) - 1, huge(1_int64), -huge(1_int64) - 1
    print *, 1_int8, -127_int8 - 1_int8, 32767_int16
    edges = [0.1d0, 0.09999999999999999d0, 0.099999999999999999d0, 1d16, 9.9999999999999998d16, &
             1d17, 1.5d-300, 3.3d-300, huge(1d0), tiny(1d0), -0.0d0, 123456.789d0, &
             0.5d0, 2.5d0, 1d-5, 99999999999999999d0]
    do i = 1, size(edges)
        print *, edges(i), real(edges(i))
    end do
    print *, 0.1, 0.099999994, 1e9, 9.99999999e8, 1e-38, huge(1.0), tiny(1.0)
    x = tiny(1d0)
    y = tiny(1.0)
    do i = 1, 3
        x = x / 1d5
        y = y / 1e3
        print *, x, y
    end do
    print *, cmplx(1d20, -2d-20, kind=8), cmplx(0.5, 1e10)
    write (*, *, round='up') 0.1d0, 2d0/3d0, 1d20 / 3d0
    write (*, *, round='down') 0.1d0, 2d0/3d0, 1d20 / 3d0
    write (*, *, round='zero') -2d0/3d0, -1d20 / 3d0
    write (*, *, sign='plus') 1.5d0, 0, 3, 1d30
    write (*, *, decimal='comma') 1.5d0, 1d30, 2.5
    seed = 12345
    do i = 1, 3000
        seed = mod(seed * 1103515245_int64 + 12345_int64, 2147483648_int64)
        k = seed - 1073741824_int64
        x = real(k, 8) * 10d0 ** (mod(seed, 41_int64) - 20)
        y = real(x)
        if (mod(i, 3) == 0) then
            print *, x, y, k
        else
            print '(i12, 1x, i0, 1x, i14.11)', k, k * 1000, -k
        end if
    end do
end program output_edits_own_digits
