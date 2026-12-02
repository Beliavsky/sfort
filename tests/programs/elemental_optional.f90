! OPTIONAL arguments of ELEMENTAL procedures, present or absent, with scalar
! and array arguments.
module signs
    implicit none
    integer, parameter :: dp = kind(1d0)
contains
    elemental function sgn(xx, thresh, smooth) result(yy)
        real(dp), intent(in) :: xx
        real(dp), intent(in), optional :: thresh
        logical, intent(in), optional :: smooth
        real(dp) :: yy
        if (present(thresh)) then
            if (abs(xx) < thresh) then
                yy = xx / thresh
                if (present(smooth)) then
                    if (.not. smooth) yy = 0
                end if
            else
                yy = sign(1.0_dp, xx)
            end if
        else
            yy = sign(1.0_dp, xx)
            if (xx == 0) yy = 0
        end if
    end function sgn

    elemental subroutine clip(x, hi)
        real(dp), intent(inout) :: x
        real(dp), intent(in), optional :: hi
        if (present(hi)) then
            x = min(x, hi)
        else
            x = min(x, 1.0_dp)
        end if
    end subroutine clip
end module signs

program elemental_optional
    use signs
    implicit none
    real(dp) :: x(5) = [-3.0_dp, -0.5_dp, 0.0_dp, 0.25_dp, 2.0_dp]
    real(dp) :: t(5) = [1.0_dp, 1.0_dp, 2.0_dp, 0.5_dp, 4.0_dp]
    print *, sgn(x)
    print *, sgn(x, 1.0_dp)
    print *, sgn(x, t)
    print *, sgn(x, 1.0_dp, .false.)
    print *, sgn(-0.2_dp, 0.5_dp), sgn(0.0_dp)
    call clip(x)
    print *, x
    call clip(x, 0.1_dp)
    print *, x
end program elemental_optional
