! A native module using a module from the first file.
!$sfort native
module kernel
    use kinds, only: dp
    implicit none
contains
    subroutine smooth(x, y)
        real(dp), intent(in) :: x(:)
        real(dp), intent(out) :: y(size(x))
        integer :: i
        y(1) = x(1)
        y(size(x)) = x(size(x))
        do i = 2, size(x) - 1
            y(i) = (x(i - 1) + x(i) + x(i + 1))/3
        end do
    end subroutine smooth
end module kernel
