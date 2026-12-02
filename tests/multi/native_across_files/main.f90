program main
    use kinds, only: dp
    use kernel, only: smooth
    implicit none
    real(dp) :: x(6), y(6)
    integer :: i
    x = [(real(i*i, dp), i = 1, 6)]
    call smooth(x, y)
    print *, y
end program main
