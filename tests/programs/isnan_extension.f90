program t15
    implicit none
    real(8) :: x(3), z
    z = 0
    x = [1d0, 0d0, 2d0]
    x(2) = x(2) / z
    x(2) = x(2) - x(2)
    print *, isnan(x), any(isnan(x)), isnan(1.5)
end program t15
