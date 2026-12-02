program main
    use table
    implicit none
    integer :: v(3) = [10, 20, 30]
    print *, pick(v, 2)
    print *, pick(v, 4)
end program main
