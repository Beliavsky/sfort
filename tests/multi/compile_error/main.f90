program main
    use ops
    implicit none
    integer :: k
    k = add(1, 2)
    print *, k + undeclared
end program main
