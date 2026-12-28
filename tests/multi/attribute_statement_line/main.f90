program main
    use ops
    implicit none
    integer :: k
    integer :: c
    dimension c(3)
    c = [1, 2, 3]
    k = twice(sum(c))
    print *, k
end program main
