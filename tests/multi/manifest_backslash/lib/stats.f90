! Statistics, using the kinds of kinds.f90.
module stats
    use kinds, only: dp
    implicit none
contains
    pure function mean(x) result(m)
        real(dp), intent(in) :: x(:)
        real(dp) :: m
        m = sum(x)/size(x)
    end function mean

    subroutine describe(x)
        real(dp), intent(in) :: x(:)
        print *, 'n =', size(x), ' mean =', mean(x), ' max =', maxval(x)
    end subroutine describe
end module stats
