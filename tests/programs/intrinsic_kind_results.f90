! KIND= of SHAPE, LBOUND, UBOUND, COUNT, MAXLOC, MINLOC and FINDLOC: the
! result is INTEGER of that kind.
program intrinsic_kind_results
    implicit none
    integer :: a(0:2, 3) = reshape([4, 9, 1, 7, 2, 8, 3, 6, 5], [3, 3])
    logical :: m(4) = [.true., .false., .true., .true.]
    print *, shape(a, kind=8), kind(shape(a, kind=8)), kind(shape(a, 2))
    print *, lbound(a, kind=8), ubound(a, kind=2), kind(lbound(a, kind=8)), kind(ubound(a, kind=1))
    print *, count(m, kind=8), kind(count(m, kind=8)), count(reshape(m, [2, 2]), 1, 2)
    print *, maxloc(a, kind=8), minloc(a, dim=1, kind=2), kind(maxloc(a, kind=8)), kind(minloc(a, 1, kind=2))
    print *, findloc([3, 5, 3], 3, kind=8), findloc([3, 5, 3], 3, 1, back=.true., kind=2)
    print *, maxloc([4, 1, 9], 1, kind=8), kind(maxloc([4, 1, 9], 1, kind=8))
end program intrinsic_kind_results
