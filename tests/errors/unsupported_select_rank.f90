module m
contains
subroutine s(x)
  real, intent(in) :: x(..)
  select rank (x)
  rank (1)
    print *, 'rank 1', size(x)
  rank default
    print *, 'other'
  end select
end subroutine s
end module m
program p
use m
call s([1., 2.])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_select_rank.f90:4:25: error: assumed-rank arrays, declared with (..), are not supported yet
