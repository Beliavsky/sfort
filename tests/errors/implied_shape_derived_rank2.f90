! Implied-shape arrays of derived type of rank above 1 are not supported.
program implied_shape_derived_rank2
  type :: t
    integer :: k
  end type t
  type(t), parameter :: a(*, *) = reshape([t(1), t(2)], [1, 2])
end program implied_shape_derived_rank2
! EXPECT-EXIT: 1
! EXPECT-STDERR: implied_shape_derived_rank2.f90:6:25: error: implied-shape arrays of derived type of rank above 1 are not supported yet
