program p
  implicit none
  integer, target :: a(2, 2) = 1
  integer, pointer :: whole(:, :), line(:)
  whole => a
  line(1:4) => whole
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pointer_remap_not_contiguous.f90:6:16: error: the target of a pointer with lower and upper bounds must have rank 1 or be simply contiguous; pointer "whole" is not CONTIGUOUS
