! An undefined scalar passed to an INTENT(OUT) assumed-rank dummy, defined
! in the dummy's RANK (0) block (from M_flatten's example alt4).
program assumed_rank_out_scalar
  implicit none
  integer :: a
  integer :: b0, b1(-1:1), b2(2,2)
  a = 0
  call wanted(a, b0)
  print *, 'a=', a, 'b0=', b0
  call wanted(a, b1)
  print *, 'a=', a, 'b1=', b1
  call wanted(a, b2)
  print *, 'a=', a, 'b2=', b2
  call wanted(a, b1(0))
  print *, 'a=', a, 'b1=', b1
contains
  subroutine wanted(a, b)
    integer, intent(inout) :: a
    integer, intent(out) :: b(..)
    integer :: i, j
    select rank (b)
    rank (0)
      a = a + 1
      b = a
    rank (1)
      do i = 1, size(b)
        a = a + 1
        b(i) = a
      end do
    rank (2)
      do j = 1, size(b, dim=2)
        do i = 1, size(b, dim=1)
          a = a + 1
          b(i, j) = a
        end do
      end do
    end select
  end subroutine
end program
