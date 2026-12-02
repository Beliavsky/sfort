module m
type :: t
  integer :: v = 4
contains
  procedure :: wr
  generic :: write(formatted) => wr
end type t
contains
subroutine wr(dtv, unit, iotype, v_list, iostat, iomsg)
  class(t), intent(in) :: dtv
  integer, intent(in) :: unit
  character(*), intent(in) :: iotype
  integer, intent(in) :: v_list(:)
  integer, intent(out) :: iostat
  character(*), intent(inout) :: iomsg
  write (unit, '(a,i0)', iostat=iostat) 'v=', dtv%v
end subroutine wr
end module m
program p
use m
type(t) :: x
print '(dt)', x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_dtio.f90:6:14: error: defined input/output, as in GENERIC :: WRITE(FORMATTED), is not supported yet
