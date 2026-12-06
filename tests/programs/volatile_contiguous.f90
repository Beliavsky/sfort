! VOLATILE (F2003) and CONTIGUOUS (F2008) attributes and statements
module counters
implicit none
integer, volatile :: ticks = 0
integer :: hits
volatile :: hits
type :: grid
  real, pointer, contiguous :: cells(:) => null()
end type grid
contains
subroutine bump()
  ticks = ticks + 1
end subroutine bump
real function total(x)
  real, contiguous, intent(in) :: x(:)
  total = sum(x)
end function total
subroutine scale(x, f)
  real, contiguous, intent(inout) :: x(:,:)
  real, value :: f
  x = x*f
end subroutine scale
subroutine fill(x)
  real, intent(out) :: x(:)
  contiguous :: x
  integer :: i
  x = [(real(i), i = 1, size(x))]
end subroutine fill
end module counters

program t
use counters
implicit none
volatile :: hits
real, target :: a(6), m(3, 4)
real, pointer, contiguous :: p(:), q(:, :)
real, volatile :: r(3)
character(len=5), volatile :: s
type(grid) :: g
integer :: i
logical, volatile :: done
hits = 0
do i = 1, 3
  call bump()
  hits = hits + 2
end do
print *, ticks, hits
call fill(a)
print *, total(a), total(a(2:5)), total(a(::2))
p => a(2:5)
print *, p, size(p)
p => a
print *, sum(p)
m = reshape([(real(i), i = 1, 12)], [3, 4])
call scale(m, 2.0)
print *, m(2, :)
call scale(m(1:2, ::2), 0.5)
print *, m
q => m(:, 2:3)
print *, q
allocate (g%cells(4))
g%cells = 1.5
print *, sum(g%cells)
r = [1., 2., 3.]; s = 'hello'; done = .true.
print *, r, s, done
end program t
