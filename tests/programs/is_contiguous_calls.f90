! IS_CONTIGUOUS through functions, INTENT(INOUT), nested and recursive calls, derived types, pointers
module mm
implicit none
type :: pt
  real :: x, y
end type
contains
logical function fc(x)
  real, intent(in) :: x(:)
  fc = is_contiguous(x)
end function
subroutine inout(x)
  real, intent(inout) :: x(:)
  print *, 'inout', is_contiguous(x)
  x = x + 1
end subroutine
subroutine outer(x)
  real, intent(in) :: x(:,:)
  print *, 'outer', is_contiguous(x), fc(x(:,1)), fc(x(1,:)), fc(x(:,2))
  call inner(x(:,2:3))
end subroutine
subroutine inner(y)
  real, intent(in) :: y(:,:)
  print *, 'inner', is_contiguous(y), fc(y(:,1))
end subroutine
subroutine opt(x)
  real, intent(in), optional :: x(:)
  if (present(x)) print *, 'opt', is_contiguous(x)
end subroutine
subroutine al(x)
  real, allocatable, intent(in) :: x(:)
  print *, 'al', is_contiguous(x)
end subroutine
subroutine pp(x)
  real, pointer, intent(in) :: x(:)
  print *, 'pp', is_contiguous(x)
end subroutine
subroutine pts(p)
  type(pt), intent(in) :: p(:)
  print *, 'pts', is_contiguous(p)
end subroutine
recursive subroutine rec(x, n)
  real, intent(in) :: x(:)
  integer, intent(in) :: n
  print *, 'rec', n, is_contiguous(x), size(x)
  if (n > 0) call rec(x(::2), n - 1)
end subroutine
end module
program t
use mm
implicit none
real :: a(12), m(4,6)
real, allocatable :: b(:)
real, pointer :: q(:)
type(pt) :: ps(6)
a = 1; m = 2
allocate (b(5)); b = 3
allocate (q(4)); q = 4
ps = pt(1., 2.)
print *, fc(a), fc(a(::3)), fc(a(4:9)), fc(m(2,:)), fc(m(:,3))
call inout(a(::2))
call inout(a(1:4))
print *, a
call outer(m)
call outer(m(::2,:))
call outer(m(2:3,:))
call opt(a(::4)); call opt(a); call opt()
call al(b)
call pp(q)
call pts(ps); call pts(ps(::2))
call rec(a, 2)
print *, is_contiguous(ps), is_contiguous(ps(::2)), is_contiguous(b(2:4)), is_contiguous(q(::2)), is_contiguous(array=a)
end program
