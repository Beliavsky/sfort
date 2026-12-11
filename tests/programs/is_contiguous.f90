! IS_CONTIGUOUS of arrays, sections and assumed-shape dummies, as gfortran answers it
module mm
contains
subroutine show(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:)
  print *, tag, is_contiguous(x), size(x)
end subroutine
subroutine show2(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:,:)
  print *, tag, is_contiguous(x), size(x)
  call show2b(tag//'>', x)
end subroutine
subroutine show2b(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:,:)
  print *, tag, is_contiguous(x)
end subroutine
subroutine showc(tag, x)
  character(*), intent(in) :: tag
  real, contiguous, intent(in) :: x(:)
  print *, tag, is_contiguous(x)
  call show(tag//'>', x)
end subroutine
subroutine shows(x, n)
  integer :: n
  real :: x(n)
  print *, 'explicit', is_contiguous(x)
end subroutine
end module
program t
use mm
real :: a(10), m(3,4), c(3,4,2)
real, allocatable :: al(:,:)
real, pointer :: p(:)
real, target :: tg(10)
integer :: k
allocate(al(3,4)); a = 1; m = 2; c = 3; al = 4; tg = 5
print *, 'a', is_contiguous(a), is_contiguous(a(2:5)), is_contiguous(a(::2)), is_contiguous(a(::1))
print *, 'neg', is_contiguous(a(5:1:-1)), is_contiguous(a(5:5:-1)), is_contiguous(a(1:9:9)), is_contiguous(a(3:2))
! (Not a vector subscript, a([1,2,3]): gfortran 16 calls it contiguous, 17 not.)
print *, 'zero', is_contiguous(a(5:4:2)), is_contiguous(a(1:1:3))
print *, 'm', is_contiguous(m), is_contiguous(m(:,2:3)), is_contiguous(m(1:2,:)), is_contiguous(m(2,:)), is_contiguous(m(:,2))
print *, 'm1', is_contiguous(m(1:1,:)), is_contiguous(m(2:2,2:3)), is_contiguous(m(1:3,2:2)), is_contiguous(m(2:3,2:2))
print *, 'm2', is_contiguous(m(:,::2)), is_contiguous(m(:,1:3:2)), is_contiguous(m(1:2,1:1)), is_contiguous(m(::2, 1:1))
print *, 'mz', is_contiguous(m(1:0,:)), is_contiguous(m(1:2,3:2))
print *, 'c', is_contiguous(c(:,:,1)), is_contiguous(c(:,1,:)), is_contiguous(c(1,:,:)), is_contiguous(c(:,2:2,:)), is_contiguous(c(:,:,2:2))
print *, 'c2', is_contiguous(c(:,4:4,1:2)), is_contiguous(c(1:3,4,1)), is_contiguous(c(2,4,:))
print *, 'al', is_contiguous(al), is_contiguous(al(:,1)), is_contiguous(al(1,:))
p => tg; print *, 'p', is_contiguous(p)
p => tg(2:6); print *, 'p2', is_contiguous(p)
call show('full', a)
call show('sec', a(2:5))
call show('str', a(::2))
call show('row', m(2,:))
call show('col', m(:,2))
call show('expr', a*2)
call show('vec', a([1,3,5]))
call show2('m', m)
call show2('m12', m(1:2,:))
call show2('mcols', m(:,2:3))
call show2('mstr', m(:,::2))
call showc('c-str', a(::2))
call showc('c-full', a)
call shows(a(::2), 5)
k = 2
print *, 'k', is_contiguous(a(::k)), is_contiguous(m(:,1:k))
print *, kind(is_contiguous(a))
end program
