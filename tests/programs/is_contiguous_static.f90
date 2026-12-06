! IS_CONTIGUOUS: simply contiguous sections, and CONTIGUOUS dummies (copies)
module mm
contains
subroutine s2(x, y)
  real, intent(in) :: x(:,:)
  real, contiguous, intent(in) :: y(:,:)
  print *, 'x', is_contiguous(x(1:2,1:1)), is_contiguous(x(1:2,2:2)), is_contiguous(x(:,1:1))
  print *, 'y', is_contiguous(y(1:2,1:1)), is_contiguous(y(1:2,2:2)), is_contiguous(y(1:1,:)), is_contiguous(y(:,1))
end subroutine
end module
program t
use mm
real :: m(3,4), c(3,4,2)
real, pointer :: p(:,:)
real, target :: tg(3,4)
integer :: j
j = 2; m = 1; c = 2; tg = 3
p => tg
print *, is_contiguous(m(2:2,2:2)), is_contiguous(m(1:2,j:j)), is_contiguous(m(2:3,2:2:1)), is_contiguous(c(1:2,2:2,1:1))
print *, is_contiguous(c(1:2,2,1)), is_contiguous(c(1:2,2:2,:)), is_contiguous(m(1:2,2:2+0))
print *, 'p', is_contiguous(p(2:3,1:1)), is_contiguous(p(1:2,:))
call s2(m, m)
call s2(m(::2,:), m(::2,:))
end program
