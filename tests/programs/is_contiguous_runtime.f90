! IS_CONTIGUOUS: sections with variable bounds and dummies that are sections, by gfortran's run-time test
module mm
contains
subroutine s1(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:)
  print *, tag, is_contiguous(x), size(x)
end subroutine
subroutine s2(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:,:)
  if (size(x, 1) > 0 .and. size(x, 2) > 0) then
    print *, tag, is_contiguous(x), size(x), is_contiguous(x(:,1)), is_contiguous(x(1:1,:))
  else
    print *, tag, is_contiguous(x), size(x)
  end if
end subroutine
subroutine s3(tag, x)
  character(*), intent(in) :: tag
  real, intent(in) :: x(:,:,:)
  print *, tag, is_contiguous(x)
end subroutine
end module
program t
use mm
real :: a(10), m(3,4), c(3,4,2)
integer :: k, i, j, z
k = 1; i = 2; j = 3; z = 0; a = 1; m = 2; c = 3
print *, 'v', is_contiguous(a(::k)), is_contiguous(m(i:i,:)), is_contiguous(m(1:i,j:j)), is_contiguous(m(:,i:j)), is_contiguous(m(1:j,i:j))
print *, 'v2', is_contiguous(m(i:j,1:k)), is_contiguous(m(1:z,:)), is_contiguous(a(j:i))
call s1('a55', a(5:5:-1))
call s1('a19', a(1:9:9))
call s1('a54', a(5:4:2))
call s1('aneg', a(5:1:-1))
call s1('ak', a(::k))
call s2('m11', m(1:1,:))
call s2('m2322', m(2:3,2:2))
call s2('m10', m(1:0,:))
call s2('m1232', m(1:2,3:2))
call s2('m2223', m(2:2,2:3))
call s2('mfull', m)
call s2('mstr1', m(:,1:1))
call s2('mrow2', m(::2,1:1))
call s3('c1', c(:,2:2,:))
call s3('c2', c(1:1,1:1,:))
call s3('c3', c(:,:,1:1))
call s3('c4', c(2:3,1:1,1:1))
call s3('c5', c(2:3,1:2,1:1))
call s3('cz', c(:,1:0,:))
end program
