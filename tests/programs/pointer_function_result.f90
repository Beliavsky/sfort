! POINTER array function results (as nrutil's reallocate): allocated in the
! function, taken over by p => f(...), their elements possibly undefined.
module util
implicit none
interface reallocate
   module procedure reallocate_rv, reallocate_im
end interface
contains
function reallocate_rv(p, n)
real, dimension(:), pointer :: p, reallocate_rv
integer, intent(in) :: n
integer :: nold, ierr
allocate (reallocate_rv(n), stat=ierr)
if (ierr /= 0) stop 'allocate failed'
if (.not. associated(p)) return
nold = size(p)
reallocate_rv(1:min(nold, n)) = p(1:min(nold, n))
deallocate (p)
end function reallocate_rv
function reallocate_im(p, n, m)
integer, dimension(:,:), pointer :: p, reallocate_im
integer, intent(in) :: n, m
integer :: nold, mold
allocate (reallocate_im(n, m))
reallocate_im = 0
if (.not. associated(p)) return
nold = size(p, 1); mold = size(p, 2)
reallocate_im(1:min(nold, n), 1:min(mold, m)) = p(1:min(nold, n), 1:min(mold, m))
deallocate (p)
end function reallocate_im
end module util
program pointer_function_result
use util
implicit none
real, pointer :: x(:) => null()
integer, pointer :: k(:,:) => null()
integer :: i
x => reallocate(x, 3)
x = [1.0, 2.0, 3.0]
x => reallocate(x, 5)
x(4:5) = [4.0, 5.0]
print *, size(x), x
x => reallocate(x, 2)
print *, size(x), x, associated(x)
k => reallocate(k, 2, 2)
k = reshape([(i, i = 1, 4)], [2, 2])
k => reallocate(k, 3, 3)
print *, shape(k), k
deallocate (x, k)
print *, associated(x)
end program pointer_function_result
