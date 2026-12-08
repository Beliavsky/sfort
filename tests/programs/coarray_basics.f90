! Coarrays (F2008), run on one image as gfortran -fcoarray=single runs them:
! scalar and array coarrays, coindexed references and assignments, SYNC ALL,
! THIS_IMAGE, NUM_IMAGES, CO_SUM, LCOBOUND, UCOBOUND, CRITICAL.
program coarray_basics
implicit none
integer :: x[*], s
real :: a(3)[*]
x = this_image()
a = [1., 2., 3.] * x
sync all
if (this_image() == 1) then
   s = 0
   s = s + x[1]
   print *, num_images(), s, a(2)[1]
end if
call co_sum(x)
print *, x, lcobound(x), ucobound(x)
critical
   x = x + 1
end critical
print *, x
end program coarray_basics
