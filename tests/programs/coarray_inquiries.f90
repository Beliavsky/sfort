! Coarray inquiries on one image: THIS_IMAGE with a coarray and DIM,
! cobounds of corank 2 ([0:1, 2:*]), COSHAPE, IMAGE_INDEX (0 for images that
! do not exist), ALLOCATABLE coarrays, the collectives with RESULT_IMAGE,
! SOURCE_IMAGE and STAT=, FAILED_IMAGES, STOPPED_IMAGES, IMAGE_STATUS, the
! STAT_ constants of ISO_FORTRAN_ENV, SYNC ALL, IMAGES and MEMORY, named
! CRITICAL constructs.
program coarray_inquiries
use, intrinsic :: iso_fortran_env
implicit none
integer :: x[*], y(2)[0:1, 2:*], s
integer, allocatable :: z(:)[:]
character(len=20) :: msg
real :: r[*]
x = 4
r = 2.5
print *, this_image(), num_images(), this_image(x), this_image(y), this_image(y, 2)
print *, lcobound(x), ucobound(x), lcobound(y), ucobound(y), lcobound(y, 1), coshape(y)
print *, image_index(y, [0, 2]), image_index(y, [1, 2]), image_index(x, [1]), image_index(x, [2])
allocate (z(3)[*])
z = [1, 2, 3]
print *, lcobound(z), ucobound(z), size(z)
call co_sum(x)
call co_max(r)
call co_min(x, result_image=1)
call co_broadcast(r, source_image=1)
call co_sum(z, stat=s)
print *, x, r, z, s
print *, size(failed_images()), size(stopped_images()), image_status(1)
print *, stat_failed_image, stat_stopped_image, stat_locked, stat_locked_other_image, stat_unlocked
sync all
sync all (stat=s, errmsg=msg)
sync images (*)
sync images (1)
sync images ([1])
sync memory
print *, s
critical
   x = x + 1
end critical
outer: critical
   x = x * 2
end critical outer
print *, x
deallocate (z)
end program coarray_inquiries
