! Successive ALLOCATE and DEALLOCATE statements written as one by the
! Fortran backend, where they can be, and WRITEs of an empty line around a
! formatted WRITE as / in its format, where the format cannot revert (an
! empty line after a WRITE goes to it, rather than to the WRITE after).
program p
   implicit none
   integer :: n, i, ios
   real, allocatable :: x(:), w(:), y(:), z(:)
   integer, allocatable :: v(:)
   real :: t
   n = 3
   allocate (x(1:n))
   allocate (w(1:n))
   allocate (y(size(x)))
   allocate (z(n), stat=ios)
   x = 1.0
   w = 2.0
   y = 3.0
   z = 4.0
   t = 2.5
   allocate (v(n))
   v = [1, 2, 3]
   write (*, '(a)') ''
   write (*, '(a, f6.2)') 'Sum:', sum(x + w)
   write (*, '(a)') ''
   write (*, '(a)') ''
   write (*, '(a)') &
      '  Rule  Order   J'
   write (*, '(a)') ''
   write (*, '(a)') ''
   write (*, '(51x,a,g14.6)') 'Exact:', t
   ! An array: the format would start again.
   write (*, '(a)') ''
   write (*, '(i5)') v
   ! Fewer items than descriptors: no / at the end.
   write (*, '(a)') ''
   write (*, '(a,i3,a)') 'n =', n
   write (*, '(a)') ''
   ! One space is not an empty line.
   write (*, '(a)') ' '
   write (*, '(a)') 'after a space'
   write (*, '(a)') ''
   do i = 1, 2
      write (*, '(a)') ''
      write (*, '(i3)') i
   end do
   print *, sum(y), sum(z)
   deallocate (x)
   deallocate (w)
   deallocate (y)
   deallocate (z)
   deallocate (v)
end program p
! EMIT-CONTAINS: allocate (x(n), w(n))
! EMIT-CONTAINS: allocate (y(size(x)))
! EMIT-CONTAINS: allocate (z(n), stat=ios)
! EMIT-CONTAINS: write (*, '(/, a, f6.2, //)') 'Sum:', sum(x + w)
! EMIT-CONTAINS: write (*, '(a, //)') '  Rule  Order   J'
! EMIT-CONTAINS: write (*, '(51x, a, g14.6)') 'Exact:', t
! EMIT-CONTAINS: write (*, '(i5)') v
! EMIT-CONTAINS: write (*, '(a, /)') 'after a space'
! EMIT-CONTAINS: write (*, '(/, a, i3)') 'n =', n
! EMIT-CONTAINS: write (*, '(a)') ' '
! EMIT-CONTAINS: write (*, '(/, i3)') i
! EMIT-CONTAINS: deallocate (x, w, y, z, v)
