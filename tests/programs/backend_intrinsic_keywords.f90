! The Fortran backend writes the arguments of intrinsics that name what
! they are with their keywords (DIM, KIND, MASK, BACK, NCOPIES, BOUNDARY),
! as enfor requires and as reads more clearly; a MASK given second is told
! from a DIM by its type. --keep-intrinsic-args writes them as given.
program p
   implicit none
   integer :: a(2, 3), i
   real :: x(4)
   logical :: m(4)
   character(len=8) :: s
   integer(kind=8) :: big
   a = reshape([(i, i = 1, 6)], [2, 3])
   x = [3.0, -1.0, 4.0, -1.5]
   m = x > 0
   s = 'abcabc'
   print *, sum(a, 1), product(a, 2), sum(x, m), maxval(x, 1, m)
   print *, maxloc(x, 1), minloc(x, m), findloc(x, 4.0, 1), count(m, 1)
   print *, size(a, 2), ubound(a, 1), any(m, 1), all(a > 0, 2)
   big = int(x(1), 8)
   print *, big, nint(x(4), 8), real(a(1, 1), 8), cmplx(x(1), x(2), 8)
   print *, index(s, 'b', .true.), scan(s, 'c', .true.), len_trim(s, 8)
   print *, cshift(x, 1, 1), eoshift(x, 1, 0.0, 1)
   print *, spread(x(1:2), 1, 2), sum(a, dim=2), maxloc(x, mask=m)
end program p
! EMIT-CONTAINS: sum(a, dim=1), product(a, dim=2), sum(x, mask=m), maxval(x, dim=1, mask=m)
! EMIT-CONTAINS: maxloc(x, dim=1), minloc(x, mask=m), findloc(x, 4.0, dim=1), count(m, dim=1)
! EMIT-CONTAINS: size(a, dim=2), ubound(a, dim=1), any(m, dim=1), all(a > 0, dim=2)
! EMIT-CONTAINS: int(x(1), kind=8)
! EMIT-CONTAINS: index(s, 'b', back=.true.), scan(s, 'c', back=.true.), len_trim(s, kind=8)
! EMIT-CONTAINS: cshift(x, 1, dim=1), eoshift(x, 1, boundary=0.0, dim=1)
! EMIT-CONTAINS: spread(x(1:2), dim=1, ncopies=2), sum(a, dim=2), maxloc(x, mask=m)
