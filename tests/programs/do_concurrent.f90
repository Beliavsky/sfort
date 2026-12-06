! DO CONCURRENT (F2008): a type in the header, a mask, and the locality
! specifiers LOCAL, LOCAL_INIT, SHARED, DEFAULT (NONE) (F2018) and REDUCE (F2023).
program do_concurrent_basic
implicit none
integer :: i, j, n
real :: a(5), b(3,3), s, t, m
integer :: k
logical :: all_pos
i = 99
n = 5
do concurrent (i = 1:n)
  a(i) = i * 1.5
end do
print *, i, a
do concurrent (integer :: j2 = 1:3, i = 1:3, j2 /= i)
  b(i, j2) = 10*i + j2
end do
do concurrent (i = 1:3)
  b(i, i) = 0
end do
print '(3f6.1)', b
t = 7
do concurrent (i = 1:5) local(t)
  t = a(i) * 2
  a(i) = t + 1
end do
print *, t, a
t = 2
do concurrent (i = 1:5) local_init(t) shared(a)
  a(i) = a(i) * t
end do
print *, a
s = 0; m = -huge(m); all_pos = .true.; k = 0
do concurrent (i = 1:5) reduce(+: s, k) reduce(max: m) reduce(.and.: all_pos)
  s = s + a(i)
  k = k + 1
  m = max(m, a(i))
  all_pos = all_pos .and. a(i) > 0
end do
print *, s, k, m, all_pos
do concurrent (i = 1:5) default(none) shared(a) local(t)
  t = a(i)
  a(i) = -t
end do
print *, a
end program do_concurrent_basic
