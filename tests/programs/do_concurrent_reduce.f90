! REDUCE (F2023) accumulates in iteration order, as gfortran does without
! OpenMP: every operation, array variables, and values seen inside.
program do_concurrent_reduce
implicit none
integer :: i, mx, mn, ia, io, ix, s2(2), si
logical :: lo, le, ln
real :: s, v(2) = [1e8, -1e8], q, p
s = 1
do concurrent (i = 1:2) reduce(+: s)
  s = s + v(i)
end do
print *, s
q = 3
do concurrent (i = 1:2) reduce(*: q)
  q = q * 2
  print *, 'inside', q
end do
print *, q
mx = -100; mn = 100; ia = -1; io = 0; ix = 0; lo = .false.; le = .true.; ln = .false.; p = 1
do concurrent (i = 1:4) reduce(max: mx) reduce(min: mn) reduce(iand: ia) reduce(ior: io) reduce(ieor: ix) &
    reduce(.or.: lo) reduce(.eqv.: le) reduce(.neqv.: ln) reduce(*: p)
  mx = max(mx, i*3); mn = min(mn, i*3); ia = iand(ia, i+4); io = ior(io, i); ix = ieor(ix, i)
  lo = lo .or. i == 3; le = le .eqv. i > 2; ln = ln .neqv. i > 1; p = p * i
end do
print *, mx, mn, ia, io, ix, lo, le, ln, p
s2 = 0
do concurrent (i = 1:4) reduce(+: s2)
  s2(1) = s2(1) + i
  s2 = s2 + 1
end do
print *, s2
si = 0
do concurrent (i = 1:4) reduce(+: si)
  si = si * 2 + i
end do
print *, si
end program do_concurrent_reduce
