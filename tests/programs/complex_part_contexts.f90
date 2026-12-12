! Complex part designators (F2008) in WHERE, FORALL, DO CONCURRENT,
! ASSOCIATE, through a pointer and of an INTENT(INOUT) dummy array.
program complex_part_contexts
implicit none
complex :: v(5), z
complex, pointer :: p
complex, target :: t
integer :: i
v = [(cmplx(i, -i), i = 1, 5)]
where (v%re > 2.0) v%im = 0.0
print *, v
forall (i = 1:5) v(i)%re = 10*i
print *, v
do concurrent (i = 1:5)
   v(i)%im = v(i)%re/2
end do
print *, v
associate (r => v%re)
   print *, r
end associate
t = (1.0, 2.0)
p => t
p%re = 3.0
print *, t, p%im
call twice(v)
print *, v
z = (0.0, 0.0)
z%re = 4.5
print *, z
contains
subroutine twice(w)
complex, intent(inout) :: w(:)
w%im = 2*w%im
end subroutine twice
end program complex_part_contexts
