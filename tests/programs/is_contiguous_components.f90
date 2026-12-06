! IS_CONTIGUOUS of structure components: across an array of structures they are never contiguous
program p
type t
  real :: v(3)
end type t
type u
  real :: x
end type u
type w
  real :: x, y
end type w
type(t) :: s, sa(4)
type(u) :: us(4)
type(w) :: ws(4)
s%v = 1; sa = t(2.); us = u(1.); ws = w(1., 2.)
print *, is_contiguous(s%v), is_contiguous(s%v(1:2)), is_contiguous(s%v(::2))
print *, is_contiguous(sa(2)%v), is_contiguous(us%x), is_contiguous(ws%x)
print *, is_contiguous(ws(1:2)%x), is_contiguous(sa%v(1)), is_contiguous(sa(1:2)%v(2)), is_contiguous(sa(3)%v(1:2)), is_contiguous(array=us(2:2)%x)
end program p
