! The implied-DO variable of an array constructor is a variable of its own:
! the program's n keeps its value, for constructors of structures too.
program constructor_implied_do_variable
type :: t
  integer :: i
end type
type(t) :: b(3)
integer :: n = 42, c(3)
b = [(t(n), n = 1, 3)]
print *, n, b%i
c = [(n*2, n = 1, 3)]
print *, n, c
end program constructor_implied_do_variable
