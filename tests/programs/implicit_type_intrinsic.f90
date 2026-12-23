! TYPE(intrinsic-type-spec) in IMPLICIT and as the interface of PROCEDURE
! (F2008), and PROCEDURE(type) :: f for an external function (Fujitsu 0055).
program implicit_type_intrinsic
  implicit type(integer) (i-k)
  implicit type(real) (x)
  implicit type(double precision) (d)
  procedure(type(double precision)) :: f4
  procedure(real) :: f5
  procedure(type(complex(4))) :: f6
  procedure(integer(8)) :: f7
  i = 7
  x = 1.0d0/3
  d = 2.5
  print *, i, kind(i), x, kind(x), d
  print *, f4(), f5(), f6(), f7(), kind(f4()), kind(f7())
end program implicit_type_intrinsic

type(double precision) function f4()
  f4 = 200.5
end function f4

real function f5()
  f5 = 1.25
end function f5

complex function f6()
  f6 = (1, 2)
end function f6

integer(8) function f7()
  f7 = 2_8**40
end function f7
