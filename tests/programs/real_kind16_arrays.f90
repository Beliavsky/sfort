! Arrays of REAL(16): constructors, elemental functions, WHERE, sections,
! RESHAPE, TRANSPOSE, MERGE, PACK, CSHIFT, SPREAD, internal list-directed
! WRITE and READ, and the reductions (SUM ... NORM2, MAXLOC ..., with DIM=
! too) and MATMUL, which give gfortran's own real(16) results.
program real_kind16_arrays
  implicit none
  integer, parameter :: qp = 16
  real(qp) :: v(4), w(4), m(2,2)
  real(qp), allocatable :: a(:)
  real(qp) :: m4(2, 2)
  integer :: i
  character(120) :: line
  v = [(i / 3.0_qp, i = 1, 4)]
  print *, v
  w = sqrt(v) + 1
  print '(4f20.15)', w
  a = v(2:3)
  print *, size(a), a
  where (v > 0.5_qp) v = -v
  print *, v
  m = reshape(v, [2, 2])
  print *, m(2, 1), transpose(m)
  v = [1.5_qp, 2.5_qp, 3.5_qp, 4.5_qp]
  write (line, *) v(1:2)
  print '(a)', trim(line)
  read (line, *) w(1:2)
  print *, w(1:2) == v(1:2)
  print *, merge(v, w, v > 2)
  print *, pack(v, v > 2), v(4:1:-1)
  print *, cshift(v, 1), spread(v(1), 1, 2)
  m4 = reshape([1.5_qp, 2.5_qp, 3.5_qp, 0.5_qp] / 3, [2, 2])
  print *, sum(v), product(v), maxval(v), minval(v), maxloc(v), minloc(v)
  print *, dot_product(v, v), norm2(v), findloc(v, 2.5_qp)
  print *, sum(m4, dim=1), sum(m4, dim=2), product(m4, dim=1), norm2(m4, dim=1)
  print *, maxval(m4, dim=2), minval(m4, dim=1), maxloc(m4, dim=1), minloc(m4, dim=2)
  print *, maxloc(m4, dim=1, back=.true.), findloc(m4, 0.5_qp / 3, dim=2), sum(m4, dim=1, mask=m4 > 1)
  print *, matmul(m4, m4), matmul(m4, v(1:2)), matmul(v(3:4), m4), matmul(transpose(m4), m4)
end program
