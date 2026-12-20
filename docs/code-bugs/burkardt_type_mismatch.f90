! John Burkardt's bvec_test.f90:470: call bvec_uniform ( n, b ), with
! logical b(n), for the dummy integer bvec(n) (also uniform_test; and
! graph_adj_test and color_graph_adj_test pass an INTEGER for a LOGICAL
! result, pyramid_grid_test an INTEGER for a REAL(8)). An actual argument
! must have the type of its dummy (F2018 15.5.2.4).
program burkardt_type_mismatch
  implicit none
  logical :: b(4)
  call uniform_bits ( 4, b )
  print *, b
end program burkardt_type_mismatch
subroutine uniform_bits ( n, bvec )
  implicit none
  integer n, bvec(n)
  bvec = [0, 1, 1, 0]
end subroutine uniform_bits
