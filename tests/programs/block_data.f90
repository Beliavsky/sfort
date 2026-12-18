! BLOCK DATA units giving COMMON blocks their initial values: named and
! unnamed, scalars and arrays, a repeat count, before and after the main
! program.
block data init
  integer :: n, k(4)
  real :: x
  common /c/ n, x, k
  data n /5/, x /2.5/
  data k /1, 2, 2*7/
end block data init

program block_data_program
  integer :: n, k(4), m
  real :: x
  double precision :: d(3)
  common /c/ n, x, k
  common /tab/ m, d
  print *, n, x, k
  print *, m, d
  n = n + 1
  call show()
end program block_data_program

subroutine show()
  integer :: n
  common /c/ n
  print *, 'n is now', n
end subroutine show

blockdata
  integer m
  double precision d
  common /tab/ m, d(3)
  data m /3/, d /1.d0, 2.d0, 3.d0/
end
! EMIT-CONTAINS: integer :: k(4) = [1, 2, 7, 7]
! EMIT-CONTAINS: use common_c, only: n
! EMIT-CONTAINS: ! sfort: blockdata: its values initialize common_tab
! EMIT-LACKS: common /c/
