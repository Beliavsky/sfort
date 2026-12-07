program p
implicit none
integer, parameter :: qp = selected_real_kind(30)
real(qp) :: x
x = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: selected_real_kind_quad.f90:4:1: error: REAL kind 16 (quadruple precision) is not supported; sfort has REAL kinds 4 and 8
