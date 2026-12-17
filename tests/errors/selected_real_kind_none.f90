program p
implicit none
integer, parameter :: k = selected_real_kind(40)
real(k) :: x
x = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: selected_real_kind_none.f90:4:1: error: REAL kind -1: no REAL kind has the precision asked for, as SELECTED_REAL_KIND reports; sfort has REAL kinds 4, 8 and 16
