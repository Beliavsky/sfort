program p
implicit none
integer, parameter :: ik = selected_int_kind(2)
integer(kind=ik) :: i
i = 100
print *, i, kind(i), selected_int_kind(9)
end program p
! EXPECT-EXIT: 0
! EXPECT-STDERR: selected_int_kind_small.f90:3:28: warning: SELECTED_INT_KIND(2) gives 4: sfort has INTEGER kinds 4 and 8 only, not the kind 1 that gfortran gives, so HUGE, BIT_SIZE and overflow are those of INTEGER(4)
