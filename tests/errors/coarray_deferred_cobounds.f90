program p
integer, allocatable :: z(:)[:]
print *, lcobound(z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_deferred_cobounds.f90:3:10: error: the cobounds of "z" are not known before it is allocated
