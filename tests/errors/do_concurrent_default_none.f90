program p
integer :: i, a(3), n
n = 2
do concurrent (i = 1:3) default(none) shared(a)
  a(i) = n
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_default_none.f90:5:10: error: "n" needs a locality (LOCAL, LOCAL_INIT, SHARED or REDUCE), since the DO CONCURRENT construct has DEFAULT (NONE)
