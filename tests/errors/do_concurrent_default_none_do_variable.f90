program p
integer :: i, j, a(3)
integer, parameter :: c = 2
do concurrent (i = 1:3) default(none) shared(a)
  do j = 1, c
   a(i) = j + f(i)
  end do
end do
print *, a
contains
pure integer function f(k)
integer, intent(in) :: k
f = k
end function
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: do_concurrent_default_none_do_variable.f90:5:6: error: "j" needs a locality (LOCAL, LOCAL_INIT, SHARED or REDUCE), since the DO CONCURRENT construct has DEFAULT (NONE)
