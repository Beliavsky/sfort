program p
integer :: i = 2
s: select case (i)
case (2)
  if (i > 1) exit s
  print *, 'not here'
end select s
print *, 'out'
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_exit_select.f90:5:14: error: no enclosing construct is named "s"
