program p
integer :: i = 2
b: block
  if (i > 1) exit b
  print *, 'not here'
end block b
print *, 'out'
end program p
