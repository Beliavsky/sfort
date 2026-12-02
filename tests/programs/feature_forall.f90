program p
integer :: i, a(4)
forall (i = 1:4) a(i) = i*i
print *, a
end program p
