program p
integer :: a(0), b(3) = [1, 2, 3]
print *, size(a), sum(a), size(b(3:2)), maxval(b(3:2)), size([integer ::])
end program p
