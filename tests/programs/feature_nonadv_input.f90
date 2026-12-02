program p
character(3) :: a
integer :: n, ios
read (*, '(a)', advance='no', size=n, iostat=ios) a
print *, a, n
end program p
