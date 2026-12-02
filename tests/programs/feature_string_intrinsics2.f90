program p
character(10) :: s = '  hello   '
print *, len_trim(s), index(s, 'l', back=.true.), scan(s, 'lo'), verify(s, ' '), trim(adjustl(s)), repeat('ab', 3)
end program p
