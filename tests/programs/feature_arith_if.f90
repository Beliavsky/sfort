program p
integer :: k = -1
if (k) 10, 20, 30
10 print *, 'neg'
go to 40
20 print *, 'zero'
go to 40
30 print *, 'pos'
40 continue
end program p
