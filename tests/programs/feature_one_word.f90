program p
doubleprecision :: x
integer :: i
x = 1
i = 2
selectcase (i)
case (2)
  print *, 'two'
endselect
if (x > 0) then
  print *, 'pos'
elseif (x < 0) then
  print *, 'neg'
endif
do i = 1, 1
enddo
endprogram p
