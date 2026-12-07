! SPLIT (F2023): the position of the next token delimiter after POS, or
! with BACK, the one before it.
program split_intrinsic
implicit none
character(len=*), parameter :: line = 'alpha, beta;gamma,,delta'
integer :: p, q
integer(8) :: p8
p = 0
do
   q = p
   call split(line, ',;', p)
   print '(a,i3,a,a,a)', 'token at', q + 1, ' [', line(q + 1:p - 1), ']'
   if (p > len(line)) exit
end do
p = len(line) + 1
do
   q = p
   call split(line, ',;', p, back=.true.)
   print '(a,i3,a,a,a)', 'back token at', p + 1, ' [', line(p + 1:q - 1), ']'
   if (p == 0) exit
end do
p8 = 0
call split(string='a b c', set=' ', pos=p8)
print *, p8
p = 3
call split('no delimiters', ',', p)
print *, p
p = 0
call split('', ',', p)
print *, p
p = 1
call split('x', 'x', p, .true.)
print *, p
end program split_intrinsic
