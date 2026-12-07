! SELECT RANK (F2018): CHARACTER assumed-rank dummies, a named construct,
! INTENT(OUT) sections and array elements (copied back), OPTIONAL with
! PRESENT, RANK (*), and a function.
module m2
implicit none
contains
subroutine words(c)
   character(len=*), intent(in) :: c(..)
   select rank (c)
   rank (0)
      print *, 'one word [', c, ']', len(c)
   rank (1)
      print *, 'words', size(c), len(c), '[', c(size(c)), ']'
   end select
end subroutine
subroutine fill(x, v)
   integer, intent(out) :: x(..)
   integer, intent(in) :: v
   sel: select rank (x)
   rank (1) sel
      x = v
   rank (2) sel
      x = v * 10
   rank default sel
      print *, 'not filled', rank(x)
   end select sel
end subroutine
subroutine bump(x)
   integer, intent(inout) :: x(..)
   select rank (x)
   rank (0)
      x = x + 100
   end select
end subroutine
real function total(x) result(t)
   real, intent(in), optional :: x(..)
   t = -1
   if (.not. present(x)) return
   select rank (x)
   rank (0)
      t = x
   rank (1)
      t = sum(x)
   rank (*)
      t = -2
   end select
end function
end module m2
program select_rank
use m2
implicit none
character(len=4) :: names(3) = ['ann ', 'bob ', 'cy  ']
integer :: k(6), g(2, 3)
real :: r(4) = [1, 2, 3, 4]
call words('hello')
call words(names)
call words(names(2:3))
k = 0
call fill(k(2:6:2), 5)
print *, k
call fill(g, 1)
print *, g
call fill(k(1), 9)
call bump(k(4))
print *, k
print *, total(), total(2.5), total(r), total(r(2:3))
end program select_rank
