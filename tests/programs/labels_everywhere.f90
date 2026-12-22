! A label may be on any statement (F2018 6.2.5): on MODULE, CONTAINS, END
! MODULE, a type definition's statements, interface bodies and external
! procedures too, though only executable statements can be branched to.
1 module labels_everywhere_m
2    implicit none
3    type point
4        integer :: x = 1
5    end type point
6    interface
7        subroutine show(p)
8            import :: point
9            type(point), intent(in) :: p
10       end subroutine show
11   end interface
12 contains
13   integer function twice(n)
14       integer, intent(in) :: n
15       twice = 2*n
16   end function twice
17 end module labels_everywhere_m

18 program labels_everywhere
19   use labels_everywhere_m
20   implicit none
21   type(point) :: p
22   p%x = twice(p%x)
23   call show(p)
24   go to 26
25   print *, 'skipped'
26 end program labels_everywhere

27 subroutine show(p)
28   use labels_everywhere_m, only: point
29   implicit none
30   type(point), intent(in) :: p
31   print *, p%x
32 end subroutine show
