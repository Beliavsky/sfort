! A FORALL assignment evaluates its value for every index value before it
! assigns any (F2018 10.2.4.2.3), so s(3)%a gets the old s(2)%a plus 1000:
! 1002 1020 1200. gfortran 17 and ifx 2025 assign in turn, as a DO loop
! would, giving 2001 2010 2100 (the new s(2)%a plus 1000); with plain arrays
! instead of components they are right.
program gfortran_ifx_forall_component_overlap
    implicit none
    type t
        integer :: a(3)
    end type
    type(t) :: s(3)
    integer :: i
    do i = 1, 3
        s(i)%a = [i, 10*i, 100*i]
    end do
    forall (i = 2:3)
        s(i)%a = s(i - 1)%a + 1000
    end forall
    print '(9i6)', s(1)%a, s(2)%a, s(3)%a
end program gfortran_ifx_forall_component_overlap
