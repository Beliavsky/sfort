program main
    implicit none
    integer, parameter :: three = 3
    integer :: clip
    real :: w(3)
    external show, fill_all, fill_some
    call apply(three, 2.0)
    call save_value('views.tmp', 1.0)
    call each(2, show)
    print '(i0)', clip(three)
    w = 0.0
    call run(3, w, fill_all)
    print '(3f5.1)', w
    call run(3, w, fill_some)
    print '(3f5.1)', w
end program main

subroutine report(n, x)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: x
    print '(i0, f5.1)', n, x
end subroutine report

subroutine show(i)
    implicit none
    integer, intent(in) :: i
    print '(a, i0)', 'show ', i
end subroutine show
