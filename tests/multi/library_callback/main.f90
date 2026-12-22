! The procedure the library calls, supplied by the program.
subroutine report(step, value)
    implicit none
    integer, intent(in) :: step
    real, intent(in) :: value
    print '(a, i2, a, f6.2)', 'step', step, ': placed', value
end subroutine report

program main
    implicit none
    real :: x(5)
    x = [3.0, 1.0, 4.0, 1.5, 2.0]
    call sort_report(5, x)
    print '(5f6.2)', x
end program main
