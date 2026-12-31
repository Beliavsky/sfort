program main
    implicit none
    real :: a, b
    character(len=12) :: s
    a = 1.0
    b = 2.0
    call copy_one('x', a, b)
    print '(2f6.2)', a, b
    ! (A constant for y, which copy_one does not change for 'x': passed
    ! in a temporary, as y is INTENT(INOUT).)
    call copy_one('x', a, 3.0)
    print '(2f6.2)', a, b
    b = 5.0
    call copy_one('y', a, b)
    print '(2f6.2)', a, b
    s = 'old text'
    call stamp(42, s)
    print '(3a)', '[', s, ']'
end program main
