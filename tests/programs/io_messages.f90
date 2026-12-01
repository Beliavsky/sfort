module helpers
    implicit none
    character(len=100) :: m
    integer :: ios
contains
    subroutine r(f, what)
        character(*), intent(in) :: f, what
        m = '(unchanged)'
        write (*, '(a)', advance='no') what // ': '
    end subroutine r
    subroutine show()
        print '(i0, 1x, a)', ios, trim(m)
    end subroutine show
end module helpers
program p
    use helpers
    implicit none
    character(len=10) :: s
    integer :: i
    real :: x
    logical :: l
    call r('(a)', 'list int'); read (*, *, iostat=ios, iomsg=m) i; call show()
    call r('', 'list real'); read (*, *, iostat=ios, iomsg=m) x; call show()
    call r('', 'list logical'); read (*, *, iostat=ios, iomsg=m) l; call show()
    call r('', 'list int 3rd'); read (*, *, iostat=ios, iomsg=m) i, i, i; call show()
    call r('', 'fmt int'); read (*, '(i4)', iostat=ios, iomsg=m) i; call show()
    call r('', 'fmt real'); read (*, '(f6.2)', iostat=ios, iomsg=m) x; call show()
    call r('', 'fmt logical'); read (*, '(l3)', iostat=ios, iomsg=m) l; call show()
    call r('', 'eor'); read (*, '(a)', advance='no', iostat=ios, iomsg=m) s; call show()
    call r('', 'int overflow'); read (*, *, iostat=ios, iomsg=m) i; call show()
    call r('', 'internal eof'); read (s(1:0), *, iostat=ios, iomsg=m) i; call show()
    call r('', 'internal bad'); s = 'abc'; read (s, *, iostat=ios, iomsg=m) i; call show()
    read (*, '(a)')
    call r('', 'eof list'); read (*, *, iostat=ios, iomsg=m) i; call show()
    call r('', 'after eof'); read (*, *, iostat=ios, iomsg=m) i; call show()
end program p
