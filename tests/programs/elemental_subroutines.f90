module em
    implicit none
contains
    elemental subroutine clip(x, lo, hi)
        real, intent(inout) :: x
        real, intent(in) :: lo, hi
        x = max(lo, min(hi, x))
    end subroutine clip
    elemental subroutine split(x, ip, fp)
        real, intent(in) :: x
        integer, intent(out) :: ip
        real, intent(out) :: fp
        ip = int(x)
        fp = x - ip
    end subroutine split
end module em
program e
    use em
    implicit none
    real :: a(5) = [-2.0, 0.5, 1.5, 3.0, 9.0], f(0:4), s
    integer :: n(10:14)
    call clip(a, 0.0, 2.0)
    print *, a
    call split(a, n, f)
    print *, n, f
    call split(fp=f, ip=n, x=a * 2)
    s = 7.25
    call clip(s, hi=5.0, lo=1.0)
    print *, s
end program e
