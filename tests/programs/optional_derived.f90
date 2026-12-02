! OPTIONAL arguments of derived type: present, absent, INTENT(OUT), and
! passed on to another procedure.
module params
    implicit none
    type :: stretch
        real :: lo = 0, hi = 1
        character(len=6) :: kind = 'linear'
    end type stretch
contains
    subroutine show(par, label)
        type(stretch), intent(in), optional :: par
        character(*), intent(in) :: label
        if (.not. present(par)) then
            print *, label, ': no parameters'
            return
        end if
        print *, label, ':', par%lo, par%hi, trim(par%kind)
    end subroutine show

    subroutine relay(par)
        type(stretch), intent(in), optional :: par
        call show(par, 'relayed')
    end subroutine relay

    subroutine defaults(par, n)
        type(stretch), intent(out), optional :: par
        integer, intent(out) :: n
        n = 0
        if (present(par)) then
            par = stretch(-1.0, 1.0, 'tanh')
            n = 1
        end if
    end subroutine defaults

    real function width(par)
        type(stretch), intent(in), optional :: par
        width = 1
        if (present(par)) width = par%hi - par%lo
    end function width
end module params

program optional_derived
    use params
    implicit none
    type(stretch) :: s
    integer :: n
    call show(label='none')
    call show(stretch(2.0, 5.0, 'log'), 'given')
    call relay()
    call relay(stretch(1.0, 3.0))
    call defaults(n=n)
    print *, n
    call defaults(s, n)
    print *, n, s%lo, s%hi, s%kind
    print *, width(), width(s)
end program optional_derived
