module config
    implicit none
    integer :: verbosity = 1
    real(8) :: tolerance = 1.0d-6
    character(len=10) :: label = 'default'
    integer, protected :: ncalls = 0
    real(8), allocatable :: history(:)
    integer :: table(3) = [10, 20, 30]
    type :: settings_t
        integer :: level = 2
        logical :: debug = .false.
    end type settings_t
    type(settings_t) :: settings
contains
    subroutine record(x)
        real(8), intent(in) :: x
        ncalls = ncalls + 1
        if (.not. allocated(history)) then
            history = [x]
        else
            history = [history, x]
        end if
    end subroutine record

    pure real(8) function scaled(x)
        real(8), intent(in) :: x
        scaled = x * verbosity + table(2)
    end function scaled

    integer function counter()
        integer :: n = 0
        n = n + 1
        counter = n
    end function counter

    subroutine bump()
        integer, save :: times
        logical, save :: first = .true.
        if (first) then
            times = 0
            first = .false.
        end if
        times = times + 1
        print '(a, i0)', 'bump ', times
    end subroutine bump
end module config

module report
    use config, only: ncalls, lab => label, settings
    implicit none
contains
    subroutine show()
        print *, 'calls:', ncalls, ' label: ', trim(lab), settings%level, settings%debug
    end subroutine show
end module report

program use_state
    use config
    use report
    implicit none
    integer :: i
    print *, verbosity, tolerance, label, ncalls, table
    verbosity = 3
    label = 'changed'
    call record(1.5d0)
    call record(2.5d0)
    call record(-1d0)
    print *, size(history), history, ncalls
    print *, scaled(2d0)
    call show()
    settings%debug = .true.
    settings%level = 5
    call show()
    print *, (counter(), i = 1, 3), counter()
    call bump()
    call bump()
    call bump()
    table(1) = sum(table)
    print *, table
end program use_state
