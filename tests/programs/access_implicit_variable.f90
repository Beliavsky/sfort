! With implicit typing, a name in a PUBLIC or PRIVATE statement that the
! module declares nowhere else is an implicitly typed variable of it.
! SFORT-OPTIONS: --implicit-typing
module access_implicit_variable_m
    public :: count, ratio
    private :: hidden
contains
    subroutine bump()
        count = count + 1
        hidden = 2
        ratio = count / 2.0
    end subroutine bump
end module access_implicit_variable_m
program access_implicit_variable
    use access_implicit_variable_m
    count = 4
    call bump()
    print *, count, ratio
end program access_implicit_variable
