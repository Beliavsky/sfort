! -Wunused-private: PRIVATE module entities nothing in the module uses
! (gfortran's -Wall reports only the variables): dead code, or a missing
! PUBLIC. PRIVATE by an attribute, a PRIVATE statement naming it, or the
! module's default; a PRIVATE statement is no use, nor a procedure's own
! name inside it (its result, a recursive call). Used: by a public
! procedure, a generic interface, a type-bound procedure, a declaration.
module tools
    implicit none
    private
    public :: get, gen, box
    integer :: priv_unused = 1
    integer :: priv_used = 2
    integer, parameter :: unused_const = 3, used_const = 4
    type :: hidden_unused
        integer :: v
    end type hidden_unused
    type :: hidden_used
        integer :: v = used_const
    end type hidden_used
    type :: box
        type(hidden_used) :: h
    contains
        procedure :: show
    end type box
    interface gen
        module procedure gen_one
    end interface gen
    interface unused_gen
        module procedure gen_one
    end interface unused_gen
    integer :: in_list
    namelist /unused_nml/ in_list
contains
    integer function get()
        get = priv_used + count_down(3)
    end function get
    recursive integer function count_down(n) result(r)
        integer, intent(in) :: n
        r = 0
        if (n > 0) r = count_down(n - 1)
    end function count_down
    recursive integer function never_called(n) result(r)
        integer, intent(in) :: n
        r = n
        if (n > 0) r = never_called(n - 1)
    end function never_called
    integer function gen_one(x)
        integer, intent(in) :: x
        gen_one = x
    end function gen_one
    subroutine show(self)
        class(box), intent(in) :: self
        print *, self%h%v
    end subroutine show
end module tools

program warn_unused_private
    use tools
    implicit none
    print *, get(), gen(1)
end program warn_unused_private
! SFORT-OPTIONS: -Wunused-private
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_private.f90:11:16: warning: unused PRIVATE variable "priv_unused" [-Wunused-private]
! (Then:)
! warn_unused_private.f90:13:27: warning: unused PRIVATE named constant "unused_const" [-Wunused-private]
! warn_unused_private.f90:14:5: warning: unused PRIVATE type "hidden_unused" [-Wunused-private]
! warn_unused_private.f90:28:5: warning: unused PRIVATE generic interface "unused_gen" [-Wunused-private]
! warn_unused_private.f90:32:15: warning: unused PRIVATE namelist "unused_nml" [-Wunused-private]
! warn_unused_private.f90:42:5: warning: unused PRIVATE procedure "never_called" [-Wunused-private]
