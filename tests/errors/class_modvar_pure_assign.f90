module m
    implicit none
    type :: t
        integer :: n = 0
    end type t
    class(t), allocatable :: g
contains
    pure subroutine set(k)
        integer, intent(in) :: k
        g%n = k
    end subroutine set
end module m
program p
    use m
    implicit none
    allocate (g)
    call set(3)
    print *, g%n
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: class_modvar_pure_assign.f90:10:9: error: pure subroutine "set" cannot change the module variable "g"
