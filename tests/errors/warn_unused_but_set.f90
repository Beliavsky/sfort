! -Wunused-but-set-variable: a local variable only set, by assignment (to
! the whole, an element, a substring or a component), ALLOCATE or READ, its
! value never used. Not one also used: as an actual argument, a DO variable,
! on the right of its own assignment, through a pointer (TARGET), by an
! internal procedure, as IOSTAT= or IOMSG=.
subroutine s(n, out)
    implicit none
    integer, intent(in) :: n
    integer, intent(out) :: out
    integer :: a, b(3), c, d, e, f, g, h, i, by_host, ios
    real, target :: tgt
    real, pointer :: ptr
    character(10) :: str
    character(80) :: msg
    type :: pt
        integer :: x
    end type pt
    type(pt) :: p
    integer, allocatable :: q(:)
    a = 1
    b(2) = n
    c = 1
    out = c
    do d = 1, 3
    end do
    read (*, *, iostat=ios, iomsg=msg) e
    call random_seed(size=f)
    g = 1
    g = g + 1
    p%x = 1
    allocate (q(3))
    h = 1
    if (n > 0) h = 2
    str(1:2) = 'ab'
    ptr => tgt
    tgt = 2
    print *, ptr, ios, msg
    by_host = 4
    call show()
contains
    subroutine show()
        print *, by_host
    end subroutine show
end subroutine s

program warn_unused_but_set
    implicit none
end program warn_unused_but_set
! SFORT-OPTIONS: -Wunused-but-set-variable --check
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_unused_but_set.f90:20:5: warning: variable "a" is set but never used [-Wunused-but-set-variable]
! (Then:)
! warn_unused_but_set.f90:21:5: warning: variable "b" is set but never used [-Wunused-but-set-variable]
! warn_unused_but_set.f90:26:40: warning: variable "e" is read but never used [-Wunused-but-set-variable]
! warn_unused_but_set.f90:30:5: warning: variable "p" is set but never used [-Wunused-but-set-variable]
! warn_unused_but_set.f90:31:15: warning: variable "q" is allocated but never used [-Wunused-but-set-variable]
! warn_unused_but_set.f90:33:16: warning: variable "h" is set but never used [-Wunused-but-set-variable]
! warn_unused_but_set.f90:34:5: warning: variable "str" is set but never used [-Wunused-but-set-variable]
