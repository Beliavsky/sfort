! PRIVATE components: used freely inside their module, through procedures
! outside it; a PRIVATE statement making components private by default; and
! SEQUENCE, which is accepted.
module account_mod
    implicit none
    private
    public :: account, open_account, deposit, balance, pair
    type :: account
        character(len=8) :: owner = ''
        real, private :: total = 0
        integer, private :: moves = 0
    end type account
    type :: pair
        private
        integer :: a = 1
        integer, public :: b = 2
    end type pair
contains
    function open_account(name, amount) result(acc)
        character(*), intent(in) :: name
        real, intent(in) :: amount
        type(account) :: acc
        acc = account(name, amount, 1)
    end function open_account
    subroutine deposit(acc, amount)
        type(account), intent(inout) :: acc
        real, intent(in) :: amount
        acc%total = acc%total + amount
        acc%moves = acc%moves + 1
    end subroutine deposit
    real function balance(acc)
        type(account), intent(in) :: acc
        balance = acc%total
    end function balance
end module account_mod

program private_components
    use account_mod
    implicit none
    type :: plain
        sequence
        integer :: i = 5
    end type plain
    type(account) :: a, b
    type(pair) :: p
    type(plain) :: q
    a = open_account('ann', 10.0)
    call deposit(a, 2.5)
    b = a
    call deposit(b, 1.0)
    print *, a%owner, balance(a), balance(b)
    b = account('bob')
    print *, b%owner, balance(b)
    p = pair(b=7)
    print *, p%b, q%i
end program private_components
