! SFORT-OPTIONS: --procedure-interfaces=functions --keep-unused
! A dummy procedure called with CHARACTER arguments of a constant length
! (an element of a CHARACTER array, a literal) gets an abstract interface
! with dummies of that length, character(len=1) here, instead of EXTERNAL,
! as Burkardt's sequence alignment codes need (ss_score(a(i), b(j))). total
! is called by nothing here, as in a library whose users are elsewhere, so
! its interface comes from how it calls f.
function score(c1, c2)
    implicit none
    character, intent(in) :: c1, c2
    real :: score
    score = merge(1.0, -1.0, c1 == c2)
end function score

function total(n, a, b, f)
    implicit none
    integer, intent(in) :: n
    character, intent(in) :: a(n), b(n)
    real, external :: f
    real :: total
    integer :: i
    total = f('x', 'x')
    do i = 1, n
        total = total + f(a(i), b(i))
    end do
end function total

program proc_iface_char
    implicit none
    real, external :: score
    print *, score('A', 'A'), score('A', 'G')
end program proc_iface_char
! EMIT-CONTAINS: procedure(real_fn_char1_char1) :: f
! EMIT-CONTAINS: character(len=1), intent(in) :: a1
! EMIT-LACKS: external :: f
