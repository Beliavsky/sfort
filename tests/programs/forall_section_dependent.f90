! FORALL assignments to sections that read elements other index values
! assign: every right side is evaluated before any element is assigned.
program forall_section_dependent
    implicit none
    integer :: k(5, 3), n, m(4, 2, 3)
    real :: r(6)
    k = 0
    k(1, :) = [1, 2, 3]
    forall (n = 1:4)
        k(n + 1, :) = k(n, :) + 1
    end forall
    print '(5i4)', k
    forall (n = 1:2) k(:, n + 1) = 10*k(:, n)
    print '(5i4)', k
    m = reshape([(n, n = 1, 24)], [4, 2, 3])
    forall (n = 1:2) m(:, :, n + 1) = m(:, :, n) + 100
    print '(8i5)', m
    r = [(real(n), n = 1, 6)]
    forall (n = 1:5:2) r(n:n + 1) = r(7 - n:6 - n:-1)
    print '(6f5.1)', r
    forall (n = 2:3) k(n, 2:3) = n
    print '(5i4)', k
    ! (A component of a derived-type array, held as an array of its own.)
    block
        type pt
            integer :: x, y
        end type pt
        type(pt) :: q(4)
        q = [(pt(n, 10*n), n = 1, 4)]
        forall (n = 1:3) q(n + 1)%x = q(n)%x + q(n)%y
        print '(8i4)', q
    end block
end program forall_section_dependent
