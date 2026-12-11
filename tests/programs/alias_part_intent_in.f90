! An element or section of an array passed to an INTENT(IN) dummy along
! with the whole array to an INTENT(INOUT) one: allowed, since the call
! changes another element (a queue push, as in Changepoint-Library).
module queue_mod
implicit none
contains
subroutine push(q, n, v)
integer, intent(inout) :: q(:), n
integer, intent(in) :: v
n = n + 1
q(n) = v
end subroutine push

subroutine first_is_sum(q, w)
integer, intent(inout) :: q(:)
integer, intent(in) :: w(:)
q(1) = sum(w)
end subroutine first_is_sum
end module queue_mod

program alias_part_intent_in
use queue_mod
implicit none
integer :: q(5) = 0, n = 0
call push(q, n, 7)
call push(q, n, 2*q(1))
call push(q, n, q(n))
print *, n, q
call first_is_sum(q, q(2:3))
print *, q
end program alias_part_intent_in
