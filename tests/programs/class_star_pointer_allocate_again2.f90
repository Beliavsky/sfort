! ALLOCATE of an associated CLASS(*) POINTER keeps the old target for
! another pointer to it.
program class_star_pointer_allocate_again2
implicit none
class(*), pointer :: p, q
class(*), allocatable :: k
allocate (p, source=21)
q => p
allocate (p, source=7)
allocate (k, source=5)
select type (q)
type is (integer); print *, q
end select
select type (p)
type is (integer); print *, p
end select
end program class_star_pointer_allocate_again2
