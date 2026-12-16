! What the Fortran backend writes, for a reader: long lines broken after a
! comma, one-line logical IFs (with a trailing comment kept, and the block form
! when the statement needs more than one line), WRITE kept as WRITE, labels
! written only where something branches to them, a format with quotes in
! another delimiter. (Implicit declarations grouped: f77_implicit. GO TOs
! kept here, by --keep-goto; restructured: backend_goto.)
program backend_readable
implicit none
integer :: i, total, first_value_of_interest, second_value_of_interest, third_value_of_interest
first_value_of_interest = 1
second_value_of_interest = 22
third_value_of_interest = 333
total = 0
do 10 i = 1, 5
    if (mod(i, 2) == 0) total = total + i   ! even ones
    if (i == 4) cycle
    total = total + 1
10 continue
if (total > 100) go to 20
write (*, '(a, i0)') 'total = ', total
write (*, "('it''s ', i0)") total
print *, 'the values of interest are', first_value_of_interest, second_value_of_interest, third_value_of_interest
20 continue
end program backend_readable
! EMIT-CONTAINS: if (mod(i, 2) == 0) total = total + i  ! even ones
! EMIT-CONTAINS: if (i == 4) cycle
! EMIT-CONTAINS: write (*, '(a, i0)') 'total = ', total
! EMIT-CONTAINS: write (*, "('it''s ', i0)") total
! EMIT-CONTAINS: if (total > 100) go to 20
! EMIT-CONTAINS: 20 continue
! EMIT-CONTAINS: print *, 'the values of interest are', first_value_of_interest, second_value_of_interest, &
! EMIT-CONTAINS: third_value_of_interest
! EMIT-LACKS: 10 continue
! EMIT-LACKS: end if
! SFORT-OPTIONS: --keep-goto
