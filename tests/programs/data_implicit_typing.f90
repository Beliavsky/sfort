! SFORT-OPTIONS: --implicit-typing
! DATA for variables typed implicitly: one with no declaration at all, and
! an array declared only by DIMENSION, in a procedure. DATA makes each SAVEd,
! so the values it changes last from call to call. The backend gives them
! declarations: initialized, or named constants for those never changed.
subroutine tally(k)
    dimension v(4), w(3)
    data v / 1.0, 2.0, 2*3.0 /, w / 3*0.5 /
    data kount / 0 /, limit / 3 /
    kount = kount + k
    w(k) = w(k) + 1.0
    print *, kount, limit, v, w
end subroutine tally

program data_implicit_typing
    data total / 2.5 /
    call tally(1)
    call tally(2)
    call tally(3)
    print *, total
end program data_implicit_typing
! EMIT-CONTAINS: real, parameter :: v(4) = [1.0, 2.0, 3.0, 3.0]
! EMIT-CONTAINS: real, save :: w(3) = 0.5
! EMIT-CONTAINS: integer, save :: kount = 0
! EMIT-CONTAINS: integer, parameter :: limit = 3
! EMIT-CONTAINS: real, parameter :: total = 2.5
! EMIT-LACKS: data v
! EMIT-LACKS: data kount
