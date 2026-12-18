! SFORT-OPTIONS: --no-pure
! --no-pure: no procedure is declared PURE that is not so in the source.
program no_pure
    implicit none
    real, external :: half
    print *, half(3.0)
end program no_pure

real function half(x)
    implicit none
    real, intent(in) :: x
    half = x/2
end function half
! EMIT-LACKS: pure real function
