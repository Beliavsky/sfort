! A module nothing uses (and that would not compile): --dep leaves it out.
module unused_m
implicit none
integer :: k = this is not Fortran
end module unused_m
