! --dep -I lib: modules in this directory come first (config), then those in
! lib (geometry, with its submodule).
program main
use geometry
use config
implicit none
print *, area(2.0), where
end program main
