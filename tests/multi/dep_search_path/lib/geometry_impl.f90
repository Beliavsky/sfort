! A submodule: --dep reads it after its module, though nothing USEs it.
submodule (geometry) geometry_impl
implicit none
contains
module procedure area
   area = 3.0 * r * r
end procedure area
end submodule geometry_impl
