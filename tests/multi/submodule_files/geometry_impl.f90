submodule (geometry) geometry_impl
   implicit none
contains
   module procedure hyp
      c = sqrt(a*a + b*b)
   end procedure hyp
end submodule geometry_impl
