program p
use iso_c_binding, only: c_uint
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: iso_c_binding_no_entity.f90:2:26: error: module "iso_c_binding" has no entity named "c_uint"
