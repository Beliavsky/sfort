! SFORT-OPTIONS: --keep-rule-comments
! --keep-rule-comments: comment lines with no letter or digit are kept
! (backend_rule_comments shows the default).
!------------------------
program backend_keep_rule_comments
  implicit none
  !****
  print *, 1
end program backend_keep_rule_comments
! EMIT-CONTAINS: !****
