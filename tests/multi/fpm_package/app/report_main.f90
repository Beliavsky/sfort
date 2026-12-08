! The executable "report" (named in fpm.toml).
program report_main
use report_m, only: report
implicit none
call report(2.0)
end program report_main
