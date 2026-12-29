#include "options.h"

! The module in the inactive branch does not exist: fpm has to find ENABLED in config/options.h
program main
#ifndef ENABLED
  use absent_module
#endif
  implicit none

  print *, "The macro from options.h is defined"
end program main
