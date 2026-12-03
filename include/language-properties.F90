! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
! Portability macros for fpm source files that use the C preprocessor.
! #include this file at the top of any .F90 source that needs HAVE_* guards.
! Keep all compiler-id checks here; never scatter #ifdef __GFORTRAN__ in src/.

#ifndef FPM_LANGUAGE_PROPERTIES_F90
#define FPM_LANGUAGE_PROPERTIES_F90

! F2023 do concurrent type specifier and locality specifiers.
! Supported by: gfortran 16+, ifx (all recent), nagfor 7.2+.
! Not yet supported by: flang-new < 21, gfortran <= 15.
#if defined(__GFORTRAN__) && __GNUC__ >= 16
# define HAVE_DO_CONCURRENT_TYPE_SPEC_SUPPORT 1
# define HAVE_LOCALITY_SPECIFIER_SUPPORT 1
#elif defined(__INTEL_COMPILER) || defined(__INTEL_LLVM_COMPILER)
# define HAVE_DO_CONCURRENT_TYPE_SPEC_SUPPORT 1
# define HAVE_LOCALITY_SPECIFIER_SUPPORT 1
#elif defined(NAGFOR)
# define HAVE_DO_CONCURRENT_TYPE_SPEC_SUPPORT 1
# define HAVE_LOCALITY_SPECIFIER_SUPPORT 1
#endif /* compiler type-spec check */

#endif /* FPM_LANGUAGE_PROPERTIES_F90 */
