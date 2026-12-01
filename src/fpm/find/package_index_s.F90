! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
#include "language-support.F90"

submodule(package_index_m) package_index_s
  !! Implementation of package_index_t procedures.
  !! Adapted from berkeleylab/fpm-find; extract_packages uses the same hand-rolled
  !! block-YAML splitter from the original (splitting on "- name:" delimiters).
  !! TODO: replace extract_packages body with fortran-yaml API calls once an
  !!       fpm-compatible YAML library is available.

  use fpm_strings, only : string_t
  implicit none

contains

  module procedure new_index_from_strings
    package_index%packages_ = extract_packages(lines)
  end procedure

  module procedure find
    integer :: p
    allocate(package_list(0))
    do p = 1, size(self%packages_)
      if (self%packages_(p)%matches(search_string, search_name, search_url, case_sensitive)) &
          package_list = [package_list, self%packages_(p)]
    end do
  end procedure

  ! ---------------------------------------------------------------------------
  ! Private helpers
  ! ---------------------------------------------------------------------------

  pure function extract_packages(lines) result(indexed_packages)
    type(string_t), intent(in) :: lines(:)
    type(indexed_package_t), allocatable :: indexed_packages(:)
    integer, allocatable :: delimiters(:)
    associate(d => [name_key_line_numbers(lines), size(lines)+1])
      allocate(indexed_packages(size(d)-1))
#if defined(HAVE_DO_CONCURRENT_TYPE_SPEC_SUPPORT) && defined(HAVE_LOCALITY_SPECIFIER_SUPPORT)
      do concurrent(integer :: p = 1:size(indexed_packages)) default(none) shared(indexed_packages, lines, d)
        indexed_packages(p) = indexed_package_t(lines(d(p):d(p+1)-1))
      end do
#else
      block
        integer :: p
        do concurrent(p = 1:size(indexed_packages))
          indexed_packages(p) = indexed_package_t(lines(d(p):d(p+1)-1))
        end do
      end block
#endif
    end associate
  end function

  pure function name_key_line_numbers(lines) result(line_numbers)
    !! Return the 1-based indices of lines that begin a new package entry ("- name:").
    type(string_t), intent(in) :: lines(:)
    integer, allocatable :: line_numbers(:), tmp(:)
    integer :: name_keys, l
    name_keys = 0
    allocate(line_numbers(0))
    do l = 1, size(lines)
      if (is_dash_name_colon(lines(l)%s)) then
        name_keys = name_keys + 1
        if (name_keys > size(line_numbers)) then
          call move_alloc(line_numbers, tmp)
          allocate(line_numbers(2*name_keys))
          line_numbers(1:size(tmp)) = tmp
          deallocate(tmp)
        end if
        line_numbers(name_keys) = l
      end if
    end do
    line_numbers = line_numbers(1:name_keys)
  end function

  pure function is_dash_name_colon(line) result(match)
    !! True when line begins a new package entry: leading "- name :" (after whitespace).
    character(len=*), intent(in) :: line
    logical :: match
    character(len=:), allocatable :: rest
    rest = adjustl(line)
    if (len(rest) < 2) then; match = .false.; return; end if
    match = rest(1:2) == "- "
    if (.not. match) return
    rest = adjustl(rest(len("- ")+1:))
    match = rest(1:4) == "name"
    if (.not. match) return
    rest = adjustl(rest(len("name")+1:))
    match = len(rest) >= 1 .and. rest(1:1) == ":"
  end function

end submodule package_index_s
