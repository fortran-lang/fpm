module fpm_find_package_index
! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
  !! Abstraction for the fortran-lang package_index.yml as a searchable list.
  !! Adapted from berkeleylab/fpm-find; extends(file_t) removed (julienne type);
  !! constructor now takes string_t lines so file I/O stays in the caller (cmd_find).

  use fpm_strings,       only : string_t
  use fpm_find_indexed_package, only : indexed_package_t
  implicit none
  private
  public :: package_index_t

  type :: package_index_t
    !! Encapsulate the package list from the fortran-lang package_index.yml file
    private
    type(indexed_package_t), allocatable :: packages_(:)
  contains
    procedure :: find
  end type

  interface package_index_t
    pure module function new_index_from_strings(lines) result(package_index)
      !! Construct package_index_t from an array of string_t lines
      !! (the parsed lines of a package_index.yml file, as returned by read_lines)
      implicit none
      type(string_t), intent(in) :: lines(:)
      type(package_index_t) package_index
    end function
  end interface

  interface
    pure module function find(self, search_string, search_name, search_url, &
                              case_sensitive) result(package_list)
      !! Return all packages whose entries contain search_string as a substring.
      !! search_name/search_url restrict the search fields; when both are false all fields are searched.
      implicit none
      class(package_index_t), intent(in) :: self
      character(len=*), intent(in) :: search_string
      logical, intent(in) :: search_name, search_url, case_sensitive
      type(indexed_package_t), allocatable :: package_list(:)
    end function
  end interface

end module fpm_find_package_index
