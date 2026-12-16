module fpm_find_indexed_package
! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
  !! Abstraction for a single package entry from the fortran-lang package_index.yml file.
  !! Adapted from berkeleylab/fpm-find; julienne dependency replaced with fpm_strings.

  use fpm_strings, only : string_t
  implicit none
  private
  public :: indexed_package_t

  type :: indexed_package_t
    !! Encapsulate package-specific information from the fortran-lang package_index.yml file
    private
    character(len=:), allocatable :: name_, description_, categories_, tags_
    character(len=:), allocatable :: github_, gitlab_, url_   ! optional (zero length if absent)
    character(len=:), allocatable :: license_, version_       ! optional (zero length if absent)
  contains
    procedure :: url
    procedure :: as_text
    procedure :: matches
  end type

  interface indexed_package_t
    pure module function construct_from_strings(lines) result(indexed_package)
      !! Construct new indexed_package_t object from file lines as an array of string_t
      implicit none
      type(string_t), intent(in) :: lines(:)
      type(indexed_package_t) indexed_package
    end function

    pure module function construct_from_components( &
        name, description, categories, tags, license, version, github, gitlab, url) result(indexed_package)
      !! Construct new indexed_package_t object from components
      implicit none
      character(len=*), intent(in) :: name, description, categories, tags
      character(len=*), intent(in), optional :: github, gitlab, url
      character(len=*), intent(in), optional :: license, version
      type(indexed_package_t) indexed_package
    end function
  end interface

  interface
    pure module function url(self) result(package_url)
      !! Result is self's Uniform Resource Locator (URL)
      implicit none
      class(indexed_package_t), intent(in) :: self
      character(len=:), allocatable :: package_url
    end function

    pure module function as_text(self) result(text)
      !! Result is a new-line-separated text rendering of self's entries
      implicit none
      class(indexed_package_t), intent(in) :: self
      character(len=:), allocatable :: text
    end function

    pure module function matches(self, search_string, search_name, search_url, case_sensitive) result(match)
      !! True if any of the package's searchable entries contain search_string as a substring.
      !! search_name/search_url restrict the search; when both are false, all fields are searched.
      implicit none
      class(indexed_package_t), intent(in) :: self
      character(len=*), intent(in) :: search_string
      logical, intent(in) :: search_name, search_url, case_sensitive
      logical match
    end function
  end interface

end module fpm_find_indexed_package
