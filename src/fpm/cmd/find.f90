module fpm_cmd_find
! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
  !! Implement the "fpm find" subcommand: download the fortran-lang package index
  !! and search it for packages matching the user's search term.

  use fpm_command_line,         only : fpm_find_settings
  use fpm_find_package_index,   only : package_index_t
  use fpm_find_indexed_package, only : indexed_package_t
  use fpm_error,                only : error_t, fpm_stop
  use fpm_downloader,           only : downloader_t
  use fpm_filesystem,           only : get_local_prefix, join_path, mkdir, read_lines
  use fpm_environment,          only : os_is_unix
  use fpm_strings,              only : string_t
  use, intrinsic :: iso_fortran_env, only : output_unit
  implicit none
  private
  public :: cmd_find

  ! URL of the fortran-lang package index YAML file: the list behind
  ! https://fortran-lang.org/packages, kept in the fortran-lang/webpage repository.
  character(*), parameter :: package_index_url = &
      'https://raw.githubusercontent.com/fortran-lang/webpage/main/data/package_index.yml'

contains

  subroutine cmd_find(settings)
    type(fpm_find_settings), intent(in) :: settings
    type(package_index_t) :: index
    type(indexed_package_t), allocatable :: matches(:)
    type(error_t), allocatable :: error
    type(downloader_t) :: downloader
    type(string_t), allocatable :: lines(:)
    character(len=:), allocatable :: cache_dir, cache_path
    integer :: i

    cache_dir  = find_cache_dir()
    call mkdir(cache_dir)
    cache_path = join_path(cache_dir, 'package_index.yml')

    call downloader%get_file(package_index_url, cache_path, error)
    if (allocated(error)) call fpm_stop(1, '*fpm find* cannot fetch package index: '//error%message)

    lines   = read_lines(cache_path)
    index   = package_index_t(lines)
    matches = index%find(settings%search_term, &
                         search_name=settings%search_name, &
                         search_url=settings%search_url,   &
                         case_sensitive=settings%case_sensitive)

    if (size(matches) == 0) then
      write(output_unit, '(a)') 'No packages match "'//settings%search_term//'"'
      return
    end if
    do i = 1, size(matches)
      write(output_unit, '(a)') matches(i)%as_text()
    end do
  end subroutine

  function find_cache_dir() result(d)
    character(len=:), allocatable :: d
    if (os_is_unix()) then
      d = join_path(get_local_prefix(), 'share', 'fpm', 'index')
    else
      d = join_path(get_local_prefix(), 'fpm', 'index')
    end if
  end function

end module fpm_cmd_find
