module fpm_cmd_find
! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
  !! Implement the "fpm find" subcommand: download the fortran-lang package index
  !! and search it for packages matching the user's search term.

  use fpm_command_line,         only : fpm_find_settings
  use fpm_find_package_index,   only : package_index_t
  use fpm_find_indexed_package, only : indexed_package_t
  use fpm_error,                only : error_t, fatal_error, fpm_stop
  use fpm_downloader,           only : downloader_t
  use fpm_filesystem,           only : get_local_prefix, join_path, mkdir, read_lines, exists, delete_file
  use fpm_environment,          only : os_is_unix
  use fpm_strings,              only : string_t
  use, intrinsic :: iso_fortran_env, only : output_unit, error_unit
  implicit none
  private
  public :: cmd_find, minutes_since_epoch

  ! URL of the fortran-lang package index YAML file: the list behind
  ! https://fortran-lang.org/packages, kept in the fortran-lang/webpage repository.
  character(*), parameter :: package_index_url = &
      'https://raw.githubusercontent.com/fortran-lang/webpage/main/data/package_index.yml'

  ! A cached index younger than this is used without downloading it again.
  integer, parameter :: max_age_minutes = 24*60

contains

  subroutine cmd_find(settings)
    type(fpm_find_settings), intent(in) :: settings
    type(package_index_t) :: index
    type(indexed_package_t), allocatable :: matches(:)
    type(string_t), allocatable :: lines(:)
    character(len=:), allocatable :: cache_dir, cache_path
    integer :: i

    cache_dir  = find_cache_dir()
    call mkdir(cache_dir)
    cache_path = join_path(cache_dir, 'package_index.yml')

    call update_index(cache_path)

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

  !> Make sure cache_path holds a copy of the package index. A copy younger than
  !> max_age_minutes is used as is. An older one is refreshed; if the refresh fails,
  !> the old copy is kept and a warning is printed. Only a failed first download is fatal.
  subroutine update_index(cache_path)
    character(*), intent(in) :: cache_path
    type(downloader_t) :: downloader
    type(error_t), allocatable :: error
    type(string_t), allocatable :: lines(:)
    character(len=:), allocatable :: stamp_path, part_path
    integer :: saved, now
    logical :: have_cache

    stamp_path = cache_path//'.stamp'
    part_path  = cache_path//'.part'
    have_cache = exists(cache_path)
    now        = minutes_now()

    if (have_cache .and. read_stamp(stamp_path, saved)) then
      if (now >= saved .and. now - saved < max_age_minutes) return
    end if

    ! Download next to the cache, so that a failed or partial download never replaces it
    call downloader%get_file(package_index_url, part_path, error)
    if (.not. allocated(error)) then
      if (exists(part_path)) then
        lines = read_lines(part_path)
        if (.not. has_packages(lines)) &
          call fatal_error(error, "no packages found in '"//package_index_url//"'")
      else
        call fatal_error(error, "no file downloaded from '"//package_index_url//"'")
      end if
    end if
    call delete_file(part_path)

    if (allocated(error)) then
      if (.not. have_cache) call fpm_stop(1, '*fpm find* cannot fetch package index: '//error%message)
      write(error_unit, '(a)') '<WARN> *fpm find* cannot refresh the package index: '//error%message
      write(error_unit, '(a)') '<WARN> using the cached copy in '//cache_path//', which may be out of date'
      return
    end if

    call write_lines(cache_path, lines)
    call write_stamp(stamp_path, now)
  end subroutine

  !> True if the lines contain at least one package entry ("- name:")
  logical function has_packages(lines)
    type(string_t), intent(in) :: lines(:)
    integer :: i
    has_packages = .false.
    do i = 1, size(lines)
      if (index(adjustl(lines(i)%s), '- name:') == 1) then
        has_packages = .true.
        return
      end if
    end do
  end function

  subroutine write_lines(path, lines)
    character(*), intent(in) :: path
    type(string_t), intent(in) :: lines(:)
    integer :: unit, i
    open(newunit=unit, file=path, status='replace', action='write')
    do i = 1, size(lines)
      write(unit, '(a)') lines(i)%s
    end do
    close(unit)
  end subroutine

  !> Read the time of the last successful download; false if there is none
  logical function read_stamp(path, minutes)
    character(*), intent(in) :: path
    integer, intent(out) :: minutes
    integer :: unit, stat
    minutes = 0
    read_stamp = .false.
    if (.not. exists(path)) return
    open(newunit=unit, file=path, status='old', action='read', iostat=stat)
    if (stat /= 0) return
    read(unit, *, iostat=stat) minutes
    close(unit)
    read_stamp = stat == 0
  end function

  subroutine write_stamp(path, minutes)
    character(*), intent(in) :: path
    integer, intent(in) :: minutes
    integer :: unit
    open(newunit=unit, file=path, status='replace', action='write')
    write(unit, '(i0)') minutes
    close(unit)
  end subroutine

  integer function minutes_now()
    integer :: values(8)
    call date_and_time(values=values)
    minutes_now = minutes_since_epoch(values)
  end function

  !> UTC minutes since 1970-01-01 00:00 for a date_and_time values(8) array
  pure integer function minutes_since_epoch(values) result(minutes)
    integer, intent(in) :: values(8)
    integer :: y, m, era, yoe, doy, doe, days
    ! Days from the civil date (proleptic Gregorian calendar)
    y   = values(1)
    m   = values(2)
    if (m <= 2) y = y - 1
    era = (y - merge(399, 0, y < 0)) / 400
    yoe = y - era*400
    doy = (153*(m + merge(-3, 9, m > 2)) + 2)/5 + values(3) - 1
    doe = yoe*365 + yoe/4 - yoe/100 + doy
    days = era*146097 + doe - 719468
    ! values(4) is the local offset from UTC, in minutes
    minutes = days*24*60 + values(5)*60 + values(6) - values(4)
  end function

  function find_cache_dir() result(d)
    character(len=:), allocatable :: d
    if (os_is_unix()) then
      d = join_path(get_local_prefix(), 'share', 'fpm', 'index')
    else
      d = join_path(get_local_prefix(), 'fpm', 'index')
    end if
  end function

end module fpm_cmd_find
