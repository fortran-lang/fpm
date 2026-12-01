! Copyright (c) 2026, The Regents of the University of California
! Terms of use are as specified in src/fpm/find/LICENSE.txt
#include "language-support.F90"

submodule(indexed_package_m) indexed_package_s
  !! Implementation of indexed_package_t procedures.
  !! Adapted from berkeleylab/fpm-find; julienne replaced with fpm_strings;
  !! call_julienne_assert replaced with error stop.

  use fpm_strings, only : string_t
  implicit none

contains

  module procedure construct_from_components
    indexed_package%name_        = name
    indexed_package%description_ = description
    indexed_package%categories_  = categories
    indexed_package%tags_        = tags
    if (.not.(present(github) .or. present(gitlab) .or. present(url))) &
        error stop "indexed_package_t: at least one of github, gitlab, or url must be present"
    if (present(github)) then
      indexed_package%github_ = github
    else
      allocate(character(len=0) :: indexed_package%github_)
    end if
    if (present(gitlab)) then
      indexed_package%gitlab_ = gitlab
    else
      allocate(character(len=0) :: indexed_package%gitlab_)
    end if
    if (present(url)) then
      indexed_package%url_ = url
    else
      allocate(character(len=0) :: indexed_package%url_)
    end if
    if (present(license)) then
      indexed_package%license_ = license
    else
      allocate(character(len=0) :: indexed_package%license_)
    end if
    if (present(version)) then
      indexed_package%version_ = version
    else
      allocate(character(len=0) :: indexed_package%version_)
    end if
  end procedure

  module procedure construct_from_strings
    indexed_package = construct_from_components( &
        name        = get_key_value("- name",    lines), &
        description = get_key_value("description", lines), &
        categories  = get_key_value("categories",  lines), &
        tags        = get_key_value("tags",         lines), &
        github      = get_key_value("github",       lines), &
        gitlab      = get_key_value("gitlab",       lines), &
        url         = get_key_value("url",          lines), &
        license     = get_key_value("license",      lines), &
        version     = get_key_value("version",      lines))
  end procedure

  module procedure url
    if (len(self%url_) /= 0) then
      package_url = self%url_
    else if (len(self%github_) /= 0) then
      package_url = "https://github.com/" // self%github_
    else if (len(self%gitlab_) /= 0) then
      package_url = "https://gitlab.com/" // self%gitlab_
    else
      package_url = "(insufficient information in package_index.yml)"
    end if
  end procedure

  module procedure as_text
    text = &
        "- name : "        // self%name_        // new_line('') &
        // "description : " // self%description_ // new_line('') &
        // "categories : "  // self%categories_  // new_line('') &
        // "tags : "        // self%tags_
    if (len(self%github_) /= 0) then
      text = text // new_line('') // "url : " // self%url()
    else if (len(self%gitlab_) /= 0) then
      text = text // new_line('') // "url : " // self%url()
    else if (len(self%url_) /= 0) then
      text = text // new_line('') // "url : " // self%url_
    else
      text = text // new_line('') // "url : (insufficient information in package_index.yml)"
    end if
    if (len(self%license_) /= 0) text = text // new_line('') // "license : " // self%license_
    if (len(self%version_) /= 0) text = text // new_line('') // "version : " // self%version_
    text = text // new_line('') // new_line('')
  end procedure

  module procedure matches
    character(len=:), allocatable :: search_subject
    allocate(character(len=0) :: search_subject)
    if (search_name .or. (.not. search_url))  search_subject = search_subject // self%name_
    if (search_url  .or. (.not. search_name)) search_subject = search_subject // self%url()
    if (.not. any([search_name, search_url])) &
        search_subject = search_subject &
            // self%description_ // self%categories_ // self%tags_ &
            // self%github_ // self%gitlab_ // self%license_ // self%version_
    if (case_sensitive) then
      match = index(search_subject, search_string) /= 0
    else
      match = index(lower_case(search_subject), lower_case(search_string)) /= 0
    end if
  end procedure

  ! ---------------------------------------------------------------------------
  ! Private helpers
  ! ---------------------------------------------------------------------------

  pure function get_key_value(key, lines) result(key_value)
    !! Scan lines for the first occurrence of "key: value" and return value.
    !! Returns an empty string when the key is not found.
    ! TODO: replace with a fortran-yaml library call once an fpm-compatible
    !       YAML package is available (neither Nicholaswogan/fortran-yaml-c nor
    !       BoldingBruggeman/fortran-yaml has an fpm.toml as of 2026-12).
    character(len=*), intent(in) :: key
    type(string_t),   intent(in) :: lines(:)
    character(len=:), allocatable :: key_value
    integer :: l
    do l = 1, size(lines)
      block
        character(len=:), allocatable :: characters
        characters = lines(l)%s
        if (is_blank_or_comment(characters)) cycle
        associate(colon => index(characters, ":"))
          if (colon == 0) error stop "indexed_package_t: missing ':' in package_index.yml line"
          if (index(characters(1:colon-1), key) /= 0) then
            key_value = adjustl(characters(colon+1:))
            return
          end if
        end associate
      end block
    end do
    key_value = ""
  end function

  pure function is_blank_or_comment(line) result(blank_or_comment)
    character(len=*), intent(in) :: line
    logical :: blank_or_comment
    character(len=:), allocatable :: trimmed
    trimmed = adjustl(line)
    if (len_trim(trimmed) == 0) then
      blank_or_comment = .true.
    else
      blank_or_comment = trimmed(1:1) == "#"
    end if
  end function

  pure function lower_case(string) result(lower_case_string)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: lower_case_string
#if defined(HAVE_DO_CONCURRENT_TYPE_SPEC_SUPPORT) && defined(HAVE_LOCALITY_SPECIFIER_SUPPORT)
    do concurrent(integer :: i = 1:len(string)) default(none) shared(string, lower_case_string)
      associate(c => iachar(string(i:i)))
        lower_case_string(i:i) = merge(achar(c + (iachar('a') - iachar('A'))), string(i:i), &
            c >= iachar('A') .and. c <= iachar('Z'))
      end associate
    end do
#else
    block
      integer :: i
      do concurrent(i = 1:len(string))
        associate(c => iachar(string(i:i)))
          lower_case_string(i:i) = merge(achar(c + (iachar('a') - iachar('A'))), string(i:i), &
              c >= iachar('A') .and. c <= iachar('Z'))
        end associate
      end do
    end block
#endif
  end function

end submodule indexed_package_s
