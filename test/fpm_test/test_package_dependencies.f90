!> Define tests for the `fpm_dependency` module
module test_package_dependencies
  use fpm_filesystem, only: get_temp_filename
  use testsuite, only: new_unittest, unittest_t, error_t, test_failed
  use fpm_filesystem, only: is_dir, join_path, filewrite, mkdir, os_delete_dir, &
      exists, unix_path, delete_file
  use fpm_git, only: git_revision
  use fpm_environment, only: os_is_unix, get_env, set_env
  use fpm_os, only: get_current_directory, get_absolute_path, change_directory
  use fpm_command_line, only: fpm_update_settings
  use fpm_cmd_update, only: cmd_update
  use fpm_dependency
  use fpm_manifest_dependency
  use fpm_manifest_metapackages, only: metapackage_config_t
  use fpm_manifest_preprocess, only: new_preprocessors
  use fpm_manifest, only: package_config_t, get_package_data
  use tomlf, only: toml_table, new_table
  use fpm_toml, only: toml_key, add_table, set_value, get_value
  use fpm_settings, only: fpm_global_settings, get_registry_settings, get_global_settings
  use fpm_downloader, only: downloader_t
  use fpm_versioning, only: version_t
  use fpm_strings, only: string_t
  use, intrinsic :: iso_fortran_env, only: output_unit
  use jonquil, only: json_object, json_value, json_loads, cast_to_object

  implicit none
  private

  public :: collect_package_dependencies

  character(*), parameter :: tmp_folder = 'tmp'
  character(*), parameter :: config_file_name = 'config.toml'

  type, extends(dependency_tree_t) :: mock_dependency_tree_t
  contains
    procedure, private :: resolve_dependency => resolve_dependency_once
  end type mock_dependency_tree_t

  type, extends(downloader_t) :: mock_downloader_t
  contains
    procedure, nopass :: get_pkg_data, get_file, unpack => unpack_mock_package
  end type mock_downloader_t

contains

  !> Collect all exported unit tests
  subroutine collect_package_dependencies(testsuite)

    !> Collection of tests
    type(unittest_t), allocatable, intent(out) :: testsuite(:)

    testsuite = [ &
        & new_unittest("cache-load-dump", test_cache_load_dump), &
        & new_unittest("cache-dump-load", test_cache_dump_load), &
        & new_unittest("cache-preserves-features", test_cache_preserves_features), &
        & new_unittest("cache-preserves-preprocess", test_cache_preserves_preprocess), &
        & new_unittest("features-change-detection", test_features_change_detection), &
        & new_unittest("path-change-detection", test_path_change_detection), &
        & new_unittest("status-after-load", test_status), &
        & new_unittest("add-dependencies", test_add_dependencies), &
        & new_unittest("absolute-path-dependency", test_absolute_path_dependency), &
        & new_unittest("update-dependencies", test_update_dependencies), &
        & new_unittest("update-without-cache", test_update_without_cache), &
        & new_unittest("fetch-only-test-project", &
                       test_fetch_only_test_project), &
        & new_unittest("metapackage-override", test_metapackage_override), &
        & new_unittest("do-not-update-dependencies", test_non_updated_dependencies), &
        & new_unittest("registry-dir-not-found", registry_dir_not_found, should_fail=.true.), &
        & new_unittest("no-versions-in-registry", no_versions_in_registry, should_fail=.true.), &
  & new_unittest("local-registry-specified-version-not-found", local_registry_specified_version_not_found, should_fail=.true.), &
        & new_unittest("local-registry-specified-no-manifest", local_registry_specified_no_manifest, should_fail=.true.), &
        & new_unittest("local-registry-specified-has-manifest", local_registry_specified_has_manifest), &
        & new_unittest("local-registry-specified-not-a-dir", local_registry_specified_not_a_dir, should_fail=.true.), &
        & new_unittest("local-registry-unspecified-no-versions", local_registry_unspecified_no_versions, should_fail=.true.), &
        & new_unittest("local-registry-unspecified-no-manifest", local_registry_unspecified_no_manifest, should_fail=.true.), &
        & new_unittest("local-registry-unspecified-has-manifest", local_registry_unspecified_has_manifest), &
        & new_unittest("cache-specified-version-found", cache_specified_version_found), &
        & new_unittest("specified-version-not-found-in-cache", registry_specified_version_not_found_in_cache), &
        & new_unittest("registry-specified-version-not-exists", registry_specified_version_not_exists, should_fail=.true.), &
        & new_unittest("registry-specified-version-other-versions-exist", registry_specified_version_other_versions_exist), &
        & new_unittest("registry-unspecified-version", registry_unspecified_version), &
        & new_unittest("registry-unspecified-version_exists_in_cache", registry_unspecified_version_exists_in_cache), &
        & new_unittest("pkg-data-no-code", pkg_data_no_code, should_fail=.true.), &
        & new_unittest("pkg-data-corrupt-code", pkg_data_corrupt_code, should_fail=.true.), &
        & new_unittest("pkg-data-missing-error-message", pkg_data_missing_error_msg, should_fail=.true.), &
        & new_unittest("pkg-data-error-reading-message", pkg_data_error_reading_msg, should_fail=.true.), &
        & new_unittest("pkg-data-error-has-message", pkg_data_error_has_msg, should_fail=.true.), &
        & new_unittest("pkg-data-error-no-data", pkg_data_no_data, should_fail=.true.), &
        & new_unittest("pkg-data-error-reading-data", pkg_data_error_reading_data, should_fail=.true.), &
        & new_unittest("pkg-data-requested-version-wrong-key", pkg_data_requested_version_wrong_key, should_fail=.true.), &
        & new_unittest("pkg-data-no-version-requested-wrong-key", pkg_data_no_version_requested_wrong_key, should_fail=.true.), &
        & new_unittest("pkg-data-error-reading-latest-version", pkg_data_error_reading_latest_version, should_fail=.true.), &
        & new_unittest("pkg-data-no-download-url", pkg_data_no_download_url, should_fail=.true.), &
        & new_unittest("pkg-data-error-reading-donwload-url", pkg_data_error_reading_download_url, should_fail=.true.), &
        & new_unittest("pkg-data-no-version", pkg_data_no_version, should_fail=.true.), &
        & new_unittest("pkg-data-error-reading-version", pkg_data_error_reading_version, should_fail=.true.), &
        & new_unittest("pkg-data-invalid-version", pkg_data_invalid_version, should_fail=.true.) &
        & ]

  end subroutine collect_package_dependencies

  !> Round trip of the dependency cache from a dependency tree to a TOML document
  !> to a dependency tree
  subroutine test_cache_dump_load(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(dependency_tree_t) :: deps
    type(dependency_config_t) :: dep
    integer :: unit

    call new_dependency_tree(deps)
    call resize(deps%dep, 5)
    deps%ndep = 3
    dep%name = "dep1"
    dep%path = "fpm-tmp1-dir"
    call new_dependency_node(deps%dep(1), dep, proj_dir=dep%path)
    dep%name = "dep2"
    dep%path = "fpm-tmp2-dir"
    call new_dependency_node(deps%dep(2), dep, proj_dir=dep%path)
    dep%name = "dep3"
    dep%path = "fpm-tmp3-dir"
    call new_dependency_node(deps%dep(3), dep, proj_dir=dep%path)

    open (newunit=unit, status='scratch')
    call deps%dump_cache(unit, error)
    if (.not. allocated(error)) then
      rewind (unit)

      call new_dependency_tree(deps)
      call resize(deps%dep, 2)
      call deps%load_cache(unit, error)
      close (unit)
    end if
    if (allocated(error)) return

    if (deps%ndep /= 3) then
      call test_failed(error, "Expected three dependencies in loaded cache")
      return
    end if

  end subroutine test_cache_dump_load

  !> A dependency's requested features and profile are part of its IDENTITY --
  !> they change its macros and can change its own dependency set -- so they
  !> must survive the cache round trip.  When they did not, the first build
  !> applied the feature and every incremental build silently resolved the
  !> dependency without it.
  subroutine test_cache_preserves_features(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(dependency_tree_t) :: deps
    type(dependency_config_t) :: dep
    integer :: unit, id

    call new_dependency_tree(deps)
    call resize(deps%dep, 5)
    deps%ndep = 2

    dep%name = "dep1"
    dep%path = "fpm-tmp1-dir"
    allocate (dep%features(2))
    dep%features(1)%s = "serial"
    dep%features(2)%s = "openmp"
    call new_dependency_node(deps%dep(1), dep, proj_dir=dep%path)

    !> dep2 requests a profile and NO features, so it also pins that one
    !> entry's optionals do not leak into the next while loading.
    call dependency_destroy(dep)
    dep%name = "dep2"
    dep%path = "fpm-tmp2-dir"
    dep%profile = "parallel-mpi"
    call new_dependency_node(deps%dep(2), dep, proj_dir=dep%path)

    open (newunit=unit, status='scratch')
    call deps%dump_cache(unit, error)
    if (.not. allocated(error)) then
      rewind (unit)

      call new_dependency_tree(deps)
      call resize(deps%dep, 2)
      call deps%load_cache(unit, error)
      close (unit)
    end if
    if (allocated(error)) return

    id = deps%find("dep1")
    if (id <= 0) then
      call test_failed(error, "Dependency 'dep1' missing from the loaded cache")
      return
    end if
    if (.not. allocated(deps%dep(id)%features)) then
      call test_failed(error, "Cached dependency 'dep1' lost its requested features")
      return
    end if
    if (size(deps%dep(id)%features) /= 2) then
      call test_failed(error, "Expected two features on 'dep1' after the cache round trip")
      return
    end if
    if (deps%dep(id)%features(1)%s /= "serial" .or. &
        deps%dep(id)%features(2)%s /= "openmp") then
      call test_failed(error, "Feature names not preserved by the cache round trip")
      return
    end if

    id = deps%find("dep2")
    if (id <= 0) then
      call test_failed(error, "Dependency 'dep2' missing from the loaded cache")
      return
    end if
    if (allocated(deps%dep(id)%features)) then
      call test_failed(error, "Dependency 'dep2' inherited the previous entry's features")
      return
    end if
    if (.not. allocated(deps%dep(id)%profile)) then
      call test_failed(error, "Cached dependency 'dep2' lost its requested profile")
      return
    end if
    if (deps%dep(id)%profile /= "parallel-mpi") then
      call test_failed(error, "Profile not preserved by the cache round trip")
      return
    end if

  end subroutine test_cache_preserves_features

  !> A dependency's preprocess table is compared with fpm.toml on every run,
  !> so it must survive the cache round trip.  When it did not, every build
  !> after the first saw a change and fetched the dependency again.
  subroutine test_cache_preserves_preprocess(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(dependency_tree_t) :: deps
    type(dependency_config_t) :: dep, dep2
    type(toml_table) :: table
    type(toml_table), pointer :: cpp
    integer :: unit, id

    call new_dependency_tree(deps)
    call resize(deps%dep, 5)
    deps%ndep = 2

    !> dep1 asks for the C preprocessor with one macro
    table = toml_table()
    call add_table(table, "cpp", cpp)
    call set_value(cpp, "macros", "FOO")
    dep%name = "dep1"
    dep%path = "fpm-tmp1-dir"
    call new_preprocessors(dep%preprocess, table, error)
    if (allocated(error)) return
    call new_dependency_node(deps%dep(1), dep, proj_dir=dep%path)

    !> dep2 has no preprocess table and must not pick up dep1's
    dep2%name = "dep2"
    dep2%path = "fpm-tmp2-dir"
    call new_dependency_node(deps%dep(2), dep2, proj_dir=dep2%path)

    open (newunit=unit, status='scratch')
    call deps%dump_cache(unit, error)
    if (.not. allocated(error)) then
      rewind (unit)

      call new_dependency_tree(deps)
      call resize(deps%dep, 2)
      call deps%load_cache(unit, error)
      close (unit)
    end if
    if (allocated(error)) return

    id = deps%find("dep1")
    if (id <= 0) then
      call test_failed(error, "Dependency 'dep1' missing from the loaded cache")
      return
    end if
    if (.not. allocated(deps%dep(id)%preprocess)) then
      call test_failed(error, "Cached dependency 'dep1' lost its preprocess table")
      return
    end if
    if (size(deps%dep(id)%preprocess) /= 1) then
      call test_failed(error, "Expected one preprocessor on 'dep1' after the cache round trip")
      return
    end if
    if (deps%dep(id)%preprocess(1)%name /= "cpp") then
      call test_failed(error, "Preprocessor name not preserved by the cache round trip")
      return
    end if
    if (.not. allocated(deps%dep(id)%preprocess(1)%macros)) then
      call test_failed(error, "Preprocessor macros lost in the cache round trip")
      return
    end if
    if (deps%dep(id)%preprocess(1)%macros(1)%s /= "FOO") then
      call test_failed(error, "Preprocessor macros not preserved by the cache round trip")
      return
    end if

    id = deps%find("dep2")
    if (id <= 0) then
      call test_failed(error, "Dependency 'dep2' missing from the loaded cache")
      return
    end if
    if (allocated(deps%dep(id)%preprocess)) then
      call test_failed(error, "Dependency 'dep2' inherited the previous entry's preprocess table")
      return
    end if

  end subroutine test_cache_preserves_preprocess

  !> Differing features must mark a dependency as changed, so a cache entry
  !> written before the feature was requested is re-resolved instead of being
  !> accepted as equal.
  subroutine test_features_change_detection(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(dependency_config_t) :: cached, manifest

    cached%name = "dep1"
    cached%path = "fpm-tmp1-dir"

    manifest%name = "dep1"
    manifest%path = "fpm-tmp1-dir"
    allocate (manifest%features(1))
    manifest%features(1)%s = "serial"

    !> Cache has no features, manifest asks for one: that is a change.
    if (.not. manifest_has_changed(cached=cached, manifest=manifest, &
                                   verbosity=0, iunit=output_unit)) then
      call test_failed(error, "Requesting a feature absent from the cache must count as a change")
      return
    end if

    !> Same feature on both sides: not a change.
    allocate (cached%features(1))
    cached%features(1)%s = "serial"
    if (manifest_has_changed(cached=cached, manifest=manifest, &
                             verbosity=0, iunit=output_unit)) then
      call test_failed(error, "Identical features must not count as a change")
      return
    end if

    !> Different feature name: a change again.
    manifest%features(1)%s = "openmp"
    if (.not. manifest_has_changed(cached=cached, manifest=manifest, &
                                   verbosity=0, iunit=output_unit)) then
      call test_failed(error, "A different feature name must count as a change")
      return
    end if

  end subroutine test_features_change_detection

  !> A changed local path must mark a dependency as changed, while the
  !> canonical form stored in the cache must not.
  subroutine test_path_change_detection(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(dependency_config_t) :: cached, manifest

    cached%name = "dep1"
    cached%path = "../old"

    manifest%name = "dep1"
    manifest%path = "./../old/"
    if (manifest_has_changed(cached=cached, manifest=manifest, verbosity=0, iunit=output_unit)) then
      call test_failed(error, "An equivalent local path must not count as a change")
      return
    end if

    manifest%path = "../new"
    if (.not. manifest_has_changed(cached=cached, manifest=manifest, verbosity=0, iunit=output_unit)) then
      call test_failed(error, "A different local path must count as a change")
      return
    end if

  end subroutine test_path_change_detection

  !> Round trip of the dependency cache from a TOML data structure to
  !> a dependency tree to a TOML data structure
  subroutine test_cache_load_dump(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(toml_table), pointer :: ptr
    type(toml_key), allocatable :: list(:)
    type(dependency_tree_t) :: deps

    table = toml_table()
    call add_table(table, "dep1", ptr)
    call set_value(ptr, "version", "1.1.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(table, "dep2", ptr)
    call set_value(ptr, "version", "0.55.3")
    call set_value(ptr, "proj-dir", "fpm-tmp2-dir")
    call set_value(ptr, "git", "https://github.com/fortran-lang/dep2")
    call add_table(table, "dep3", ptr)
    call set_value(ptr, "version", "20.1.15")
    call set_value(ptr, "proj-dir", "fpm-tmp3-dir")
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/dep3")
    call set_value(ptr, "rev", "c0ffee")
    call add_table(table, "dep4", ptr)
    call set_value(ptr, "proj-dir", "fpm-tmp4-dir")

    call new_dependency_tree(deps)
    call deps%load_cache(table, error)
    if (allocated(error)) return

    if (deps%ndep /= 4) then
      call test_failed(error, "Expected four dependencies in loaded cache")
      return
    end if

    call table%destroy
    table = toml_table()

    call deps%dump_cache(table, error)
    if (allocated(error)) return

    call table%get_keys(list)

    if (size(list) /= 4) then
      call test_failed(error, "Expected four dependencies in dumped cache")
      return
    end if

  end subroutine test_cache_load_dump

  subroutine test_status(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(toml_table), pointer :: ptr
    type(dependency_tree_t) :: deps

    table = toml_table()
    call add_table(table, "dep1", ptr)
    call set_value(ptr, "version", "1.1.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(table, "dep2", ptr)
    call set_value(ptr, "version", "0.55.3")
    call set_value(ptr, "proj-dir", "fpm-tmp2-dir")
    call set_value(ptr, "git", "https://github.com/fortran-lang/dep2")

    call new_dependency_tree(deps)
    call deps%load_cache(table, error)
    if (allocated(error)) return

    if (deps%finished()) then
      call test_failed(error, "Newly initialized dependency tree cannot be reolved")
      return
    end if

  end subroutine test_status

  subroutine test_add_dependencies(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(toml_table), pointer :: ptr
    type(mock_dependency_tree_t) :: deps
    class(dependency_config_t), allocatable :: nodes(:)

    table = toml_table()
    call add_table(table, "sub1", ptr)
    call set_value(ptr, "path", "external")
    call add_table(table, "lin2", ptr)
    call set_value(ptr, "git", "https://github.com/fortran-lang/lin2")
    call add_table(table, "pkg3", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/pkg3")
    call set_value(ptr, "rev", "c0ffee")
    call add_table(table, "proj4", ptr)
    call set_value(ptr, "path", "vendor")

    call new_dependencies(nodes, table, error=error)
    if (allocated(error)) return

    call new_dependencies(nodes, table, root='.', error=error)
    if (allocated(error)) return

    call new_dependency_tree(deps%dependency_tree_t)
    call deps%add(nodes, error)
    if (allocated(error)) return

    if (deps%finished()) then
      call test_failed(error, "Newly added nodes cannot be already resolved")
      return
    end if

    if (deps%ndep /= 4) then
      call test_failed(error, "Expected for dependencies in tree")
      return
    end if

    ! Do not use polymorphic version due to Ifort issue
    call resolve_dependencies(deps, ".", error)
    if (allocated(error)) return

    if (.not. deps%finished()) then
      call test_failed(error, "Mocked dependency tree must resolve in one step")
      return
    end if

  end subroutine test_add_dependencies

  !> A dependency declared with an absolute path is neither prefixed with the
  !> directory of its manifest nor with the resolution root
  subroutine test_absolute_path_dependency(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(toml_table), pointer :: ptr
    type(dependency_tree_t) :: deps
    class(dependency_config_t), allocatable :: nodes(:)
    character(len=:), allocatable :: dep_dir, abs_dir

    call delete_tmp_folder
    dep_dir = join_path(tmp_folder, 'abs-dep')
    call mkdir(dep_dir)
    call filewrite(join_path(dep_dir, 'fpm.toml'), ['name = "abs-dep"'])

    call get_absolute_path(dep_dir, abs_dir, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    table = toml_table()
    call add_table(table, "abs-dep", ptr)
    call set_value(ptr, "path", abs_dir)

    call new_dependencies(nodes, table, root='consumer', error=error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (nodes(1)%path /= abs_dir) then
      call test_failed(error, "Absolute dependency path changed to '"//nodes(1)%path//"'")
      call delete_tmp_folder; return
    end if

    call new_dependency_tree(deps)
    call deps%add(nodes, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call deps%resolve(".", error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (deps%dep(1)%proj_dir /= abs_dir) then
      call test_failed(error, "Absolute dependency resolved to '"//deps%dep(1)%proj_dir//"'")
    end if

    call delete_tmp_folder

  end subroutine test_absolute_path_dependency

  subroutine test_non_updated_dependencies(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: cache, manifest
    type(toml_table), pointer :: ptr
    type(toml_key), allocatable :: list(:)
    type(dependency_tree_t) :: cached, manifest_deps
    integer :: ii

    ! Create a dummy cache
    cache = toml_table()
    call add_table(cache, "dep1", ptr)
    call set_value(ptr, "version", "1.1.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep2", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/lin2")
    call set_value(ptr, "rev", "c0ffee")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep3", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/pkg3")
    call set_value(ptr, "rev", "t4a")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep4", ptr)
    call set_value(ptr, "version", "1.0.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")

    ! Load into a dependency tree
    call new_dependency_tree(cached)
    call cached%load_cache(cache, error)
    if (allocated(error)) return
    ! Mark all dependencies as "cached"
    do ii=1,cached%ndep
        cached%dep(ii)%cached = .true.
    end do
    call cache%destroy()

    ! Create a dummy manifest, with different version
    manifest = toml_table()
    call add_table(manifest, "dep1", ptr)
    call set_value(ptr, "version", "1.1.1")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(manifest, "dep2", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/lin4")
    call set_value(ptr, "rev", "c0ffee")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(manifest, "dep3", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/pkg3")
    call set_value(ptr, "rev", "t4a")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")

    ! Load dependencies from manifest
    call new_dependency_tree(manifest_deps)
    call manifest_deps%load_cache(manifest, error)
    call manifest%destroy()
    if (allocated(error)) return

    ! Add cached dependencies afterwards; will flag those that need udpate
    do ii=1,cached%ndep
        cached%dep(ii)%cached = .true.
        call manifest_deps%add(cached%dep(ii), error)
        if (allocated(error)) return
    end do

    ! Test that dependencies 1-2 are flagged as "update"
    if (.not. manifest_deps%dep(1)%update) then
      call test_failed(error, "Updated dependency (different version) not detected")
      return
    end if
    if (.not. manifest_deps%dep(2)%update) then
      call test_failed(error, "Updated dependency (git address) not detected")
      return
    end if

    ! Test that dependency 3 is flagged as "not update"
    if (manifest_deps%dep(3)%update) then
      call test_failed(error, "Updated dependency (git rev) detected, should not be")
      return
    end if

  end subroutine test_non_updated_dependencies

  subroutine test_update_dependencies(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: cache, manifest
    type(toml_table), pointer :: ptr
    type(toml_key), allocatable :: list(:)
    type(dependency_tree_t) :: cached, manifest_deps
    integer :: ii

    ! Create a dummy cache
    cache = toml_table()
    call add_table(cache, "dep1", ptr)
    call set_value(ptr, "version", "1.1.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep2", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/lin2")
    call set_value(ptr, "rev", "c0ffee")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep3", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/pkg3")
    call set_value(ptr, "rev", "t4a")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(cache, "dep4", ptr)
    call set_value(ptr, "version", "1.0.0")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")

    ! Load into a dependency tree
    call new_dependency_tree(cached)
    call cached%load_cache(cache, error)
    if (allocated(error)) return
    ! Mark all dependencies as "cached"
    do ii=1,cached%ndep
        cached%dep(ii)%cached = .true.
    end do
    call cache%destroy()

    ! Create a dummy manifest, with different version
    manifest = toml_table()
    call add_table(manifest, "dep1", ptr)
    call set_value(ptr, "version", "1.1.1")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(manifest, "dep2", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/lin4")
    call set_value(ptr, "rev", "c0ffee")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")
    call add_table(manifest, "dep3", ptr)
    call set_value(ptr, "git", "https://gitlab.com/fortran-lang/pkg3")
    call set_value(ptr, "rev", "l4tte")
    call set_value(ptr, "proj-dir", "fpm-tmp1-dir")

    ! Load dependencies from manifest
    call new_dependency_tree(manifest_deps)
    call manifest_deps%load_cache(manifest, error)
    call manifest%destroy()
    if (allocated(error)) return

    ! Add cached dependencies afterwards; will flag those that need udpate
    do ii=1,cached%ndep
        cached%dep(ii)%cached = .true.
        call manifest_deps%add(cached%dep(ii), error)
        if (allocated(error)) return
    end do

    ! Test that all dependencies are flagged as "update"
    if (.not. manifest_deps%dep(1)%update) then
      call test_failed(error, "Updated dependency (different version) not detected")
      return
    end if
    if (.not. manifest_deps%dep(2)%update) then
      call test_failed(error, "Updated dependency (git address) not detected")
      return
    end if
    if (.not. manifest_deps%dep(3)%update) then
      call test_failed(error, "Updated dependency (git rev) not detected")
      return
    end if

  end subroutine test_update_dependencies


  subroutine test_update_without_cache(error)
    type(error_t), allocatable, intent(out) :: error

    type(fpm_update_settings) :: settings
    type(error_t), allocatable :: cleanup_error
    type(dependency_tree_t) :: cached, resolved
    type(package_config_t) :: package
    character(:), allocatable :: work_dir, repo_dir, old_dir, git_prefix
    character(:), allocatable :: first, second, actual, checkout_dir, repo_url
    character(:), allocatable :: old_build_dir
    integer :: stat, command_stat, phase, id
    logical :: changed_directory

    changed_directory = .false.
    call get_current_directory(old_dir, error)
    if (allocated(error)) return
    work_dir = get_temp_filename()
    repo_dir = join_path(work_dir, "dep")
    call mkdir(repo_dir)
    call mkdir(join_path(repo_dir, "src"))
    call mkdir(join_path(work_dir, "consumer", "src"))
    git_prefix = 'git -C "'//repo_dir//'" '
    call filewrite(join_path(repo_dir, "fpm.toml"), ['name = "dep"'])
    call filewrite(join_path(repo_dir, "src", "dep.f90"), &
        [character(len=80) :: 'module dep', 'integer, parameter :: value = 7', 'end module'])
    call execute_command_line(git_prefix//'-c init.defaultBranch=main init -q', &
                              exitstat=stat, cmdstat=command_stat)
    if (stat /= 0 .or. command_stat /= 0) then
      call test_failed(error, "Could not initialize local Git dependency")
      goto 900
    end if
    do phase = 1, 2
      if (phase == 2) call delete_file(join_path(repo_dir, "src", "dep.f90"))
      if (phase == 2) call filewrite(join_path(repo_dir, "src", "dep.f90"), &
          [character(len=80) :: 'module dep', 'integer, parameter :: value = 11', 'end module'])
      call execute_command_line(git_prefix//'add .', &
                                exitstat=stat, cmdstat=command_stat)
      if (stat /= 0 .or. command_stat /= 0) then
        call test_failed(error, "Could not stage local Git dependency")
        goto 900
      end if
      call execute_command_line(git_prefix// &
          '-c user.email=fpm-test@example.invalid -c user.name=fpm-test commit --no-gpg-sign -qm fixture', &
                                exitstat=stat, cmdstat=command_stat)
      if (stat /= 0 .or. command_stat /= 0) then
        call test_failed(error, "Could not commit local Git dependency")
        goto 900
      end if
      call git_revision(repo_dir, actual, error)
      if (allocated(error)) goto 900
      if (phase == 1) first = actual
      if (phase == 2) second = actual
    end do
    call execute_command_line(git_prefix//'branch next', exitstat=stat, cmdstat=command_stat)
    if (command_stat /= 0 .or. stat /= 0) then
      call test_failed(error, "Could not create local Git branch")
      goto 900
    end if
    call filewrite(join_path(work_dir, "consumer", "src", "consumer.f90"), &
        [character(len=80) :: 'module consumer', 'end module'])
    call change_directory(join_path(work_dir, "consumer"), error)
    if (allocated(error)) goto 900
    changed_directory = .true.
    old_build_dir = get_env("FPM_BUILD_DIR")
    if (len(old_build_dir) > 0) then
      if (.not. set_env("FPM_BUILD_DIR", "build")) then
        call test_failed(error, "Could not set the test build directory")
        goto 900
      end if
    end if
    checkout_dir = join_path("build", "dependencies", "dep")
    repo_url = unix_path(repo_dir)
    settings%fetch_only = .false.
    settings%clean = .false.
    settings%verbose = .false.
    settings%name = [character(len=3) :: 'dep']
    settings%dump = ""

    call check_update("initial checkout", first, first)
    if (allocated(error)) goto 900
    call delete_file(join_path("build", "cache.toml"))
    call check_update("uncached update", second, second)
    if (allocated(error)) goto 900
    call check_update("repeat update", second, second)
    if (allocated(error)) goto 900
    settings%clean = .true.
    call check_update("clean update", second, second)
    if (allocated(error)) goto 900
    settings%clean = .false.
    call check_update("cached revision change", first, first)
    if (allocated(error)) goto 900

    ! The cache and manifest agree, but the checkout is still at the first commit.
    cached%dep(id)%git%object = second
    cached%dep(id)%revision = second
    call cached%dump_cache(join_path("build", "cache.toml"), error)
    if (allocated(error)) goto 900
    call check_update("stale checkout", second, second)
    if (allocated(error)) goto 900

    cached%dep(id)%git%object = first
    call cached%dump_cache(join_path("build", "cache.toml"), error)
    if (allocated(error)) goto 900
    call check_update("legacy mismatched cache", first, first)
    if (allocated(error)) goto 900

    call delete_file(join_path("build", "cache.toml"))
    settings%fetch_only = .true.
    call check_update("fetch-only without cache", second, first)
    if (allocated(error)) goto 900
    settings%fetch_only = .false.
    call check_update("build after fetch-only", second, second, whole_tree=.true.)
    if (allocated(error)) goto 900

    ! An existing checkout may be the only copy available to an offline build.
    repo_url = unix_path(join_path(work_dir, "offline"))
    call delete_file(join_path("build", "cache.toml"))
    call check_update("offline pinned commit", second, second, whole_tree=.true.)
    if (allocated(error)) goto 900
    call delete_file(join_path("build", "cache.toml"))
    call check_update("offline tag", first, second, whole_tree=.true., ref="tag")
    if (allocated(error)) goto 900
    call check_update("repeat offline tag", first, second, whole_tree=.true., ref="tag")
    if (allocated(error)) goto 900
    call delete_file(join_path("build", "cache.toml"))
    call check_update("offline branch", "next", second, whole_tree=.true., ref="branch")
    if (allocated(error)) goto 900

    ! A build can reuse the old checkout, but an explicit update must follow the branch.
    repo_url = unix_path(repo_dir)
    call check_update("whole-tree update", first, first, whole_tree=.true.)
    if (allocated(error)) goto 900
    call delete_file(join_path("build", "cache.toml"))
    call check_update("matching short revision", first(:8), first)
    if (allocated(error)) goto 900
    call delete_file(join_path("build", "cache.toml"))
    call check_update("uncached branch", "next", first, whole_tree=.true., ref="branch")
    if (allocated(error)) goto 900
    call check_update("named branch update", "next", second, ref="branch")

900 if (changed_directory) then
      if (len(old_build_dir) > 0) then
        if (.not. set_env("FPM_BUILD_DIR", old_build_dir)) then
          if (.not. allocated(error)) call test_failed(error, "Could not restore the build directory")
        end if
      end if
      call change_directory(old_dir, cleanup_error)
      if (allocated(cleanup_error)) then
        if (.not. allocated(error)) call test_failed(error, cleanup_error%message)
        return
      end if
    end if
    if (is_dir(work_dir)) call os_delete_dir(os_is_unix(), work_dir)

  contains

    subroutine check_update(scenario, requested, expected, whole_tree, ref)
      character(*), intent(in) :: scenario, requested, expected
      logical, optional, intent(in) :: whole_tree
      character(*), optional, intent(in) :: ref
      character(:), allocatable :: key
      logical :: use_tree

      key = "rev"
      if (present(ref)) key = ref
      use_tree = .false.
      if (present(whole_tree)) use_tree = whole_tree

      if (exists("fpm.toml")) call delete_file("fpm.toml")
      call filewrite("fpm.toml", [character(len=1024) :: &
          'name = "consumer"', '[dependencies]', &
          'dep = { git = "'//repo_url//'", '//key//' = "'//requested//'" }'])

      if (use_tree) then
        call get_package_data(package, "fpm.toml", error)
        if (allocated(error)) return
        call new_dependency_tree(resolved, cache=join_path("build", "cache.toml"))
        call resolved%add(package, error)
        if (allocated(error)) return
        call resolved%update(error)
        if (allocated(error)) return
      else
        call cmd_update(settings)
      end if
      call git_revision(checkout_dir, actual, error)
      if (allocated(error)) return
      if (actual /= expected) then
        call test_failed(error, "Unexpected Git revision: "//scenario)
        return
      end if
      call new_dependency_tree(cached)
      call cached%load_cache(join_path("build", "cache.toml"), error)
      if (allocated(error)) return
      id = cached%find("dep")
      if (id <= 0) then
        call test_failed(error, "Updated dependency is missing from cache")
        return
      end if
      if (.not. allocated(cached%dep(id)%revision)) then
        call test_failed(error, "Missing cached revision: "//scenario)
        return
      end if
      if (cached%dep(id)%revision /= actual) then
        call test_failed(error, "Cache does not record the updated Git revision")
        return
      end if
    end subroutine check_update

  end subroutine test_update_without_cache


  subroutine test_fetch_only_test_project(error)

    type(error_t), allocatable, intent(out) :: error

    type(fpm_update_settings) :: settings
    type(package_config_t) :: package
    type(error_t), allocatable :: cleanup_error
    character(len=:), allocatable :: work_dir, repo_dir, consumer_dir, old_dir
    character(len=:), allocatable :: git_prefix, repo_url, fetched_manifest
    character(len=128) :: source_line
    integer :: stat, command_stat, unit
    logical :: changed_directory

    changed_directory = .false.
    call get_current_directory(old_dir, error)
    if (allocated(error)) return
    work_dir = get_temp_filename()
    repo_dir = join_path(work_dir, "local-dep")
    consumer_dir = join_path(work_dir, "consumer")
    git_prefix = 'git -C "'//repo_dir//'" '
    repo_url = unix_path(repo_dir)
    call mkdir(work_dir)
    call mkdir(repo_dir)
    call mkdir(consumer_dir)
    call mkdir(join_path(consumer_dir, "test"))
    call mkdir(join_path(repo_dir, "src"))

    call filewrite(join_path(repo_dir, "fpm.toml"), [character(len=80) :: &
        'name = "local_dep"', 'version = "0.1.0"', '[library]', 'source-dir = "src"'])
    call filewrite(join_path(repo_dir, "src", "local_dep.f90"), [character(len=80) :: &
        'module local_dep', 'integer, parameter :: fetched_value = 1329', &
        'end module local_dep'])

    stat = 1
    call execute_command_line(git_prefix//"init -q", exitstat=stat, cmdstat=command_stat)
    if (command_stat /= 0 .or. stat /= 0) then
      call test_failed(error, "Could not initialize local Git dependency")
      goto 900
    end if
    stat = 1
    call execute_command_line(git_prefix//"add fpm.toml src/local_dep.f90", &
        exitstat=stat, cmdstat=command_stat)
    if (command_stat /= 0 .or. stat /= 0) then
      call test_failed(error, "Could not stage local Git dependency")
      goto 900
    end if
    stat = 1
    call execute_command_line(git_prefix// &
        "-c user.email=fpm-test@example.invalid -c user.name=fpm-test commit -qm fixture", &
        exitstat=stat, cmdstat=command_stat)
    if (command_stat /= 0 .or. stat /= 0) then
      call test_failed(error, "Could not commit local Git dependency")
      goto 900
    end if

    call filewrite(join_path(consumer_dir, "fpm.toml"), [character(len=512) :: &
        'name = "fetch_only_consumer"', 'version = "0.1.0"', '[dependencies]', &
        'local_dep = { git = "'//repo_url//'" }'])
    call filewrite(join_path(consumer_dir, "test", "check_dep.f90"), &
        [character(len=80) :: 'program check_dep', 'use local_dep', &
        'if (fetched_value /= 1329) stop 1', 'end program check_dep'])
    call change_directory(consumer_dir, error)
    if (allocated(error)) goto 900
    changed_directory = .true.

    settings%fetch_only = .true.
    settings%clean = .false.
    settings%verbose = .false.
    settings%name = [character(len=1) ::]
    settings%dump = ""
    call cmd_update(settings)

    fetched_manifest = join_path(consumer_dir, "build", "dependencies", &
        "local_dep", "fpm.toml")
    call get_package_data(package, fetched_manifest, error, apply_defaults=.true.)
    if (allocated(error)) goto 900
    if (package%name /= "local_dep") then
      call test_failed(error, "Fetch-only update materialized the wrong dependency")
      goto 900
    end if
    source_line = ""
    open(newunit=unit, file=join_path(join_path(consumer_dir, "build", &
        "dependencies", "local_dep"), "src", "local_dep.f90"), &
        status="old", iostat=stat)
    if (stat /= 0) then
      call test_failed(error, "Fetch-only update did not materialize dependency source")
      goto 900
    end if
    read(unit, '(a)', iostat=stat) source_line
    if (stat == 0) read(unit, '(a)', iostat=stat) source_line
    close(unit)
    if (stat /= 0 .or. trim(source_line) /= "integer, parameter :: fetched_value = 1329") then
      call test_failed(error, "Fetch-only update did not preserve dependency source")
      goto 900
    end if

    call get_package_data(package, "fpm.toml", error, apply_defaults=.true.)
    if (.not. allocated(error)) then
      call test_failed(error, "Ordinary target validation accepted a dependency-only project")
      goto 900
    end if
    if (index(error%message, "Neither library nor executable found") == 0) then
      deallocate(error)
      call test_failed(error, "Ordinary target validation failed for an unexpected reason")
    else
      deallocate(error)
    end if

900 if (changed_directory) then
      call change_directory(old_dir, cleanup_error)
      if (allocated(cleanup_error)) then
        if (.not. allocated(error)) call test_failed(error, cleanup_error%message)
        return
      end if
    end if
    if (is_dir(work_dir)) call os_delete_dir(os_is_unix(), work_dir)

  end subroutine test_fetch_only_test_project


  !> Test that a metapackage is overridden if a regular dependency is provided
  subroutine test_metapackage_override(error)

    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: manifest
    type(toml_table), pointer :: ptr
    class(dependency_config_t), allocatable :: deps(:)
    type(metapackage_config_t) :: meta
    logical :: found
    integer :: i

    ! Create a dummy manifest, with a standard git dependency for stdlib
    manifest = toml_table()
    call add_table(manifest, "stdlib", ptr)
    call set_value(ptr, "git", "https://github.com/fortran-lang/stdlib")
    call set_value(ptr, "branch", "stdlib-fpm")

    ! Load dependencies from manifest
    call new_dependencies(deps, manifest, meta=meta, error=error)
    if (allocated(error)) return

    ! Check that stdlib is in the regular dependency list
    found = .false.
    do i=1,size(deps)
       if (deps(i)%name=="stdlib") found = .true.
    end do

    if (.not.found) then
        call test_failed(error,"standard git-based dependency for stdlib not recognized")
        return
    end if
    call manifest%destroy()


    ! Create a dummy manifest, with a version-based metapackage dependency for stdlib
    manifest = toml_table()
    call set_value(manifest, "stdlib", "*")

    ! Load dependencies from manifest
    call new_dependencies(deps, manifest, meta=meta, error=error)
    if (allocated(error)) return

    ! Check that stdlib is in the metapackage config and not the standard dependencies
    found = .false.
    do i=1,size(deps)
       if (deps(i)%name=="stdlib") found = .true.
    end do

    if (found) then
        call test_failed(error,"metapackage dependency for stdlib should not be in the tree")
        return
    end if
    call manifest%destroy()

    if (.not.meta%stdlib%on) then
        call test_failed(error,"metapackage dependency for stdlib should be in the metapackage config")
        return
    end if

  end subroutine test_metapackage_override

  !> Directories for namespace and package name not found in path registry.
  subroutine registry_dir_not_found(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache')) ! Missing directories for namesapce and package name

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_dir_not_found

  !> No versions found in path registry.
  subroutine no_versions_in_registry(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine no_versions_in_registry

  !> Specific version not found in the local registry.
  subroutine local_registry_specified_version_not_found(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '0.1.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.9'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.1'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_specified_version_not_found

  !> Target package in path registry does not contain manifest.
  subroutine local_registry_specified_no_manifest(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '0.1.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.9'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.1'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_specified_no_manifest

  !> Target package in path registry contains manifest.
  subroutine local_registry_specified_has_manifest(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '0.1.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'))
    call filewrite(join_path(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'), 'fpm.toml'), [''])
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.2.0'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'))) then
      call test_failed(error, 'target_dir not set correctly')
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_specified_has_manifest

  !> Target is a file, not a directory.
  subroutine local_registry_specified_not_a_dir(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep'))
    call filewrite(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'), ['']) ! File, not directory

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_specified_not_a_dir

  !> Try fetching the latest version in the local registry, but none are found.
  !> Compared to no-versions-in-registry, we aren't requesting a specific version here.
  subroutine local_registry_unspecified_no_versions(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_unspecified_no_versions

  !> Latest version in the local registry does not have a manifest.
  subroutine local_registry_unspecified_no_manifest(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.3.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.2.1'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.3.0'))) then
      call test_failed(error, 'target_dir not set correctly: '//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_unspecified_no_manifest

  !> Latest version in the local registry has a manifest.
  subroutine local_registry_unspecified_has_manifest(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.3.0'))
    call filewrite(join_path(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.3.0'), 'fpm.toml'), [''])
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.2.1'))

    call new_table(table)
    call add_table(table, 'registry', child)
    call set_value(child, 'path', 'cache')

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.3.0'))) then
      call test_failed(error, 'target_dir not set correctly: '//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine local_registry_unspecified_has_manifest

  !> Version specified in manifest, version found in cache.
  subroutine cache_specified_version_found(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd, path
    type(toml_table), pointer :: child

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '2.3.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    path = join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '2.3.0')
    call mkdir(path)
    call filewrite(join_path(path, 'fpm.toml'), [''])

    call new_table(table)
    call add_table(table, 'registry', child) ! No cache_path specified, use default

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '2.3.0'))) then
      call test_failed(error, "Target directory not set correctly: '"//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine cache_specified_version_found

  !> Version specified in manifest, but not found in cache. Therefore download dependency.
  subroutine registry_specified_version_not_found_in_cache(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child
    type(mock_downloader_t) :: mock_downloader

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '0.1.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(tmp_folder) ! Dependencies folder doesn't exist

    call new_table(table)
    call add_table(table, 'registry', child)

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error, mock_downloader)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '0.1.0'))) then
      call test_failed(error, "Target directory not set correctly: '"//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_specified_version_not_found_in_cache

  !> Version specified in manifest, but not found in cache or registry.
  subroutine registry_specified_version_not_exists(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child
    type(mock_downloader_t) :: mock_downloader

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '9.9.9')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(tmp_folder)

    call new_table(table)
    call add_table(table, 'registry', child)

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error, mock_downloader)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_specified_version_not_exists

  subroutine registry_specified_version_other_versions_exist(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir
    type(toml_table), pointer :: child
    type(mock_downloader_t) :: mock_downloader

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')
    call set_value(table, 'v', '0.1.0')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '2.1.0'))
    call mkdir(join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '9.1.0'))

    call new_table(table)
    call add_table(table, 'registry', child)

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error, mock_downloader)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_specified_version_other_versions_exist

  !> No version specified, get the newest version from the registry.
  subroutine registry_unspecified_version(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child
    type(mock_downloader_t) :: mock_downloader

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(tmp_folder)

    call new_table(table)
    call add_table(table, 'registry', child)

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error, mock_downloader)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '0.1.0'))) then
      call test_failed(error, "Target directory not set correctly: '"//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_unspecified_version

  !> No version specified, therefore load package data from the registry. Find out that there is a cached version of
  !> the latest package.
  subroutine registry_unspecified_version_exists_in_cache(error)
    type(error_t), allocatable, intent(out) :: error

    type(toml_table) :: table
    type(dependency_node_t) :: node
    type(fpm_global_settings) :: global_settings
    character(len=:), allocatable :: target_dir, cwd
    type(toml_table), pointer :: child
    type(mock_downloader_t) :: mock_downloader

    call new_table(table)
    table%key = 'test-dep'
    call set_value(table, 'namespace', 'test-org')

    call new_dependency(node%dependency_config_t, table, error=error)
    if (allocated(error)) return

    call delete_tmp_folder
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.0.0'))
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'))
    call filewrite(join_path(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '0.1.0'), 'fpm.toml'), [''])
    call mkdir(join_path(tmp_folder, 'cache', 'test-org', 'test-dep', '1.2.1'))

    call new_table(table)
    call add_table(table, 'registry', child)

    call setup_global_settings(global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_registry_settings(child, global_settings, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call node%get_from_registry(target_dir, global_settings, error, mock_downloader)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    call get_current_directory(cwd, error)
    if (allocated(error)) then
      call delete_tmp_folder; return
    end if

    if (target_dir /= join_path(cwd, join_path(tmp_folder, 'dependencies', 'test-org', 'test-dep', '0.1.0'))) then
      call test_failed(error, "Target directory not set correctly: '"//target_dir//"'")
      call delete_tmp_folder; return
    end if

    call delete_tmp_folder

  end subroutine registry_unspecified_version_exists_in_cache

  !> Package data returned from the registry does not contain a code field.
  subroutine pkg_data_no_code(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_no_code

  !> Error reading status code from package data.
  subroutine pkg_data_corrupt_code(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": "integer expected"}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_corrupt_code

  subroutine pkg_data_missing_error_msg(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 123}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_missing_error_msg

  subroutine pkg_data_error_reading_msg(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 123, "message": 123}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_reading_msg

  subroutine pkg_data_error_has_msg(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 123, "message": "Really bad error message"}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_has_msg

  subroutine pkg_data_no_data(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_no_data

  subroutine pkg_data_error_reading_data(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": 123}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_reading_data

  subroutine pkg_data_requested_version_wrong_key(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    allocate (node%requested_version)
    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": 123}}') ! Expected key: "version_data"
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_requested_version_wrong_key

  subroutine pkg_data_no_version_requested_wrong_key(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"version_data": 123}}') ! Expected key: "latest_version_data"
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_no_version_requested_wrong_key

  subroutine pkg_data_error_reading_latest_version(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": 123}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_reading_latest_version

  subroutine pkg_data_no_download_url(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {}}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_no_download_url

  subroutine pkg_data_error_reading_download_url(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {"download_url": 123}}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_reading_download_url

  subroutine pkg_data_no_version(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {"download_url": "abc"}}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_no_version

  subroutine pkg_data_error_reading_version(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {"download_url": "abc", "version": 123}}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_error_reading_version

  subroutine pkg_data_invalid_version(error)
    type(error_t), allocatable, intent(out) :: error

    type(dependency_node_t) :: node
    character(:), allocatable :: url
    type(version_t) :: version
    type(json_object) :: json
    class(json_value), allocatable :: j_value

    call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {"download_url": "abc", "version": "abc"}}}')
    json = cast_to_object(j_value)

    call check_and_read_pkg_data(json, node, url, version, error)

  end subroutine pkg_data_invalid_version

  !> Resolve a single dependency node
  subroutine resolve_dependency_once(self, dependency, global_settings, root, error)
    !> Mock instance of the dependency tree
    class(mock_dependency_tree_t), intent(inout) :: self
    !> Dependency configuration to add
    type(dependency_node_t), intent(inout) :: dependency
    !> Global configuration settings.
    type(fpm_global_settings), intent(in) :: global_settings
    !> Current installation prefix
    character(len=*), intent(in) :: root
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    if (dependency%done) then
      call test_failed(error, "Should only visit this node once")
      return
    end if

    dependency%done = .true.

  end subroutine resolve_dependency_once

  !> Resolve all dependencies in the tree
  subroutine resolve_dependencies(self, root, error)
    !> Instance of the dependency tree
    type(mock_dependency_tree_t), intent(inout) :: self
    !> Current installation prefix
    character(len=*), intent(in) :: root
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(fpm_global_settings) :: global_settings
    integer :: ii

    call get_global_settings(global_settings, error)
    if (allocated(error)) return

    do ii = 1, self%ndep
      call resolve_dependency_once(self, self%dep(ii), global_settings, root, error)
      if (allocated(error)) exit
    end do

    if (allocated(error)) return

  end subroutine resolve_dependencies

  subroutine delete_tmp_folder
    if (is_dir(tmp_folder)) call os_delete_dir(os_is_unix(), tmp_folder)
  end

  subroutine setup_global_settings(global_settings, error)
    type(fpm_global_settings), intent(out) :: global_settings
    type(error_t), allocatable, intent(out) :: error

    character(:), allocatable :: cwd

    call get_current_directory(cwd, error)
    if (allocated(error)) return

    global_settings%path_to_config_folder = join_path(cwd, tmp_folder)
    global_settings%config_file_name = config_file_name
  end

  subroutine get_pkg_data(url, version, tmp_pkg_file, json, error)
    character(*), intent(in) :: url
    type(version_t), allocatable, intent(in) :: version
    character(*), intent(in) :: tmp_pkg_file
    type(json_object), intent(out) :: json
    type(error_t), allocatable, intent(out) :: error

    class(json_value), allocatable :: j_value

    if (allocated(version)) then
      if (version%s() == '9.9.9') then
        call json_loads(j_value, '{"code": 404, "message": "Package not found"}')
      else
        call json_loads(j_value, '{"code": 200, "data": {"version_data": {"version": "0.1.0", "download_url": "abc"}}}')
      end if
    else
      call json_loads(j_value, '{"code": 200, "data": {"latest_version_data": {"version": "0.1.0", "download_url": "abc"}}}')
    end if

    json = cast_to_object(j_value)
  end

  subroutine get_file(url, tmp_pkg_file, error)
    character(*), intent(in) :: url
    character(*), intent(in) :: tmp_pkg_file
    type(error_t), allocatable, intent(out) :: error
  end

  subroutine unpack_mock_package(tmp_pkg_file, destination, error)
    character(*), intent(in) :: tmp_pkg_file
    character(*), intent(in) :: destination
    type(error_t), allocatable, intent(out) :: error

    integer :: stat

    call execute_command_line('cp '//tmp_pkg_file//' '//destination, exitstat=stat)

    if (stat /= 0) then
      call test_failed(error, "Failed to create mock package"); return
    end if
  end

end module test_package_dependencies
