!> Implementation of an installer object.
!>
!> The installer provides a way to install objects to their respective directories
!> in the installation prefix, a generic install command allows to install
!> to any directory within the prefix.
module fpm_installer
  use, intrinsic :: iso_fortran_env, only : output_unit
  use fpm_environment, only : get_os_type, os_is_unix, OS_WINDOWS, OS_MACOS
  use fpm_error, only : error_t, fatal_error
  use fpm_targets, only: build_target_t, FPM_TARGET_ARCHIVE, FPM_TARGET_SHARED, FPM_TARGET_NAME
  use fpm_filesystem, only : join_path, mkdir, exists, unix_path, windows_path, get_local_prefix, &
      basename, is_dir, list_files, parent_dir, is_absolute_path
  use fpm_strings, only : string_t

  implicit none
  private
  public :: installer_t, new_installer, check_data_entry

  !> Declaration of the installer type
  type :: installer_t
    !> Path to installation directory
    character(len=:), allocatable :: prefix
    !> Binary dir relative to the installation prefix
    character(len=:), allocatable :: bindir
    !> Library directory relative to the installation prefix
    character(len=:), allocatable :: libdir
    !> Test program directory relative to the installation prefix
    character(len=:), allocatable :: testdir
    !> Include directory relative to the installation prefix
    character(len=:), allocatable :: includedir
    !> Module directory relative to the installation prefix
    character(len=:), allocatable :: moduledir
    !> Data directory relative to the installation prefix
    character(len=:), allocatable :: datadir
    !> Output unit for informative printout
    integer :: unit = output_unit
    !> Verbosity of the installer
    integer :: verbosity = 1
    !> Command to copy objects into the installation prefix
    character(len=:), allocatable :: copy
    !> Command to move objects into the installation prefix
    character(len=:), allocatable :: move
    !> Cached operating system
    integer :: os
  contains
    !> Evaluate the installation path
    procedure :: install_destination  
    !> Install an executable in its correct subdirectory
    procedure :: install_executable
    !> Install a library in its correct subdirectory
    procedure :: install_library
    !> Install a header/module in its correct subdirectory
    procedure :: install_header
    !> Install a module in its correct subdirectory
    procedure :: install_module
    !> Install a test program in its correct subdirectory
    procedure :: install_test
    !> Install a data file or directory in the package's data subdirectory
    procedure :: install_data
    !> Install a generic file into a subdirectory in the installation prefix
    procedure :: install
    !> Run an installation command, type-bound for unit testing purposes
    procedure :: run
    !> Create a new directory in the prefix, type-bound for unit testing purposes
    procedure :: make_dir

  end type installer_t

  !> Default name of the binary subdirectory
  character(len=*), parameter :: default_bindir = "bin"

  !> Default name of the library subdirectory
  character(len=*), parameter :: default_libdir = "lib"
  
  !> Default name of the test subdirectory
  character(len=*), parameter :: default_testdir = "test"

  !> Default name of the include subdirectory
  character(len=*), parameter :: default_includedir = "include"

  !> Default name of the module subdirectory
  character(len=*), parameter :: default_moduledir = "include"

  !> Default name of the data subdirectory
  character(len=*), parameter :: default_datadir = "share"

  !> Copy command on Unix platforms
  character(len=*), parameter :: default_copy_unix = "cp"

  !> Copy command on Windows platforms
  character(len=*), parameter :: default_copy_win = "copy"

  !> Copy command on Unix platforms
  character(len=*), parameter :: default_force_copy_unix = "cp -f"

  !> Copy command on Windows platforms
  character(len=*), parameter :: default_force_copy_win = "copy /Y"

  !> Move command on Unix platforms
  character(len=*), parameter :: default_move_unix = "mv"

  !> Move command on Windows platforms
  character(len=*), parameter :: default_move_win = "move"

contains

  !> Create a new instance of an installer
  subroutine new_installer(self, prefix, bindir, libdir, includedir, moduledir, testdir, verbosity, &
          copy, move, datadir)
    !> Instance of the installer
    type(installer_t), intent(out) :: self
    !> Path to installation directory
    character(len=*), intent(in), optional :: prefix
    !> Binary dir relative to the installation prefix
    character(len=*), intent(in), optional :: bindir
    !> Library directory relative to the installation prefix
    character(len=*), intent(in), optional :: libdir
    !> Include directory relative to the installation prefix
    character(len=*), intent(in), optional :: includedir
    !> Module directory relative to the installation prefix
    character(len=*), intent(in), optional :: moduledir
    !> Test directory relative to the installation prefix
    character(len=*), intent(in), optional :: testdir    
    !> Verbosity of the installer
    integer, intent(in), optional :: verbosity
    !> Copy command
    character(len=*), intent(in), optional :: copy
    !> Move command
    character(len=*), intent(in), optional :: move
    !> Data directory relative to the installation prefix
    character(len=*), intent(in), optional :: datadir

    self%os = get_os_type()

    ! By default, never prompt the user for overwrites
    if (present(copy)) then
      self%copy = copy
    else
      if (os_is_unix(self%os)) then
        self%copy = default_force_copy_unix
      else
        self%copy = default_force_copy_win
      end if
    end if

    if (present(move)) then
      self%move = move
    else
      if (os_is_unix(self%os)) then
        self%move = default_move_unix
      else
        self%move = default_move_win
      end if
    end if

    if (present(includedir)) then
      self%includedir = includedir
    else
      self%includedir = default_includedir
    end if

    if (present(moduledir)) then
      self%moduledir = moduledir
    else
      self%moduledir = default_moduledir
    end if
    
    if (present(testdir)) then
      self%testdir = testdir
    else
      self%testdir = default_testdir
    end if

    if (present(datadir)) then
      self%datadir = datadir
    else
      self%datadir = default_datadir
    end if

    if (present(prefix)) then
      self%prefix = prefix
    else
      self%prefix = get_local_prefix(self%os)
    end if

    if (present(bindir)) then
      self%bindir = bindir
    else
      self%bindir = default_bindir
    end if

    if (present(libdir)) then
      self%libdir = libdir
    else
      self%libdir = default_libdir
    end if

    if (present(verbosity)) then
      self%verbosity = verbosity
    else
      self%verbosity = 1
    end if

  end subroutine new_installer

  !> Install an executable in its correct subdirectory
  subroutine install_executable(self, executable, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the executable
    character(len=*), intent(in) :: executable
    !> Error handling
    type(error_t), allocatable, intent(out) :: error
    integer :: ll
    
    character(len=:), allocatable :: exe_path, cmd

    if (.not.os_is_unix(self%os)) then
        ll = len(executable)
        if (executable(max(1, ll-3):ll) /= ".exe") then
            call self%install(executable//".exe", self%bindir, error)
            return
        end if
    end if
    
    call self%install(executable, self%bindir, error)
    if (allocated(error)) return

    ! on MacOS, add two relative paths for search of dynamic library dependencies: 
    add_rpath: if (self%os==OS_MACOS) then  
        
        exe_path = join_path(self%install_destination(self%bindir) , basename(executable))
        
        ! First path: for bin/lib/include structure
        cmd = 'install_name_tool -add_rpath @executable_path/../lib "'//exe_path//'"'
        call self%run(cmd, error)
        if (allocated(error)) return

        ! Second path: same as executable folder
        cmd = 'install_name_tool -add_rpath @executable_path "'//exe_path//'"'
        call self%run(cmd, error)
        if (allocated(error)) return
        
    end if add_rpath

  end subroutine install_executable

  !> Install a library in its correct subdirectory
  subroutine install_library(self, library, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Library target    
    type(build_target_t), intent(in) :: library
    !> Error handling
    type(error_t), allocatable, intent(out) :: error
    
    character(:), allocatable :: def_file, implib_file
    
    select case (library%target_type)
       case (FPM_TARGET_ARCHIVE)
          call self%install(library%output_file, self%libdir, error)
       case (FPM_TARGET_SHARED)
          call self%install(library%output_file, self%libdir, error)
          if (allocated(error)) return
          
          ! Handle shared library side-files only on Windows
          if (self%os==OS_WINDOWS) then 
            
            ! Try both compiler-dependent import library names
            implib_file = join_path(library%output_dir, library%package_name // ".dll.a")           
            if (exists(implib_file)) then 
                call self%install(implib_file, self%libdir, error)            
                if (allocated(error)) return
            else
                implib_file = join_path(library%output_dir, library%package_name // ".lib")
                if (exists(implib_file)) call self%install(implib_file, self%libdir, error)            
                if (allocated(error)) return
            endif

          end if
          
       case default 
          call fatal_error(error,"Installer error: "//library%package_name//" is a "// &
                                 FPM_TARGET_NAME(library%target_type)//", not a library")
          return        
    end select
    
  end subroutine install_library

  !> Install a test program in its correct subdirectory
  subroutine install_test(self, test, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the test executable
    character(len=*), intent(in) :: test
    !> Error handling
    type(error_t), allocatable, intent(out) :: error
    integer :: ll

    if (.not.os_is_unix(self%os)) then
        ll = len(test)
        if (test(max(1, ll-3):ll) /= ".exe") then
            call self%install(test//".exe", self%testdir, error)
            return
        end if
    end if

    call self%install(test, self%testdir, error)

  end subroutine install_test

  !> Install a header/module in its correct subdirectory
  subroutine install_header(self, header, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the header
    character(len=*), intent(in) :: header
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    call self%install(header, self%includedir, error)
  end subroutine install_header

  !> Install a module in its correct subdirectory
  subroutine install_module(self, module, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the module
    character(len=*), intent(in) :: module
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    call self%install(module, self%moduledir, error)
  end subroutine install_module

  !> Install a data file, or every file in a data directory, into
  !> `<datadir>/<package>` in the installation prefix. Each file keeps its path
  !> relative to the package root, so `data/table.dat` is installed to
  !> `<prefix>/<datadir>/<package>/data/table.dat`.
  subroutine install_data(self, package_name, entry, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Name of the package the data belongs to
    character(len=*), intent(in) :: package_name
    !> Path of the data file or directory, relative to the package root
    character(len=*), intent(in) :: entry
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    type(string_t), allocatable :: files(:)
    integer :: ii

    call check_data_entry(entry, error)
    if (allocated(error)) return

    if (.not.is_dir(entry)) then
      call self%install(entry, data_destination(self, package_name, entry), error)
      return
    end if

    call list_files(entry, files, recurse=.true.)
    do ii = 1, size(files)
      if (is_dir(files(ii)%s)) cycle
      call self%install(files(ii)%s, data_destination(self, package_name, files(ii)%s), error)
      if (allocated(error)) return
    end do

  end subroutine install_data

  !> Directory inside the prefix that receives the data file at `path`
  function data_destination(self, package_name, path) result(destination)
    !> Instance of the installer
    class(installer_t), intent(in) :: self
    !> Name of the package the data belongs to
    character(len=*), intent(in) :: package_name
    !> Path of the data file, relative to the package root
    character(len=*), intent(in) :: path
    character(len=:), allocatable :: destination

    character(len=:), allocatable :: dir

    dir = parent_dir(path)
    if (len(dir) == 0) then
      destination = join_path(self%datadir, package_name)
    else
      destination = join_path(self%datadir, package_name, dir)
    end if

  end function data_destination

  !> Check that a data entry of the install table is a path inside the package
  !> that exists
  subroutine check_data_entry(entry, error)
    !> Path of the data file or directory, relative to the package root
    character(len=*), intent(in) :: entry
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    character(len=:), allocatable :: path
    integer :: ii

    if (len_trim(entry) == 0) then
      call fatal_error(error, "Empty entry in the 'data' list of the install table")
      return
    end if

    ! Compare with '/' only, and pad so that a leading or trailing '..' is found
    path = '/'//entry//'/'
    do ii = 1, len(path)
      if (path(ii:ii) == '\') path(ii:ii) = '/'
    end do

    if (is_absolute_path(entry, is_unix=.true.) .or. is_absolute_path(entry, is_unix=.false.) &
        .or. entry(1:1) == '\' .or. index(path, '/../') > 0) then
      call fatal_error(error, "Data entry '"//entry//"' must be a path inside the package")
      return
    end if

    if (.not.exists(entry) .and. .not.is_dir(entry)) then
      call fatal_error(error, "Data entry '"//entry//"' listed in the install table does not exist")
      return
    end if

  end subroutine check_data_entry

  !> Install a generic file into a subdirectory in the installation prefix
  subroutine install(self, source, destination, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the original file
    character(len=*), intent(in) :: source
    !> Path to the destination inside the prefix
    character(len=*), intent(in) :: destination
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    character(len=:), allocatable :: install_dest

    install_dest = self%install_destination(destination)
    call self%make_dir(install_dest, error)
    if (allocated(error)) return

    if (self%verbosity > 0) then
      if (exists(install_dest)) then
        write(self%unit, '("# Update:", 1x, a, 1x, "->", 1x, a)') &
          source, install_dest
      else
        write(self%unit, '("# Install:", 1x, a, 1x, "->", 1x, a)') &
          source, install_dest
      end if
    end if

    ! Use force-copy to never prompt the user for overwrite if a package was already installed
    call self%run(self%copy//' "'//source//'" "'//install_dest//'"', error)

    if (allocated(error)) return

  end subroutine install
  
  !> Evaluate the installation path
  function install_destination(self, destination) result(install_dest)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Path to the destination inside the prefix
    character(len=*), intent(in) :: destination    
    
    character(len=:), allocatable :: install_dest

    install_dest = join_path(self%prefix, destination)
    if (os_is_unix(self%os)) then
      install_dest = unix_path(install_dest)
    else
      install_dest = windows_path(install_dest)
    end if    
    
  end function install_destination

  !> Create a new directory in the prefix
  subroutine make_dir(self, dir, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Directory to be created
    character(len=*), intent(in) :: dir
    !> Error handling
    type(error_t), allocatable, intent(out) :: error

    if (.not.exists(dir)) then
       if (self%verbosity > 1) then
          write(self%unit, '("# Dir:", 1x, a)') dir
       end if
       call mkdir(dir)
    end if
  end subroutine make_dir

  !> Run an installation command
  subroutine run(self, command, error)
    !> Instance of the installer
    class(installer_t), intent(inout) :: self
    !> Command to be launched
    character(len=*), intent(in) :: command
    !> Error handling
    type(error_t), allocatable, intent(out) :: error
    integer :: stat

    if (self%verbosity > 1) then
      write(self%unit, '("# Run:", 1x, a)') command
    end if
    call execute_command_line(command, exitstat=stat)

    if (stat /= 0) then
      call fatal_error(error, "Failed in command: '"//command//"'")
      return
    end if
  end subroutine run

end module fpm_installer
