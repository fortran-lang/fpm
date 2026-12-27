program main

! for each set of command options, call this command recursively which will print the resulting parameters with a
! given test command CMD from the TEST() array.
!
! Then read the expected values as a NAMELIST group from the test array and compare the expected
! results with the actual results.
!
! the PARSE() subroutine is a copy of the app/main.f90 program except it creates and writes a NAMELIST file instead
! of actually calling the subcommands.
!
! The program will exit with a non-zero status if any of the tests fail

use, intrinsic :: iso_fortran_env, only : compiler_version, compiler_options
implicit none

! convenient arbitrary sizes for test

! assuming no name over 15 characters to make output have shorter lines
integer,parameter                    :: max_names=10
character(len=15),allocatable        :: name(:)
! Fixed size: NAG 7.2 writes garbage after the names if this is an allocatable array
character(len=15)                    :: act_name(max_names)  ; namelist/act_cli/act_name
character(len=15),allocatable        :: features(:),act_features(:) ; namelist/act_cli/act_features

character(len=:),allocatable         :: command
character(len=:),allocatable         :: cmd
integer                              :: cstat, estat
integer                              :: act_cstat, act_estat
integer                              :: i, ios
logical                              :: w_e,act_w_e          ; namelist/act_cli/act_w_e
logical                              :: w_t,act_w_t          ; namelist/act_cli/act_w_t
logical                              :: c_s,act_c_s          ; namelist/act_cli/act_c_s
logical                              :: c_a,act_c_a          ; namelist/act_cli/act_c_a
logical                              :: c_t,act_c_t          ; namelist/act_cli/act_c_t
logical                              :: c_apps,act_c_apps    ; namelist/act_cli/act_c_apps
logical                              :: c_ex,act_c_ex        ; namelist/act_cli/act_c_ex
logical                              :: reg_c,act_reg_c      ; namelist/act_cli/act_reg_c
logical                              :: show_v,act_show_v    ; namelist/act_cli/act_show_v
logical                              :: show_u_d,act_show_u_d; namelist/act_cli/act_show_u_d
logical                              :: dry_run,act_dry_run  ; namelist/act_cli/act_dry_run
character(len=:), allocatable        :: token, act_token     ; namelist/act_cli/act_token
integer                              :: jobs,act_jobs        ; namelist/act_cli/act_jobs

character(len=:), allocatable        :: profile,act_profile  ; namelist/act_cli/act_profile
character(len=:), allocatable        :: args,act_args        ; namelist/act_cli/act_args
logical                              :: status_only          ! only check the exit status (e.g. "list" stops after printing)
namelist/expected/cmd,cstat,estat,w_e,w_t,c_s,c_a,c_t,c_apps,c_ex,reg_c,name,features,profile,args,show_v,show_u_d,dry_run,token, &
                 & jobs,status_only
integer                              :: lun
logical,allocatable                  :: tally(:)
logical,allocatable                  :: subtally(:)
character(len=256)                   :: message

! table of arguments to pass to program and expected non-default values for that execution in NAMELIST group format
character(len=*),parameter           :: tests(*)= [ character(len=256) :: &

'CMD="new",                                           ESTAT=1,', &
!'CMD="new -unknown",                                  ESTAT=2,', &
'CMD="new my_project another yet_another -test", ESTAT=2,', &
'CMD="new my_project --app",                          W_E=T,       NAME="my_project",',  &
'CMD="new my_project --app --test",                   W_E=T,W_T=T, NAME="my_project",',  &
'CMD="new my_project --test",                               W_T=T, NAME="my_project",',  &
'CMD="new my_project",                                W_E=T,W_T=T, NAME="my_project",',  &

'CMD="run",                                                                                               ', &
'CMD="run my_project",                                             NAME="my_project",                     ', &
'CMD="run proj1 p2 project3",                                      NAME="proj1","p2","project3",          ', &
'CMD="run proj1 p2 project3 --profile debug",                      NAME="proj1","p2","project3",profile="debug",', &
'CMD="run proj1 p2 project3 --profile release",                    NAME="proj1","p2","project3",profile="release",', &
'CMD="run proj1 p2 project3 --profile release -- arg1 -x ""and a long one""", &
   &NAME="proj1","p2","project3",profile="release",ARGS="""arg1"" ""-x"" ""and a long one""",                         ', &

'CMD="test",                                                                                              ', &
'CMD="test my_project",                                            NAME="my_project",                     ', &
'CMD="test proj1 p2 project3",                                     NAME="proj1","p2","project3",          ', &
'CMD="test proj1 p2 project3 --profile debug",                     NAME="proj1","p2","project3",profile="debug",', &
'CMD="test proj1 p2 project3 --profile release",                   NAME="proj1","p2","project3",profile="release",', &
'CMD="test proj1 p2 project3 --profile release -- arg1 -x ""and a long one""", &
   &NAME="proj1","p2","project3",profile="release",ARGS="""arg1"" ""-x"" ""and a long one""",                         ', &

'CMD="build",                                                      NAME=, profile="",features=,ARGS="",', &
'CMD="build --profile release",                                    NAME=, profile="release",features=,ARGS="",', &
'CMD="build --features debug,mpi",                                 NAME=, profile="",features="debug","mpi",ARGS="",', &
'CMD="build --features single_feature",                            NAME=, profile="",features="single_feature",ARGS="",', &
'CMD="test --features debug,openmp",                               NAME=, profile="",features="debug","openmp",ARGS="",', &

'CMD="clean",                                                      NAME=, ARGS="",', &
'CMD="clean --skip",                                        C_S=T, NAME=, ARGS="",', &
'CMD="clean --all",                                         C_A=T, NAME=, ARGS="",', &
'CMD="clean --yes",                                         C_S=T, NAME=, ARGS="",', &
'CMD="clean -y",                                            C_S=T, NAME=, ARGS="",', &
'CMD="clean -y --all",                                C_S=T, C_A=T, NAME=, ARGS="",', &
'CMD="clean --test",                                        C_T=T, NAME=, ARGS="",', &
'CMD="clean --apps",                                     C_APPS=T, NAME=, ARGS="",', &
'CMD="clean --examples",                                    C_EX=T, NAME=, ARGS="",', &
'CMD="clean --test --apps",                           C_T=T, C_APPS=T, NAME=, ARGS="",', &
'CMD="clean --registry-cache",                            REG_C=T, NAME=, ARGS="",', &
'CMD="publish --token abc --show-package-version",       SHOW_V=T, NAME=, token="abc",ARGS="",', &
'CMD="publish --token abc --show-upload-data",           SHOW_U_D=T, NAME=, token="abc",ARGS="",', &
'CMD="publish --token abc --dry-run",                    DRY_RUN=T, NAME=, token="abc",ARGS="",', &
'CMD="publish --token abc",                                        NAME=, token="abc",ARGS="",', &

! subcommands without positional arguments reject them, but still take flags followed by values
'CMD="build foo",                                     ESTAT=1,', &
'CMD="build --tests foo",                             ESTAT=1,', &
'CMD="build --flag ""-O2 -g"" --profile release",                  NAME=, profile="release",features=,ARGS="",', &
'CMD="install foo",                                   ESTAT=1,', &
'CMD="install --prefix ./installed --flag ""-O2""",                NAME=, ARGS="",', &
'CMD="list foo",                                      ESTAT=1,', &
'CMD="list --list",                                   STATUS_ONLY=T,', &
'CMD="export foo",                                    ESTAT=1,', &
'CMD="export --manifest manifest.json --flag ""-O2""",             NAME=, ARGS="",', &
'CMD="clean --all foo",                               ESTAT=1,', &
'CMD="clean --skip --config-file cfg.toml",                 C_S=T, NAME=, ARGS="",', &
'CMD="publish foo",                                   ESTAT=1,', &
'CMD="publish --token abc --flag ""-O2""",                         NAME=, token="abc",ARGS="",', &

! number of targets to build at once
'CMD="build --jobs 4",                                             NAME=, JOBS=4, ARGS="",', &
'CMD="build -j 2 --profile release",                               NAME=, JOBS=2, profile="release",ARGS="",', &
'CMD="build -j 0",                                                 NAME=, JOBS=0, ARGS="",', &
'CMD="run -j 3 my_project",                                        NAME="my_project", JOBS=3,', &
'CMD="test --jobs 1",                                              JOBS=1,', &
'CMD="install -j 8 --prefix ./installed",                          NAME=, JOBS=8, ARGS="",', &
'CMD="build --jobs=3",                                             NAME=, JOBS=3, ARGS="",', &
'CMD="build -j",                                                   NAME=, JOBS=0, ARGS="",', &
'CMD="build -j --profile release",                                 NAME=, JOBS=0, profile="release",ARGS="",', &
'CMD="run my_project -j",                                          NAME="my_project", JOBS=0,', &
'CMD="test -j -- -j4",                                             JOBS=0, ARGS="""-j4""",', &
'CMD="build --jobs -1",                               ESTAT=1,', &
'CMD="build --jobs two",                              ESTAT=1,', &
'CMD="build -j 1.5",                                  ESTAT=1,', &
'CMD="build --jobs",                                  ESTAT=1,', &
'CMD="build --jobs --profile release",                ESTAT=1,', &
'CMD="build --jobs=",                                 ESTAT=1,', &
'CMD="build -j4",                                     ESTAT=1,', &
'CMD="build -jv",                                     ESTAT=1,', &
'CMD="run -j my_project",                             ESTAT=1,', &
' ' ]
character(len=256) :: readme(3)

readme(1)='&EXPECTED'  ! top and bottom line for a NAMELIST group read from TEST() used to set the expected values
readme(3)=' /'
tally=[logical ::]     ! an array that tabulates the command test results as pass or fail.

if(command_argument_count()==0)then  ! assume if called with no arguments to do the tests. This means you cannot
                                       ! have a test of no parameters. Could improve on this.
                                       ! if called with parameters assume this is a test and call the routine to
                                       ! parse the resulting values after calling the CLI command line parser
                                       ! and write the NAMELIST group so it can be read and tested against the
                                       ! expected results
   write(*,*)'start tests of the CLI command line parser'
   command=repeat(' ',4096)
   call get_command_argument(0,command)
   command=trim(command)
   write(*,*)'command=',command

   do i=1,size(tests)
      if(tests(i)==' ')then
         open(file='_test_cli',newunit=lun,delim='quote')
         close(unit=lun,status='delete')
         exit
      endif
      ! blank out name group EXPECTED
      name=[(repeat(' ',len(name)),i=1,max_names)] ! the words on the command line sans the subcommand name
      if(.not.allocated(features)) allocate(character(len=15) :: features(max_names))
      features=[(repeat(' ',15),i=1,max_names)] ! the features on the command line
      profile=''                     ! --profile PROF
      w_e=.false.                    ! --app
      w_t=.false.                    ! --test
      c_s=.false.                    ! --skip
      c_a=.false.                    ! --all
      reg_c=.false.                  ! --registry-cache
      show_v=.false.                 ! --show-package-version
      show_u_d=.false.               ! --show-upload-data
      dry_run=.false.                ! --dry-run
      token=''                       ! --token TOKEN
      jobs=0                         ! --jobs N
      args=repeat(' ',132)           ! -- ARGS
      cmd=repeat(' ',132)            ! the command line arguments to test
      cstat=0                        ! status values from EXECUTE_COMMAND_LINE()
      estat=0
      status_only=.false.
      readme(2)=' '//tests(i)        ! select command options to test for CMD and set nondefault expected values
      read(readme,nml=expected)

      write(*,'(*(g0))')'START:  TEST ',i,' CMD=',trim(cmd)
      ! call this program which will crack command line and write results to scratch file _test_cli
      call execute_command_line(command//' '//trim(cmd),cmdstat=act_cstat,exitstat=act_estat)
      ! NAG returns the raw wait status, in which a program that exits with n reads n*256
      if(act_estat>255.and.modulo(act_estat,256)==0) act_estat=act_estat/256
      if(cstat==act_cstat.and.estat==act_estat)then
          if(estat==0.and..not.status_only)then
             open(file='_test_cli',newunit=lun,delim='quote')
             act_name=[(repeat(' ',len(act_name)),i=1,max_names)]
             if(.not.allocated(act_features)) allocate(character(len=15) :: act_features(max_names))
             act_features=[(repeat(' ',15),i=1,max_names)]
             act_profile=''
             act_w_e=.false.
             act_w_t=.false.
             act_c_s=.false.
             act_c_a=.false.
             act_reg_c=.false.
             act_show_v=.false.
             act_show_u_d=.false.
             act_dry_run=.false.
             act_token=''
             act_jobs=0
             act_args=repeat(' ',132)
             read(lun,nml=act_cli,iostat=ios,iomsg=message)
             if(ios/=0)then
                write(*,'(a)')'ERROR:',trim(message)
             endif
             close(unit=lun)
             ! compare results to expected values
             subtally=[logical ::]
             call test_test('NAME',all(act_name==name))
             call test_test('FEATURES',all(act_features==features))
             call test_test('PROFILE',act_profile==profile)
             call test_test('SKIP',act_c_s.eqv.c_s)
             call test_test('ALL',act_c_a.eqv.c_a)
             call test_test('REGISTRY-CACHE',act_reg_c.eqv.reg_c)
             call test_test('WITH_EXPECTED',act_w_e.eqv.w_e)
             call test_test('WITH_TESTED',act_w_t.eqv.w_t)
             call test_test('WITH_TEST',act_w_t.eqv.w_t)
             call test_test('SHOW-PACKAGE-VERSION',act_show_v.eqv.show_v)
             call test_test('SHOW-UPLOAD-DATA',act_show_u_d.eqv.show_u_d)
             call test_test('DRY-RUN',act_dry_run.eqv.dry_run)
             call test_test('TOKEN',act_token==token)
             call test_test('JOBS',act_jobs==jobs)
             call test_test('ARGS',act_args==args)
             if(all(subtally))then
                write(*,'(*(g0))')'PASSED: TEST ',i,' STATUS: expected ',cstat,' ',estat,' actual ',act_cstat,' ',act_estat,&
                & ' for [',trim(cmd),']'
                tally=[tally,.true.]
             else
                write(*,'(*(g0))')'FAILED: TEST ',i,' STATUS: expected ',cstat,' ',estat,' actual ',act_cstat,' ',act_estat,&
                & ' for [',trim(cmd),']'
                print '(4a)', &
                   'This file was compiled by ', &
                   compiler_version(),           &
                   ' using the options ',        &
                   compiler_options()
                write(*,nml=act_cli,delim='quote')
                tally=[tally,.false.]
             endif
          else
             write(*,'(*(g0))')'PASSED: TEST ',i,' EXPECTED STATUS: expected ',cstat,' ',estat, &
             ' actual ',act_cstat,' ',act_estat,' for [',trim(cmd),']'
             tally=[tally,.true.]
          endif
      else
          write(*,'(*(g0))')'FAILED: TEST ',i,'BAD STATUS: expected ',cstat,' ',estat,' actual ',act_cstat,' ',act_estat,&
          ' for [',trim(cmd),']'
          tally=[tally,.false.]
      endif
   enddo
   ! write up total results and if anything failed exit with a non-zero status
   write(*,'(*(g0))')'TALLY;',tally
   if(all(tally))then
      write(*,'(*(g0))')'PASSED: all ',count(tally),' tests passed '
   else
      write(*,*)'FAILED: PASSED=',count(tally),' FAILED=',count(.not.tally)
      stop 4
   endif
else
   ! call this program with arguments
   !=============================================
   debugit: block
   integer :: j, ilen
   character(len=256) :: big_argument
   write(*,*)'arguments seen directly by program'
   do j=1,command_argument_count()
      call get_command_argument(number=j,value=big_argument,length=ilen)
      write(*,'(*(g0))')j,'[',big_argument(:ilen),']'
   enddo
   end block debugit
   !=============================================
   call parse()
   ! Write the group here and not in parse(): NAG 7.2 generates invalid C for a namelist
   ! write of a host-associated group in an internal procedure.
   ! A long record keeps the group on one line: LLVM Flang may otherwise split a
   ! doubled quote across records, which it then cannot read back.
   open(file='_test_cli',newunit=lun,delim='quote',recl=4096)
   write(lun,nml=act_cli,delim='quote')
   close(unit=lun)
endif

contains

subroutine test_test(name,tst)
character(len=*) :: name
logical,intent(in) :: tst
   !!write(*,'(*(g0,1x))')'        SUBTEST ',name,' ',merge('PASSED','FAILED',tst)
   subtally=[subtally,tst]
end subroutine test_test

subroutine parse()
! all the extended types for settings from the main program
use fpm_command_line, only: &
        fpm_cmd_settings, &
        fpm_new_settings, &
        fpm_build_settings, &
        fpm_run_settings, &
        fpm_test_settings, &
        fpm_clean_settings, &
        fpm_install_settings, &
        get_command_line_settings, &
        fpm_publish_settings
use fpm, only: cmd_run, cmd_clean
use fpm_cmd_install, only: cmd_install
use fpm_cmd_new, only: cmd_new
use fpm_cmd_publish, only: cmd_publish
class(fpm_cmd_settings), allocatable :: cmd_settings
! duplicates the calls as seen in the main program for fpm
call get_command_line_settings(cmd_settings)

act_name=''
allocate(character(len=15) :: act_features(max_names))
act_features=[(repeat(' ',15),i=1,max_names)]
act_args=''
act_w_e=.false.
act_w_t=.false.
act_c_s=.false.
act_c_a=.false.
act_reg_c=.false.
act_show_v=.false.
act_show_u_d=.false.
act_dry_run=.false.
act_token=''
act_profile=''
act_jobs=0

select type(settings=>cmd_settings)
class is (fpm_build_settings)
    act_jobs=settings%jobs
end select

select type(settings=>cmd_settings)
type is (fpm_new_settings)
    act_w_e=settings%with_executable
    act_w_t=settings%with_test
    act_name(1)=settings%name
type is (fpm_build_settings)
    if (allocated(settings%profile)) act_profile=settings%profile
    if (allocated(settings%features)) then
        do i = 1, min(size(settings%features),size(act_features))
            act_features(i) = settings%features(i)%s
        end do
    end if
type is (fpm_run_settings)
    if (allocated(settings%profile)) act_profile=settings%profile
    if (allocated(settings%features)) then
        do i = 1, min(size(settings%features),size(act_features))
            act_features(i) = settings%features(i)%s
        end do
    end if
    act_name(:size(settings%name))=settings%name
    if (allocated(settings%args)) act_args=settings%args
type is (fpm_test_settings)
    if (allocated(settings%profile)) act_profile=settings%profile
    if (allocated(settings%features)) then
        do i = 1, min(size(settings%features),size(act_features))
            act_features(i) = settings%features(i)%s
        end do
    end if
    act_name(:size(settings%name))=settings%name
    if (allocated(settings%args)) act_args=settings%args
type is (fpm_clean_settings)
    act_c_s=settings%clean_skip
    act_c_a=settings%clean_all
    act_c_t=settings%clean_test
    act_c_apps=settings%clean_apps
    act_c_ex=settings%clean_examples
    act_reg_c=settings%registry_cache
type is (fpm_install_settings)
type is (fpm_publish_settings)
    act_show_v=settings%show_package_version
    act_show_u_d=settings%show_upload_data
    act_dry_run=settings%is_dry_run
    act_token=settings%token
end select

end subroutine parse

end program main
