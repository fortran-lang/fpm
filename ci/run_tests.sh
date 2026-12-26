#!/usr/bin/env bash
set -ex

cd "$(dirname $0)/.."

if [ "$1" ]; then
   fpm="$1"
else
   fpm=fpm
fi

# Build example packages
pushd example_packages/
rm -rf ./*/build

dir=hello_world
"$fpm" build -C $dir
"$fpm" run -C $dir --target hello_world
"$fpm" run -C $dir/app

# An invalid FPM_JOBS stops fpm with an error
EXIT_CODE=0
jobs_out=$(FPM_JOBS=two "$fpm" build -C $dir 2>&1) || EXIT_CODE=$?
test $EXIT_CODE -eq 1
# fpm prints only its own message when it stops: no stop code or IEEE exception summary (#1411)
test "$(wc -l <<< "$jobs_out")" -eq 1
[[ "$jobs_out" == "<ERROR> "* ]]
list_err=$("$fpm" list 2>&1 >/dev/null)
test -z "$list_err"

# fpm export writes each requested file, and nothing else
rm -f $dir/manifest.json $dir/model.json $dir/dependencies.json $dir/filename
"$fpm" export -C $dir --manifest manifest.json
test -f $dir/manifest.json
test ! -e $dir/filename
"$fpm" export -C $dir --model model.json --dependencies dependencies.json
test -f $dir/model.json
test -f $dir/dependencies.json
test ! -e $dir/filename
rm $dir/manifest.json $dir/model.json $dir/dependencies.json

# fpm publish stops with an error, not a crash, when fpm.toml has no [build] table
publish_dir=$(mktemp -d)
mkdir "$publish_dir/src"
printf 'name = "pub"\nversion = "0.1.0"\nlicense = "MIT"\n' > "$publish_dir/fpm.toml"
EXIT_CODE=0
publish_out=$("$fpm" publish --dry-run -C "$publish_dir" 2>&1) || EXIT_CODE=$?
test $EXIT_CODE -eq 1
grep -q "module naming requirements" <<< "$publish_out"
rm -rf "$publish_dir"

# --verbose prints long flags and commands on one line, however fpm was compiled (#1405)
long_macro=FPM_VERBOSE_LINE_$(printf '%0100d' 0)
verbose_on_one_line() {
   grep -q "^ <INFO> COMPILER OPTIONS: .*-D$long_macro" <<< "$1" &&
   grep -q "^ + .*-D$long_macro" <<< "$1"
}
verbose_out=$("$fpm" build -C $dir --verbose --flag "-D$long_macro")
echo "$verbose_out"
verbose_on_one_line "$verbose_out"
# The check must reject the same output wrapped at 80 columns, as flang and Intel printed it
wrapped_out=$(awk '{ while (length($0) > 80) { print substr($0, 1, 80); $0 = " " substr($0, 81) } print }' <<< "$verbose_out")
if verbose_on_one_line "$wrapped_out"; then
  echo "The --verbose check does not catch output wrapped at 80 columns"
  exit 1
fi

# fpm publish writes fpm_model.json before git archive adds it to the tarball
archive_dir=$(mktemp -d)
mkdir "$archive_dir/src"
printf 'module pub\nend module pub\n' > "$archive_dir/src/pub.f90"
printf 'name = "pub"\nversion = "0.1.0"\nlicense = "MIT"\n[build]\nmodule-naming = true\n' > "$archive_dir/fpm.toml"
git -C "$archive_dir" init -q
git -C "$archive_dir" add .
git -C "$archive_dir" -c user.name=fpm -c user.email=fpm@example.com commit -q -m init
archive_out=$("$fpm" publish --token abc --dry-run -C "$archive_dir")
grep -q "Dry run successful" <<< "$archive_out"
rm -rf "$archive_dir"

pushd hello_fpm
"$fpm" build
"$fpm" run --target hello_fpm
popd

pushd circular_test
"$fpm" build
popd

pushd circular_example
"$fpm" build
popd

pushd nonintrinsic
"$fpm" build
popd

pushd hello_complex
"$fpm" build
"$fpm" test
"$fpm" run --target say_Hello
"$fpm" run --target say_goodbye
"$fpm" test --target greet_test
"$fpm" test --target farewell_test
popd

pushd hello_complex_2
"$fpm" build
"$fpm" run --target say_hello_world
"$fpm" run --target say_goodbye
"$fpm" test --target greet_test
"$fpm" test --target farewell_test
popd

pushd with_examples
"$fpm" build
"$fpm" run --example --target demo-prog
"$fpm" run --target demo-prog
popd

pushd many_examples

"$fpm" run --example --all
test -e demo1.txt
test -e demo2.txt
popd

# Test building individual targets
pushd many_targets
cases=( "1" "2" "3" )
targets=( "run" "example" "test" )
cmdrun=( "run --target" "run --example" "test --target" )
for j in {0..2}
do
   for i in {0..2}
   do
      rm -f *.txt
      this=${cases[$i]}
      others=${cases[@]/$this}
      filename=${targets[$j]}$this
      echo "$filename"
      "$fpm" ${cmdrun[$j]} $filename
      test -e $filename.txt
      # non-i-th tests should not have run
      for k in ${others[@]}
      do
         test ! -e ${targets[$k]}$k.txt
      done
   done
done

# Test building all targets and with runner
if [[ "$(which time)" ]]; then
targets=( "run" "run --example" "test" )
names=( "run" "example" "test" )
cmdrun=( " " " --runner time" )
for j in {0..2}
do
  for i in {0..1}
  do
    rm -f *.txt
    "$fpm" ${targets[$j]}${cmdrun[$i]}
    # all targets should have run
    for k in ${cases[@]}
    do
       test -e ${names[$j]}$k.txt
    done
  done
done
fi
popd


pushd auto_discovery_off
"$fpm" build
"$fpm" run --target auto_discovery_off
"$fpm" test --target my_test
test ! -x ./build/*_*/app/unused
test ! -x ./build/*_*/test/unused_test
popd

pushd auto_with_nondefault_main
"$fpm" build
"$fpm" install --prefix=./installed
test -x ./installed/bin/non_default_name
popd

pushd tree_shake
"$fpm" build
"$fpm" run
"$fpm" test
test ! -e ./build/*_*/tree_shake/src_farewell_m.f90.o
test ! -e ./build/*_*/tree_shake/src_farewell_m.f90.o.log
popd

pushd submodule_tree_shake
"$fpm" run
test ! -e ./build/*_*/submodule_tree_shake/src_parent_unused.f90.o
test ! -e ./build/*_*/submodule_tree_shake/src_parent_unused.f90.o.log
test ! -e ./build/*_*/submodule_tree_shake/src_child_unused.f90.o
test ! -e ./build/*_*/submodule_tree_shake/src_child_unused.f90.o.log
popd

pushd version_file
"$fpm" build
"$fpm" run
popd

pushd include_directory_with_spaces
"$fpm" run
popd

pushd with_c
"$fpm" build
"$fpm" run --target with_c
popd

pushd submodules
"$fpm" build
popd

pushd submodule_same_name
"$fpm" run
popd

pushd app_with_submodule
"$fpm" run --all
popd

pushd program_with_module
"$fpm" build
"$fpm" run --target Program_with_module
popd

pushd program_with_cpp_guarded_module
"$fpm" build
"$fpm" run 
popd

# link_executable links gomp, GCC's OpenMP runtime
if [[ "$FPM_FC" != *flang* ]]; then
   pushd link_executable
   "$fpm" build
   "$fpm" run --target gomp_test
   popd
fi

# Link libraries follow the objects and the package archive (#1441): GNU ld skips a
# static library placed before the code that calls it
pushd link_order
rm -rf ext/build installed
pushd ext
"$fpm" install --prefix ../installed
popd
"$fpm" run --target by_flag --link-flag "-Linstalled/lib -lext"
"$fpm" run --target by_link --link-flag "-Linstalled/lib"
rm -rf ext/build installed
popd

pushd fortran_includes
"$fpm" build
popd

pushd c_includes
"$fpm" build
popd

pushd c_header_only
"$fpm" build
popd

pushd c_main
"$fpm" run
popd

pushd c_main_preprocess
"$fpm" build --c-flag "-DVAL"
popd

pushd app_with_c
"$fpm" run
popd

pushd hello_fpm_path
"$fpm" run
popd

pushd preprocess_cpp
"$fpm" build
popd

pushd preprocess_cpp_c
"$fpm" run
popd

pushd preprocess_cpp_deps
"$fpm" build
popd

pushd preprocess_cpp_suffix
"$fpm" run
popd

pushd preprocess_per_dependency
"$fpm" run

# Build again: the dependency's preprocess table is read back from the
# cache, so the dependency must not be seen as changed
"$fpm" build > rebuild.log 2>&1
if grep -q "Dependency change detected" rebuild.log; then
  echo "Dependency with a preprocess table was seen as changed on rebuild";
  exit 1;
fi
popd

pushd preprocess_fypp
FPM_FYPP="${PYTHON:-python} -m fypp" "$fpm" run --target fypp_app
"$fpm" test

include_backup=$(mktemp)
cp "include files/fypp_include.inc" "$include_backup"
restore_fypp_include() {
   cp "$include_backup" "include files/fypp_include.inc"
   rm -f "$include_backup"
}
trap restore_fypp_include EXIT
printf '%s\n' '    integer, parameter :: included_value = 20' > "include files/fypp_include.inc"
"$fpm" build
grep -q "included_value = 20" build/preprocess/preprocess_fypp/src/fypp_module.F90
restore_fypp_include
trap - EXIT

printf '%s\n' 'module duplicate_fypp_source' 'end module duplicate_fypp_source' > src/fypp_module.F90
if "$fpm" build > twin.log 2>&1; then
   echo "A same-name .F90 and .fypp pair should fail with a diagnostic"
   exit 1
fi
grep -q "same-name Fortran source" twin.log
rm -f src/fypp_module.F90 twin.log
"$fpm" test
popd

pushd preprocess_fypp_stdlib
"$fpm" run
popd

pushd preprocess_hello
"$fpm" build
popd

pushd fpm_test_exe_issues
"$fpm" build
popd

pushd cpp_files
"$fpm" test --verbose 
popd

# Test Fortran features
for feature in free-form fixed-form implicit-typing implicit-external
do
  pushd $feature
  "$fpm" run
  popd
done

# Test app exit codes
pushd fpm_test_exit_code
"$fpm" build

# odd number -> success!
EXIT_CODE=0
"$fpm" run -- 1 || EXIT_CODE=$?
test $EXIT_CODE -eq 0

# even number -> error 3
EXIT_CODE=0
"$fpm" run -- 512 || EXIT_CODE=$?
test $EXIT_CODE -eq 3

# even number -> error 3
EXIT_CODE=0
"$fpm" run -- 0 || EXIT_CODE=$?
test $EXIT_CODE -eq 3

# not an integer -> error 2
EXIT_CODE=0
"$fpm" run -- 3.1415 || EXIT_CODE=$?
if [[ "$FPM_FC" == "ifx" ]]; then
   test $EXIT_CODE -eq 0  # ifx does not return error code on non-integer input
else
   test $EXIT_CODE -eq 2
fi

# not a number -> error 2
EXIT_CODE=0
"$fpm" run -- notanumber || EXIT_CODE=$?
test $EXIT_CODE -eq 2

# no arguments -> error 1
EXIT_CODE=0
"$fpm" run || EXIT_CODE=$?
test $EXIT_CODE -eq 1
popd

# test dependency priority
pushd dependency_priority

# first build should run OK
EXIT_CODE=0
"$fpm" run || EXIT_CODE=$?
test $EXIT_CODE -eq 0

"$fpm" build --verbose

# Build again, should update nothing
"$fpm" build --verbose > build.log
if [[ -n "$(grep Update build.log)" ]]; then
  echo "Some dependencies were updated that should not be";
  exit 1;
fi

# Request update --clean, should update all dependencies
"$fpm" update --clean --verbose > update.log
if [[ -z "$(grep Update update.log)" ]]; then
  echo "No updated dependencies after 'fpm update --clean'";
  exit 1;
fi

# Test that no files are lost during multiple `install`s
# including overwriting the same install
"$fpm" install --prefix a
"$fpm" install --prefix a
"$fpm" install --prefix a
"$fpm" install --prefix b
"$fpm" install --prefix c

popd

# Test shared library dependencies
pushd shared_lib
"$fpm" build --verbose || EXIT_CODE=$?
test $EXIT_CODE -eq 0
popd

pushd shared_lib_extra
"$fpm" build || EXIT_CODE=$?
test $EXIT_CODE -eq 0
popd

pushd shared_lib_empty
"$fpm" build
"$fpm" run
"$fpm" test
popd

pushd static_lib_empty
"$fpm" build
"$fpm" run
"$fpm" test
popd

pushd shared_app_only
"$fpm" test || EXIT_CODE=$?
test $EXIT_CODE -eq 0
popd

# Static library dependencies
pushd static_app_only
"$fpm" test || EXIT_CODE=$?
test $EXIT_CODE -eq 0
popd

# Test custom module directory
pushd custom_module_dir
"$fpm" build
rm -rf ./test_custom_install
"$fpm" install --prefix ./test_custom_install
# Verify modules are installed in custom directory
test -f ./test_custom_install/custom_modules/greeting.mod
test -f ./test_custom_install/custom_modules/math_utils.mod
# Verify library is still installed normally
test -f ./test_custom_install/lib/libcustom-module-dir.a
# Clean up
rm -rf ./test_custom_install
popd

# Test both shared and static library types
pushd both_lib_types
"$fpm" build
"$fpm" install --prefix=.
# Check that exactly 2 libboth_lib_types library files were installed
test $(ls lib/libboth_lib_types* | wc -l) -eq 2
popd

# Test custom build directory functionality 
bash "../ci/test_custom_build_dir.sh" "$fpm" hello_world

# Test FPM features functionality
echo "=== Testing FPM Features Functionality ==="
bash "../ci/test_features.sh" "$fpm"

# Test incremental rebuilds after failed or partial builds
bash "../ci/test_incremental_rebuild.sh" "$fpm"

# Preserve dots in executable names in both list-output paths
bash "../ci/test_dotted_executable_names.sh" "$fpm"

# Test archives and executables made in parallel
bash "../ci/test_parallel_link.sh" "$fpm"

# Test fpm processes running at the same time on one package
bash "../ci/test_concurrent_builds.sh" "$fpm"

# Cleanup
rm -rf ./*/build
