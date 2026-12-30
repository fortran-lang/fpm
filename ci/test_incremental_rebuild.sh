#!/usr/bin/env bash
set -exo pipefail

# Test that incremental builds rebuild every target whose dependencies were rebuilt
# by an earlier run that did not rebuild the target itself (#1323)
# Usage: ./test_incremental_rebuild.sh [fpm_executable]

if [ "$1" ]; then
   fpm="$1"
else
   fpm=fpm
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# Run a command, and check that it prints the expected value
expect() {
    local expected="$1"
    shift
    "$@" > output.txt
    local result
    result="$(tr -d ' \r' < output.txt)"
    if [ "$result" != "$expected" ]; then
        echo "ERROR: '$*' printed '$result', expected '$expected'"
        exit 1
    fi
}

# Build that must fail
build_fails() {
    if "$fpm" build; then
        echo "ERROR: build was expected to fail"
        exit 1
    fi
}

module_a() {
    printf 'module a\ncontains\n  integer function f()\n    f = %s\n  end function\nend module\n' "$1" > src/a.f90
}

app_main() {
    printf 'program main\n  use a\n  print *, f(%s\nend program\n' "$1" > app/main.f90
}

echo "Test 1: link targets after a build that failed before linking"
for lib_type in default static shared; do
    mkdir -p "$work/link_$lib_type/src" "$work/link_$lib_type/app"
    pushd "$work/link_$lib_type"
    printf 'name = "link_%s"\n' "$lib_type" > fpm.toml
    if [ "$lib_type" != default ]; then
        printf '[library]\ntype = "%s"\n' "$lib_type" >> fpm.toml
    fi
    module_a 1
    app_main ')'
    "$fpm" build
    expect 1 "$fpm" run

    # Change the module and break the app: the module is compiled, the app is not linked
    module_a 2
    app_main ''
    build_fails

    # Fix the app, back to its last built source
    app_main ')'
    "$fpm" build
    expect 2 "$fpm" run
    popd
done
echo "✓ Link targets are rebuilt after a failed build"

echo "Test 2: objects using a module recompiled by a failed build"
mkdir -p "$work/objects/src" "$work/objects/app"
pushd "$work/objects"
printf 'name = "objects"\n' > fpm.toml
module_k() {
    printf 'module k\n  integer, parameter :: n = %s\nend module\n' "$1" > src/k.f90
}
# Uses k, so that it builds after k and before main
module_b() {
    printf 'module b\n  use k\ncontains\n  integer function g()\n    g = 0*n\n  end function\nend module%s\n' "$1" > src/b.f90
}
module_k 1
module_b ''
printf 'program main\n  use k\n  use b\n  print *, n + g()\nend program\n' > app/main.f90
"$fpm" build
expect 1 "$fpm" run

# Change k and break b: k is compiled, the build stops before main
module_k 2
module_b ' x'
build_fails

# Fix b, back to its last built source: main must be compiled against the new k
module_b ''
"$fpm" build
expect 2 "$fpm" run
popd
echo "✓ Dependent objects are rebuilt after a failed build"

echo "Test 3: tests left out of a build that recompiled their dependencies"
mkdir -p "$work/tests/src" "$work/tests/test"
pushd "$work/tests"
printf 'name = "tests"\n' > fpm.toml
module_k 1
printf 'program check\n  use k\n  print *, n\nend program\n' > test/check.f90
"$fpm" build --tests
expect 1 "$fpm" test

# `fpm build` compiles k, but not the test
module_k 2
"$fpm" build
"$fpm" build --tests
expect 2 "$fpm" test
popd
echo "✓ Tests are rebuilt after a build without them"

echo "Test 4: up-to-date project is not rebuilt"
pushd "$work/tests"
"$fpm" build --tests 2>&1 | tee build.log
grep -q "Project is up to date" build.log
popd
echo "✓ Up-to-date project is not rebuilt"

echo "Test 5: sources whose included files changed"
mkdir -p "$work/include/src" "$work/include/include" "$work/include/app"
pushd "$work/include"
printf 'name = "include"\n' > fpm.toml
printf 'module a\ncontains\n  integer function f()\n    include "a.inc"\n  end function\nend module\n' > src/a.f90
printf 'program main\n  use a\n  print *, f()\nend program\n' > app/main.f90
# a.inc includes b.inc from the include directory
include_a() {
    printf 'include "b.inc"\nf = f + %s\n' "$1" > src/a.inc
}
include_b() {
    printf 'f = 10*%s\n' "$1" > include/b.inc
}
include_a 1
include_b 1
"$fpm" build
expect 11 "$fpm" run
include_a 2
"$fpm" build
expect 12 "$fpm" run
include_b 2
"$fpm" build
expect 22 "$fpm" run
rm include/b.inc
build_fails
popd
echo "✓ Sources are rebuilt after their included files changed"

echo "Test 6: adding or removing blank lines triggers a rebuild"
mkdir -p "$work/blank_lines/app"
pushd "$work/blank_lines"
printf 'name = "blank_lines"\n' > fpm.toml
printf 'program main\n  print *, "ok"\nend program\n' > app/main.f90
"$fpm" build
printf 'program main\n\n\n\n  print *, "ok"\nend program\n' > app/main.f90
"$fpm" build > build.log 2>&1
if grep -q "Project is up to date" build.log; then
    echo "ERROR: adding blank lines did not trigger a rebuild"
    exit 1
fi
expect ok "$fpm" run
# Rebuilding without further changes is up to date
"$fpm" build > build.log 2>&1
grep -q "Project is up to date" build.log
printf 'program main\n  print *, "ok"\nend program\n' > app/main.f90
"$fpm" build > build.log 2>&1
if grep -q "Project is up to date" build.log; then
    echo "ERROR: removing blank lines did not trigger a rebuild"
    exit 1
fi
popd
echo "✓ Blank lines trigger a rebuild"

echo "All incremental rebuild tests passed"
