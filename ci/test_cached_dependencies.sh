#!/usr/bin/env bash
set -exo pipefail

# Test that a dependency which only another dependency asks for follows the
# manifest of that one, although build/cache.toml lists another revision
# Usage: ./test_cached_dependencies.sh [fpm_executable]

if [ "$1" ]; then
   fpm="$1"
else
   fpm=fpm
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"

# Commit all files of a repository and print the revision
commit() {
    git -C "$1" add .
    git -C "$1" -c user.name=fpm -c user.email=fpm@example.org commit -q -m "$2"
    git -C "$1" rev-parse HEAD
}

# Dependency "inner", whose function returns the given number
inner() {
    printf 'module inner\ncontains\n  integer function f()\n    f = %s\n  end function\nend module\n' "$1" > inner/src/inner.f90
    commit inner "$1"
}

# Dependency "outer", which asks for the given revision of "inner"
outer() {
    printf 'name = "outer"\n[dependencies]\ninner = { git = "../inner", rev = "%s" }\n' "$1" > outer/fpm.toml
    commit outer "$1"
}

# Project that asks for revisions of "outer" and, if given, of "inner"
main() {
    printf 'name = "main"\n[dependencies]\nouter = { git = "../outer", rev = "%s" }\n' "$1" > main/fpm.toml
    if [ "$2" ]; then
        printf 'inner = { git = "../inner", rev = "%s" }\n' "$2" >> main/fpm.toml
    fi
}

# Run the project and check what the function of "inner" returns
expect() {
    local result
    (cd main && "$fpm" run > ../output.txt)
    # Messages of fpm may come before or after the output of the program
    result="$(tr -d ' \r' < output.txt | grep -xE '[0-9]+' || true)"
    if [ "$result" != "$1" ]; then
        echo "ERROR: 'inner' returned '$result', expected '$1'"
        exit 1
    fi
}

mkdir -p inner/src outer/src main/app
git init -q inner
git init -q outer
printf 'name = "inner"\n' > inner/fpm.toml
printf 'module outer\n  use inner\nend module\n' > outer/src/outer.f90
printf 'program main\n  use outer\n  print *, f()\nend program\n' > main/app/main.f90

inner1="$(inner 1)"
inner2="$(inner 2)"
outer1="$(outer "$inner1")"
outer2="$(outer "$inner2")"

echo "Test 1: a changed dependency asks for another revision"
main "$outer1"
expect 1
main "$outer2"
expect 2

echo "Test 2: the project no longer overrides the revision"
main "$outer2" "$inner1"
expect 1
main "$outer2"
expect 2

echo "All cached dependency tests passed!"
