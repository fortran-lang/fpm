#!/usr/bin/env bash
set -exo pipefail

# Test script for FPM features functionality
# Usage: ./test_features.sh [fpm_executable]
# Note: This script should be run from the repo root or integrated into run_tests.sh

if [ "$1" ]; then
   fpm="$1"
else
   # Default to the fpm passed from run_tests.sh or system fpm
   fpm="${fpm:-fpm}"
fi

echo "Testing FPM features functionality"

echo "=== Testing features_demo package ==="

# Test 1: Basic features - debug feature
pushd "features_demo"
echo "Test 1: Basic debug feature"
rm -rf build
"$fpm" run --features debug > output.txt
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled"; exit 1; }
echo "✓ Debug feature works"

# Test 2: Profile usage - development profile (includes debug)
echo "Test 2: Development profile (debug feature)"
rm -rf build
"$fpm" run --profile development --target features_demo > output.txt
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled in development profile"; exit 1; }
echo "✓ Development profile works"

# Test 3: Multiple features
echo "Test 3: Multiple features (debug + openmp)"
rm -rf build
"$fpm" run --features debug,openmp --target features_demo > output.txt
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled with multiple features"; exit 1; }
grep -q "OpenMP support enabled" output.txt || { echo "ERROR: OpenMP not enabled with multiple features"; exit 1; }
echo "✓ Multiple features work"

# Test 4: Feature-specific executable (debug_demo only available with debug feature)
echo "Test 4: Feature-specific executable"
rm -rf build
"$fpm" run --features debug --target debug_demo > output.txt
grep -q "Debug Demo Program" output.txt || { echo "ERROR: Debug Demo Program not found"; exit 1; }
grep -q "Debug mode: ON" output.txt || { echo "ERROR: Debug mode not ON in debug_demo"; exit 1; }
echo "✓ Feature-specific executable works"

# Test 5: Profile with multiple features - production profile (release + openmp)
echo "Test 5: Production profile (release + openmp)"
rm -rf build
"$fpm" run --profile production --target features_demo > output.txt
grep -q "RELEASE mode enabled" output.txt || { echo "ERROR: RELEASE mode not enabled in production profile"; exit 1; }
grep -q "OpenMP support enabled" output.txt || { echo "ERROR: OpenMP not enabled in production profile"; exit 1; }
# Should NOT have debug
if grep -q "DEBUG mode enabled" output.txt; then
    echo "ERROR: DEBUG mode should not be enabled in production profile"
    exit 1
fi
echo "✓ Production profile works"

# Test 6: No features - baseline behavior
echo "Test 6: No features (baseline)"
rm -rf build
"$fpm" run --target features_demo > output.txt
# Should have neither DEBUG nor RELEASE without explicit features
if grep -q "DEBUG mode enabled" output.txt; then
    echo "ERROR: DEBUG mode should not be enabled in baseline"
    exit 1
fi
if grep -q "RELEASE mode enabled" output.txt; then
    echo "ERROR: RELEASE mode should not be enabled in baseline"
    exit 1
fi
if ! grep -q "Features: NONE" output.txt && ! grep -q "Demo completed successfully" output.txt; then
    echo "ERROR: Expected baseline features output not found"
    exit 1
fi
echo "✓ Baseline (no features) works"

# Test 7: Error handling - invalid feature
echo "Test 7: Error handling for invalid feature"
rm -rf build
if ! "$fpm" run --features nonexistent --target features_demo > /dev/null 2>&1; then
    echo "Correctly rejected invalid feature"
else
    echo "ERROR: Should reject invalid feature" && exit 1
fi

# Test 8: Error handling - invalid profile  
echo "Test 8: Error handling for invalid profile"
rm -rf build
if ! "$fpm" run --profile nonexistent --target features_demo > /dev/null 2>&1; then
    echo "Correctly rejected invalid profile"  
else
    echo "ERROR: Should reject invalid profile" && exit 1
fi

# Test 9: Features and profile mutual exclusion
echo "Test 9: Features and profile mutual exclusion"
rm -rf build
if ! "$fpm" run --features debug --profile development --target features_demo > /dev/null 2>&1; then
    echo "Correctly rejected features + profile combination"
else
    echo "ERROR: Should reject features + profile combination" && exit 1  
fi

# Cleanup
rm -rf build output.txt build_list.txt
popd

echo "=== Testing features_with_dependency package ==="

# Test dependency features
pushd "features_with_dependency"

# RE-ENABLE AFTER MERGING fpm WITH CPP PARSING PR
# Test 10: No features - should show NONE for both local and dependency
# echo "Test 10: Dependency package without features"
rm -rf build
#"$fpm" run | tee output.txt
# grep -q "NONE - no local features active" output.txt || { echo "ERROR: Local features NONE message not found"; exit 1; }
# grep -q "Features: NONE" output.txt || { echo "ERROR: Features NONE not found in dependency test"; exit 1; }
# echo "✓ Dependency package baseline works"

# Test 11: Debug dependency feature
echo "Test 11: Debug dependency feature"
rm -rf build
"$fpm" run --features with_feat_debug > output.txt
grep -q "WITH_DEBUG_DEPENDENCY" output.txt || { echo "ERROR: WITH_DEBUG_DEPENDENCY not found"; exit 1; }
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled in dependency test"; exit 1; }
echo "✓ Debug dependency feature works"

# Test 12: Release dependency feature
echo "Test 12: Release dependency feature"
rm -rf build
"$fpm" run --features with_feat_release > output.txt
grep -q "WITH_RELEASE_DEPENDENCY" output.txt || { echo "ERROR: WITH_RELEASE_DEPENDENCY not found"; exit 1; }
grep -q "RELEASE mode enabled" output.txt || { echo "ERROR: RELEASE mode not enabled in dependency test"; exit 1; }
echo "✓ Release dependency feature works"

# Test 13: Multi dependency feature
echo "Test 13: Multi dependency feature"
rm -rf build
"$fpm" run --features with_feat_multi > output.txt
grep -q "WITH_MULTI_DEPENDENCY" output.txt || { echo "ERROR: WITH_MULTI_DEPENDENCY not found"; exit 1; }
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled in multi dependency test"; exit 1; }
grep -q "MPI support enabled" output.txt || { echo "ERROR: MPI support not enabled in multi dependency test"; exit 1; }
echo "✓ Multi dependency feature works"

# Test 14: Profile with dependency features
echo "Test 14: Debug dependency profile"
rm -rf build
"$fpm" run --profile debug_dep > output.txt
grep -q "WITH_DEBUG_DEPENDENCY" output.txt || { echo "ERROR: WITH_DEBUG_DEPENDENCY not found in profile test"; exit 1; }
grep -q "DEBUG mode enabled" output.txt || { echo "ERROR: DEBUG mode not enabled in dependency profile test"; exit 1; }
echo "✓ Debug dependency profile works"

# Test 15: Dependency with profile (instead of features list)
# features_demo's "prof_feats" profile resolves to ["prof_feat1", "prof_feat2"],
# which sets the PROF_FEAT1 and PROF_FEAT2 macros
echo "Test 15: Dependency with profile"
rm -rf build
"$fpm" run --profile dep_profile > output.txt
grep -q "PROF_FEAT1 enabled" output.txt || { echo "ERROR: PROF_FEAT1 not enabled via dependency profile=prof_feats"; exit 1; }
grep -q "PROF_FEAT2 enabled" output.txt || { echo "ERROR: PROF_FEAT2 not enabled via dependency profile=prof_feats"; exit 1; }
echo "Dependency profile works"

# Cleanup
rm -rf build output.txt
popd

echo "=== Testing features_per_compiler package ==="

# Test features per compiler package
pushd "features_per_compiler"

# Test 15: Development profile (debug + verbose)
echo "Test 15: Features per compiler - development profile"
rm -rf build
if "$fpm" run --profile development > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ DEBUG: debug flags found" output.txt || { echo "ERROR: Debug feature not detected"; exit 1; }
grep -q "✓ VERBOSE: -v flag found" output.txt || { echo "ERROR: Verbose feature not detected"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Check compiler-specific flags (will depend on detected compiler)
if grep -q "Detected compiler: gfortran" output.txt; then
    grep -q "✓ Debug: -Wall found" output.txt || { echo "ERROR: gfortran debug flag -Wall not found"; exit 1; }
    grep -q "✓ Debug: -fcheck=bounds found" output.txt || { echo "ERROR: gfortran debug flag -fcheck=bounds not found"; exit 1; }
fi
echo "✓ Development profile works"

# Test 16: Production profile (release + fast)
echo "Test 16: Features per compiler - production profile"
rm -rf build
if "$fpm" run --profile production > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ RELEASE: -O flags found" output.txt || { echo "ERROR: Release feature not detected"; exit 1; }
grep -q "✓ FAST: fast optimization flags found" output.txt || { echo "ERROR: Fast feature not detected"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Check compiler-specific flags (will depend on detected compiler)
if grep -q "Detected compiler: gfortran" output.txt; then
    # Check for -mtune flag (portable tuning flag)
    grep -q "✓ Release: -mtune found" output.txt || { echo "ERROR: gfortran release flag -mtune not found"; exit 1; }
    grep -q "✓ Fast: -ffast-math found" output.txt || { echo "ERROR: gfortran fast flag -ffast-math not found"; exit 1; }
fi
if grep -q "Detected compiler: flang" output.txt; then
    grep -q "✓ Release: -funroll-loops found" output.txt || { echo "ERROR: flang release flag -funroll-loops not found"; exit 1; }
    grep -q "✓ Fast: -ffast-math found" output.txt || { echo "ERROR: flang fast flag -ffast-math not found"; exit 1; }
fi
echo "✓ Production profile works"

# Test 17: Testing profile (debug + strict)
echo "Test 17: Features per compiler - testing profile"
rm -rf build
if "$fpm" run --profile testing > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ DEBUG: debug flags found" output.txt || { echo "ERROR: Debug feature not detected"; exit 1; }
grep -q "✓ STRICT: standard compliance flags found" output.txt || { echo "ERROR: Strict feature not detected"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Check compiler-specific flags (will depend on detected compiler)
if grep -q "Detected compiler: gfortran" output.txt; then
    grep -q "✓ Strict: -Wpedantic found" output.txt || { echo "ERROR: gfortran strict flag -Wpedantic not found"; exit 1; }
fi
if grep -q "Detected compiler: flang" output.txt; then
    grep -q "✓ Strict: -pedantic found" output.txt || { echo "ERROR: flang strict flag -pedantic not found"; exit 1; }
fi
echo "✓ Testing profile works"

# Test 18: Individual features - debug only
echo "Test 18: Features per compiler - debug feature only"
rm -rf build
if "$fpm" run --features debug > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ DEBUG: debug flags found" output.txt || { echo "ERROR: Debug feature not detected"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Should NOT have release or fast flags
if grep -q "✓ RELEASE: -O flags found" output.txt; then
    echo "ERROR: Release flags should not be present with debug only"
    exit 1
fi
echo "✓ Debug feature works"

# Test 19: Individual features - release only
echo "Test 19: Features per compiler - release feature only"
rm -rf build
if "$fpm" run --features release > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ RELEASE: -O flags found" output.txt || { echo "ERROR: Release feature not detected"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Should NOT have debug flags
if grep -q "✓ DEBUG: debug flags found" output.txt; then
    echo "ERROR: Debug flags should not be present with release only"
    exit 1
fi
echo "✓ Release feature works"

# Test 20: No profile/features - baseline
echo "Test 20: Features per compiler - baseline (no profile)"
rm -rf build
if "$fpm" run > output.txt 2>&1; then
    echo "✓ Exit code 0 (success) as expected"
else
    echo "ERROR: Expected exit code 0 but got non-zero exit code"
    echo "=== Program output ==="
    cat output.txt
    echo "======================"
    exit 1
fi
grep -q "Features Per Compiler Demo" output.txt || { echo "ERROR: Features Per Compiler Demo not found"; exit 1; }
grep -q "✓ All compiler flag checks PASSED" output.txt || { echo "ERROR: Expected all checks to pass"; exit 1; }
# Should NOT have any feature flags in baseline
if grep -q "✓ DEBUG: debug flags found" output.txt; then
    echo "ERROR: Debug flags should not be present in baseline"
    exit 1
fi
if grep -q "✓ RELEASE: -O flags found" output.txt; then
    echo "ERROR: Release flags should not be present in baseline"
    exit 1
fi
echo "✓ Baseline (no profile) works"

# Cleanup
rm -rf build output.txt
popd

echo "=== Testing features_default_profile package ==="

pushd "features_default_profile"

# Test: --profile debug should include default (baseline) + debug features
echo "Test: Default profile with --profile debug"
rm -rf build
"$fpm" run --profile debug > output.txt
grep -q "BASELINE active" output.txt || { echo "ERROR: BASELINE not active with --profile debug"; exit 1; }
grep -q "DEBUG active" output.txt || { echo "ERROR: DEBUG not active with --profile debug"; exit 1; }
echo "Default + debug profile works"

# Test: --profile release should include default (baseline) + release features
echo "Test: Default profile with --profile release"
rm -rf build
"$fpm" run --profile release > output.txt
grep -q "BASELINE active" output.txt || { echo "ERROR: BASELINE not active with --profile release"; exit 1; }
grep -q "RELEASE active" output.txt || { echo "ERROR: RELEASE not active with --profile release"; exit 1; }
echo "Default + release profile works"

# Test: --profile myprofile (custom) should NOT include default features
echo "Test: Custom profile skips default features"
rm -rf build
"$fpm" run --profile myprofile > output.txt
grep -q "CUSTOM active" output.txt || { echo "ERROR: CUSTOM not active with --profile myprofile"; exit 1; }
if grep -q "BASELINE active" output.txt; then
    echo "ERROR: BASELINE should NOT be active with custom profile"
    exit 1
fi
echo "Custom profile correctly skips default"

# Test: no profile (implicit debug) should include default features
echo "Test: No profile includes default features"
rm -rf build
"$fpm" run > output.txt
grep -q "BASELINE active" output.txt || { echo "ERROR: BASELINE not active with no explicit profile"; exit 1; }
echo "Implicit build includes default features"

# Test: FPM_PROFILE selects the profile when --profile is not given
echo "Test: FPM_PROFILE=release without --profile"
rm -rf build
FPM_PROFILE=release "$fpm" run > output.txt
grep -q "BASELINE active" output.txt || { echo "ERROR: BASELINE not active with FPM_PROFILE=release"; exit 1; }
grep -q "RELEASE active" output.txt || { echo "ERROR: RELEASE not active with FPM_PROFILE=release"; exit 1; }
echo "FPM_PROFILE selects the profile"

# Test: --profile overrides FPM_PROFILE
echo "Test: --profile debug overrides FPM_PROFILE=release"
rm -rf build
FPM_PROFILE=release "$fpm" run --profile debug > output.txt
grep -q "DEBUG active" output.txt || { echo "ERROR: DEBUG not active with --profile debug"; exit 1; }
if grep -q "RELEASE active" output.txt; then
    echo "ERROR: FPM_PROFILE should not apply when --profile is given"
    exit 1
fi
echo "--profile overrides FPM_PROFILE"

# Test: --features is not an error with FPM_PROFILE, and FPM_PROFILE is ignored
echo "Test: --features ignores FPM_PROFILE"
rm -rf build
FPM_PROFILE=myprofile "$fpm" run --features debug > output.txt
grep -q "DEBUG active" output.txt || { echo "ERROR: DEBUG not active with --features debug"; exit 1; }
if grep -q "CUSTOM active" output.txt; then
    echo "ERROR: FPM_PROFILE should not apply when --features is given"
    exit 1
fi
echo "--features ignores FPM_PROFILE"

# Cleanup
rm -rf build output.txt
popd

echo "=== Testing archive_profile_switch package ==="

# Regression test: switching profiles between builds (without `fpm clean`) must
# rebuild the archive so the executable links the new profile's objects.
# See https://fortran-lang.discourse.group/t/fpm-conditional-compilation/10925
pushd "archive_profile_switch"
rm -rf build

echo "Test: build with --profile prof1"
"$fpm" run --profile prof1 > output.txt
grep -q "prof1" output.txt || { echo "ERROR: prof1 not active on first build"; exit 1; }
echo "prof1 build works"

echo "Test: re-run --profile prof1 is a no-op and still prints prof1"
"$fpm" run --profile prof1 > output.txt
grep -q "prof1" output.txt || { echo "ERROR: prof1 not active on rebuild"; exit 1; }
if grep -q "prof2" output.txt; then
    echo "ERROR: prof2 output should not appear on prof1 rebuild"
    exit 1
fi
echo "prof1 rebuild is idempotent"

echo "Test: switch to --profile prof2 without cleaning"
"$fpm" run --profile prof2 > output.txt
grep -q "prof2" output.txt || { echo "ERROR: prof2 not active after switching profiles (stale archive bug)"; exit 1; }
if grep -q "prof1" output.txt; then
    echo "ERROR: prof1 output still present after switching to prof2"
    exit 1
fi
echo "Archive is refreshed when switching profiles"

echo "Test: bounce back to --profile prof1 must restore prof1 output"
"$fpm" run --profile prof1 > output.txt
grep -q "prof1" output.txt || { echo "ERROR: prof1 not active after bouncing back from prof2"; exit 1; }
if grep -q "prof2" output.txt; then
    echo "ERROR: prof2 output still present after bouncing back to prof1"
    exit 1
fi
echo "Bouncing between profiles preserves per-profile output"

# Cleanup
rm -rf build output.txt
popd

echo "=== Testing features_library_type package ==="

# A profile chooses the library type of a package whose library fpm finds in src/,
# as gtk-fortran does: https://fortran-lang.discourse.group/t/11382
pushd "features_library_type"
lib=libfeatures_library_type
shared_libs() { find build \( -name "$lib.so" -o -name "$lib.dylib" -o -name "$lib.dll" \); }
static_libs() { find build -name "$lib.a"; }

echo "Test: --profile shared-library builds a shared library only"
rm -rf build
"$fpm" build --profile shared-library
test -n "$(shared_libs)" || { echo "ERROR: no shared library with --profile shared-library"; exit 1; }
test -z "$(static_libs)" || { echo "ERROR: static library built with --profile shared-library"; exit 1; }
echo "Shared library profile works"

echo "Test: --profile static-library builds a static library only"
rm -rf build
"$fpm" build --profile static-library
test -n "$(static_libs)" || { echo "ERROR: no static library with --profile static-library"; exit 1; }
test -z "$(shared_libs)" || { echo "ERROR: shared library built with --profile static-library"; exit 1; }
echo "Static library profile works"

echo "Test: no profile keeps the default archive"
rm -rf build
"$fpm" build
test -n "$(static_libs)" || { echo "ERROR: no archive without a profile"; exit 1; }
test -z "$(shared_libs)" || { echo "ERROR: shared library built without a profile"; exit 1; }
echo "Default library type works"

# Cleanup
rm -rf build
popd

echo "All FPM features tests passed!"
