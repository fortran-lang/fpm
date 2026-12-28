#!/usr/bin/env bash
set -euo pipefail

fpm="${1:-fpm}"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir app

cat > fpm.toml <<'EOF'
name = "commit_macro"

[preprocess.cpp]
macros = ["COMMIT='\"{commit}\"'"]
EOF

cat > app/main.f90 <<'EOF'
program commit_macro
#ifdef COMMIT
  print '(a)', 'commit '//COMMIT
#else
  print '(a)', 'commit unknown'
#endif
end program commit_macro
EOF

git init -q
git -c user.name=fpm -c user.email=fpm@example.com -c commit.gpgsign=false add fpm.toml app/main.f90
git -c user.name=fpm -c user.email=fpm@example.com -c commit.gpgsign=false commit -q -m Initial
expected="$(git describe --always --dirty --abbrev=12)"

# `fpm run` leaves the macro undefined so that development builds do not rebuild on every commit
"$fpm" run > run.log 2>&1
grep -q 'commit unknown' run.log

# `fpm install` fills in the commit of this package
"$fpm" install --prefix ./installed > install.log 2>&1
test "$(./installed/bin/commit_macro | tr -d '\r')" = "commit $expected"

# `--no-rebuild` installs the build made without the commit
"$fpm" install --no-rebuild --prefix ./installed > install.log 2>&1
test "$(./installed/bin/commit_macro | tr -d '\r')" = "commit unknown"
