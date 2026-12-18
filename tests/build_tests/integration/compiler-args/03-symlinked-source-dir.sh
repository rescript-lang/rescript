#!/bin/bash

cd $(dirname $0)
source "../utils.sh"

bold "Test: compiler-args names a source under its symlinked source directory as the build does"

# Symlinks need extra privileges on Windows
if is_windows; then
  success "Skipped on Windows"
  exit 0
fi

fixture=$(mktemp -d 2>/dev/null || mktemp -d -t build-system-symlinked-source)
trap "rm -rf '$fixture'" EXIT

mkdir -p "$fixture/src/real"
ln -s src/real "$fixture/link"

cat > "$fixture/rescript.json" <<'JSON'
{
  "name": "build-system-symlinked-source",
  "sources": ["link"],
  "package-specs": { "module": "esmodule", "in-source": true },
  "suffix": ".mjs"
}
JSON

# The class of a relative module is the file it leads to from the source's
# directory, which the compiler gets from -bs-source-dir: an editor that
# compiled with another directory than the build would see two classes.
cat > "$fixture/src/real/Shapes.res" <<'RES'
@module("./shapes.js") @instanceOf("Circle")
type circle
RES

cd "$fixture"
if ! output=$("$RESCRIPT_EXECUTABLE" build 2>&1); then
  error "Build of the symlinked source failed"
  printf "%s\n" "$output" >&2
  exit 1
fi

# Through the symlink and through the directory it points to
for file in link/Shapes.res src/real/Shapes.res; do
  if ! args=$("$RESCRIPT_EXECUTABLE" compiler-args "$file" 2>&1); then
    error "compiler-args failed for $file"
    printf "%s\n" "$args" >&2
    exit 1
  fi
  source_dir=$(printf "%s" "$args" | tr -d ' \n' | grep -o '"-bs-source-dir","[^"]*"')
  if [ "$source_dir" != '"-bs-source-dir","link"' ]; then
    error "compiler-args for $file passes $source_dir, the build passes link"
    printf "%s\n" "$args" >&2
    exit 1
  fi
done

success "compiler-args passes the configured source directory"
