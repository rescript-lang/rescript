#!/bin/bash
# Verifies that dependents are compiled again when a module's .cmj changes
# while its interface does not. Dependents read the .cmj for the values they
# copy in and for whether the module has side effects, which decides whether
# they import it.

cd $(dirname $0)
source "../utils.sh"

bold "Test: Rebuild dependents when a .cmj changes behind an interface"

fixture=$(mktemp -d 2>/dev/null || mktemp -d -t build-system-cmj-change)
trap "rm -rf '$fixture'" EXIT

mkdir -p "$fixture/src"

cat > "$fixture/package.json" <<'EOF'
{
  "name": "cmj-change",
  "version": "0.0.1"
}
EOF

cat > "$fixture/rescript.json" <<'EOF'
{
  "name": "cmj-change",
  "sources": { "dir": "src" },
  "package-specs": { "module": "esmodule", "in-source": true },
  "suffix": ".mjs"
}
EOF

# The interface hides the value, so changing it leaves A's .cmi as it is.
printf 'let flag: bool\n' > "$fixture/src/A.resi"
printf 'let flag = true\n' > "$fixture/src/A.res"
printf 'let f = A.flag\n' > "$fixture/src/B.res"

build() {
  if ! compiler_output=$(cd "$fixture" && "$RESCRIPT_EXECUTABLE" build 2>&1); then
    error "$1: build failed"
    printf "%s\n" "$compiler_output" >&2
    exit 1
  fi
}

build "Initial build"
if ! grep -q 'let f = true' "$fixture/src/B.mjs"; then
  error "Expected B to copy in A.flag"
  cat "$fixture/src/B.mjs" >&2
  exit 1
fi

# A copied value changes.
printf 'let flag = false\n' > "$fixture/src/A.res"
build "Build after changing A.flag"
if ! grep -q 'let f = false' "$fixture/src/B.mjs"; then
  error "Expected B to be compiled again with the new value of A.flag"
  cat "$fixture/src/B.mjs" >&2
  exit 1
fi

# A gains a side effect, so B must import it.
printf 'let flag = false\nConsole.log("effect")\n' > "$fixture/src/A.res"
build "Build after adding a side effect to A"
if ! grep -q 'A.mjs' "$fixture/src/B.mjs"; then
  error "Expected B to import A once A has a side effect"
  cat "$fixture/src/B.mjs" >&2
  exit 1
fi

# An edit that changes neither A's interface nor its .cmj compiles only A.
printf '// A comment\nlet flag = false\nConsole.log("effect")\n' > "$fixture/src/A.res"
build "Build after a line shift in A"
if ! printf '%s\n' "$compiler_output" | grep -q "Compiled 1 module"; then
  error "Expected only A to be compiled after a line shift"
  printf "%s\n" "$compiler_output" >&2
  exit 1
fi

success "Dependents are compiled again exactly when a .cmj changes"
