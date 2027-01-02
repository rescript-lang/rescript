#!/bin/sh
set -eu
. "$(dirname "$0")/test_helpers.sh"
# Many checks fail silently under set -e; name the failing command where the
# shell can (bash, which is sh on Windows CI).
if [ -n "${BASH_VERSION:-}" ]; then
  trap 'case $- in *e*) echo "run.sh: line $LINENO failed: $BASH_COMMAND" >&2 ;; esac' ERR
fi

# artifacts_removed ROOT: a clean removed every artifact below ROOT and left
# lib/rescript empty, or with the lock files of a running watcher.
artifacts_removed() {
  [ ! -d "$1/lib/rescript" ] || [ -z "$(ls -A "$1/lib/rescript")" ]
}

port="$1"
port_directory=$(CDPATH= cd -- "$(dirname "$port")" && pwd)
port="$port_directory/$(basename "$port")"
root=$(CDPATH= cd -- "$(dirname "$0")/../../.." && pwd)
: "${RESCRIPT_RUNTIME:=$root/packages/@rescript/runtime}"
native_path() {
  if $windows_posix_shell; then cygpath -am "$1"; else printf '%s\n' "$1"; fi
}
if $windows_posix_shell; then
  RESCRIPT_RUNTIME=$(native_path "$RESCRIPT_RUNTIME")
fi
export RESCRIPT_RUNTIME
work="$root/tmp/build_system/test-$$"
mkdir -p "$work"
cp -R "$root/tests/build_tests/isolated/basic" "$work/basic"
cp -R "$root/tests/build_tests/isolated/basic" "$work/cleanup-lifecycle"
cp -R "$root/tests/build_tests/isolated/basic" "$work/cleanup-failure"
cp -R "$root/tests/build_tests/isolated/basic" "$work/suffix-removal"
cp -R "$root/tests/build_tests/isolated/basic" "$work/suffix-failure"
cp -R "$root/tests/build_tests/isolated/basic" "$work/packaged-basic"
cp -R "$root/tests/build_tests/isolated/basic" "$work/runtime-discovery"
mkdir -p "$work/no-bin-annot/src"
printf '{"name":"no-bin-annot","sources":["src"]}\n' \
  >"$work/no-bin-annot/rescript.json"
printf '@@config({flags: ["-bs-no-bin-annot"]})\nlet value = 1\n' \
  >"$work/no-bin-annot/src/NoBinAnnot.res"
cp -R "$root/tests/build_tests/isolated/basic" "$work/legacy-config"
cp -R "$root/tests/build_tests/isolated/failure" "$work/failure"
cp -R "$root/tests/build_tests/isolated/features" "$work/features"
cp -R "$root/tests/build_tests/isolated/feature-dependencies" "$work/feature-dependencies"
cp -R "$root/tests/build_tests/isolated/gentype" "$work/gentype"
cp -R "$root/tests/build_tests/isolated/dependency" "$work/dependency"
cp -R "$root/tests/build_tests/isolated/package-output-dependency" \
  "$work/package-output-dependency"
mkdir -p "$work/feature-dependencies/node_modules"
for dependency in consumer dep-union dep-transitive dep-empty; do
  directory_link "$work/feature-dependencies/packages/$dependency" \
    "$work/feature-dependencies/node_modules/$dependency"
done
unlinked_dependency="$work/unlinked-dependency"
mkdir -p "$unlinked_dependency/src" \
  "$unlinked_dependency/packages/dep/src" \
  "$unlinked_dependency/packages/dep/lib/rescript"
printf '%s\n' \
  '{"name":"unlinked-root","sources":"src","dependencies":["dep"]}' \
  >"$unlinked_dependency/rescript.json"
printf 'let value = 1\n' >"$unlinked_dependency/src/Root.res"
printf '%s\n' '{"name":"dep","sources":"src"}' \
  >"$unlinked_dependency/packages/dep/rescript.json"
printf 'let value = 1\n' >"$unlinked_dependency/packages/dep/src/Dep.res"
printf 'export const value = 1;\n' \
  >"$unlinked_dependency/packages/dep/src/Dep.js"
printf 'owned outside the resolved graph\n' \
  >"$unlinked_dependency/packages/dep/lib/rescript/marker"
mkdir -p "$work/standalone-output/src" \
  "$work/standalone-output/node_modules"
cp -R "$root/tests/build_tests/isolated/shared-dep" \
  "$work/standalone-output/node_modules/dep"
printf '%s\n' \
  '{"name":"standalone-output","sources":"src","dependencies":["dep"],"package-specs":{"module":"esmodule","in-source":false,"suffix":".mjs"}}' \
  >"$work/standalone-output/rescript.json"
printf 'let value = Dep.value\n' >"$work/standalone-output/src/Main.res"
mkdir -p "$work/gentype/node_modules" "$work/dependency/node_modules" \
  "$work/package-output-dependency/node_modules"
cp -R "$root/tests/build_tests/isolated/shared-dep" "$work/gentype/node_modules/dep"
cp -R "$root/tests/build_tests/isolated/shared-dep" "$work/dependency/node_modules/dep"
cp -R "$root/tests/build_tests/isolated/shared-dep" \
  "$work/package-output-dependency/node_modules/dep"
cp -R "$root/tests/build_tests/isolated/external-boundary" "$work/external-boundary"
cp -R "$root/tests/build_tests/isolated/post-build" "$work/post-build"
if $windows_posix_shell; then
  cp -R "$root/tests/build_tests/isolated/post-build" "$work/quoted-post-build"
  NODE_EXE=$(native_path "$(command -v node)") \
    CONFIG_PATH=$(native_path "$work/quoted-post-build/rescript.json") \
    node - <<'NODE'
const fs = require("fs");
const config = {
  name: "quoted-post-build",
  sources: "src",
  "js-post-build": {cmd: `"${process.env.NODE_EXE}" --version`},
};
fs.writeFileSync(process.env.CONFIG_PATH, JSON.stringify(config));
NODE
fi
cp -R "$root/tests/build_tests/isolated/out-of-source" "$work/out-of-source"
cp -R "$root/tests/build_tests/isolated/ppx-filter" "$work/ppx-filter"
cp -R "$root/tests/build_tests/isolated/namespace" "$work/namespace"
cp -R "$root/tests/build_tests/isolated/namespace-entry" "$work/namespace-entry"
cp -R "$root/tests/build_tests/isolated/qualified-namespace" \
  "$work/qualified-namespace"
cp -R "$root/tests/build_tests/isolated/namespace-collision" \
  "$work/namespace-collision"
mkdir -p "$work/namespace-collision/node_modules"
for dependency in namespace-one namespace-two; do
  directory_link "$work/namespace-collision/packages/$dependency" \
    "$work/namespace-collision/node_modules/$dependency"
done
cp -R "$root/tests/build_tests/isolated/source-map" "$work/source-map"
cp -R "$root/tests/build_tests/isolated/monorepo" "$work/monorepo"
basic="$work/basic"
cleanup_lifecycle="$work/cleanup-lifecycle"
cleanup_failure="$work/cleanup-failure"
suffix_removal="$work/suffix-removal"
suffix_failure="$work/suffix-failure"
packaged_basic="$work/packaged-basic"
runtime_discovery="$work/runtime-discovery"
no_bin_annot="$work/no-bin-annot"
legacy_config="$work/legacy-config"
failure="$work/failure"
features="$work/features"
feature_dependencies="$work/feature-dependencies"
gentype="$work/gentype"
dependency="$work/dependency"
package_output_dependency="$work/package-output-dependency"
standalone_output="$work/standalone-output"
external_boundary="$work/external-boundary"
post_build="$work/post-build"
out_of_source="$work/out-of-source"
ppx_filter="$work/ppx-filter"
namespace="$work/namespace"
namespace_entry="$work/namespace-entry"
qualified_namespace="$work/qualified-namespace"
namespace_collision="$work/namespace-collision"
source_map="$work/source-map"
monorepo="$work/monorepo"

package_name_mismatch="$work/package-name-mismatch"
mkdir -p "$package_name_mismatch/src" \
  "$package_name_mismatch/packages/dep/src" \
  "$package_name_mismatch/node_modules"
printf '%s\n' \
  '{"name":"root","sources":"src","dependencies":["dep"]}' \
  >"$package_name_mismatch/rescript.json"
printf '%s\n' '{"name":"root"}' >"$package_name_mismatch/package.json"
printf 'let value: int = Dep.value\n' \
  >"$package_name_mismatch/src/Main.res"
printf '%s\n' '{"name":"old-name","sources":"src"}' \
  >"$package_name_mismatch/packages/dep/rescript.json"
printf '%s\n' '{"name":"dep"}' \
  >"$package_name_mismatch/packages/dep/package.json"
printf 'let value = 1\n' \
  >"$package_name_mismatch/packages/dep/src/Dep.res"
config_cleanup_invalidation="$work/config-cleanup-invalidation"
cp -R "$package_name_mismatch" "$config_cleanup_invalidation"
directory_link "$package_name_mismatch/packages/dep" \
  "$package_name_mismatch/node_modules/dep"
directory_link "$config_cleanup_invalidation/packages/dep" \
  "$config_cleanup_invalidation/node_modules/dep"
printf '%s\n' '{"name":"dep","sources":"src"}' \
  >"$config_cleanup_invalidation/packages/dep/rescript.json"

transitive_local_watch="$work/transitive-local-watch"
mkdir -p "$transitive_local_watch/src" \
  "$transitive_local_watch/node_modules/external/src" \
  "$transitive_local_watch/node_modules/external/node_modules" \
  "$transitive_local_watch/packages/local/src"
printf '%s\n' '{"workspaces":["packages/*"]}' \
  >"$transitive_local_watch/package.json"
printf '%s\n' \
  '{"name":"transitive-local-watch","sources":"src","dependencies":["external"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$transitive_local_watch/rescript.json"
printf 'let value = External.value\n' \
  >"$transitive_local_watch/src/Main.res"
printf '%s\n' \
  '{"name":"external","sources":"src","dependencies":["local"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$transitive_local_watch/node_modules/external/rescript.json"
printf 'let value = Local.value\n' \
  >"$transitive_local_watch/node_modules/external/src/External.res"
printf '%s\n' \
  '{"name":"local","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$transitive_local_watch/packages/local/rescript.json"
printf 'let value = 1\n' \
  >"$transitive_local_watch/packages/local/src/Local.res"
directory_link "$transitive_local_watch/packages/local" \
  "$transitive_local_watch/node_modules/external/node_modules/local"

namespace_invalidation="$work/namespace-invalidation"
mkdir -p "$namespace_invalidation/src" \
  "$namespace_invalidation/packages/dep/src" \
  "$namespace_invalidation/node_modules"
printf '%s\n' \
  '{"name":"namespace-consumer","sources":"src","dependencies":["namespace-dep"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$namespace_invalidation/rescript.json"
printf 'let value = Ns.A.value\n' >"$namespace_invalidation/src/Main.res"
printf '%s\n' \
  '{"name":"namespace-dep","namespace":"Ns","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$namespace_invalidation/packages/dep/rescript.json"
printf 'let value = 1\n' \
  >"$namespace_invalidation/packages/dep/src/A.res"
printf 'let value = 2\n' \
  >"$namespace_invalidation/packages/dep/src/B.res"
namespace_restart="$work/namespace-restart"
cp -R "$namespace_invalidation" "$namespace_restart"
printf 'let value: int = Ns.A.value\n' >"$namespace_restart/src/Main.res"

namespace_repair="$work/namespace-repair"
cp -R "$namespace_invalidation" "$namespace_repair"
printf 'let other = 1\n' >"$namespace_repair/src/Other.res"
for project in "$namespace_invalidation" "$namespace_restart" \
  "$namespace_repair"; do
  directory_link "$project/packages/dep" \
    "$project/node_modules/namespace-dep"
done

interface_failure_recovery="$work/interface-failure-recovery"
mkdir -p "$interface_failure_recovery/src"
printf '%s\n' \
  '{"name":"interface-failure-recovery","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$interface_failure_recovery/rescript.json"
printf 'let value: int\n' >"$interface_failure_recovery/src/A.resi"
printf 'let value = 1\n' >"$interface_failure_recovery/src/A.res"
printf 'let dependent = A.value + 1\n' \
  >"$interface_failure_recovery/src/B.res"
printf 'let valid = true\n' \
  >"$interface_failure_recovery/src/Broken.res"

missing_nested_source="$work/missing-nested-source"
mkdir -p "$missing_nested_source"
printf '%s\n' \
  '{"name":"missing-nested-source","sources":"generated/./nested","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$missing_nested_source/rescript.json"

directory_symlink="$work/directory-symlink"
mkdir -p "$directory_symlink/shared"
printf '%s\n' \
  '{"name":"directory-symlink","sources":[{"dir":"src","subdirs":true}],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$directory_symlink/rescript.json"
printf 'let value = 1\n' >"$directory_symlink/shared/Linked.res"
directory_link "$directory_symlink/shared" "$directory_symlink/src"

recursive_lib="$work/recursive-lib"
mkdir -p "$recursive_lib/src/lib"
printf '%s\n' \
  '{"name":"recursive-lib","sources":[{"dir":"src","subdirs":true}],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$recursive_lib/rescript.json"
printf 'let value = 1\n' >"$recursive_lib/src/lib/Nested.res"

filtered_dependency="$work/filtered-dependency"
mkdir -p "$filtered_dependency/src" \
  "$filtered_dependency/packages/dep/src" \
  "$filtered_dependency/node_modules"
printf '%s\n' \
  '{"name":"filtered-root","sources":"src","dependencies":["dep"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$filtered_dependency/rescript.json"
printf 'let value = Helper.value\n' >"$filtered_dependency/src/Main.res"
printf 'let ignored = 1\n' >"$filtered_dependency/src/Ignored.res"
printf '%s\n' \
  '{"name":"dep","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$filtered_dependency/packages/dep/rescript.json"
printf 'let value = 1\n' \
  >"$filtered_dependency/packages/dep/src/Helper.res"
directory_link "$filtered_dependency/packages/dep" \
  "$filtered_dependency/node_modules/dep"

symlink_source="$work/symlink-source"
mkdir -p "$symlink_source/src" "$symlink_source/shared"
printf '%s\n' \
  '{"name":"symlink-source","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$symlink_source/rescript.json"
printf 'let value = 1\n' >"$symlink_source/shared/Source.js"
file_symlinks_supported=true
if ! file_link_if_supported "$symlink_source/shared/Source.js" \
    "$symlink_source/src/Linked.res"; then
  file_symlinks_supported=false
fi

symlink_alias="$work/symlink-alias"
mkdir -p "$symlink_alias/src"
printf '%s\n' \
  '{"name":"symlink-alias","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$symlink_alias/rescript.json"
printf 'let value = 1\n' >"$symlink_alias/src/Original.res"
if $file_symlinks_supported; then
  file_link_if_supported "$symlink_alias/src/Original.res" \
    "$symlink_alias/src/Linked.res"
fi

multiple_cycles="$work/multiple-cycles"
mkdir -p "$multiple_cycles/src"
printf '%s\n' \
  '{"name":"multiple-cycles","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$multiple_cycles/rescript.json"
printf 'let value = B.value\n' >"$multiple_cycles/src/A.res"
printf 'let value = A.value\n' >"$multiple_cycles/src/B.res"
printf 'let value = D.value\n' >"$multiple_cycles/src/C.res"
printf 'let value = C.value\n' >"$multiple_cycles/src/D.res"
printf 'let value = 1\n' >"$multiple_cycles/src/Valid.res"

post_build_cmi="$work/post-build-cmi"
mkdir -p "$post_build_cmi/src"
printf '%s\n' \
  '{"name":"post-build-cmi","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"},"js-post-build":{"cmd":"node -e \"process.exit(require('\''fs'\'').existsSync('\''allow-post-build'\'') ? 0 : 7)\""}}' \
  >"$post_build_cmi/rescript.json"
printf 'let value = 1\n' >"$post_build_cmi/src/A.res"
printf 'let dependent = A.value + 1\n' >"$post_build_cmi/src/B.res"
touch "$post_build_cmi/allow-post-build"

post_build_retry="$work/post-build-retry"
mkdir -p "$post_build_retry/src"
printf '%s\n' \
  '{"name":"post-build-retry","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"},"js-post-build":{"cmd":"node -e \"process.exit(require('\''fs'\'').existsSync('\''allow-post-build'\'') ? 0 : 7)\""}}' \
  >"$post_build_retry/rescript.json"
printf 'let value = 1\n' >"$post_build_retry/src/A.res"
touch "$post_build_retry/allow-post-build"

parse_publication="$work/parse-publication"
mkdir -p "$parse_publication/src"
printf '%s\n' \
  '{"name":"parse-publication","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$parse_publication/rescript.json"
printf 'let value = 1\n' >"$parse_publication/src/A.res"
printf 'let other = 1\n' >"$parse_publication/src/B.res"

multi_package_pending="$work/multi-package-pending"
mkdir -p "$multi_package_pending/src" \
  "$multi_package_pending/packages/dep1/src" \
  "$multi_package_pending/packages/dep2/src" \
  "$multi_package_pending/node_modules"
printf '%s\n' \
  '{"name":"multi-package-pending","sources":"src","dependencies":["dep1","dep2"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$multi_package_pending/rescript.json"
printf 'let value = A.value + B.value\n' \
  >"$multi_package_pending/src/Main.res"
printf 'let other = 1\n' >"$multi_package_pending/src/Other.res"
printf '%s\n' \
  '{"name":"dep1","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$multi_package_pending/packages/dep1/rescript.json"
printf 'let value = 1\n' \
  >"$multi_package_pending/packages/dep1/src/A.res"
printf '%s\n' \
  '{"name":"dep2","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$multi_package_pending/packages/dep2/rescript.json"
printf 'let value = 1\n' \
  >"$multi_package_pending/packages/dep2/src/B.res"
directory_link "$multi_package_pending/packages/dep1" \
  "$multi_package_pending/node_modules/dep1"
directory_link "$multi_package_pending/packages/dep2" \
  "$multi_package_pending/node_modules/dep2"

full_watch_recovery="$work/full-watch-recovery"
mkdir -p "$full_watch_recovery/src"
printf '%s\n' \
  '{"name":"full-watch-recovery","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$full_watch_recovery/rescript.json"
printf 'let value = B.value\n' >"$full_watch_recovery/src/A.res"
printf 'let value = 1\n' >"$full_watch_recovery/src/B.res"
printf 'let value = 1\n' >"$full_watch_recovery/src/C.res"

deletion_retry="$work/deletion-retry"
cp -R "$full_watch_recovery" "$deletion_retry"

moved_source="$work/moved-source"
mkdir -p "$moved_source/src/nested"
printf '%s\n' \
  '{"name":"moved-source","sources":{"dir":"src","subdirs":true},"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$moved_source/rescript.json"
printf 'let value = 1\n' >"$moved_source/src/A.res"

retained_cycle="$work/retained-cycle"
mkdir -p "$retained_cycle/src"
printf '%s\n' \
  '{"name":"retained-cycle","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$retained_cycle/rescript.json"
printf 'let value = 1\n' >"$retained_cycle/src/A.res"
printf 'let dependent = A.value\n' >"$retained_cycle/src/B.res"

initial_failure_freshness="$work/initial-failure-freshness"
mkdir -p "$initial_failure_freshness/src"
printf '%s\n' \
  '{"name":"initial-failure-freshness","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$initial_failure_freshness/rescript.json"
printf 'let value = 1\n' >"$initial_failure_freshness/src/A.res"
printf 'let other = 1\n' >"$initial_failure_freshness/src/B.res"

duplicate_selection="$work/duplicate-selection"
mkdir -p "$duplicate_selection/src" \
  "$duplicate_selection/node_modules" \
  "$duplicate_selection/packages/a/src" \
  "$duplicate_selection/packages/a/node_modules" \
  "$duplicate_selection/packages/shared/src" \
  "$duplicate_selection/packages/nested-shared/src"
printf '%s\n' \
  '{"name":"duplicate-root","sources":"src","dependencies":["a","shared"],"package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$duplicate_selection/rescript.json"
printf 'let value = Shared.value\n' >"$duplicate_selection/src/Main.res"
printf '%s\n' \
  '{"name":"a","sources":"src","dependencies":["shared"]}' \
  >"$duplicate_selection/packages/a/rescript.json"
printf 'let value = 1\n' >"$duplicate_selection/packages/a/src/A.res"
printf '%s\n' \
  '{"name":"shared","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$duplicate_selection/packages/shared/rescript.json"
printf 'let value = 1\n' \
  >"$duplicate_selection/packages/shared/src/Shared.res"
printf '%s\n' \
  '{"name":"shared","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$duplicate_selection/packages/nested-shared/rescript.json"
printf 'let value = 2\n' \
  >"$duplicate_selection/packages/nested-shared/src/Shared.res"
directory_link "$duplicate_selection/packages/a" \
  "$duplicate_selection/node_modules/a"
directory_link "$duplicate_selection/packages/shared" \
  "$duplicate_selection/node_modules/shared"
directory_link "$duplicate_selection/packages/nested-shared" \
  "$duplicate_selection/packages/a/node_modules/shared"

external_duplicate_base="$work/external-duplicate"
external_duplicate="$external_duplicate_base/project"
mkdir -p "$external_duplicate/src" \
  "$external_duplicate/node_modules/a/src" \
  "$external_duplicate/node_modules/a/node_modules/shared/src" \
  "$external_duplicate_base/node_modules/shared/src"
printf '%s\n' \
  '{"name":"external-duplicate-root","sources":"src","dependencies":["a","shared"],"package-specs":{"module":"esmodule","in-source":true}}' \
  >"$external_duplicate/rescript.json"
printf 'let value = Shared.value\n' >"$external_duplicate/src/Main.res"
printf '%s\n' '{"name":"a","sources":"src","dependencies":["shared"]}' \
  >"$external_duplicate/node_modules/a/rescript.json"
printf 'let value = 1\n' >"$external_duplicate/node_modules/a/src/A.res"
printf '%s\n' '{"name":"shared","sources":"src"}' \
  >"$external_duplicate/node_modules/a/node_modules/shared/rescript.json"
printf 'let value = 1\n' \
  >"$external_duplicate/node_modules/a/node_modules/shared/src/Shared.res"
printf '%s\n' '{"name":"shared","sources":"src"}' \
  >"$external_duplicate_base/node_modules/shared/rescript.json"
printf 'let value = 2\n' \
  >"$external_duplicate_base/node_modules/shared/src/Shared.res"

external_diagnostics_base="$work/external-diagnostics"
external_cycle="$external_diagnostics_base/project"
external_cycle_dependency="$external_diagnostics_base/store/cycle-dep"
mkdir -p "$external_cycle/src" "$external_cycle/node_modules" \
  "$external_cycle_dependency/src" "$external_cycle_dependency/node_modules"
printf '%s\n' \
  '{"name":"external-cycle-root","sources":"src","dependencies":["cycle-dep"]}' \
  >"$external_cycle/rescript.json"
printf 'let value = CycleDep.value\n' >"$external_cycle/src/Root.res"
printf '%s\n' \
  '{"name":"cycle-dep","sources":"src","dependencies":["external-cycle-root"]}' \
  >"$external_cycle_dependency/rescript.json"
printf 'let value = Root.value\n' >"$external_cycle_dependency/src/CycleDep.res"
directory_link "$external_cycle_dependency" \
  "$external_cycle/node_modules/cycle-dep"
directory_link "$external_cycle" \
  "$external_cycle_dependency/node_modules/external-cycle-root"

external_namespace="$external_diagnostics_base/namespace-project"
mkdir -p "$external_namespace/src" "$external_namespace/node_modules" \
  "$external_diagnostics_base/store/ns-one/src" \
  "$external_diagnostics_base/store/ns-two/src"
printf '%s\n' \
  '{"name":"external-namespace-root","sources":"src","dependencies":["ns-one","ns-two"]}' \
  >"$external_namespace/rescript.json"
printf 'let value = 1\n' >"$external_namespace/src/Main.res"
for namespace_dependency_name in ns-one ns-two; do
  printf '%s\n' \
    "{\"name\":\"$namespace_dependency_name\",\"namespace\":\"SharedNs\",\"sources\":\"src\"}" \
    >"$external_diagnostics_base/store/$namespace_dependency_name/rescript.json"
  printf 'let value = 1\n' \
    >"$external_diagnostics_base/store/$namespace_dependency_name/src/Value.res"
  directory_link "$external_diagnostics_base/store/$namespace_dependency_name" \
    "$external_namespace/node_modules/$namespace_dependency_name"
done

# Builds use the embedded compiler, but editor tooling finds bsc.exe and the
# other platform binaries through compiler-info.json, so it must record the
# bsc.exe shipped next to the executable.
"$port" build "$packaged_basic" >"$packaged_basic/build.log"
test -f "$packaged_basic/src/A.mjs"
COMPILER_INFO=$(native_path "$packaged_basic/lib/rescript/compiler-info.json") \
  EXPECTED_BSC=$(native_path "$port_directory/bsc.exe") node -e '
  const fs = require("node:fs");
  const path = require("node:path");
  const info = JSON.parse(fs.readFileSync(process.env.COMPILER_INFO, "utf8"));
  const expected = path.join(
    fs.realpathSync(path.dirname(process.env.EXPECTED_BSC)),
    "bsc.exe",
  );
  if (path.relative(info.bsc_path, expected) !== "") {
    console.error(`compiler-info.json bsc_path ${info.bsc_path}, expected ${expected}`);
    process.exit(1);
  }
'

mkdir -p "$runtime_discovery/node_modules/@rescript/runtime"
runtime_path=$(CDPATH= cd -- \
  "$runtime_discovery/node_modules/@rescript/runtime" && pwd)
runtime_args=$(env -u RESCRIPT_RUNTIME \
  "$port" compiler-args "$runtime_discovery/src/A.res")
RUNTIME_PATH=$(native_path "$runtime_path") node -e '
  let input = "";
  process.stdin.setEncoding("utf8");
  process.stdin.on("data", chunk => input += chunk);
  process.stdin.on("end", () => {
    const args = JSON.parse(input).compiler_args;
    const index = args.indexOf("-runtime-path");
    const normalize = value => value.replaceAll("\\", "/").toLowerCase();
    if (index < 0 || normalize(args[index + 1]) !== normalize(process.env.RUNTIME_PATH)) {
      process.exit(1);
    }
  });
' <<EOF
$runtime_args
EOF

missing_project="$work/does-not-exist"
if "$port" build "$missing_project" >"$work/missing-project.log" 2>&1; then
  echo "build unexpectedly accepted a missing project folder" >&2
  exit 1
fi
missing_project_native=$(native_path "$missing_project")
tr '\\' '/' <"$work/missing-project.log" | grep -F \
  "Project folder '$missing_project_native' does not exist." \
  >/dev/null

compiler_args_json=$("$port" compiler-args "$basic/src/A.res")
printf '%s\n' "$compiler_args_json" | grep '"compiler_args"' >/dev/null
printf '%s\n' "$compiler_args_json" | node -e '
  const path = require("path");
  let input = "";
  process.stdin.on("data", chunk => input += chunk);
  process.stdin.on("end", () => {
    const args = JSON.parse(input).parser_args;
    if (args.at(-1) !== path.join("..", "..", "src", "A.res")) process.exit(1);
  });
'
# Editors parse compiler-args' stdout, so verbose logs go to stderr.
"$port" compiler-args -v "$basic/src/A.res" >"$work/compiler-args-verbose.out" \
  2>"$work/compiler-args-verbose.err"
node -e 'JSON.parse(require("fs").readFileSync(process.argv[1], "utf8"))' \
  "$work/compiler-args-verbose.out"
grep 'Created project context' "$work/compiler-args-verbose.err" >/dev/null
(cd "$basic" && "$port" format -v --check >"$work/format-verbose.out" \
  2>"$work/format-verbose.err") || true
grep 'Created project context' "$work/format-verbose.err" >/dev/null
if grep 'DEBUG' "$work/format-verbose.out" >/dev/null; then
  echo "format -v wrote logs to stdout" >&2
  exit 1
fi
# Format resolves the package graph once, so a package metadata mismatch is
# reported once. This rewrites rather than checks: on Windows the formatter
# emits CRLF, so --check would flag this LF fixture.
format_name_mismatch="$work/format-name-mismatch"
mkdir -p "$format_name_mismatch/src"
printf '%s\n' '{"name":"rescript-name","sources":["src"]}' \
  >"$format_name_mismatch/rescript.json"
printf '%s\n' '{"name":"package-name"}' >"$format_name_mismatch/package.json"
printf 'let value = 1\n' >"$format_name_mismatch/src/A.res"
if ! (cd "$format_name_mismatch" && "$port" format \
  >"$work/format-name-mismatch.out" 2>"$work/format-name-mismatch.err"); then
  echo "format failed on a package with a name mismatch" >&2
  cat "$work/format-name-mismatch.out" "$work/format-name-mismatch.err" >&2
  exit 1
fi
mismatch_warnings=$(grep -c 'package name mismatch' "$work/format-name-mismatch.err" || true)
if [ "$mismatch_warnings" != 1 ]; then
  echo "format reported a package name mismatch $mismatch_warnings times" >&2
  cat "$work/format-name-mismatch.err" >&2
  exit 1
fi
sed 's/"suffix": "\.mjs"/"suffix": "\.mjs", "bsc-flags": ["-w -9"]/' "$basic/rescript.json" > "$basic/rescript.next"
mv "$basic/rescript.next" "$basic/rescript.json"
sed 's/"module": "esmodule"/"module": "es6"/' "$basic/rescript.json" > "$basic/rescript.next"
mv "$basic/rescript.next" "$basic/rescript.json"
"$port" compiler-args "$basic/src/A.res" | grep '"-9"' >/dev/null
gentype_compiler_args=$("$port" compiler-args "$gentype/src/Main.res")
printf '%s\n' "$gentype_compiler_args" | grep '"-bs-gentype-generated-extension"' >/dev/null
printf '%s\n' "$gentype_compiler_args" | grep '"-bs-gentype-bsb-project-root"' >/dev/null
printf '%s\n' "$gentype_compiler_args" | node -e '
  let input = "";
  process.stdin.on("data", chunk => input += chunk);
  process.stdin.on("end", () => {
    const args = JSON.parse(input).compiler_args;
    const runtime = args.indexOf("-runtime-path");
    const dependencyInclude = args.indexOf("-I", 2);
    if (runtime < 0 || (dependencyInclude >= 0 && runtime > dependencyInclude)) {
      process.exit(1);
    }
  });
'
if printf '%s\n' "$gentype_compiler_args" | grep -E '"-bs-gentype-(dep-path|source-dir)"' >/dev/null; then
  echo "compiler-args unexpectedly included full-build GenType paths" >&2
  exit 1
fi

cleanup() {
  for pid in $background_pids; do
    kill -TERM "$pid" 2>/dev/null || true
  done
  for pid in $background_pids; do
    wait "$pid" 2>/dev/null || true
  done
  if [ "${RESCRIPT_KEEP_TEST_WORK:-}" = "1" ]; then
    echo "Preserving isolated test workspace: $work" >&2
  else
    rm -rf "$work"
  fi
}
background_pids=""
trap cleanup EXIT

obstruct_file_with_directory() {
  path=$1
  attempts=0
  while [ "$attempts" -lt 200 ]; do
    rm -f "$path"
    if mkdir "$path" 2>/dev/null; then
      return 0
    fi
    attempts=$((attempts + 1))
    sleep 0.01
  done
  return 1
}

# Waits until a -v watcher logs a watch handle for a path ending in the given
# extended regular expression. Paths use native separators; trailing space
# tolerates CRLF output on Windows.
wait_for_initial_build() {
  log="$1"
  if ! wait_for_text "$log" 'Finished initial compilation'; then
    cat "$log" >&2
    echo "watcher did not finish its initial build" >&2
    return 1
  fi
}

wait_for_any_text() {
  file="$1"
  shift
  attempts=0
  while [ "$attempts" -lt 200 ]; do
    for pattern in "$@"; do
      if grep -Fq "$pattern" "$file" 2>/dev/null; then
        return 0
      fi
    done
    attempts=$((attempts + 1))
    sleep 0.1
  done
  return 1
}

wait_for_count() {
  file="$1"
  pattern="$2"
  expected="$3"
  attempts=0
  while [ "$attempts" -lt 200 ]; do
    count=$(grep -c -- "$pattern" "$file" 2>/dev/null) || count=0
    if [ "$count" -ge "$expected" ]; then
      return 0
    fi
    attempts=$((attempts + 1))
    sleep 0.1
  done
  return 1
}

wait_for_file_gone() {
  file="$1"
  attempts=0
  while [ "$attempts" -lt 200 ]; do
    if [ ! -f "$file" ]; then
      return 0
    fi
    attempts=$((attempts + 1))
    sleep 0.1
  done
  return 1
}

remove_file_with_retry() {
  file=$1
  attempts=0
  while [ "$attempts" -lt 200 ]; do
    if rm -f "$file" 2>/dev/null; then
      return 0
    fi
    attempts=$((attempts + 1))
    sleep 0.01
  done
  echo "could not remove $file" >&2
  return 1
}

stop_watch() {
  project=$1
  pid=$2
  if $windows_posix_shell; then
    remove_file_with_retry "$project/lib/rescript/watch.lock"
    expected_status=0
  else
    kill -TERM "$pid"
    expected_status=143
  fi
  set +e
  wait "$pid"
  stop_status=$?
  set -e
  if [ "$stop_status" -ne "$expected_status" ]; then
    echo "watch of $project exited with $stop_status, expected $expected_status" >&2
    exit 1
  fi
}

remove_obstruction_directory() {
  directory="$1"
  if ! rmdir "$directory" 2>/dev/null && [ -e "$directory" ]; then
    echo "could not remove publication obstruction $directory" >&2
    return 1
  fi
}

printf 'let formatted=1\n' | "$port" format --stdin .res | grep 'let formatted = 1' >/dev/null
if printf 'let =\n' | "$port" format --stdin .res \
  >"$work/format-invalid.out" 2>"$work/format-invalid.err"; then
  echo "format stdin unexpectedly accepted invalid syntax" >&2
  exit 1
fi
grep -F "Error formatting <stdin>:" "$work/format-invalid.err" >/dev/null

format_stdin_tmp="$work/format-stdin-tmp"
format_stdin_fifo="$work/format-stdin.fifo"
# MSYS kill forcibly terminates native processes instead of delivering a
# Windows console control event. Keep the real signal assertions on Unix;
# Windows exercises the same cleanup path through watch.lock removal below.
if ! $windows_posix_shell; then
  mkdir -p "$format_stdin_tmp"
  mkfifo "$format_stdin_fifo"
  exec 9<>"$format_stdin_fifo"
  TMPDIR="$format_stdin_tmp" "$port" format --stdin .res \
    <"$format_stdin_fifo" >"$work/format-signal.out" \
    2>"$work/format-signal.err" &
  format_stdin_pid=$!
  background_pids="$background_pids $format_stdin_pid"
  attempts=0
  while [ "$attempts" -lt 100 ] && \
    [ -z "$(find "$format_stdin_tmp" -type f -print -quit)" ]; do
    attempts=$((attempts + 1))
    sleep 0.05
  done
  if [ "$attempts" -eq 100 ]; then
    echo "stdin formatter did not start reading" >&2
    exit 1
  fi
  kill -TERM "$format_stdin_pid"
  if ! wait_for_pid_gone "$format_stdin_pid"; then
    echo "stdin formatter did not respond to termination" >&2
    exit 1
  fi
  wait "$format_stdin_pid" 2>/dev/null || true
  exec 9>&-
  if find "$format_stdin_tmp" -type f -print -quit | grep . >/dev/null; then
    echo "stdin formatter left a temporary file after termination" >&2
    exit 1
  fi
fi

printf 'let unformatted=1\n' >"$work/unformatted.res"
if "$port" format --check "$work/unformatted.res" \
  >"$work/format-check.out" 2>"$work/format-check.err"; then
  echo "format check unexpectedly accepted an unformatted file" >&2
  exit 1
fi
# Paths are shown relative to the current directory when they are below it.
tr '\\' '/' <"$work/format-check.err" | \
  grep -E '^\[format check\] .*unformatted\.res$' >/dev/null
grep -F "The file listed above needs formatting" \
  "$work/format-check.err" >/dev/null
grep -F "Formatting check failed" "$work/format-check.err" >/dev/null

"$port" build "$no_bin_annot" >/dev/null
test -f "$no_bin_annot/lib/rescript/NoBinAnnot.cmi"
test -f "$no_bin_annot/lib/rescript/NoBinAnnot.cmj"
test -f "$no_bin_annot/src/NoBinAnnot.js"
test ! -e "$no_bin_annot/lib/rescript/NoBinAnnot.cmt"

if (cd "$basic/src" && "$port" format --check) \
  >"$work/format-nested.out" 2>"$work/format-nested.err"; then
  echo "format unexpectedly searched above the current directory" >&2
  exit 1
fi
basic_src_native=$(native_path "$basic/src")
tr '\\' '/' <"$work/format-nested.err" | \
  grep -F "Could not read rescript.json at $basic_src_native" >/dev/null

rm -rf "$basic/lib" "$failure/lib"
rm -rf "$legacy_config/lib"
mv "$legacy_config/rescript.json" "$legacy_config/bsconfig.json"
rm -rf "$features/lib"
rm -rf "$gentype/lib"
rm -rf "$gentype/node_modules/dep/lib"
rm -rf "$dependency/lib" "$dependency/node_modules/dep/lib"
sed 's/"dependencies"/"bs-dependencies"/' "$dependency/rescript.json" > "$dependency/rescript.next"
mv "$dependency/rescript.next" "$dependency/rescript.json"
sed 's/}$/,"suffix":".mjs"}/' "$dependency/rescript.json" > "$dependency/rescript.next"
mv "$dependency/rescript.next" "$dependency/rescript.json"
sed 's/}$/,"suffix":".cjs"}/' "$dependency/node_modules/dep/rescript.json" > "$dependency/node_modules/dep/rescript.next"
mv "$dependency/node_modules/dep/rescript.next" "$dependency/node_modules/dep/rescript.json"
rm -rf "$post_build/lib"
rm -rf "$ppx_filter/lib"
rm -rf "$out_of_source/lib"
rm -rf "$namespace/lib"
rm -rf "$namespace_entry/lib"
rm -rf "$source_map/lib"
mkdir -p "$monorepo/node_modules"
directory_link "$monorepo/packages/consumer" "$monorepo/node_modules/consumer"
directory_link "$monorepo/packages/dep" "$monorepo/node_modules/dep"

# A command run from a listed workspace package may resolve sibling packages,
# but those siblings are ordinary dependencies for this invocation. In
# particular, their development-only dependency graph must remain dormant and
# their sources must not be added to the invoking package's analysis metadata.
cp "$monorepo/packages/dep/rescript.json" \
  "$monorepo/packages/dep/rescript.original"
printf '%s\n' \
  '{"name":"dep","sources":"src","dev-dependencies":["missing-dev"]}' \
  >"$monorepo/packages/dep/rescript.json"
"$port" build "$monorepo/packages/consumer"
test -f "$monorepo/packages/consumer/src/Consumer.js"
test -f "$monorepo/packages/dep/src/Dep.js"
test ! -f "$monorepo/packages/dep/lib/rescript/.sourcedirs.json"
node - "$monorepo/packages/consumer/lib/rescript/.sourcedirs.json" \
  "$monorepo/packages/dep" <<'NODE'
const fs = require("fs");
const [sourceDirsPath, dependencyPath] = process.argv.slice(2);
const sourceDirs = JSON.parse(fs.readFileSync(sourceDirsPath, "utf8"));
const normalize = value => value.replaceAll("\\", "/");
if (JSON.stringify(sourceDirs.dirs) !== JSON.stringify(["src"])) {
  throw new Error(`unexpected direct-package source dirs: ${JSON.stringify(sourceDirs.dirs)}`);
}
if (sourceDirs.cmt_scan.length !== 1 || normalize(sourceDirs.cmt_scan[0].build_root) !== "lib/rescript") {
  throw new Error(`unexpected direct-package scan plan: ${JSON.stringify(sourceDirs.cmt_scan)}`);
}
const packages = new Map(sourceDirs.pkgs);
if (normalize(packages.get("dep")) !== normalize(dependencyPath)) {
  throw new Error(`missing absolute sibling dependency path: ${JSON.stringify(sourceDirs.pkgs)}`);
}
NODE
mv "$monorepo/packages/dep/rescript.original" \
  "$monorepo/packages/dep/rescript.json"
rm -f "$basic/src/A.mjs" "$basic/src/B.mjs" "$basic/src/WithInterface.mjs"

"$port" build "$legacy_config"
test -f "$legacy_config/src/A.mjs"

"$port" build --filter 'A\.res$' "$basic"
test -f "$basic/src/A.mjs"
test -f "$basic/src/Authored.js"
test ! -f "$basic/src/B.mjs"
rm -rf "$basic/lib"
rm -f "$basic/src/A.mjs"
# A lib/bs of an earlier version is removed by the first build, and does not
# make it remove authored JavaScript.
mkdir -p "$basic/lib/bs/other"
touch "$basic/lib/bs/other/Authored.js"

"$port" build --after-build 'test -f src/A.mjs' "$basic"
# The command runs through the shell, so its operators and exit status count;
# this one works in both /bin/sh and cmd.exe.
if "$port" build --after-build 'echo shell-ok && exit 3' "$basic" \
  >"$work/after-build-shell.log" 2>&1; then
  echo "a failing --after-build shell command did not fail the build" >&2
  exit 1
fi
grep -q 'shell-ok' "$work/after-build-shell.log"
grep -q -- '--after-build command failed with exit code 3' \
  "$work/after-build-shell.log"
test ! -d "$basic/lib/bs"
test -f "$basic/src/A.mjs"
test -f "$basic/src/Authored.js"
test -f "$basic/src/B.mjs"
test -f "$basic/src/WithInterface.mjs"
test -f "$basic/lib/rescript/A.cmi"
test -f "$basic/lib/rescript/WithInterface.cmti"

printf '\nlet streamedAfterBuild = 1\n' >>"$basic/src/A.res"
after_build_release="$basic/after-build-release"
after_build_log="$basic/after-build-stream.log"
"$port" build --after-build \
  "node $(native_path "$root/tests/build_tests/isolated/stream-after-build.js") $(native_path "$after_build_release")" \
  "$basic" >"$after_build_log" 2>&1 &
after_build_pid=$!
background_pids="$background_pids $after_build_pid"
if ! wait_for_text "$after_build_log" RESCRIPT_AFTER_BUILD_READY; then
  cat "$after_build_log" >&2
  exit 1
fi
touch "$after_build_release"
wait "$after_build_pid"

# Keep a stale working CMI only while its dependents compile, so bsc can emit
# its source-level missing-module diagnostic. It must not survive the command.
"$port" build "$cleanup_lifecycle" >/dev/null
mv "$cleanup_lifecycle/src/A.res" "$cleanup_lifecycle/src/A2.res"
if "$port" build "$cleanup_lifecycle" >/dev/null 2>&1; then
  echo "build after a depended-on rename unexpectedly succeeded" >&2
  exit 1
fi
test ! -f "$cleanup_lifecycle/lib/rescript/A.cmi"

# Destructive cleanup must invalidate consumers before a later deletion error
# can abort the command and erase the removed module's AST provenance.
"$port" build "$cleanup_failure" >/dev/null
rm "$cleanup_failure/src/A.res" "$cleanup_failure/src/A.mjs"
mkdir "$cleanup_failure/src/A.mjs"
if "$port" build "$cleanup_failure" >/dev/null 2>&1; then
  echo "cleanup with an obstructing output unexpectedly succeeded" >&2
  exit 1
fi
rmdir "$cleanup_failure/src/A.mjs"
if "$port" build "$cleanup_failure" \
  >"$cleanup_failure/retry.log" 2>&1; then
  echo "cleanup failure forgot the removed dependency" >&2
  exit 1
fi
grep -F 'A' "$cleanup_failure/retry.log" >/dev/null

"$port" build "$config_cleanup_invalidation" >/dev/null
printf '%s\n' '{"name":"dep","sources":[]}' \
  >"$config_cleanup_invalidation/packages/dep/rescript.json"
if "$port" build "$config_cleanup_invalidation" \
  >"$config_cleanup_invalidation/removal.log" 2>&1; then
  echo "config cleanup forgot a removed dependency" >&2
  exit 1
fi
grep -F 'Dep' "$config_cleanup_invalidation/removal.log" >/dev/null

"$port" build "$package_name_mismatch" >/dev/null
printf 'let value = "changed"\n' \
  >"$package_name_mismatch/packages/dep/src/Dep.res"
if "$port" build "$package_name_mismatch" \
  >"$package_name_mismatch/mismatch.log" 2>&1; then
  echo "package metadata mismatch dropped a dependency edge" >&2
  exit 1
fi
grep -F 'string' "$package_name_mismatch/mismatch.log" >/dev/null

sed 's/"suffix": "\.mjs"/"suffix": ".custom.js"/' \
  "$suffix_removal/rescript.json" >"$suffix_removal/rescript.next"
mv "$suffix_removal/rescript.next" "$suffix_removal/rescript.json"
"$port" build "$suffix_removal" >/dev/null
test -f "$suffix_removal/src/A.custom.js"
rm "$suffix_removal/src/A.res"
sed 's/"suffix": "\.custom.js"/"suffix": ".js"/' \
  "$suffix_removal/rescript.json" >"$suffix_removal/rescript.next"
mv "$suffix_removal/rescript.next" "$suffix_removal/rescript.json"
if "$port" build "$suffix_removal" >/dev/null 2>&1; then
  echo "suffix change with a removed dependency unexpectedly succeeded" >&2
  exit 1
fi
test ! -e "$suffix_removal/src/A.custom.js"

sed 's/"suffix": "\.mjs"/"suffix": ".custom.js"/' \
  "$suffix_failure/rescript.json" >"$suffix_failure/rescript.next"
mv "$suffix_failure/rescript.next" "$suffix_failure/rescript.json"
"$port" build "$suffix_failure" >/dev/null
test -f "$suffix_failure/src/A.custom.js"
printf 'let value: int = "broken"\n' >"$suffix_failure/src/A.res"
if "$port" build "$suffix_failure" >/dev/null 2>&1; then
  echo "invalid source unexpectedly compiled before suffix change" >&2
  exit 1
fi
printf 'let value = 41\n' >"$suffix_failure/src/A.res"
sed 's/"suffix": "\.custom.js"/"suffix": ".js"/' \
  "$suffix_failure/rescript.json" >"$suffix_failure/rescript.next"
mv "$suffix_failure/rescript.next" "$suffix_failure/rescript.json"
"$port" build "$suffix_failure" >/dev/null
test ! -e "$suffix_failure/src/A.custom.js"
test -f "$suffix_failure/src/A.js"

# A successful parse must remain compile-dirty when another file aborts the
# same build before compilation starts.
cp "$basic/src/B.res" "$basic/src/B.backup"
printf '\nlet recoveredAfterPeerParseFailure = 42\n' >> "$basic/src/A.res"
printf 'let broken =\n' > "$basic/src/B.res"
if "$port" build "$basic" >/dev/null 2>&1; then
  echo "build with parser error unexpectedly succeeded" >&2
  exit 1
fi
mv "$basic/src/B.backup" "$basic/src/B.res"
if ! "$port" build "$basic" >"$basic/peer-parse-retry.log" 2>&1; then
  cat "$basic/peer-parse-retry.log" >&2
  exit 1
fi
if ! grep 'recoveredAfterPeerParseFailure' "$basic/src/A.mjs" >/dev/null; then
  cat "$basic/peer-parse-retry.log" >&2
  echo "peer parse failure left stale output for A" >&2
  exit 1
fi

# Removing an interface from a lowercase-named source must rebuild the
# implementation before dependents can observe exports hidden by that interface.
printf 'let visible = 1\nlet hidden = 2\n' > "$basic/src/lower.res"
printf 'let visible: int\n' > "$basic/src/lower.resi"
printf 'let value = Lower.visible\n' > "$basic/src/LowerConsumer.res"
"$port" build "$basic" >/dev/null
rm "$basic/src/lower.resi"
printf 'let value = Lower.hidden\n' > "$basic/src/LowerConsumer.res"
"$port" build "$basic" >/dev/null
grep 'hidden' "$basic/src/LowerConsumer.mjs" >/dev/null
test ! -f "$basic/lib/rescript/lower.cmti"

"$port" clean "$basic"
test ! -f "$basic/src/A.mjs"

watch_basic="$work/watch-basic"
cp -R "$root/tests/build_tests/isolated/basic" "$watch_basic"
rm -rf "$watch_basic/lib"
rm -f "$watch_basic/src/A.mjs" "$watch_basic/src/B.mjs" "$watch_basic/src/WithInterface.mjs"
"$port" watch "$watch_basic" >"$watch_basic/watch.log" 2>&1 &
watch_pid=$!
background_pids="$background_pids $watch_pid"
if ! wait_for_file "$watch_basic/src/A.mjs"; then
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
wait_for_initial_build "$watch_basic/watch.log"
test -f "$watch_basic/lib/rescript/watch.lock"
grep '^[0-9][0-9]*$' "$watch_basic/lib/rescript/watch.lock" >/dev/null
printf '\nlet watchedValue = 1\n' >> "$watch_basic/src/B.res"
if ! wait_for_text "$watch_basic/src/B.mjs" 'watchedValue'; then
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
sed 's/"\.mjs"/".js"/' "$watch_basic/rescript.json" > "$watch_basic/rescript.next"
mv "$watch_basic/rescript.next" "$watch_basic/rescript.json"
if ! wait_for_file "$watch_basic/src/A.js"; then
  cat "$watch_basic/watch.log" >&2
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
test -f "$watch_basic/src/A.js"
test ! -f "$watch_basic/src/A.mjs"
printf 'let message = "new source"\n' > "$watch_basic/src/New.res"
if ! wait_for_file "$watch_basic/src/New.js"; then
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
test -f "$watch_basic/src/New.js"
mkdir "$watch_basic/src/new-directory"
printf 'let nested = "new directory"\n' \
  > "$watch_basic/src/new-directory/Nested.res"
if ! wait_for_file "$watch_basic/src/new-directory/Nested.js"; then
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
rm -f "$watch_basic/src/New.res"
if ! wait_for_file_gone "$watch_basic/src/New.js"; then
  kill -TERM "$watch_pid" 2>/dev/null || true
  wait "$watch_pid" 2>/dev/null || true
  exit 1
fi
test ! -f "$watch_basic/src/New.js"

# A shallow watch on the nearest existing ancestor must advance one directory
# at a time until a configured nested source root exists. The slash in the JSON
# path also exercises native separator normalization on Windows.
"$port" watch -v "$missing_nested_source" \
  >"$missing_nested_source/watch.log" 2>&1 &
missing_nested_source_pid=$!
background_pids="$background_pids $missing_nested_source_pid"
wait_for_initial_build "$missing_nested_source/watch.log"
mkdir "$missing_nested_source/generated"
if ! wait_for_watch "$missing_nested_source/watch.log" '[/\\]generated[/\\]\.'; then
  cat "$missing_nested_source/watch.log" >&2
  exit 1
fi
mkdir "$missing_nested_source/generated/nested"
if ! wait_for_watch "$missing_nested_source/watch.log" '[/\\]nested'; then
  cat "$missing_nested_source/watch.log" >&2
  exit 1
fi
printf 'let value = 1\n' \
  >"$missing_nested_source/generated/nested/Main.res"
if ! wait_for_file "$missing_nested_source/generated/nested/Main.mjs"; then
  cat "$missing_nested_source/watch.log" >&2
  exit 1
fi
# The watcher announces why it exits. MSYS cannot deliver a catchable signal,
# so the signal case is checked on Unix only.
kill -TERM "$missing_nested_source_pid"
wait "$missing_nested_source_pid" 2>/dev/null || true
if ! $windows_posix_shell && \
  ! grep -F 'Exiting...' "$missing_nested_source/watch.log" >/dev/null; then
  echo "watch did not report its exit after SIGTERM" >&2
  cat "$missing_nested_source/watch.log" >&2
  exit 1
fi
"$port" watch "$missing_nested_source" \
  >"$missing_nested_source/lock-exit.log" 2>&1 &
lock_exit_pid=$!
background_pids="$background_pids $lock_exit_pid"
wait_for_initial_build "$missing_nested_source/lock-exit.log"
rm -f "$missing_nested_source/lib/rescript/watch.lock"
wait "$lock_exit_pid" 2>/dev/null || true
if ! grep -F 'Exiting... (lockfile removed)' \
    "$missing_nested_source/lock-exit.log" >/dev/null; then
  echo "watch did not report its exit after lib/rescript/watch.lock was removed" >&2
  cat "$missing_nested_source/lock-exit.log" >&2
  exit 1
fi

# A successfully published interface must invalidate its dependents even when
# the corresponding implementation fails and aborts the rest of that build.
interface_failure_log="$interface_failure_recovery/watch.log"
"$port" watch "$interface_failure_recovery" \
  >"$interface_failure_log" 2>&1 &
interface_failure_pid=$!
background_pids="$background_pids $interface_failure_pid"
if ! wait_for_file "$interface_failure_recovery/src/B.mjs"; then
  cat "$interface_failure_log" >&2
  exit 1
fi
wait_for_initial_build "$interface_failure_log"
printf 'let value: string\n' \
  >"$interface_failure_recovery/src/A.resi"
if ! wait_for_text "$interface_failure_log" 'does not match the interface'; then
  cat "$interface_failure_log" >&2
  exit 1
fi
printf 'let value = "fixed"\n' \
  >"$interface_failure_recovery/src/A.res"
if ! wait_for_text "$interface_failure_log" 'This has type:'; then
  cat "$interface_failure_log" >&2
  exit 1
fi
kill -TERM "$interface_failure_pid"
wait "$interface_failure_pid" 2>/dev/null || true

# A parsed interface remains pending when another source prevents compilation.
printf 'let value: int\n' >"$interface_failure_recovery/src/A.resi"
printf 'let value = 1\n' >"$interface_failure_recovery/src/A.res"
"$port" build "$interface_failure_recovery"
printf 'let value: string\n' \
  >"$interface_failure_recovery/src/A.resi"
printf 'let =\n' >"$interface_failure_recovery/src/Broken.res"
if "$port" build "$interface_failure_recovery" \
  >"$interface_failure_recovery/pending-interface.log" 2>&1; then
  echo "build unexpectedly accepted the broken source" >&2
  exit 1
fi
printf 'let valid = true\n' >"$interface_failure_recovery/src/Broken.res"
if "$port" build "$interface_failure_recovery" \
  >>"$interface_failure_recovery/pending-interface.log" 2>&1; then
  echo "pending interface change was forgotten after a parse failure" >&2
  exit 1
fi
grep 'does not match the interface' \
  "$interface_failure_recovery/pending-interface.log" >/dev/null

"$port" build "$directory_symlink"
"$port" build "$directory_symlink" >"$directory_symlink/unchanged.log" 2>&1
grep 'Parsed 0 source files' "$directory_symlink/unchanged.log" >/dev/null
grep 'Compiled 0 modules' "$directory_symlink/unchanged.log" >/dev/null

"$port" watch "$recursive_lib" >"$recursive_lib/watch.log" 2>&1 &
recursive_lib_pid=$!
background_pids="$background_pids $recursive_lib_pid"
if ! wait_for_file "$recursive_lib/src/lib/Nested.mjs"; then
  cat "$recursive_lib/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$recursive_lib/watch.log"
printf 'let value = 2\n' >"$recursive_lib/src/lib/Nested.res"
if ! wait_for_text "$recursive_lib/src/lib/Nested.mjs" 'value = 2'; then
  cat "$recursive_lib/watch.log" >&2
  exit 1
fi
kill -TERM "$recursive_lib_pid"
wait "$recursive_lib_pid" 2>/dev/null || true

"$port" watch --filter '^Main\.res$' "$filtered_dependency" \
  >"$filtered_dependency/watch.log" 2>&1 &
filtered_dependency_pid=$!
background_pids="$background_pids $filtered_dependency_pid"
if ! wait_for_file "$filtered_dependency/packages/dep/src/Helper.mjs"; then
  cat "$filtered_dependency/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$filtered_dependency/watch.log"
test -f "$filtered_dependency/src/Main.mjs"
test ! -f "$filtered_dependency/src/Ignored.mjs"
printf 'let value = 2\n' \
  >"$filtered_dependency/packages/dep/src/Helper.res"
if ! wait_for_text "$filtered_dependency/packages/dep/src/Helper.mjs" \
  'value = 2'; then
  cat "$filtered_dependency/watch.log" >&2
  exit 1
fi
kill -TERM "$filtered_dependency_pid"
wait "$filtered_dependency_pid" 2>/dev/null || true
printf 'let value = { let unused = 2; 1 }\n' \
  >"$filtered_dependency/packages/dep/src/Helper.res"
if "$port" build --warn-error A "$filtered_dependency" \
  >"$filtered_dependency/warn-error.log" 2>&1; then
  echo "--warn-error did not apply to a local dependency" >&2
  exit 1
fi

if $file_symlinks_supported; then
  "$port" watch "$symlink_source" >"$symlink_source/watch.log" 2>&1 &
  symlink_source_pid=$!
  background_pids="$background_pids $symlink_source_pid"
  if ! wait_for_file "$symlink_source/src/Linked.mjs"; then
    cat "$symlink_source/watch.log" >&2
    exit 1
  fi
  wait_for_initial_build "$symlink_source/watch.log"
  printf 'let value = 2\n' >"$symlink_source/shared/Source.js"
  if ! wait_for_text "$symlink_source/src/Linked.mjs" 'value = 2'; then
    cat "$symlink_source/watch.log" >&2
    exit 1
  fi
  symlink_replacement=$(mktemp "${TMPDIR:-/tmp}/build-system-symlink-target.XXXXXX")
  printf 'let value = 3\n' >"$symlink_replacement"
  mv "$symlink_replacement" "$symlink_source/shared/Source.js"
  if ! wait_for_text "$symlink_source/src/Linked.mjs" 'value = 3'; then
    cat "$symlink_source/watch.log" >&2
    exit 1
  fi
  kill -TERM "$symlink_source_pid"
  wait "$symlink_source_pid" 2>/dev/null || true

  "$port" watch "$symlink_alias" >"$symlink_alias/watch.log" 2>&1 &
  symlink_alias_pid=$!
  background_pids="$background_pids $symlink_alias_pid"
  if ! wait_for_file "$symlink_alias/src/Linked.mjs"; then
    cat "$symlink_alias/watch.log" >&2
    exit 1
  fi
  wait_for_initial_build "$symlink_alias/watch.log"
  printf 'let value = 2\n' >"$symlink_alias/src/Original.res"
  if ! wait_for_text "$symlink_alias/src/Original.mjs" 'value = 2' \
    || ! wait_for_text "$symlink_alias/src/Linked.mjs" 'value = 2'; then
    cat "$symlink_alias/watch.log" >&2
    exit 1
  fi
  kill -TERM "$symlink_alias_pid"
  wait "$symlink_alias_pid" 2>/dev/null || true
fi

"$port" watch "$post_build_cmi" >"$post_build_cmi/watch.log" 2>&1 &
post_build_cmi_pid=$!
background_pids="$background_pids $post_build_cmi_pid"
if ! wait_for_file "$post_build_cmi/src/B.mjs"; then
  cat "$post_build_cmi/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$post_build_cmi/watch.log"
rm "$post_build_cmi/allow-post-build"
printf 'let value = "changed"\n' >"$post_build_cmi/src/A.res"
if ! wait_for_text "$post_build_cmi/watch.log" \
  'js-post-build command failed'; then
  cat "$post_build_cmi/watch.log" >&2
  exit 1
fi
touch "$post_build_cmi/allow-post-build"
printf 'let value = "changed"\n\n' >"$post_build_cmi/src/A.res"
if ! wait_for_text "$post_build_cmi/watch.log" 'This has type:'; then
  cat "$post_build_cmi/watch.log" >&2
  exit 1
fi
kill -TERM "$post_build_cmi_pid"
wait "$post_build_cmi_pid" 2>/dev/null || true

"$port" build "$post_build_retry"
rm "$post_build_retry/allow-post-build"
printf 'let value = 2\n' >"$post_build_retry/src/A.res"
if "$port" build "$post_build_retry" \
  >"$post_build_retry/first-failure.log" 2>&1; then
  echo "post-build failure unexpectedly succeeded" >&2
  exit 1
fi
if "$port" build "$post_build_retry" \
  >"$post_build_retry/retry-failure.log" 2>&1; then
  echo "a fresh build forgot the failed post-build command" >&2
  exit 1
fi
grep 'js-post-build command failed' \
  "$post_build_retry/retry-failure.log" >/dev/null
touch "$post_build_retry/allow-post-build"
"$port" build "$post_build_retry"
grep 'value = 2' "$post_build_retry/src/A.mjs" >/dev/null

"$port" build "$moved_source"
mv "$moved_source/src/A.res" "$moved_source/src/nested/A.res"
"$port" build "$moved_source"
if [ -f "$moved_source/src/A.mjs" ]; then
  echo "moved source left its old generated output" >&2
  find "$moved_source" -type f -print >&2
  exit 1
fi
if ! grep 'value = 1' "$moved_source/src/nested/A.mjs" >/dev/null; then
  echo "moved source did not produce the expected nested output" >&2
  find "$moved_source" -type f -print >&2
  exit 1
fi

"$port" watch "$parse_publication" \
  >"$parse_publication/watch.log" 2>&1 &
parse_publication_pid=$!
background_pids="$background_pids $parse_publication_pid"
parse_destination="$parse_publication/lib/rescript/A.ast"
if ! wait_for_text "$parse_publication/watch.log" \
  'Finished initial compilation' \
  || ! wait_for_file "$parse_destination"; then
  cat "$parse_publication/watch.log" >&2
  echo "initial watch did not finish and publish $parse_destination" >&2
  exit 1
fi
if ! rm "$parse_destination"; then
  cat "$parse_publication/watch.log" >&2
  echo "could not remove published parse artifact $parse_destination" >&2
  exit 1
fi
if ! mkdir "$parse_destination"; then
  cat "$parse_publication/watch.log" >&2
  echo "could not obstruct parse publication at $parse_destination" >&2
  exit 1
fi
printf 'let value = 2\n' >"$parse_publication/src/A.res"
if ! wait_for_text "$parse_publication/watch.log" \
  "$(basename "$parse_destination")"; then
  cat "$parse_publication/watch.log" >&2
  exit 1
fi
remove_obstruction_directory "$parse_destination"
printf 'let other = 2\n' >"$parse_publication/src/B.res"
if ! wait_for_text "$parse_publication/src/A.mjs" 'value = 2'; then
  cat "$parse_publication/watch.log" >&2
  echo "parse publication failure forgot the changed source" >&2
  exit 1
fi
kill -TERM "$parse_publication_pid"
wait "$parse_publication_pid" 2>/dev/null || true

"$port" watch "$multi_package_pending" \
  >"$multi_package_pending/watch.log" 2>&1 &
multi_package_pending_pid=$!
background_pids="$background_pids $multi_package_pending_pid"
dep1_destination="$multi_package_pending/packages/dep1/lib/rescript/A.ast"
if ! wait_for_text "$multi_package_pending/watch.log" \
  'Finished initial compilation' \
  || ! wait_for_file "$dep1_destination"; then
  cat "$multi_package_pending/watch.log" >&2
  echo "initial watch did not finish and publish $dep1_destination" >&2
  exit 1
fi
obstruct_file_with_directory "$dep1_destination"
printf 'let value = 2\n' >"$multi_package_pending/packages/dep2/src/B.res"
printf 'let value = 2\n' >"$multi_package_pending/packages/dep1/src/A.res"
if ! wait_for_text "$multi_package_pending/watch.log" \
  "$(basename "$dep1_destination")"; then
  cat "$multi_package_pending/watch.log" >&2
  exit 1
fi
remove_obstruction_directory "$dep1_destination"
printf 'let other = 2\n' >"$multi_package_pending/src/Other.res"
if ! wait_for_text "$multi_package_pending/packages/dep2/src/B.mjs" \
  'value = 2'; then
  cat "$multi_package_pending/watch.log" >&2
  echo "an earlier package failure forgot another package's edit" >&2
  exit 1
fi
kill -TERM "$multi_package_pending_pid"
wait "$multi_package_pending_pid" 2>/dev/null || true

"$port" watch "$full_watch_recovery" \
  >"$full_watch_recovery/watch.log" 2>&1 &
full_watch_recovery_pid=$!
background_pids="$background_pids $full_watch_recovery_pid"
full_watch_destination="$full_watch_recovery/lib/rescript/C.ast"
if ! wait_for_text "$full_watch_recovery/watch.log" \
  'Finished initial compilation' \
  || ! wait_for_file "$full_watch_destination"; then
  cat "$full_watch_recovery/watch.log" >&2
  echo "initial watch did not finish and publish $full_watch_destination" >&2
  exit 1
fi
obstruct_file_with_directory "$full_watch_destination"
rm "$full_watch_recovery/src/B.res"
printf 'let value = 2\n' >"$full_watch_recovery/src/C.res"
if ! wait_for_text "$full_watch_recovery/watch.log" \
  "$(basename "$full_watch_destination")"; then
  cat "$full_watch_recovery/watch.log" >&2
  exit 1
fi
remove_obstruction_directory "$full_watch_destination"
printf 'let value = 3\n' >"$full_watch_recovery/src/C.res"
if ! wait_for_text "$full_watch_recovery/watch.log" 'Compiled 2 modules'; then
  cat "$full_watch_recovery/watch.log" >&2
  echo "full-watch parse recovery forgot deleted-dependency invalidation" >&2
  exit 1
fi
kill -TERM "$full_watch_recovery_pid"
wait "$full_watch_recovery_pid" 2>/dev/null || true

"$port" build "$deletion_retry" >/dev/null
rm "$deletion_retry/src/B.res"
printf 'let value =\n' >"$deletion_retry/src/C.res"
if "$port" build "$deletion_retry" >/dev/null 2>&1; then
  echo "deletion plus parse failure unexpectedly succeeded" >&2
  exit 1
fi
printf 'let value = 2\n' >"$deletion_retry/src/C.res"
if "$port" build "$deletion_retry" \
  >"$deletion_retry/retry.log" 2>&1; then
  echo "a fresh build forgot deleted-dependency invalidation" >&2
  exit 1
fi
if ! grep 'Compiled 2 modules' "$deletion_retry/retry.log" >/dev/null; then
  cat "$deletion_retry/retry.log" >&2
  echo "deleted dependency did not invalidate its consumer after parse recovery" >&2
  exit 1
fi

"$port" build "$namespace_repair" >/dev/null
namespace_repair_destination="$namespace_repair/packages/dep/lib/rescript/Ns.cmj"
obstruct_file_with_directory "$namespace_repair_destination"
"$port" watch "$namespace_repair" >"$namespace_repair/watch.log" 2>&1 &
namespace_repair_pid=$!
background_pids="$background_pids $namespace_repair_pid"
if ! wait_for_text "$namespace_repair/watch.log" \
  "$(basename "$namespace_repair_destination")"; then
  cat "$namespace_repair/watch.log" >&2
  exit 1
fi
remove_obstruction_directory "$namespace_repair_destination"
printf 'let other = 2\n' >"$namespace_repair/src/Other.res"
if ! wait_for_file "$namespace_repair_destination" \
  || ! wait_for_text "$namespace_repair/src/Other.mjs" 'other = 2'; then
  cat "$namespace_repair/watch.log" >&2
  echo "failed namespace repair was not retried" >&2
  exit 1
fi
kill -TERM "$namespace_repair_pid"
wait "$namespace_repair_pid" 2>/dev/null || true

"$port" watch "$retained_cycle" >"$retained_cycle/watch.log" 2>&1 &
retained_cycle_pid=$!
background_pids="$background_pids $retained_cycle_pid"
if ! wait_for_file "$retained_cycle/src/A.mjs"; then
  cat "$retained_cycle/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$retained_cycle/watch.log"
printf 'let value: int = "broken"\n' >"$retained_cycle/src/A.res"
if ! wait_for_text "$retained_cycle/watch.log" 'expected to have type'; then
  cat "$retained_cycle/watch.log" >&2
  exit 1
fi
printf 'let value = B.dependent\n' >"$retained_cycle/src/A.res"
if ! wait_for_text "$retained_cycle/watch.log" 'circular dependency'; then
  cat "$retained_cycle/watch.log" >&2
  exit 1
fi
if grep -F 'from "./B.mjs"' "$retained_cycle/src/A.mjs" >/dev/null; then
  cat "$retained_cycle/src/A.mjs" >&2
  cat "$retained_cycle/watch.log" >&2
  echo "cycle member was compiled from retained dirty state" >&2
  exit 1
fi
printf 'let dependent = 1\n' >"$retained_cycle/src/B.res"
if ! wait_for_text "$retained_cycle/src/A.mjs" 'from "./B.mjs"'; then
  cat "$retained_cycle/src/A.mjs" >&2
  cat "$retained_cycle/watch.log" >&2
  echo "cycle recovery did not compile retained pending work" >&2
  exit 1
fi
kill -TERM "$retained_cycle_pid"
wait "$retained_cycle_pid" 2>/dev/null || true

# Initial watch recovery must retain freshness work discovered alongside an
# unrelated parse failure.
"$port" build "$initial_failure_freshness" >/dev/null
rm "$initial_failure_freshness/lib/rescript/A.cmi"
printf 'let other =\n' >"$initial_failure_freshness/src/B.res"
"$port" watch "$initial_failure_freshness" \
  >"$initial_failure_freshness/watch.log" 2>&1 &
initial_failure_freshness_pid=$!
background_pids="$background_pids $initial_failure_freshness_pid"
if ! wait_for_text "$initial_failure_freshness/watch.log" \
  'This let-binding misses an expression'; then
  cat "$initial_failure_freshness/watch.log" >&2
  exit 1
fi
printf 'let other = 2\n' >"$initial_failure_freshness/src/B.res"
if ! wait_for_file "$initial_failure_freshness/lib/rescript/A.cmi"; then
  cat "$initial_failure_freshness/watch.log" >&2
  echo "initial parse recovery forgot missing compile artifacts" >&2
  exit 1
fi
kill -TERM "$initial_failure_freshness_pid"
wait "$initial_failure_freshness_pid" 2>/dev/null || true

"$port" build "$duplicate_selection" >/dev/null
"$port" build "$external_duplicate" >"$external_duplicate/build.log" 2>&1
tr '\\' '/' <"$external_duplicate/build.log" | \
  grep -F 'node_modules/shared (chosen)' >/dev/null
if "$port" build "$external_cycle" \
  >"$external_cycle/build.log" 2>&1; then
  echo "external dependency cycle unexpectedly built" >&2
  exit 1
fi
grep -F "circular dependency" "$external_cycle/build.log" >/dev/null
tr '\\' '/' <"$external_cycle/build.log" | \
  grep -F 'store/cycle-dep/src/CycleDep.res' >/dev/null
if "$port" build "$external_namespace" \
  >"$external_namespace/build.log" 2>&1; then
  echo "external namespace collision unexpectedly built" >&2
  exit 1
fi
grep -F "Namespace SharedNs is provided by both" \
  "$external_namespace/build.log" >/dev/null
tr '\\' '/' <"$external_namespace/build.log" | \
  grep -F 'store/ns-one' >/dev/null
mkdir -p \
  "$duplicate_selection/node_modules/a/node_modules/shared/lib/rescript"
printf 'preserve nested duplicate\n' \
  >"$duplicate_selection/node_modules/a/node_modules/shared/lib/rescript/marker"
"$port" clean "$duplicate_selection" >/dev/null
test ! -f "$duplicate_selection/node_modules/shared/src/Shared.mjs"
test -f \
  "$duplicate_selection/node_modules/a/node_modules/shared/lib/rescript/marker"
"$port" watch "$duplicate_selection" \
  >"$duplicate_selection/watch.log" 2>&1 &
duplicate_selection_pid=$!
background_pids="$background_pids $duplicate_selection_pid"
if ! wait_for_file "$duplicate_selection/src/Main.mjs"; then
  cat "$duplicate_selection/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$duplicate_selection/watch.log"
printf 'let value = 3\n' \
  >"$duplicate_selection/node_modules/shared/src/Shared.res"
if ! wait_for_text \
  "$duplicate_selection/node_modules/shared/src/Shared.mjs" 'value = 3'; then
  cat "$duplicate_selection/watch.log" >&2
  exit 1
fi
kill -TERM "$duplicate_selection_pid"
wait "$duplicate_selection_pid" 2>/dev/null || true

# Dependency traversal must continue through installed packages because a
# later edge can resolve back into the local workspace and therefore needs a
# source watch.
"$port" watch "$transitive_local_watch" \
  >"$transitive_local_watch/watch.log" 2>&1 &
transitive_local_watch_pid=$!
background_pids="$background_pids $transitive_local_watch_pid"
transitive_local_output="$transitive_local_watch/packages/local/src/Local.mjs"
if ! wait_for_text "$transitive_local_output" 'value = 1'; then
  cat "$transitive_local_watch/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$transitive_local_watch/watch.log"
printf 'let value = 2\n' \
  >"$transitive_local_watch/packages/local/src/Local.res"
if ! wait_for_text "$transitive_local_output" 'value = 2'; then
  cat "$transitive_local_watch/watch.log" >&2
  exit 1
fi
kill -TERM "$transitive_local_watch_pid"
wait "$transitive_local_watch_pid" 2>/dev/null || true

# A watch rebuild after an unrelated edit replays warnings from modules it
# doesn't recompile. Compiler requests are counted at the logical request log.
cp -R "$root/tests/build_tests/isolated/warning-replay" "$work/warning-replay"
warning_replay="$work/warning-replay"
warning_call_log="$warning_replay/compiler-calls.log"
warning_watch_log="$warning_replay/watch.log"
env RESCRIPT_COMPILER_CALL_LOG="$(native_path "$warning_call_log")" \
  "$port" watch "$warning_replay" >"$warning_watch_log" 2>&1 &
warning_watch_pid=$!
background_pids="$background_pids $warning_watch_pid"
if ! wait_for_count "$warning_watch_log" 'unused value unusedValue' 1; then
  cat "$warning_watch_log" >&2
  exit 1
fi
wait_for_initial_build "$warning_watch_log"
warning_a_calls=$(grep -c 'WarningA.ast' "$warning_call_log" || true)
test "$warning_a_calls" -gt 0
printf '\nlet changed = 1\n' >> "$warning_replay/src/B.res"
if ! wait_for_count "$warning_watch_log" 'unused value unusedValue' 2; then
  cat "$warning_watch_log" >&2
  exit 1
fi
warning_a_calls_after=$(grep -c 'WarningA.ast' "$warning_call_log" || true)
test "$warning_a_calls_after" -eq "$warning_a_calls"
stop_watch "$warning_replay" "$warning_watch_pid"

# Leaving watch mode with warnings tries to take the build lock for a cleanup.
# Another build holding that lock must not delay the exit by its full wait. The
# previous session left the warning module stale, so this one recompiles it.
if ! $windows_posix_shell; then
  lock_holder="$work/lock-holder/rescript"
  mkdir -p "$work/lock-holder"
  # The lock owner check reads the executable name, so the holder must be a
  # real executable named rescript. A copied sleep does not work where it is
  # a multi-call coreutils binary (uutils on Ubuntu 26.04), and bash runs a
  # loop in its own process instead of exec'ing it.
  cp "$(command -v bash)" "$lock_holder"
  "$lock_holder" -c 'while :; do sleep 1; done' &
  lock_holder_pid=$!
  background_pids="$background_pids $lock_holder_pid"
  exit_watch_log="$warning_replay/exit-watch.log"
  "$port" watch "$warning_replay" >"$exit_watch_log" 2>&1 &
  exit_watch_pid=$!
  background_pids="$background_pids $exit_watch_pid"
  if ! wait_for_count "$exit_watch_log" 'unused value unusedValue' 1; then
    cat "$exit_watch_log" >&2
    exit 1
  fi
  wait_for_initial_build "$exit_watch_log"
  printf '%s' "$lock_holder_pid" >"$warning_replay/lib/rescript/build.lock"
  exit_started=$(date +%s)
  kill -TERM "$exit_watch_pid"
  set +e
  wait "$exit_watch_pid"
  set -e
  exit_seconds=$(($(date +%s) - exit_started))
  if [ "$exit_seconds" -ge 15 ]; then
    echo "watch exit waited ${exit_seconds}s for another build's lock" >&2
    exit 1
  fi
  test "$(cat "$warning_replay/lib/rescript/build.lock")" = "$lock_holder_pid"
  kill "$lock_holder_pid"
  rm "$warning_replay/lib/rescript/build.lock"
fi
stop_watch "$watch_basic" "$watch_pid"
test ! -f "$watch_basic/lib/rescript/watch.lock"

# Watch startup shares normal build initialization, so deleting a public output
# between sessions must dirty its module even when compiler artifacts are current.
rm "$watch_basic/src/A.js"
"$port" watch "$watch_basic" >"$watch_basic/restart.log" 2>&1 &
watch_restart_pid=$!
background_pids="$background_pids $watch_restart_pid"
if ! wait_for_file "$watch_basic/src/A.js"; then
  cat "$watch_basic/restart.log" >&2
  exit 1
fi
wait_for_initial_build "$watch_basic/restart.log"
stop_watch "$watch_basic" "$watch_restart_pid"
test ! -f "$watch_basic/lib/rescript/watch.lock"

if ! $windows_posix_shell; then
# One-shot builds must unwind through the same process and lock owners when
# the shell terminates them. Compilation runs in process, but a js-post-build
# hook is still an external child in its own process group, so a closing
# terminal's SIGHUP and a SIGQUIT reach only rescript and must be handled like
# SIGTERM, or the hook outlives the build and its lock is left behind. The hook
# records its pid and then sleeps, so the build is still running when it is
# signalled.
for hook_signal in TERM:143 HUP:129 QUIT:131; do
  signal_name=${hook_signal%%:*}
  expected_status=${hook_signal#*:}
  hook_build="$work/hook-interrupt-$signal_name"
  mkdir -p "$hook_build/src"
  hook_pid_file="$hook_build/hook.pid"
  hook_script="$hook_build/slow-post-build.sh"
  printf '#!/bin/sh\necho $$ >"%s.tmp"\nmv "%s.tmp" "%s"\nexec sleep 30\n' \
    "$hook_pid_file" "$hook_pid_file" "$hook_pid_file" >"$hook_script"
  chmod +x "$hook_script"
  printf '%s\n' \
    "{\"name\":\"hook-interrupt\",\"sources\":\"src\",\"package-specs\":{\"module\":\"esmodule\",\"in-source\":true},\"suffix\":\".mjs\",\"js-post-build\":{\"cmd\":\"$hook_script\"}}" \
    >"$hook_build/rescript.json"
  printf 'let value = 1\n' >"$hook_build/src/Main.res"
  "$port" build "$hook_build" >"$hook_build/build.log" 2>&1 &
  hook_build_pid=$!
  background_pids="$background_pids $hook_build_pid"
  if ! wait_for_file "$hook_pid_file"; then
    cat "$hook_build/build.log" >&2
    echo "js-post-build hook did not start before $signal_name" >&2
    exit 1
  fi
  hook_pid=$(cat "$hook_pid_file")
  background_pids="$background_pids $hook_pid"
  kill "-$signal_name" "$hook_build_pid"
  set +e
  wait "$hook_build_pid"
  hook_build_status=$?
  set -e
  if [ "$hook_build_status" -ne "$expected_status" ]; then
    cat "$hook_build/build.log" >&2
    echo "build stopped by $signal_name during js-post-build exited with $hook_build_status, expected $expected_status" >&2
    exit 1
  fi
  if ! wait_for_pid_gone "$hook_pid"; then
    echo "js-post-build hook survived $signal_name of the build" >&2
    exit 1
  fi
  test ! -f "$hook_build/lib/rescript/build.lock"
done
fi

# One large module keeps an in-process compile running for seconds.
second_interrupt="$work/second-interrupt"
mkdir -p "$second_interrupt/src"
printf '%s\n' '{"name":"second-interrupt","sources":"src","package-specs":{"module":"esmodule","in-source":true}}' \
  >"$second_interrupt/rescript.json"
awk 'BEGIN { for (i = 1; i <= 200000; i++) printf "let v%d = (%d, \"%d\")\n", i, i, i }' \
  >"$second_interrupt/src/Slow.res"

# A second build waits for the first one's build lock and then runs.
"$port" build -vv "$second_interrupt" >"$second_interrupt/first.log" 2>&1 &
lock_first_pid=$!
background_pids="$background_pids $lock_first_pid"
# Logged when the parsed module is handed to the compiler.
if ! wait_for_text "$second_interrupt/first.log" 'compile dirty: Slow'; then
  cat "$second_interrupt/first.log" >&2
  echo "large module did not reach the compiler" >&2
  exit 1
fi
"$port" build "$second_interrupt" >"$second_interrupt/second.log" 2>&1 &
lock_second_pid=$!
background_pids="$background_pids $lock_second_pid"
wait_for_text "$second_interrupt/second.log" "Waiting for other build to finish"
test ! -f "$second_interrupt/src/Slow.js"
if ! wait "$lock_first_pid"; then
  cat "$second_interrupt/first.log" >&2
  exit 1
fi
if ! wait "$lock_second_pid"; then
  cat "$second_interrupt/second.log" >&2
  exit 1
fi
test -f "$second_interrupt/src/Slow.js"
test ! -f "$second_interrupt/lib/rescript/build.lock"

# A stop waits for the modules compiling in-process, and a repeated signal
# does not cut it short: the npm launcher forwards the Ctrl-C the terminal
# already delivered. The stop leaves no lock or temporary files, and the next
# build completes the module.
if ! $windows_posix_shell; then
  printf 'let dirty = 1\n' >>"$second_interrupt/src/Slow.res"
  rm "$second_interrupt/src/Slow.js"
  mkdir -p "$second_interrupt/tmp"
  TMPDIR="$second_interrupt/tmp" \
    "$port" build -vv "$second_interrupt" >"$second_interrupt/build.log" 2>&1 &
  second_interrupt_pid=$!
  background_pids="$background_pids $second_interrupt_pid"
  # Logged when the parsed module is handed to the compiler.
  if ! wait_for_text "$second_interrupt/build.log" 'compile dirty: Slow'; then
    echo "large module did not reach the compiler" >&2
    exit 1
  fi
  kill -INT "$second_interrupt_pid"
  # The forwarded copy arrives a little later, as a separate signal. On a fast
  # machine the build may have stopped already; the checks below still apply.
  sleep 0.2
  kill -INT "$second_interrupt_pid" 2>/dev/null || true
  if ! wait_for_pid_gone "$second_interrupt_pid" 600; then
    echo "an interrupted in-process compile did not stop" >&2
    exit 1
  fi
  set +e
  wait "$second_interrupt_pid"
  second_interrupt_status=$?
  set -e
  if [ "$second_interrupt_status" -ne 130 ] || \
    [ -e "$second_interrupt/lib/rescript/build.lock" ] || \
    [ -n "$(ls "$second_interrupt/tmp")" ]; then
    cat "$second_interrupt/build.log" >&2
    ls "$second_interrupt/tmp" >&2
    echo "repeated signal: status $second_interrupt_status, expected 130 without a lock or temporary files" >&2
    exit 1
  fi
  "$port" build "$second_interrupt" >"$second_interrupt/after.log" 2>&1
  test -f "$second_interrupt/src/Slow.js"
fi

# Namespace maps compile on the worker domains, and a stop is noticed between
# them instead of after the last one.
if ! $windows_posix_shell; then
  namespace_stop="$work/namespace-stop"
  namespace_stop_count=100
  mkdir -p "$namespace_stop/node_modules"
  namespace_stop_deps=""
  for i in $(seq 1 "$namespace_stop_count"); do
    mkdir -p "$namespace_stop/packages/p$i/src"
    printf '{"name":"p%d","sources":"src","namespace":true}\n' "$i" \
      >"$namespace_stop/packages/p$i/rescript.json"
    printf '{"name":"p%d","version":"1.0.0"}\n' "$i" \
      >"$namespace_stop/packages/p$i/package.json"
    printf 'let value = %d\n' "$i" >"$namespace_stop/packages/p$i/src/M.res"
    directory_link "$namespace_stop/packages/p$i" "$namespace_stop/node_modules/p$i"
    namespace_stop_deps="$namespace_stop_deps\"p$i\","
  done
  printf '{"name":"root","sources":[],"dependencies":[%s]}\n' \
    "${namespace_stop_deps%,}" >"$namespace_stop/rescript.json"
  printf '{"name":"root","private":true,"workspaces":["packages/*"]}\n' \
    >"$namespace_stop/package.json"
  RESCRIPT_COMPILER_CALL_LOG="$namespace_stop/calls.log" \
    "$port" build "$namespace_stop" >"$namespace_stop/build.log" 2>&1 &
  namespace_stop_pid=$!
  background_pids="$background_pids $namespace_stop_pid"
  until grep -q '^namespace' "$namespace_stop/calls.log" 2>/dev/null || \
    ! kill -0 "$namespace_stop_pid" 2>/dev/null; do
    :
  done
  kill -TERM "$namespace_stop_pid"
  set +e
  wait "$namespace_stop_pid"
  namespace_stop_status=$?
  set -e
  namespace_stop_compiled=$(grep -c '^namespace' "$namespace_stop/calls.log")
  if [ "$namespace_stop_status" -ne 143 ] || \
    [ "$namespace_stop_compiled" -ge "$namespace_stop_count" ]; then
    echo "a stop during namespace maps: status $namespace_stop_status after $namespace_stop_compiled of $namespace_stop_count maps" >&2
    exit 1
  fi
fi

# write_slow_module PATH VALUE: a module whose in-process compile takes a few
# seconds, so a test can act while it runs. VALUE marks the version.
write_slow_module() {
  awk -v value="$2" 'BEGIN {
    printf "let value = %s\n", value
    for (i = 1; i <= 60000; i++) printf "let v%d = (%d, \"%d\")\n", i, i, i
  }' >"$1"
}
slow_project() {
  mkdir -p "$1/src"
  printf '%s\n' '{"name":"slow","sources":"src","package-specs":{"module":"esmodule","in-source":true}}' \
    >"$1/rescript.json"
  write_slow_module "$1/src/Slow.res" 1
  printf 'let dependent = Slow.value\n' >"$1/src/Dependent.res"
}

# A signal during compiler work stops the build after the module compiling
# in-process: its dependent is not compiled, the exit status is the signal's
# and the lock is released. A closing terminal's SIGHUP and SIGQUIT are handled
# like SIGTERM.
if ! $windows_posix_shell; then
  for interrupt_signal in TERM:143 HUP:129 QUIT:131; do
    signal_name=${interrupt_signal%%:*}
    expected_status=${interrupt_signal#*:}
    interrupt_build="$work/interrupt-build-$signal_name"
    slow_project "$interrupt_build"
    "$port" build -vv "$interrupt_build" >"$interrupt_build/build.log" 2>&1 &
    interrupt_build_pid=$!
    background_pids="$background_pids $interrupt_build_pid"
    if ! wait_for_text "$interrupt_build/build.log" 'compile dirty: Slow'; then
      echo "large module did not reach the compiler before $signal_name" >&2
      exit 1
    fi
    kill "-$signal_name" "$interrupt_build_pid"
    set +e
    wait "$interrupt_build_pid"
    interrupt_build_status=$?
    set -e
    if [ "$interrupt_build_status" -ne "$expected_status" ] || \
      [ -e "$interrupt_build/lib/rescript/build.lock" ] || \
      [ -e "$interrupt_build/src/Dependent.js" ]; then
      cat "$interrupt_build/build.log" >&2
      echo "$signal_name during compiler work: status $interrupt_build_status, expected $expected_status without a lock or further compiles" >&2
      exit 1
    fi
  done
fi

# Removing watch.lock is the shell suite's shutdown protocol. It stops a
# watcher's compiler work like a signal, before the queued dependent.
lock_interrupt="$work/lock-interrupt"
slow_project "$lock_interrupt"
"$port" watch -vv "$lock_interrupt" >"$lock_interrupt/watch.log" 2>&1 &
lock_interrupt_pid=$!
background_pids="$background_pids $lock_interrupt_pid"
if ! wait_for_text "$lock_interrupt/watch.log" 'compile dirty: Slow'; then
  echo "large module did not reach the compiler" >&2
  exit 1
fi
remove_file_with_retry "$lock_interrupt/lib/rescript/watch.lock"
if ! wait_for_pid_gone "$lock_interrupt_pid" 600; then
  echo "watcher did not stop during compiler work after watch.lock removal" >&2
  exit 1
fi
wait "$lock_interrupt_pid" 2>/dev/null || true
if [ -e "$lock_interrupt/src/Dependent.js" ]; then
  cat "$lock_interrupt/watch.log" >&2
  echo "watcher compiled queued modules after watch.lock removal" >&2
  exit 1
fi

# An atomic save made while a rebuild compiles causes another build instead of
# becoming the baseline of the next one.
atomic_save="$work/atomic-save-rebuild"
slow_project "$atomic_save"
"$port" watch -vv "$atomic_save" >"$atomic_save/watch.log" 2>&1 &
atomic_save_pid=$!
background_pids="$background_pids $atomic_save_pid"
if ! wait_for_text "$atomic_save/watch.log" 'Finished initial compilation' 1 1200; then
  echo "watcher did not finish its initial build" >&2
  exit 1
fi
write_slow_module "$atomic_save/src/Slow.res" 2
if ! wait_for_text "$atomic_save/watch.log" 'compile dirty: Slow' 2 600; then
  echo "the edited large module did not reach the compiler" >&2
  exit 1
fi
write_slow_module "$atomic_save/src/Slow.next" 3
mv "$atomic_save/src/Slow.next" "$atomic_save/src/Slow.res"
if ! wait_for_text "$atomic_save/src/Slow.js" 'value = 3' 1 1200; then
  cat "$atomic_save/watch.log" >&2
  echo "an atomic save during a rebuild was not built" >&2
  exit 1
fi
remove_file_with_retry "$atomic_save/lib/rescript/watch.lock"
wait "$atomic_save_pid" 2>/dev/null || true

# A failed parse stays pending until the source parses: an unrelated edit
# parses it again and reports the error again, and its old AST is never
# compiled.
retained_parse="$work/retained-parse"
mkdir -p "$retained_parse/src"
printf '%s\n' '{"name":"retained-parse","sources":"src","package-specs":{"module":"esmodule","in-source":true}}' \
  >"$retained_parse/rescript.json"
printf 'let value = 1\n' >"$retained_parse/src/A.res"
printf 'let other = 1\n' >"$retained_parse/src/B.res"
RESCRIPT_COMPILER_CALL_LOG="$retained_parse/calls.log" \
  "$port" watch "$retained_parse" >"$retained_parse/watch.log" 2>&1 &
retained_parse_pid=$!
background_pids="$background_pids $retained_parse_pid"
wait_for_initial_build "$retained_parse/watch.log"
printf 'let value =\n' >"$retained_parse/src/A.res"
wait_for_text "$retained_parse/watch.log" 'This let-binding misses an expression'
# Windows can report one write as several change events, and each one starts
# a rebuild that parses A and reports its error again. Wait until those
# rebuilds are over, so that the counts only grow from the edit of B.
failed_parses=$(grep -c '^parse.*A\.res' "$retained_parse/calls.log")
quiet_polls=0
while [ "$quiet_polls" -lt 10 ]; do
  sleep 0.1
  parses=$(grep -c '^parse.*A\.res' "$retained_parse/calls.log")
  if [ "$parses" = "$failed_parses" ]; then
    quiet_polls=$((quiet_polls + 1))
  else
    failed_parses=$parses
    quiet_polls=0
  fi
done
reported_errors=$(grep -c 'This let-binding misses an expression' "$retained_parse/watch.log")
printf 'let other = 2\n' >"$retained_parse/src/B.res"
if ! wait_for_count "$retained_parse/calls.log" '^parse.*A\.res' $((failed_parses + 1)) ||
  ! wait_for_text "$retained_parse/watch.log" 'This let-binding misses an expression' $((reported_errors + 1)); then
  echo "--- watch.log" >&2
  cat "$retained_parse/watch.log" >&2
  echo "--- calls.log" >&2
  cat "$retained_parse/calls.log" >&2
  echo "the edit of B did not parse and report the pending A again (expected $((failed_parses + 1)) parses, $((reported_errors + 1)) reports)" >&2
  exit 1
fi
grep 'value = 1' "$retained_parse/src/A.js" >/dev/null
printf 'let value = 2\n' >"$retained_parse/src/A.res"
wait_for_text "$retained_parse/src/A.js" 'value = 2'
remove_file_with_retry "$retained_parse/lib/rescript/watch.lock"
wait "$retained_parse_pid" 2>/dev/null || true

# A damaged published AST, such as one cut short by a killed build, makes its
# module parse again instead of failing every later build.
damaged_ast="$work/damaged-ast"
mkdir -p "$damaged_ast/src"
printf '%s\n' '{"name":"damaged-ast","sources":"src","package-specs":{"module":"esmodule","in-source":true}}' \
  >"$damaged_ast/rescript.json"
printf 'let value = 1\n' >"$damaged_ast/src/A.res"
printf 'let value = A.value + 1\n' >"$damaged_ast/src/B.res"
"$port" build "$damaged_ast" >/dev/null
for damage in empty garbled; do
  case $damage in
    empty) : >"$damaged_ast/lib/rescript/A.ast" ;;
    garbled) printf '\377\377\377\377' >"$damaged_ast/lib/rescript/A.ast" ;;
  esac
  if ! "$port" build "$damaged_ast" >"$damaged_ast/$damage.log" 2>&1; then
    cat "$damaged_ast/$damage.log" >&2
    echo "a build failed after an $damage published AST" >&2
    exit 1
  fi
  test -s "$damaged_ast/lib/rescript/A.ast"
  test -f "$damaged_ast/src/B.js"
done

# dep-union is requested with [web] by consumer, then with all features by
# consumer's dev-dependency, then with [native] by the root. All features win
# over a later named request; under --prod (below) the named requests merge.
"$port" build "$feature_dependencies"
test -f "$feature_dependencies/packages/dep-union/extra/UnionExtra.js"
test -f "$feature_dependencies/packages/dep-transitive/native/TransitiveNative.js"
test -f "$feature_dependencies/packages/dep-empty/src/EmptyCommon.js"
test ! -f "$feature_dependencies/packages/dep-empty/optional/EmptyOptional.js"
"$port" watch "$feature_dependencies" \
  >"$feature_dependencies/watch.log" 2>&1 &
feature_dependencies_pid=$!
background_pids="$background_pids $feature_dependencies_pid"
if ! wait_for_file "$feature_dependencies/lib/rescript/watch.lock"; then
  cat "$feature_dependencies/watch.log" >&2
  exit 1
fi
wait_for_initial_build "$feature_dependencies/watch.log"
printf 'let value = 2\n' \
  >"$feature_dependencies/packages/dep-union/extra/UnionExtra.res"
if ! wait_for_text \
  "$feature_dependencies/packages/dep-union/extra/UnionExtra.js" 'value = 2'; then
  cat "$feature_dependencies/watch.log" >&2
  exit 1
fi
kill -TERM "$feature_dependencies_pid"
wait "$feature_dependencies_pid" 2>/dev/null || true

if "$port" build "$unlinked_dependency" \
  >"$unlinked_dependency/build.log" 2>&1; then
  echo "build resolved an unlinked packages dependency" >&2
  exit 1
fi
grep -q "Could not resolve dependency dep" "$unlinked_dependency/build.log"
# Clean skips the dependency it cannot resolve and cleans the rest.
"$port" clean "$unlinked_dependency" >"$unlinked_dependency/clean.log" 2>&1
grep -q "Skipping a dependency: Could not resolve dependency dep" \
  "$unlinked_dependency/clean.log"
artifacts_removed "$unlinked_dependency"
test -f "$unlinked_dependency/packages/dep/src/Dep.js"
test -f "$unlinked_dependency/packages/dep/lib/rescript/marker"

"$port" clean "$feature_dependencies"
"$port" build --prod "$feature_dependencies"
test -f "$feature_dependencies/packages/dep-union/native/UnionNative.js"
test -f "$feature_dependencies/packages/dep-union/web/UnionWeb.js"
test ! -f "$feature_dependencies/packages/dep-union/extra/UnionExtra.js"

"$port" build "$gentype"
test -f "$gentype/src/Main.js"

# The root's top-level suffix applies to the dependency as well, which
# sets ".cjs" of its own.
"$port" build "$dependency"
test -f "$dependency/src/Main.mjs"
test -f "$dependency/node_modules/dep/src/Dep.mjs"
rm "$dependency/node_modules/dep/src/Dep.mjs"
"$port" build "$dependency"
test -f "$dependency/node_modules/dep/src/Dep.mjs"
"$port" clean "$dependency"
test ! -f "$dependency/src/Main.mjs"
test ! -f "$dependency/node_modules/dep/src/Dep.mjs"

printf 'let extra = 1\n' \
  > "$package_output_dependency/node_modules/dep/src/Extra.res"
"$port" build "$package_output_dependency"
grep 'export {' "$package_output_dependency/node_modules/dep/src/Dep.js" >/dev/null
test -f "$package_output_dependency/node_modules/dep/src/Extra.js"
sed 's/"esmodule"/"commonjs"/' \
  "$package_output_dependency/rescript.json" \
  > "$package_output_dependency/rescript.next"
mv "$package_output_dependency/rescript.next" \
  "$package_output_dependency/rescript.json"
"$port" build "$package_output_dependency"
grep 'exports.value' \
  "$package_output_dependency/node_modules/dep/src/Dep.js" >/dev/null
sed -e 's/"commonjs"/"esmodule"/' \
  -e 's/"in-source": true/"in-source": false/' \
  -e 's/"suffix": "\.js"/"suffix": "\.mjs"/' \
  "$package_output_dependency/rescript.json" \
  > "$package_output_dependency/rescript.next"
mv "$package_output_dependency/rescript.next" \
  "$package_output_dependency/rescript.json"
# A dependency source deleted in the same build loses its output from the
# previous package spec too.
rm "$package_output_dependency/node_modules/dep/src/Extra.res"
"$port" build "$package_output_dependency"
if [ -f "$package_output_dependency/node_modules/dep/src/Extra.js" ] \
  || [ -f "$package_output_dependency/node_modules/dep/lib/es6/src/Extra.mjs" ]; then
  echo "output of a deleted dependency source was retained" >&2
  exit 1
fi
if [ ! -f "$package_output_dependency/node_modules/dep/lib/es6/src/Dep.mjs" ]; then
  echo "dependency was not rebuilt in its new output location" >&2
  find "$package_output_dependency/node_modules/dep" -type f -print >&2
  exit 1
fi
if [ -f "$package_output_dependency/node_modules/dep/src/Dep.js" ]; then
  echo "dependency output from the previous package spec was retained" >&2
  exit 1
fi

# The consumer lists the installed dependency, so building the dependency on
# its own uses the consumer's output settings. Its outputs and the consumer's
# imports therefore do not depend on which build ran first.
"$port" build "$standalone_output/node_modules/dep"
test -f "$standalone_output/node_modules/dep/lib/es6/src/Dep.mjs"
test ! -f "$standalone_output/node_modules/dep/src/Dep.js"
"$port" build "$standalone_output"
test -f "$standalone_output/lib/es6/src/Main.mjs"
grep 'from "dep/lib/es6/src/Dep.mjs"' "$standalone_output/lib/es6/src/Main.mjs" \
  >/dev/null
test ! -f "$standalone_output/node_modules/dep/src/Dep.js"
"$port" clean "$standalone_output"
artifacts_removed "$standalone_output"
artifacts_removed "$standalone_output/node_modules/dep"
test ! -f "$standalone_output/node_modules/dep/lib/es6/src/Dep.mjs"

mkdir -p "$external_boundary/project/node_modules"
directory_link "$external_boundary/project/packages/main" \
  "$external_boundary/project/node_modules/main"
directory_link "$external_boundary/external" \
  "$external_boundary/project/node_modules/external"
"$port" build --warn-error A "$external_boundary/project" \
  >"$external_boundary/build.log" 2>&1
grep "Please report this to the package maintainer: https://example.com/external/issues" \
  "$external_boundary/build.log" >/dev/null
test -f "$external_boundary/external/src/Sentinel.js"
test -f "$external_boundary/external/src/Foo.mjs"
test -f "$external_boundary/external/src/Foo.mjs.map"
rm "$external_boundary/external/src/Foo.res"
rm "$external_boundary/external/src/Foo.resi"
"$port" build "$external_boundary/project"
test ! -f "$external_boundary/external/src/Foo.mjs"
test ! -f "$external_boundary/external/src/Foo.mjs.map"
test -f "$external_boundary/external/src/Foo.js"
"$port" clean "$external_boundary/project"
test -f "$external_boundary/external/src/Sentinel.js"
test -f "$external_boundary/external/src/Foo.js"

"$port" build "$post_build"
test -f "$post_build/src/Main.js"
if $windows_posix_shell; then
  "$port" build "$work/quoted-post-build"
  test -f "$work/quoted-post-build/src/Main.js"
fi

"$port" build "$ppx_filter"
test -f "$ppx_filter/src/Main.js"

# A failing PPX leaves no temporary AST files behind.
ppx_cleanup="$work/ppx-temp-cleanup"
mkdir -p "$ppx_cleanup/src" "$ppx_cleanup/tmp"
printf '{"name":"ppx-temp-cleanup","sources":"src","ppx-flags":["%s/missing-ppx"]}\n' \
  "$ppx_cleanup" >"$ppx_cleanup/rescript.json"
printf 'let value = 1\n' >"$ppx_cleanup/src/A.res"
if TMPDIR="$ppx_cleanup/tmp" TEMP="$ppx_cleanup/tmp" TMP="$ppx_cleanup/tmp" \
    "$port" build "$ppx_cleanup" >"$ppx_cleanup/build.log" 2>&1; then
  echo "a build with a missing PPX succeeded" >&2
  exit 1
fi
if ls "$ppx_cleanup/tmp" | grep -q '^ppx'; then
  ls "$ppx_cleanup/tmp" >&2
  echo "a failing PPX left temporary files" >&2
  exit 1
fi
# Compiler output is captured in memory: a build needs no temporary directory.
no_temp="$work/no-temp-dir"
mkdir -p "$no_temp/src"
printf '{"name":"no-temp-dir","sources":"src"}\n' >"$no_temp/rescript.json"
printf 'let value = 1\n' >"$no_temp/src/A.res"
if ! TMPDIR="$work/missing-temp" TEMP="$work/missing-temp" TMP="$work/missing-temp" \
    "$port" build "$no_temp" >"$no_temp/build.log" 2>&1; then
  cat "$no_temp/build.log" >&2
  echo "a build failed without a temporary directory" >&2
  exit 1
fi
test -f "$no_temp/src/A.js"

if ! $windows_posix_shell; then
  # A failing PPX's error is reported with its usual indentation, whatever the
  # PPX wrote to stderr.
  ppx_stderr="$work/ppx-stderr"
  mkdir -p "$ppx_stderr/src"
  printf '#!/bin/sh\necho "bad ppx: something went wrong" >&2\nexit 1\n' \
    >"$ppx_stderr/bad-ppx.sh"
  chmod +x "$ppx_stderr/bad-ppx.sh"
  printf '{"name":"ppx-stderr","sources":"src","ppx-flags":["%s/bad-ppx.sh"]}\n' \
    "$ppx_stderr" >"$ppx_stderr/rescript.json"
  printf 'let value = 1\n' >"$ppx_stderr/src/A.res"
  if "$port" build "$ppx_stderr" >"$ppx_stderr/build.log" 2>&1 || \
    ! grep '^  Error while running external preprocessor' \
      "$ppx_stderr/build.log" >/dev/null; then
    cat "$ppx_stderr/build.log" >&2
    echo "a PPX's stderr shifted the following error" >&2
    exit 1
  fi

  # A relative temporary directory names one below the build's working
  # directory; PPX files there are found and removed.
  relative_temp="$work/relative-temp"
  mkdir -p "$relative_temp/src" "$relative_temp/tmp"
  printf '#!/bin/sh\ncp "$1" "$2"\n' >"$relative_temp/copy-ppx.sh"
  chmod +x "$relative_temp/copy-ppx.sh"
  printf '{"name":"relative-temp","sources":"src","ppx-flags":["%s/copy-ppx.sh"]}\n' \
    "$relative_temp" >"$relative_temp/rescript.json"
  printf 'let value = 1\n' >"$relative_temp/src/A.res"
  if ! (cd "$relative_temp" && TMPDIR=tmp "$port" build . >build.log 2>&1); then
    cat "$relative_temp/build.log" >&2
    echo "a PPX failed with a relative temporary directory" >&2
    exit 1
  fi
  test -f "$relative_temp/src/A.js"
  if [ -n "$(ls "$relative_temp/tmp")" ] || ls "$relative_temp" | grep -q '^ppx'; then
    ls "$relative_temp" "$relative_temp/tmp" >&2
    echo "a relative temporary directory kept PPX files" >&2
    exit 1
  fi

  # Standalone bsc -verbose prints each command before running it, so the
  # command precedes the PPX's own output.
  verbose_ppx="$work/verbose-ppx"
  mkdir -p "$verbose_ppx"
  printf '#!/bin/sh\necho PPX-RAN >&2\ncp "$1" "$2"\n' >"$verbose_ppx/ppx.sh"
  chmod +x "$verbose_ppx/ppx.sh"
  printf 'let value = 1\n' >"$verbose_ppx/A.res"
  (cd "$verbose_ppx" && "$port_directory/bsc.exe" -verbose -ppx "$verbose_ppx/ppx.sh" \
    -bs-ast -o A A.res >out.log 2>err.log)
  if [ "$(grep -n '^+ \|PPX-RAN' "$verbose_ppx/err.log" | head -1 | cut -d: -f2 | cut -c1-2)" != "+ " ]; then
    cat "$verbose_ppx/err.log" >&2
    echo "bsc -verbose printed a PPX command after the PPX's output" >&2
    exit 1
  fi
fi

"$port" build "$out_of_source"
test -f "$out_of_source/lib/es6/src/Main.js"
rm -f "$out_of_source/src/Main.res"
"$port" build "$out_of_source"
test ! -f "$out_of_source/lib/es6/src/Main.js"

namespace_call_log="$namespace/compiler-calls.log"
RESCRIPT_COMPILER_CALL_LOG="$(native_path "$namespace_call_log")" \
  "$port" build "$namespace"
test -f "$namespace/lib/rescript/A-Widget.cmi"
test -f "$namespace/src/B.js"
: > "$namespace_call_log"
RESCRIPT_COMPILER_CALL_LOG="$(native_path "$namespace_call_log")" \
  "$port" build "$namespace"
if grep -F 'Widget.mlmap' "$namespace_call_log" >/dev/null; then
  echo "unchanged build unexpectedly recompiled its namespace" >&2
  exit 1
fi
printf '\nlet changed = 1\n' >> "$namespace/src/B.res"
RESCRIPT_COMPILER_CALL_LOG="$(native_path "$namespace_call_log")" \
  "$port" build "$namespace"
grep -F 'Widget.mlmap' "$namespace_call_log" >/dev/null

"$port" build "$namespace_invalidation"
rm "$namespace_invalidation/packages/dep/src/A.res"
if "$port" build "$namespace_invalidation" \
  >"$namespace_invalidation/removal.log" 2>&1; then
  echo "namespace consumer was not invalidated after member removal" >&2
  exit 1
fi
grep -F 'Ns.A' "$namespace_invalidation/removal.log" >/dev/null

"$port" build "$namespace_restart"
printf 'let value = "changed"\n' \
  >"$namespace_restart/packages/dep/src/A.res"
if "$port" build "$namespace_restart" \
  >"$namespace_restart/first-failure.log" 2>&1; then
  echo "namespace consumer unexpectedly accepted a changed member CMI" >&2
  exit 1
fi
if "$port" build "$namespace_restart" \
  >"$namespace_restart/restarted-failure.log" 2>&1; then
  echo "restarted build forgot a changed namespace member CMI" >&2
  exit 1
fi
if ! grep -F 'This has type:' \
  "$namespace_restart/restarted-failure.log" >/dev/null || \
  ! grep -F 'string' "$namespace_restart/restarted-failure.log" >/dev/null; then
  cat "$namespace_restart/restarted-failure.log" >&2
  exit 1
fi

"$port" build "$namespace_entry"
test -f "$namespace_entry/src/Entry.mjs"
test -f "$namespace_entry/lib/rescript/Entry.cmi"
test -f "$namespace_entry/lib/rescript/Entry_alias-@EntryNamespace.cmi"

"$port" build "$qualified_namespace"
test -f "$qualified_namespace/src/Extent.js"
test -f "$qualified_namespace/src/Geometry.js"

if "$port" build "$namespace_collision" \
  >"$namespace_collision/output.log" 2>&1; then
  echo "namespace collision build unexpectedly succeeded" >&2
  exit 1
fi
grep 'Namespace SharedNamespace is provided by both' \
  "$namespace_collision/output.log" >/dev/null
grep 'namespace-one' "$namespace_collision/output.log" >/dev/null
grep 'namespace-two' "$namespace_collision/output.log" >/dev/null

"$port" build "$source_map"
test -f "$source_map/src/Main.js.map"
test -f "$source_map/lib/rescript/compiler-info.json"
"$port" build "$source_map" >"$source_map/unchanged.log"
grep 'Compiled 0 modules' "$source_map/unchanged.log" >/dev/null
sed 's/"mode": "linked"/"mode": "hidden"/' "$source_map/rescript.json" \
  > "$source_map/rescript.next"
mv "$source_map/rescript.next" "$source_map/rescript.json"
"$port" build "$source_map" >"$source_map/changed.log"
grep 'Cleaned previous build due to compiler update' \
  "$source_map/changed.log" >/dev/null
grep -x 'Compiled 1 module' "$source_map/changed.log" >/dev/null

sed 's/"sources":"src"/"sources":"src","dependencies":["consumer"]/' \
  "$monorepo/packages/dep/rescript.json" > "$monorepo/packages/dep/rescript.next"
mv "$monorepo/packages/dep/rescript.next" "$monorepo/packages/dep/rescript.json"
"$port" build "$monorepo"
test -f "$monorepo/src/Root.js"
test -f "$monorepo/packages/consumer/src/Consumer.js"
test -f "$monorepo/packages/dep/src/Dep.js"
"$port" clean "$monorepo"
artifacts_removed "$monorepo"
# The consumer was also built directly above. A workspace clean still removes
# every member's artifacts: outputs do not depend on which build ran first.
artifacts_removed "$monorepo/packages/consumer"
artifacts_removed "$monorepo/packages/dep"
"$port" build "$monorepo/packages/consumer"
test -f "$monorepo/packages/dep/lib/rescript/Dep.cmj"
"$port" clean "$monorepo/packages/consumer"
artifacts_removed "$monorepo/packages/consumer"
artifacts_removed "$monorepo/packages/dep"
"$port" build --features all "$features"
test -f "$features/native/Native.js"

if "$port" build "$multiple_cycles" \
  >"$multiple_cycles/output.log" 2>&1; then
  echo "multiple-cycle build unexpectedly succeeded" >&2
  exit 1
fi
grep "circular dependency" "$multiple_cycles/output.log" >/dev/null
test -f "$multiple_cycles/src/Valid.mjs"
test ! -f "$multiple_cycles/src/A.mjs"
test ! -f "$multiple_cycles/src/B.mjs"
test ! -f "$multiple_cycles/src/C.mjs"
test ! -f "$multiple_cycles/src/D.mjs"

if "$port" build "$failure" >"$failure/output.log" 2>&1; then
  echo "invalid build unexpectedly succeeded" >&2
  exit 1
fi
grep "expected to have type" "$failure/output.log" >/dev/null
test ! -f "$root/lib/rescript/build.lock"

# A failed first build records the compiler, so the next build does not clean
# the package again.
if "$port" build "$failure" >"$failure/retry.log" 2>&1; then
  echo "invalid build unexpectedly succeeded on retry" >&2
  exit 1
fi
if grep "Cleaned previous build" "$failure/retry.log" >/dev/null; then
  echo "a build after a failed first build cleaned the package" >&2
  cat "$failure/retry.log" >&2
  exit 1
fi

cp "$failure/Broken.fixed" "$failure/src/Broken.res"
"$port" build "$failure"
test -f "$failure/src/Broken.js"

# Sources dated to the epoch, as archives built with SOURCE_DATE_EPOCH=0 have
# them: the AST of a module that failed to compile is still parsed again.
epoch_sources="$work/epoch-sources"
mkdir -p "$epoch_sources/src"
printf '%s\n' \
  '{"name":"epoch-sources","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$epoch_sources/rescript.json"
printf 'let x = 1\n' >"$epoch_sources/src/A.res"
printf 'let y = A.x + 1\n' >"$epoch_sources/src/B.res"
date_to_epoch() {
  node -e 'for (const file of process.argv.slice(1)) require("fs").utimesSync(file, 0, 0)' \
    "$(native_path "$1")"
}
date_to_epoch "$epoch_sources/src/A.res"
date_to_epoch "$epoch_sources/src/B.res"
"$port" build "$epoch_sources"
printf 'let x = "s"\n' >"$epoch_sources/src/A.res"
for attempt in first second; do
  if "$port" build "$epoch_sources" >"$epoch_sources/$attempt.log" 2>&1; then
    echo "the $attempt build after B's dependency changed type succeeded" >&2
    cat "$epoch_sources/$attempt.log" >&2
    exit 1
  fi
done

# The compiler benchmarks add the words the worker domains allocated, which
# the runtime's report at exit leaves out, to that report.
worker_allocations="$work/worker-allocations"
mkdir -p "$worker_allocations/src"
printf '%s\n' \
  '{"name":"worker-allocations","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$worker_allocations/rescript.json"
printf 'let x = 1\n' >"$worker_allocations/src/A.res"
env RESCRIPT_REPORT_WORKER_ALLOCATIONS=1 RESCRIPT_COMPILER_DOMAINS=1 \
  "$port" build "$worker_allocations" >"$worker_allocations/build.log" 2>&1
worker_words=$(sed -n 's/^worker_allocated_words: \([0-9]*\)$/\1/p' "$worker_allocations/build.log")
if ! test "${worker_words:-0}" -gt 0; then
  cat "$worker_allocations/build.log" >&2
  exit 1
fi

# RESCRIPT_TRACE writes a Chrome trace of the build and leaves its outputs as
# they are without it.
build_trace="$work/build-trace"
mkdir -p "$build_trace/src"
printf '%s\n' \
  '{"name":"build-trace","sources":"src","package-specs":{"module":"esmodule","in-source":true,"suffix":".mjs"}}' \
  >"$build_trace/rescript.json"
printf 'let x = 1\n' >"$build_trace/src/A.res"
printf 'let x: int\n' >"$build_trace/src/A.resi"
printf 'let y = A.x + 1\n' >"$build_trace/src/B.res"
"$port" build "$build_trace" >"$build_trace/plain.log" 2>&1
cp "$build_trace/src/A.mjs" "$build_trace/A.plain.mjs"
cp "$build_trace/src/B.mjs" "$build_trace/B.plain.mjs"
"$port" clean "$build_trace" >/dev/null 2>&1
env RESCRIPT_TRACE="$(native_path "$build_trace/trace.json")" \
  "$port" build "$build_trace" >"$build_trace/traced.log" 2>&1
cmp "$build_trace/A.plain.mjs" "$build_trace/src/A.mjs"
cmp "$build_trace/B.plain.mjs" "$build_trace/src/B.mjs"
TRACE=$(native_path "$build_trace/trace.json") node -e '
  const fs = require("node:fs");
  const events = JSON.parse(fs.readFileSync(process.env.TRACE, "utf8")).traceEvents;
  const fail = message => {
    console.error(message);
    process.exit(1);
  };
  const spans = events.filter(event => event.ph === "X");
  const find = (name, cat) =>
    spans.find(event => event.name === name && event.cat === cat) ||
    fail(`no ${cat} span ${name}`);
  find("A.res", "parse");
  find("A.resi", "parse");
  find("A.iast", "interface");
  const end = event => event.ts + event.dur;
  for (const name of ["A.ast", "B.ast"]) {
    const request = find(name, "implementation");
    // Type checking and then code generation nest in the request on its track
    const child = phase =>
      spans.find(event =>
        event.name === phase && event.tid === request.tid &&
        event.ts >= request.ts && end(event) <= end(request)) ||
      fail(`no ${phase} span in ${name}`);
    if (end(child("type checking")) > child("code generation").ts)
      fail(`type checking overlaps code generation in ${name}`);
    // Its outputs are published after it on the same track
    if (!spans.some(event =>
        event.name === "publish" && event.tid === request.tid &&
        event.ts >= end(request)))
      fail(`no publish span after ${name}`);
  }
  if (!spans.some(event => event.name === "start task" && event.tid === 0))
    fail("no scheduler step spans");
  const graph = spans.find(event => event.name === "compile" && event.tid === 0);
  if (!graph || graph.args.tasks !== 2) fail("no compile graph span with 2 tasks");
  if (!events.some(event => event.ph === "C" && event.name === "tasks: compile"))
    fail("no compile task counters");
  if (!events.some(event => event.ph === "M" && event.name === "thread_name"))
    fail("no track names");
'

# RESCRIPT_NO_ARTIFACTS=1 keeps the artifacts in memory: a clean build writes
# the same JavaScript, here of a namespace and of a dependency, and no artifact
# files.
javascript_outputs() {
  (cd "$1" && find . -type f \( -name '*.js' -o -name '*.mjs' \) | sort |
    while read -r output; do
      printf '%s %s\n' "$output" "$(cksum <"$output")"
    done)
}
for fixture in namespace dependency; do
  normal_build="$work/no-artifacts-$fixture-normal"
  memory_build="$work/no-artifacts-$fixture"
  cp -R "$root/tests/build_tests/isolated/$fixture" "$normal_build"
  if [ "$fixture" = dependency ]; then
    mkdir -p "$normal_build/node_modules"
    cp -R "$root/tests/build_tests/isolated/shared-dep" \
      "$normal_build/node_modules/dep"
  fi
  cp -R "$normal_build" "$memory_build"
  "$port" build "$normal_build" >/dev/null 2>&1
  env RESCRIPT_NO_ARTIFACTS=1 "$port" build "$memory_build" \
    >"$memory_build.log" 2>&1
  javascript_outputs "$normal_build" >"$normal_build.outputs"
  javascript_outputs "$memory_build" >"$memory_build.outputs"
  test -s "$memory_build.outputs"
  cmp "$normal_build.outputs" "$memory_build.outputs"
  test -z "$(find "$memory_build" -type f \( -name '*.ast' -o -name '*.iast' \
    -o -name '*.cmi' -o -name '*.cmj' -o -name '*.cmt' -o -name '*.cmti' \
    -o -name '*.mlmap' -o -name 'compiler-info.json' \
    -o -name '.sourcedirs.json' \))"
done
