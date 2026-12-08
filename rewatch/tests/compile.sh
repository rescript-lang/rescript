#!/bin/bash
cd $(dirname $0)
source "./utils.sh"
cd ../testrepo

bold "Test: It should compile"

error_output=$(rewatch clean 2>&1)
if [ $? -eq 0 ];
then
  success "Repo Cleaned"
else
  error "Error Cleaning Repo"
  printf "%s\n" "$error_output" >&2
  exit 1
fi

error_output=$(rewatch 2>&1)
if [ $? -eq 0 ];
then
  success "Repo Built"
else
  error "Error Building Repo"
  printf "%s\n" "$error_output" >&2
  exit 1
fi


if git diff --exit-code ./;
then
  success "Testrepo has no changes"
else
  error "Build has changed"
  exit 1
fi

# Build from standalone package folder using `rescript build`
bold "Test: Standalone package can build via rescript from package folder"
pushd ./packages/standalone > /dev/null
error_output=$("$REWATCH_EXECUTABLE" build 2>&1)
if [ $? -eq 0 ];
then
  success "Standalone package built"
else
  error "Error building standalone package"
  printf "%s\n" "$error_output" >&2
  popd > /dev/null
  exit 1
fi
popd > /dev/null

node ./packages/main/src/Main.mjs > ./packages/main/src/output.txt

mv ./packages/main/src/Main.res ./packages/main/src/Main2.res
rewatch build &> ../tests/snapshots/rename-file.txt
normalize_paths ../tests/snapshots/rename-file.txt
mv ./packages/main/src/Main2.res ./packages/main/src/Main.res

# Rename a file with a dependent - this should trigger an error
mv ./packages/main/src/InternalDep.res ./packages/main/src/InternalDep2.res
rewatch build &> ../tests/snapshots/rename-file-internal-dep.txt
normalize_paths ../tests/snapshots/rename-file-internal-dep.txt
mv ./packages/main/src/InternalDep2.res ./packages/main/src/InternalDep.res

# Rename a file with a dependent in a namespaced package - this should trigger an error (regression)
mv ./packages/new-namespace/src/Other_module.res ./packages/new-namespace/src/Other_module2.res
rewatch build &> ../tests/snapshots/rename-file-internal-dep-namespace.txt
normalize_paths ../tests/snapshots/rename-file-internal-dep-namespace.txt
mv ./packages/new-namespace/src/Other_module2.res ./packages/new-namespace/src/Other_module.res

rewatch build &>  /dev/null
mv ./packages/main/src/ModuleWithInterface.resi ./packages/main/src/ModuleWithInterface2.resi
rewatch build &> ../tests/snapshots/rename-interface-file.txt
normalize_paths ../tests/snapshots/rename-interface-file.txt
mv ./packages/main/src/ModuleWithInterface2.resi ./packages/main/src/ModuleWithInterface.resi
rewatch build &> /dev/null
mv ./packages/main/src/ModuleWithInterface.res ./packages/main/src/ModuleWithInterface2.res
rewatch build &> ../tests/snapshots/rename-file-with-interface.txt
normalize_paths ../tests/snapshots/rename-file-with-interface.txt
mv ./packages/main/src/ModuleWithInterface2.res ./packages/main/src/ModuleWithInterface.res
rewatch build &> /dev/null

# when deleting a file that other files depend on, the compile should fail
rm packages/dep02/src/Dep02.res
rewatch build &> ../tests/snapshots/remove-file.txt
normalize_paths ../tests/snapshots/remove-file.txt
git checkout -- packages/dep02/src/Dep02.res
rewatch build &> /dev/null

# it should show an error when we have a dependency cycle
echo 'Dep01.log()' >> packages/new-namespace/src/NS_alias.res
rewatch build &> ../tests/snapshots/dependency-cycle.txt
normalize_paths ../tests/snapshots/dependency-cycle.txt
git checkout -- packages/new-namespace/src/NS_alias.res

# it should show an error for duplicate module names
mkdir -p packages/main/src/dupe-a packages/main/src/dupe-b
echo 'let value = 1' > packages/main/src/dupe-a/DuplicateModule.res
echo 'let value = 2' > packages/main/src/dupe-b/DuplicateModule.res
rewatch build &> ../tests/snapshots/duplicate-module-name.txt
normalize_paths ../tests/snapshots/duplicate-module-name.txt
rm -rf packages/main/src/dupe-a packages/main/src/dupe-b

# this should not compile because  "@rescript/webapi" is part of dev-dependencies
# and FileToTest.res is not listed as "type":"dev"
echo 'open WebAPI' >> packages/with-dev-deps/src/FileToTest.res
rewatch build &> ../tests/snapshots/bs-dev-dependency-used-by-non-dev-source.txt
normalize_paths ../tests/snapshots/bs-dev-dependency-used-by-non-dev-source.txt
git checkout -- packages/with-dev-deps/src/FileToTest.res

# a compile that leaves a module's interface unchanged must not make later builds compile its dependents
expect_not_compiled() {
  rewatch build &> /dev/null
  output=$(rewatch build -v 2>&1)
  if echo "$output" | grep -q "Compiling file: $2$"; then
    error "$1: the next build compiled $2 again"
    exit 1
  else
    success "$1: the next build did not compile $2"
  fi
}
rewatch build &> /dev/null
touch packages/dep02/src/Dep02.res
expect_not_compiled "Recompiled dependency" Dep01
echo 'let value: int' > packages/main/src/InternalDep.resi
rewatch build &> /dev/null
touch packages/main/src/InternalDep.res
expect_not_compiled "Recompiled dependency with an interface file" Main
rm packages/main/src/InternalDep.resi
rewatch build &> /dev/null

# it should compile dev dependencies
rewatch clean &> /dev/null
rewatch build &> /dev/null;
if [ $? -ne 0 ];
then
  error "Failed to compile dev dependencies"
  exit 1
fi

file_count=$(find ./packages/with-dev-deps/test -name *.mjs | wc -l)
expected_file_count=1
if [ "$file_count" -eq $expected_file_count ];
then
  success "Compiled dev dependencies successfully"
else
  error "Expected $expected_file_count files to be compiled, found $file_count"
  exit 1
fi

error_output=$(rewatch clean 2>&1 >/dev/null)
file_count=$(find ./packages/with-dev-deps -name *.mjs | wc -l)
if [ "$file_count" -eq 0 ];
then
  success "Cleaned dev dependencies successfully"
else
  error "Expected 0 files remaining after cleaning, found $file_count"
  printf "%s\n" "$error_output" >&2
  exit 1
fi


# it should not loop (we had an infinite loop when clean building with a cycle)
rewatch clean &> /dev/null
echo 'Dep01.log()' >> packages/new-namespace/src/NS_alias.res
git checkout -- packages/new-namespace/src/NS_alias.res
rewatch build &> /dev/null

# make sure we don't have changes in the test repo
if git diff --exit-code ./;
then
  success "Output is correct"
else
  error "Output is incorrect"
  exit 1
fi

# make sure there are no new files created by the build
# this could happen because of not cleaning up .mjs files
# after we rename files
new_files=$(git ls-files --others --exclude-standard ./)
if [[ $new_files = "" ]];
then
  success "No new files created"
else
  error "❌ - New files created"
  printf "${new_files}\n"
  exit 1
fi

# see if the snapshots have changed
changed_snapshots=$(git ls-files  --modified ../tests/snapshots)
if git diff --exit-code ../tests/snapshots &> /dev/null;
then
  success "Snapshots are correct"
else
  error "Snapshots are incorrect:"
  # print filenames in the snapshot dir call bold with the filename
  # and then cat their contents
  printf "\n\n"
  for file in $changed_snapshots; do
    bold $file
    # show diff of file vs contents in git
    git diff $file $file
    printf "\n\n"
  done

  exit 1
fi
