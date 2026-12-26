#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
source "../utils.sh"

bold "Test: Module variants across namespaces and dependency packages"
node ./namespaces-and-dependencies.mjs
success "Namespaced module variant and dependency checks completed"
