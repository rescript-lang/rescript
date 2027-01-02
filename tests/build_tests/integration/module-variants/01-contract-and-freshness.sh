#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")"
source "../utils.sh"

bold "Test: Module variant contracts, resolution and standalone freshness"
node ./contract-and-freshness.mjs
success "Module variant contract and freshness checks completed"
