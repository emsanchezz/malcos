#!/bin/bash

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

python3 "$SCRIPT_DIR/run_prog_all.py"
python3 "$SCRIPT_DIR/run_only_arch_all.py"
