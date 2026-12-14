#!/bin/bash

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

python3 "$SCRIPT_DIR/print_data.py" \
    --subdirs "ct" "tagidx" "rfc" "mul" "silstore" \
    --num-progs 100 \
    --extra-args1 "-c"

python3 "$SCRIPT_DIR/print_results.py" \
    --subdirs "ct" "tagidx" "rfc" "mul" "silstore"
