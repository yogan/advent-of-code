#!/bin/bash
set -euo pipefail
cd "$(dirname "$0")" || exit 1

[ -f "venv/bin/activate" ] && . venv/bin/activate

pypy3 ../../lib/python/aoc_runner.py "$@"
