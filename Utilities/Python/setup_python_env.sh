#!/usr/bin/env bash
# Configure and activate CFAST's environment, using package requirements synchronized with FDS.
# Usage (Linux/macOS): source ./setup_python_env.sh [--batchmode]
# Existing environments are reused; changed requirements are installed in place.

setup_cfast_python_env() {
  local arg repo fds_utilities requirements venv entry inherited pythonpath
  for arg in "$@"; do
    [[ $arg == --batchmode ]] || { echo "Unknown argument: $arg" >&2; return 1; }
  done
  repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd) || return 1
  # Select this checkout before invoking Python or pip; keep unrelated libraries.
  pythonpath="$(dirname "$repo")/fds/Utilities/Python"
  inherited="${PYTHONPATH:-}:"
  while [[ $inherited == *:* ]]; do
    entry=${inherited%%:*}
    inherited=${inherited#*:}
    case ${entry%/} in
      ''|fds/Utilities/Python|*/fds/Utilities/Python) continue;;
    esac
    pythonpath="$pythonpath:$entry"
  done
  export PYTHONPATH=$pythonpath
  fds_utilities="$(dirname "$repo")/fds/Utilities/Python"
  requirements="$repo/.github/requirements.txt"
  venv="$repo/.github/cfast_python_env"
  [[ -f $requirements ]] || { echo "Missing Python requirements: $requirements" >&2; return 1; }
  [[ -f $fds_utilities/setup.py ]] || { echo "Missing FDS Python utilities: $fds_utilities" >&2; return 1; }
  if [[ ! -x $venv/bin/python ]]; then
    python3 -c 'import sys; sys.exit(not ((3, 9) <= sys.version_info[:2] < (3, 15)))' || {
      echo 'Python 3.9 through 3.14 is required.' >&2; return 1;
    }
    python3 -m venv "$venv" || return 1
  fi
  if ! cmp -s "$requirements" "$venv/cfast_requirements.txt"; then
    "$venv/bin/python" -m pip install --upgrade pip || return 1
    "$venv/bin/python" -m pip install -r "$requirements" -e "$fds_utilities" || return 1
    cp "$requirements" "$venv/cfast_requirements.txt" || return 1
  fi
  source "$venv/bin/activate" || return 1
  "$venv/bin/python" -c 'import fdsplotlib, numpy, pandas, scipy, matplotlib, PySide6' || return 1
  echo "CFAST Python environment ready: $venv"
}

setup_cfast_python_env "$@"
