#!/bin/bash
# Requires: fish (>=3.5), bash, shellcheck (optional).  Run from anywhere.
d=$(cd "$(dirname "$0")" && pwd); rc=0
for t in autoprofile_tests module_tests profile_and_install_tests generator_tests; do echo "##### $t"; bash "$d/$t.sh" | grep -v '^PASS' ; [ "${PIPESTATUS[0]}" -eq 0 ] || rc=1; done
exit $rc
