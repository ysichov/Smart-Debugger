#!/usr/bin/env bash
# Builds src/z_smd_diag_standalone.prog.abap: the DIAG script with all classes in one file.
bash "$(dirname "${BASH_SOURCE[0]}")/generate_standalone.sh" z_smart_debugger_diag z_smd_diag_standalone
