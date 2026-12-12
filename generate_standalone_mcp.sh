#!/usr/bin/env bash
# Builds src/z_smd_mcp_standalone.prog.abap: the MCP script with all classes in one file.
bash "$(dirname "${BASH_SOURCE[0]}")/generate_standalone.sh" z_smart_debugger_mcp z_smd_mcp_standalone
