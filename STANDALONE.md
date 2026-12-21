# Standalone Generation Guide

## Overview

Smart Debugger and its MCP script each exist in two forms:

| Form | Files | Usage | Maintenance |
|------|-------|-------|-------------|
| **Modular** | `zcl_smd_*.clas.abap` | Development, testing, version control | Primary — edit these |
| **Standalone** | `z_smart_debugger_standalone.prog.abap`, `z_smd_mcp_standalone.prog.abap`, `z_smd_diag_standalone.prog.abap` | Single-file deployment, transport | **Generated — do not edit** |

## When to Generate

Generate a new standalone version when you:
- Merge pull requests with class changes
- Release a new version for distribution
- Need a transportable single-file artifact

**Do NOT manually edit** the standalone files. Changes will be lost on the next generation.

A change in the classes affects all three files, so run all three generators.

## Generation Process

### Windows

Double-click the `.bat` files or run:
```batch
generate_standalone.bat
generate_standalone_mcp.bat
generate_standalone_diag.bat
```

`generate_all.bat` builds all three and then their `_atc` versions.

### Linux/macOS/WSL

```bash
./generate_standalone.sh
./generate_standalone_mcp.sh
./generate_standalone_diag.sh
```

The `.bat` files start the `.sh` scripts in Git Bash. `generate_standalone_mcp.sh` and
`generate_standalone_diag.sh` call `generate_standalone.sh` with the names of the MCP or DIAG script and its
standalone file.

`generate_standalone_mac.sh` is the macOS variant. It builds the main file only.

### Prerequisites

Install `abapmerge` globally:
```bash
npm install -g abapmerge
```

Verify installation:
```bash
abapmerge --version
```

## What Gets Merged

The standalone program combines:
- `z_smart_debugger.prog.abap` (main entry point, renamed to `z_smart_debugger_script.prog.abap`
  during the build so abapmerge matches its `REPORT z_smart_debugger_script.` statement)
- For the MCP file, `z_smart_debugger_mcp.prog.abap` instead, as `z_smart_debugger_mcp_script`
- All `zcl_smd_*.clas.abap` classes
- All interfaces and helper classes

**Excluded:**
- The standalone files themselves
- Documentation files
- Test/example programs

**Also patched during the build:**
- The `clear_line_markers` call is removed — `cl_gui_abapedit` does not have it on 7.50
- Classes are reordered by cross-references (`fix_class_ref_order.py`); abapmerge only orders by
  `INHERITING FROM`
- A structure component named `include` is moved to the end of the line before it — at the start of a line
  abapmerge takes it for an `INCLUDE` statement and produces a line longer than 255 characters

Only the working copy under `/c/soft/GitHub/src` is touched.

## Output

On success, the script generates:
- `src/z_smart_debugger_standalone.prog.abap` — the debugger window
- `src/z_smd_mcp_standalone.prog.abap` — the MCP script. The name is short because a report name has at most
  30 characters
- `src/z_smd_diag_standalone.prog.abap` — the DIAG script (`Z_SMART_DEBUGGER_DIAG`) for the SAP GUI DIAG server

If abapmerge is not installed or bash is not available, you will see an error. Check prerequisites above.

## Verification

After generation:
1. Line count should be significantly larger than any single class
2. Header comments from the script program should be preserved
3. All class content should be concatenated in dependency order

To verify all classes were merged, count the implementation blocks (case-insensitive — some class
files are serialized in lower case):
```bash
grep -cEi "^class +zcl_smd_[a-z_]+ +implementation" src/z_smart_debugger_standalone.prog.abap
grep -cEi "^class +zcl_smd_[a-z_]+ +implementation" src/z_smd_mcp_standalone.prog.abap
grep -cEi "^class +zcl_smd_[a-z_]+ +implementation" src/z_smd_diag_standalone.prog.abap
```

Each should equal the number of `src/zcl_smd_*.clas.abap` files (currently 24).

## Troubleshooting

**"abapmerge: command not found"**
- Install via `npm install -g abapmerge`
- Or use absolute path: `/path/to/node/abapmerge`

**"bash: command not found" (Windows)**
- Install Git for Windows (includes Git Bash)
- Or use WSL: `wsl ./generate_standalone.sh`
- Or run from Git Bash terminal directly

**Merge conflict or missing dependency**
- Verify all `zcl_smd_*.clas.abap` files are present in `src/`
- Ensure class definitions have no circular dependencies
- Check that `z_smart_debugger.prog.abap` includes all required classes in REPORT statement

**Output file is smaller than expected**
- Check that abapmerge completed without errors (scroll up in terminal)
- Verify no files were removed accidentally
- Regenerate and compare line count

## Git Workflow

When committing changes:
1. Edit modular classes in feature branch
2. Run `generate_standalone.sh` and `generate_standalone_mcp.sh` locally
3. Commit both class changes **and** updated standalone files
4. Push together (ensures consistency)

Example:
```bash
git add src/zcl_smd_debugger_base.clas.abap
./generate_standalone.sh
./generate_standalone_mcp.sh
git add src/z_smart_debugger_standalone.prog.abap src/z_smd_mcp_standalone.prog.abap
git commit -m "Feature: auto-refresh table popups"
git push
```

This keeps the standalone version in sync with classes.
