#!/usr/bin/env bash
set -e

# Usage: generate_standalone.sh [<script program> <standalone program>]
# Without arguments it builds the main debugger script. generate_standalone_mcp.sh
# passes the names of the MCP script.
SCRIPT="${1:-z_smart_debugger}"
STANDALONE="${2:-z_smart_debugger_standalone}"

SD_SRC="$(cd "$(dirname "$0")" && pwd)/src"
ACE_SRC="${3:-}"
if [ -n "$ACE_SRC" ]; then
  [ "$SCRIPT" = z_smart_debugger ] || exit 1
  ACE_SRC="$(cd "$ACE_SRC" && pwd)"
fi
TARGET_DIR="$(mktemp -d)"
trap 'rm -rf -- "$TARGET_DIR"' EXIT
TARGET_SRC="$TARGET_DIR/src"
mkdir -p "$TARGET_SRC"
cp "$SD_SRC"/*.clas.abap "$SD_SRC"/*.intf.abap "$TARGET_SRC/"
# abapmerge takes every class in the folder. The agent engine belongs to the
# MCP and DIAG scripts only, so the main debugger build leaves it out.
if [ "$SCRIPT" = z_smart_debugger ]; then
  rm "$TARGET_SRC/zcl_smd_agent_engine.clas.abap"
fi

echo "Removing CLEAR_LINE_MARKERS call (cl_gui_abapedit on 7.50 doesn't have it,"
echo "only CREATE_MARKER) - only the standalone working copy is touched."
sed -i "/mo_code_viewer->clear_line_markers( 'S' )\./d" "$TARGET_SRC/zcl_smd_window.clas.abap"

echo "Preparing entrypoint..."
# abapmerge derives the "main report" name from the entrypoint filename
# (everything before the first dot) and only injects classes once it finds a
# matching "REPORT <name>." line in the file. The script program is a SAP GUI
# debugger-script container, so the working copy is named "<script>_script" and
# its REPORT statement is set to match, otherwise abapmerge silently passes the
# file through unmerged (no error, just no classes injected).
cp "$SD_SRC/$SCRIPT.prog.abap" "$TARGET_SRC/${SCRIPT}_script.prog.abap"
# The script source carries "REPORT rstpda_script_template." - that is what the
# SAP debugger wants to see in a persistent script. abapmerge wants the name of
# the entrypoint file instead, so the working copy gets it here. The build then
# does not care what stands in line 2 of the script.
sed -i "2s/.*/REPORT  ${SCRIPT}_script./" "$TARGET_SRC/${SCRIPT}_script.prog.abap"
# abapmerge takes a line that starts with "include" for an INCLUDE statement,
# also when it is a structure component, and folds everything up to the next
# full stop into one line - longer than the 255 characters ABAP allows. Such a
# component goes to the end of the line before it.
sed -i -E ':a;N;$!ba;s/\r?\n[[:space:]]*(include TYPE )/ \1/g' "$TARGET_SRC/${SCRIPT}_script.prog.abap"

echo "Running abapmerge..."
cd "$TARGET_DIR"
abapmerge -f "src/${SCRIPT}_script.prog.abap" -o "$STANDALONE.prog.abap"

echo "Copying result back to Smart-Debugger/src..."
cp "$TARGET_DIR/$STANDALONE.prog.abap" "$SD_SRC/$STANDALONE.prog.abap"

echo "Fixing cross-class reference ordering (abapmerge only orders by INHERITING FROM)..."
python "$SD_SRC/../fix_class_ref_order.py" "$SD_SRC/$STANDALONE.prog.abap"

echo "Restoring header comments..."
# Extract comment/blank lines from the script program after line 1, stop at first code line
header=$(awk 'NR==1{next} /^[[:space:]]*($|")/{print; next} {exit}' "$SD_SRC/$SCRIPT.prog.abap")
# Insert header between line 1 and the rest of standalone
{ head -1 "$SD_SRC/$STANDALONE.prog.abap"; echo "$header"; tail -n +2 "$SD_SRC/$STANDALONE.prog.abap"; } \
  > "$TARGET_DIR/${STANDALONE}_fixed.abap"
cp "$TARGET_DIR/${STANDALONE}_fixed.abap" "$SD_SRC/$STANDALONE.prog.abap"

echo "Done. Generated $STANDALONE.prog.abap"

if [ -n "$ACE_SRC" ]; then
  python - "$SD_SRC/$SCRIPT.prog.abap" "$SD_SRC/$STANDALONE.prog.abap" "$ACE_SRC" <<'PYTHON'
from pathlib import Path
import re
import sys

entry, merged, destination = map(Path, sys.argv[1:])
entry_text = entry.read_text(encoding="utf-8")
header = entry_text[:entry_text.index("CLASS lcl_debugger_script")]
body = merged.read_text(encoding="utf-8")
body = re.sub(r"(?im)^REPORT +[^.]+\. *\n", "", body, count=1)
body = re.sub(r"(?m)^\*</?SCRIPT[A-Z_:]*[> ][^\n]*\n?", "", body)
assert "CLASS lcl_debugger_script IMPLEMENTATION" in body and "Save ACE" in body
header = header.replace("<SCRIPTNAME>Z_SMART_DEBUGGER</SCRIPTNAME>",
                        "<SCRIPTNAME>Z_SMART_DEBUGGER_SCRIPT</SCRIPTNAME>")
(destination / "z_smart_debugger_script.prog.abap").write_text(
    header + body.strip() + "\n\n*</SCRIPT:SCRIPT_CLASS>\n\n*</SCRIPT:PERSISTENT>\n", encoding="utf-8")
PYTHON
fi
