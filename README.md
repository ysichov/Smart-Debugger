# Smart Debugger

**Project ARIADNA** — *Advanced Reverse Engineering ABAP Debugger with New Analytics*
Version 2.0 · SAP GUI debugger script · no modification of the inspected code

<img width="621" alt="Smart Debugger²" src="docs/smart-debugger-2.png" />

Smart Debugger is a **debugger script** for the SAP GUI New Debugger. It opens its own multi-window
workspace that shows *all* variables, structures, internal tables and object instances of the current
program at once — and, while you run, it records every step and every variable change, so you can also
step **backwards** through the execution you already passed, search it, and trace any value back to
where it came from. An AI assistant can drive the same recorder over MCP.

> Smart Debugger is also available in [VERTEX](https://github.com/ysichov/VERTEX), for
> [VS Code](https://marketplace.visualstudio.com/items?itemName=YuriiSychov.vertex-abap) and
> [Eclipse ADT](https://ysichov.github.io/VERTEX/).

---

<img width="1110" height="624" alt="image" src="https://github.com/user-attachments/assets/f66d9697-731f-4b21-a9ef-3ccd96d9e274" />


## What's new in 2.0

| | |
|---|---|
| **[Flow](#flow)** | The program as a tree of classes, routines, logic or statements, from the source or from the recorded run |
| **[Derivation and Formula](#where-a-value-comes-from)** | Where a value came from: the chain of assignments, or one expression with the recorded values in it |
| **[SELECT replay](#select-replay)** | A read found in the derivation is run again with the recorded values, and its rows are shown |
| **[Search](#search-and-watchpoints)** | Find the steps at which a variable, a field, a table row or a cell got a value. The same criteria stop the live run as conditional watchpoints |
| **[History slider](#time-machine-backward-debugging)** | Drag to any recorded step |
| **[Debug History](#debug-history-mermaid)** | The recorded run replayed on a call graph, with a control-structure diagram and coverage for every routine |
| **[MCP](#ai-assistants-over-mcp)** | A second script, `Z_SMART_DEBUGGER_MCP`, lets an AI assistant step the debugger and read the recording |
| **[Export](#exporting-the-context)** | The whole recording as one text, to a file or to the clipboard, for an external LLM or a ticket |
| **[Settings](#settings)** | The recording and engine switches moved from the toolbar into one window |

Local variables are now recorded per call: two runs of the same method, recursive ones included, no
longer share one history.

---

## Why you need it

The standard ABAP debugger shows you one variable at a time, in the present moment only. Smart Debugger
gives you the whole picture and the whole timeline.

| Everyday pain in the standard debugger | What Smart Debugger does |
|---|---|
| You add variables to the watch list one by one | All locals, globals, parameters, `SY`, `CLASS-DATA` and LDB variables are already there, in hierarchical trees |
| Deep structures and object instances take endless clicking | Full tree drill-down, objects split into public / private / protected attributes |
| Only one internal table on screen at a time | Double-click the value of any table → its own ALV window. **No limit** — open ten tables side by side |
| You stepped one line too far → restart the whole transaction | **Step back.** History of every step and every value change is recorded |
| "Where did this value come from?" | **Derivation** and **Formula** follow it back through assignments, calls and SELECTs |
| "When did this field become X?" | **Search** finds the steps, and stops the live run on the next one |
| Screen full of empty and irrelevant variables | `Initials` hides empty values; `Locals` / `Globals` / `SYST` / `CLASS-DATA` / `LDB` toggle whole groups |
| No idea of the call flow you just executed | **Flow** tree, and a **call graph** you can replay |
| "Which branches actually ran?" | **Coverage** highlights the executed lines of a routine |
| Installing tooling into a customer system | Nothing to install: paste one script into the debugger. abapGit install is optional |

**Bottom line:** fewer debug restarts, fewer "let me run it again with another breakpoint" cycles.
Time is money.

---

## Table of contents

- [What's new in 2.0](#whats-new-in-20)
- [Why you need it](#why-you-need-it)
- [Requirements](#requirements)
- [Installation](#installation)
  - [Option A — copy & paste (nothing to install)](#option-a--copy--paste-nothing-to-install)
  - [Option B — abapGit](#option-b--abapgit)
- [Quick start](#quick-start)
  - [With an AI agent in VERTEX](#with-an-ai-agent-in-vertex)
- [Window layout](#window-layout)
- [Toolbar reference](#toolbar-reference)
- [Settings](#settings)
- [Variable trees](#variable-trees)
- [Tables and strings](#tables-and-strings)
- [Search and watchpoints](#search-and-watchpoints)
- [Time machine: backward debugging](#time-machine-backward-debugging)
  - [When the program ends](#when-the-program-ends)
- [Flow](#flow)
  - [Where a value comes from](#where-a-value-comes-from)
  - [SELECT replay](#select-replay)
- [Debug History (Mermaid)](#debug-history-mermaid)
- [Exporting the context](#exporting-the-context)
- [AI assistants over MCP](#ai-assistants-over-mcp)
- [Performance tips](#performance-tips)
- [Repositories](#repositories)
- [Repository layout](#repository-layout)
- [For developers](#for-developers)
- [Links and credits](#links-and-credits)
- [License](#license)

---

## Requirements

| | |
|---|---|
| **SAP GUI** | Required. Smart Debugger is built on `CL_GUI_*` controls and runs inside the New Debugger |
| **Release** | ABAP 7.40+ (inline declarations, `VALUE`/`COND`, string templates); the standalone files are checked on 7.40 SP06 |
| **Authorization** | Standard debugging authorization (`S_DEVELOP` with activity `DEBUG`) |
| **abapMermaid** | *Optional.* [WegnerDan/abapMermaid](https://github.com/WegnerDan/abapMermaid), needed only for [Debug History](#debug-history-mermaid). Without it the button is not shown |
| **SAP-GUI-MCP** | *Optional.* [ysichov/SAP-GUI-MCP](https://github.com/ysichov/SAP-GUI-MCP), needed only for [AI assistants over MCP](#ai-assistants-over-mcp) |

---

## Installation

| | Option A — standalone | Option B — abapGit |
|---|---|---|
| Objects created in the system | none; for MCP, the saved script | the `ZCL_SMD_*` classes and the scripts |
| The debugger window with everything described here | ✓ | ✓ |
| [AI assistants over MCP](#ai-assistants-over-mcp) | ✓, a file of its own | ✓ |

### Option A — copy & paste (nothing to install)

Paste **[`src/z_smart_debugger_standalone.prog.abap`](src/z_smart_debugger_standalone.prog.abap)** —
a single self-contained file — into the debugger `Script` tab. Nothing is created in the system,
nothing is transported.

Use it on releases 7.40 and 7.50 as well: the editor control there lacks one method the classes call, and the
standalone build leaves that call out.

For MCP there is a second file of the same kind,
**[`src/z_smd_mcp_standalone.prog.abap`](src/z_smd_mcp_standalone.prog.abap)** — see
[AI assistants over MCP](#set-up).

### Option B — abapGit

Clone this repository with [abapGit](https://abapgit.org) into any package, then paste
**[`src/z_smart_debugger.prog.abap`](src/z_smart_debugger.prog.abap)** — the thin script that
instantiates the installed `ZCL_SMD_*` classes — into the `Script` tab.

Use this option if several developers should share one installed version.

---

## Quick start

1. Set break-points anywhere in the ABAP code you want to inspect and start the transaction/report.
2. When a break-point triggers, switch to the last tab of the New Debugger — **`Script`**.
3. Paste the program source (see [Installation](#installation)), or press **Load script** if you saved
   it before. *Tip: paste once, press **Save script**, and afterwards just load it by name.*
4. Select the radio button **Execute directly** and press **Start Script**.

<img width="1526" height="823" alt="Script tab" src="https://github.com/user-attachments/assets/54e99fad-be8c-4c6b-aad9-989ab141fbe9" />

### With an AI agent in VERTEX

The agent runs your report, records it with Smart Debugger and explains the result. You need Windows,
VS Code and SAP GUI.

1. Do steps 1–3 of [Set up](#set-up) once: save the script `Z_SMART_DEBUGGER_MCP`, enable SAP GUI
   Scripting and download `sap-gui-mcp.exe`.
2. Install [VERTEX](https://marketplace.visualstudio.com/items?itemName=YuriiSychov.vertex-abap) in
   VS Code and choose a provider and model in **LLM Providers**. In the VS Code settings, set
   `vertex.chat.sapGuiMcpPath` to the full path of `sap-gui-mcp.exe`.
3. Log on in SAP GUI and leave one window of the system free.
4. In the VERTEX chat, choose **MCP GUI** in the list of MCP servers.
5. Ask, for example: *Run all scenarios of ZMY_REPORT and find out why the totals differ.*
6. Read the answer and click a step it cites: the recorded run opens there in VERTEX Smart Debugger.

The report really runs, including its database changes. More: [AI assistants over MCP](#ai-assistants-over-mcp).

---

## Window layout

<img width="1749" height="900" alt="Main window" src="https://github.com/user-attachments/assets/2d6c79e4-9473-4d2c-a290-85f7bc5cfeb3" />

*The window screenshots on this page were taken with versions 0.8 and 0.9. The toolbar of 2.0 is the
one described [below](#toolbar-reference).*

| Area | Content |
|---|---|
| **Top** | Toolbar. `Search` opens a strip with the search criteria under it |
| **Left** | The [Flow](#flow) panel or the hits of the [search](#search-and-watchpoints). Hidden until one of the two is opened |
| **Center** | Source code of the current include. Click the left border of a line to set/delete a **session** break-point, `Ctrl` + click for an **external** one |
| **Right, top** | History slider. Appears with the first recorded step |
| **Right, upper** | `Variables` — locals, globals, `SY`, class data, LDB |
| **Right, lower left** | `Importing parameters` |
| **Right, lower right** | `Exporting & Returning parameters` |
| **Bottom** | Call stack |

Importing and exporting/returning parameters live in their own panels on purpose: when you debug a
method or function module, that is exactly the split you care about.

<img width="1748" height="827" alt="Import and export parameters" src="https://github.com/user-attachments/assets/1263a948-46a6-4017-a898-e61f94d79cc0" />

---

## Toolbar reference

| Button | Meaning |
|---|---|
| `Settings` | Recording and engine switches — see [Settings](#settings) |
| `Export`, `To buffer` | The whole recording to a file or to the clipboard — see [Exporting the context](#exporting-the-context) |
| `Step into` (F5) | One step ahead |
| `Step over` (F6) | One operation ahead |
| `Step out` (F7) | Leave the current stack level |
| `Plan` | Read a recording plan from the clipboard — see [Recording plan](#recording-plan) |
| `Path: right run` / `Path: find cause` | Find the cause of a wrong value along a path copied in VERTEX; the button names the next stage — see [Search along a path](#search-along-a-path) |
| `Continue` (F8) | To the next break-point or watchpoint |
| `Forward` / `Backward` | Direction switch. In `Backward` mode F6/F7 disappear, F5 becomes **Step back** and F8 becomes **to the previous stop condition** |
| `Variables` | Show or hide all variable areas |
| `Stack` | Show or hide the call stack |
| `Debug History` | Replay of the recorded run on a call graph — see [Debug History](#debug-history-mermaid). Needs abapMermaid |
| `Flow` | Program trees and the origin of a value — see [Flow](#flow) |
| `Stat` | Show timings, read counts, the slowest variable and the executed source. Full counts complete reads of enabled categories. Skip counts unclassified steps without variable reads. |
| `Search` | Search the recorded history and set watchpoints — see [Search and watchpoints](#search-and-watchpoints). The information icon next to it opens a help page |
| Globe icon | Opens the documentation links in a browser |

During a long run Smart Debugger asks from time to time whether to go on: every 1,000 operations, or
every 10,000 with `Variables history` off. **Stop here** stops at the current line.

---

## Settings

`Settings` opens a window with one checkbox per switch and three numbers that limit a recording. A change takes effect at once.

| Setting | Meaning | Default |
|---|---|---|
| `Visualization` | Follow the execution line by line during long runs | Off |
| `Stack history` | Record the executed steps. Needed to step backwards | **On** |
| `Variables history` | Record observed variable changes. Needed for the search, the derivation from the recording and the trace in the export | **On** |
| `Step over SUBMIT (F6)` | A report started with `SUBMIT` runs in one go and is not recorded. Break-points in it still stop. `Step into` always enters it | **On** |
| `Include standard object instances` | Record the attributes of standard SAP object instances too | Off |
| `Only Z code` | Off: standard SAP code is recorded as well, which is far more data. Includes `Z*`, `Y*` and `*ZZ` of standard programs (user exits such as `MV45AFZZ`, `ZX…`) count as Z code | **On** |
| `Beta engine` | Re-reads the variables on every step: slower, more precise. The default engine reads explicit targets and skips unknown statements. Indirect changes can be missed. Use Beta for a more complete recording | Off |
| `Script breakpoints` | Stop inside the debugger script itself — for developing Smart Debugger, not for debugging your program | Off |
| `Stop after steps` | `Continue` (F8) stops after this many recorded steps; press it again to go on. `0`: no limit, only the confirmation question during long runs | 1000 |
| `Stack depth` | How many calls below the block where you start `Continue`, `Step over` or `Step out` are recorded. `0`: this block only, every call in it runs as F6; `1`: also the routines it calls, with their own calls run as F6. The recording stops when the block ends. Break-points inside a skipped call still stop the program. `Step into` always steps in. Empty: no limit. A function called with `DESTINATION` counts as one call below its caller. Needs `Stack history` | 0 |
| `Table rows` | Internal tables with more rows than this are neither read nor recorded: no table copy, no change history for them. The variable keeps the state it had when it was last read, and a table first seen over the limit does not appear. `0`: no tables at all. Empty: every table. Tables inside structures and object attributes are read as before | Empty |

---

## Variable trees

Every variable is a tree node: structures, deep structures and object instances can be expanded down
to the leaf. Object attributes are grouped and colour-coded — 🟢 public, 🔴 private, 🟡 protected.

Tables with header lines and tables declared with `OCCURS` appear as `variable_name[]` next to their
header structure variable.

What a **double-click** does depends on the column:

| Column | Double-click |
|---|---|
| `Value` | Opens an internal table in its own window and a string in a text viewer |
| Any other | Selects the variable: it is highlighted, becomes a row of the [search criteria](#search-and-watchpoints) and can be chosen in the [Flow](#flow) panel. Double-click again to deselect it |

Functions in the toolbar of the `Variables` tree:

| Function | Meaning |
|---|---|
| Refresh icon | Load or re-read the variables of the current step |
| `Initials` | Show/hide variables with initial (empty) values |
| `Locals` | Show/hide local variables |
| `Globals` | Toggle global variable recording and display (off by default) |
| `SYST` | Show/hide the `SY` structure (`sy-datum`, `sy-uname`, …) |
| `CLASS-DATA` | Show/hide static (global) attributes of the active classes |
| `LDB` | Show/hide Logical Database globals — hidden by default, because in the standard debugger this noise cannot be switched off |

---

## Tables and strings

Double-click the **value** of a variable in a tree:

- an **internal table** opens in its own ALV window — as many windows as you like, side by side;
- a **string** opens in a text viewer window.

<img width="1686" height="654" alt="Tables in separate windows" src="https://github.com/user-attachments/assets/0f3bebe8-14cc-42ac-9c21-751ce5cbfcfd" />

Each table window offers:

| Function | Meaning |
|---|---|
| Select-Options panel | Filter the table with real select-options, per column |
| `Tech names` | Show the technical field names in the column headers |
| Language buttons | Translate the column headers into another logon language |
| `Show empty columns` | Show or hide columns that contain no data |
| Standard ALV functions | Show or hide the standard ALV toolbar (sort, filter, layout, export) |

Open table windows **follow navigation**: when you step forward or backward, they refresh themselves
with the table content of the step you are standing on.

---

## Search and watchpoints

`Search` opens a strip with the criteria under the toolbar and the list of hits left of the source. One
row is one criterion:

| Column | What to enter | Examples |
|---|---|---|
| `Variable` | Name. `*` stands for any text, `+` for one character | `LT_ITEMS`, `LS_HEAD`, `GV_*` |
| `Field / row` | What to look at inside the variable. Empty means all of it | `NETWR`, `[5]`, `[5]-NETWR`, `*AMOUNT*` |
| `Condition` | Click the button to choose the operator, and include or exclude as in select-options. `CHG`, the default, means every change | `CHG`, `EQ`, `LT`, `CP`, `BT` |
| `Value`, `To value` | The value to compare with; `To value` is the upper bound of `BT` / `NB` | `0`, `100.50`, `A*` |

A double-click on a variable in the trees fills in a row for you.

Press **`Search`** in the strip. It does two things:

1. **Searches the recording.** The hits show the step, the field, the value, the object and the line.
   Double-click a hit to go to that step: the source and all variable trees show the state it had then.
2. **Arms the criteria as watchpoints.** From then on the live run stops at the step where a recorded
   value matches, and the hit is added to the list.

`Clear vars` drops the criteria, the selection in the trees and the watchpoints.

For example, `LT_ITEMS` · `NETWR` · `LT` · `0` answers "when did a negative amount get into the table?"
for the run so far, and stops the run when it happens again.

Table rows are identified by their index: deleting a row in the middle shifts the following rows, and
they are reported as changed.

---

## Time machine: backward debugging

With `Stack history` and `Variables history` on (both default) Smart Debugger stores every step and
every variable change while the program runs. There are several ways into the past:

- the **slider** above the variables: drag it to any recorded step, or use the arrows for the previous
  and the next one;
- the **`Forward` / `Backward`** button: in `Backward` mode, `Step back` goes one step back and
  `to the previous stop condition` to the previous break-point or watchpoint;
- a double-click on a **search hit**, or on the step number in the `Steps` and `History` tables of
  [Debug History](#debug-history-mermaid);
- a click on a recorded step in the **Flow** panel.

Each of them restores the source position and the variable trees of that step.

### When the program ends

When the program ends during a Smart Debugger step or run (F5, F6, F7, F8), the debugger window stays
open instead of closing. Smart Debugger shows the last recorded step - the program's last statement -
and says so in a message. Save the trace then with **Save ACE JSON** or **Save TXT**, or let an active
**Backup** write its last part, which it does at once. Replay, search and Flow keep working on the
recording; stepping on and reading live variables are not possible any more. Close the Smart Debugger
window to end the debugger session.

This does not cover the standard debugger's own buttons, closing the debugger window or leaving the
transaction: there SAP ends the session at once. Use **Backup** for long runs.

Internally, table snapshots are stored as **deltas** with a full snapshot every 20 changes, so a long
run with large internal tables stays affordable in memory.

---

## Flow

`Flow` opens the program as a tree in the panel left of the source. The hits of the search use the same
panel, so the two take turns.

The first list selects the view: `FLOW` is the tree, `Derivation` and `Formula` are
[about one value](#where-a-value-comes-from). For the tree, the next list selects what it shows:

| Mode | Shows |
|---|---|
| `Classes` | The classes and programs that take part, nested by who calls whom |
| `Methods` | Every routine — method, form, function module — in the same nesting |
| `Logic` | The routines plus their control structure: `IF/ELSEIF/ELSE`, `CASE/WHEN`, `LOOP/DO/WHILE`, `TRY/CATCH` |
| `All` | All statements |

Next to it is where the tree comes from:

- `Static` reads the source, so the whole program is in the tree before the first step — branches that
  have not run yet included. `Depth: calls` limits how many call levels down it follows. Where an
  interface call has several implementing classes, choose the class right in the tree.
- `History` reads the recording, so the tree is what actually ran, in the order it ran. The choice
  appears once something has been recorded.

Click a node to go to it: to the recorded step if the tree comes from the recording, to the line in the
source otherwise. Nodes with children can be folded.

### Where a value comes from

Double-click a variable in the trees, then choose it in the list in the Flow panel:

| View | Shows |
|---|---|
| `FLOW` | The tree, with the statements that contribute to the value highlighted. `BSE` leaves only those |
| `Derivation` | The assignments the value was built from, step by step |
| `Formula` | The same derivation written as one expression |
| `Log` | `History` only: every decision the analysis made — useful when a derivation looks wrong |

In `Static` the answer is read off the source: the statement that last assigns the variable, what that
statement reads, and so on through parameters into the routines it calls. In `History` it comes from the
recorded changes, so it shows the values and only the path the run really took. Where the analysis
cannot follow a variable, it says so.

### SELECT replay

When the derivation reaches a `SELECT`, Smart Debugger puts the recorded values into the `WHERE`
condition, reads the database again and shows the first five rows under the statement. `[rows]`, offered
in the `Static` derivation, opens the result in a window of its own: up to 500 rows, with the conditions
in the Select-Options panel. Change them, and the read runs again.

It is a read of the database as it is now, so the rows can differ from those your program received.
Nothing is written. A condition whose value is not in the recording is left out and named, and a read
that cannot be repeated is reported with the reason.

---

## Debug History (Mermaid)

`Debug History` needs [abapMermaid](https://github.com/WegnerDan/abapMermaid); without it the button is
not shown. It opens the recorded run as a **call graph** and replays it:

| Control | Meaning |
|---|---|
| Slider, `Run`, `Stop` | Play the run on the graph or go to a step. The number at a node counts its recorded steps so far |
| `From`, `To` | Limit the graph to a range of steps |
| `Stack ≤` | Hide everything deeper than this stack level |
| `Zoom`, `Fit`, and the direction icons | Size and orientation of the graph |
| `Steps` | The recorded steps as a table |
| `History` | The recorded variable changes as a table |
| `Coverage` | Highlight the executed lines of the routine you have opened |

<img width="1855" height="851" alt="Mermaid calls diagram" src="https://github.com/user-attachments/assets/e2e3b4a7-988f-4e66-8068-65383f63aed4" />

**Click a routine** to open it: its branches, loops and `TRY` blocks in their real nesting. `Depth` sets
how many nesting levels are drawn, `Logic only` groups the plain statements into "operations" nodes,
`Code` shows the source instead of the diagram, and `Back` returns to the call graph. With `Coverage` on, both the diagram and
the code mark what was executed.

---

## Exporting the context

`Export` writes the recording to a Markdown file, `To buffer` puts the same text on the clipboard. Use it
to read a run outside the debugger, to attach it to a ticket, or to hand it to an external LLM.

It contains:

- a short note on how to read the recording, written for an LLM, with the settings that limited it and
  the reason it stopped;
- the current step and stack;
- the source of every include the viewer has loaded, with real line numbers;
- the **trace**: every step, with the values recorded at it under it. The call number tells two runs of
  the same routine apart;
- the variables as they stand, and the ones you selected;
- the task, at the very end. Replace the text after `Problem:` with what is wrong and what you expected.

The list of steps is complete. Of the `SY` fields only those that decide a branch or carry a message are
included. A table is written as its number of rows and the rows that changed, up to 12 cells of up
to 40 characters. Other values are cut at 200 characters. Every cut is marked in the text.

The text contains source code and business data. Check it before you send it anywhere.

### Local trace backup

In the interactive script, select **Backup** before a long run. Choose a new local filename prefix in a protected folder. The files contain source code and variable values. Backup starts with the existing history, then writes up to 1,000 new steps per JSON part and saves the remainder at a Continue stop. Click **Backup** again to flush and turn it off. A session timeout can still lose the unfinished part. Normal Save and Copy still export the whole recording.

In Smart Debugger, select **Restore** next to **Backup**. Select one complete ACE JSON or all finished parts of one recording starting at step 1. The read-only SAP GUI window shows the recorded source line and changes at each step. Use the slider, step number or Find next to navigate. The active recording stays separate.

To merge parts outside SAP, open [restore-ace.html](restore-ace.html) locally, select all completed parts from step 1 for one prefix and save the merged ACE JSON. The page works offline. This restores the recording for replay, not the SAP session.

### What the JSON holds

**Copy JSON**, **Save ACE JSON** and the parts of **Backup** can be read without access to the system:

| Field | Content |
|---|---|
| `STEPS`, `CHANGES` | The recorded positions, and the values as they were before each line ran |
| `SOURCES` | Every method, form, function module, module and event with a recorded step, whole and with line numbers: full statements and the branches that did not run. It is the code active now in the system you debug from; code missing there, for example of a remote system, is named without lines |
| `DEFINITIONS` | The `METHODS` statement of every recorded method with its parameters, for interface methods from the interface. For a redefined method also the statements of its superclasses, up to the one with the parameters |
| `STOP` | Why the recording stopped, the calls not finished at the last recorded step (`OPEN`), and whether the first recorded call ended (`ROOT_COMPLETED`: `yes`, `no`, or `unknown` after the end of the program) |
| `LOG` | The ways into and out of called RFC sessions, and the stops |
| `GUIDE` | How an assistant should read all this |

A part of **Backup** has the sources of its own steps; the last part has the reason and the log. The
sources make the file larger. Mind that it contains the code itself when you pass it on.

### Recording plan

Find a cause with several small recordings instead of one large one. Nothing but the clipboard is needed.

1. Stop at the block to analyse, start the script and press **Continue**. With `Stack depth` 0 only this
   block is recorded; its calls run in one go. When the block ends, press **Copy TXT**, **Copy JSON** or
   **To buffer** and give the text to the assistant. The text explains the plan to it.
2. The assistant names the cause, or answers with a plan for the next recording. Copy the plan.
3. Start the scenario again, stop at the same block, start the script, press **Plan**, then **Continue**.

```text
smd-plan/1
depth 0
steps 3000
skip ZCL_ORDER=====================CM003 120 | lo_log->write( ls_item ).
deep ZCL_ORDER=====================CM003 450 1 | ls_price = lo_calc->get( ls_item ).
```

| Line | Meaning |
|---|---|
| `depth` | Sets `Stack depth`; `all` for no limit |
| `steps` | Sets `Stop after steps` |
| `skip` | The calls of this line run in one go, whatever the depth |
| `deep` | The calls of this line are recorded, so many levels down (1 when left out) |

An address is the include and line of the call, as a recorded step has them, not the called method: one
method can be skipped at one place and recorded at another. The text after `|` is compared with the active
source, and a plan for changed code is refused. Nothing under a skipped call is recorded. An address in a
loop holds for every pass. With `Only Z code` on, a `deep` call of standard code is still left at once.
The plan lasts until the script ends; **Plan** without one in the clipboard offers to drop it.

The scenario must run into the same state again. Check this when the program has changed the database.

---

### Search along a path

Find the cause of a wrong value without an assistant. It needs a run with the right result to
compare with, and the path of the value: the statements that can influence it, as VERTEX works it out.

1. In VERTEX Smart Debugger choose the value in **Variables**, click *Analyze flow path* on a breakpoint in the block that
   calculates it, and press **Copy path for Smart Debugger**.
2. Start the program with the case that comes out **right**. Stop in the block that calculates the value, start the
   script, press **Path: right run** and **Keep**. The path and the values along it are kept in `smd_path.txt` in the
   temporary folder of SAP GUI, until the next right run; the clipboard is free again.
3. Start the program with the **wrong** case, stop in the same block, start the script, press **Path: find cause** and
   **Start**. **Record again** replaces the right run that is kept.

The search steps over every call of the path first and compares. Where a value comes out different it puts the variables
back, jumps back to the statement and goes into its call. It stops behind the statement that makes the difference and
explains in a window how it came there: what was compared, what differed and what follows from it. The explanation is put
together by rules from what the search saw, not by a model; `#12` in it is step 12 of the recording. Then choose:

- **The cause** — the search is over, the program stands there.
- **Expected** — the difference is as it should be, such as another order number. The search goes on and does not stop
  at it again: not at the same component, and not at the same pair of values under another name.

Before it starts, the search asks: it changes variables and runs calls a second time, so what a call writes to the
database or sends is done twice. It needs the authorizations to change values and to jump in the debugger.

| Limit | |
|---|---|
| The right case | Should be close to the wrong one. With a quite different document most values differ rightly |
| Put back | Locals, the globals the path names and the attributes of objects of own classes, one level deep. Not: references, objects behind objects, objects of standard classes, static data, the database. What could not be put back is listed |
| `Table rows` | A table over the limit is not kept and not compared |
| `Stop after steps` | Ends the walk; the right run is then not kept |
| Changed code | The text of each line is compared. A path made for other code is refused |

Every stop of the search is recorded with its values, as an ordinary step: go through it with the history, **Search** or
**Debug History**, export it with **Export**. Where the search goes back, the statement is in the recording twice, and the
values that were put back show as changes. With **REC OFF** nothing is recorded.

**`Z_SMART_DEBUGGER_DIAG`** makes the same search by commands, with the path in a local file and without questions:

| Command | |
|---|---|
| `PATH_RECORD <file>` | In the right run: walks the path in the file and writes the values back to it |
| `PATH_SEARCH <file>` | In the wrong run: stops at the first difference. It changes variables and runs calls a second time without asking first |
| `PATH_NEXT` | The difference is as it should be: goes on to the next one. Only directly behind a difference |

The state file has the result in `PATH` (`END`, `STEPS`, `JUMPS`, `STOPS`, `LOG`). A walk ends after 10,000 steps. `table_rows`
of the active profile limits the tables. `REASONING` is the explanation, each sentence with its step, and the trace has the
stops with their values. The **SAP GUI DIAG** server of VERTEX sends these commands with its tool `smd_path`.

**`Z_SMART_DEBUGGER_MCP`** has the same three as buttons, for the SAP GUI MCP server and its tool `smd_path`. The path stands
in the request field, as a local file name or as its lines in a JSON array; with the lines, the right run comes back in
`PATH-TEXT` and no file is used.

---

## AI assistants over MCP

### Clipboard mode without SAP GUI Scripting or an MCP server

Run `Z_SMART_DEBUGGER_MCP` in the ABAP Debugger and set an unconditional
line breakpoint. Choose **F8 Prompt** on the script toolbar. Keep the session
open while the script steps through the program, including standard code.
At the next matching breakpoint or program end it replaces the clipboard
with a prompt containing numbered include sources, steps, initial values,
variable changes and table history. Paste it with **Ctrl+V** and add the
expected behavior. **Copy** retries without stepping, even after program end.

Each **F8 Prompt** adds a segment to the current script's prompt. Restart
the script for a fresh recording. Regular F8 and MCP commands do not add
segments. There is no configured step or packet limit in this mode.
Use nearby breakpoints for large loops or tables. Session memory, runtime,
clipboard permissions and chat context still apply. Review sensitive code
and data before sharing. Only values readable by the recorder are included.

### Connected mode

Smart Debugger does not call any LLM itself. Instead, an assistant that supports
[MCP](https://modelcontextprotocol.io) — Claude Code, Codex, the VERTEX chat — operates the debugger
from outside, in your own SAP GUI session:

```
AI assistant  ──MCP──  SAP-GUI-MCP  ──SAP GUI Scripting──  Z_SMART_DEBUGGER_MCP in the ABAP Debugger
```

- **[`Z_SMART_DEBUGGER_MCP`](src/z_smart_debugger_mcp.prog.abap)**, in this repository, is a second
  debugger script with a small panel instead of the big window. It uses the same recorder and returns
  the stack, the source around the line, the variables and the recorded changes as JSON.
- **[SAP-GUI-MCP](https://github.com/ysichov/SAP-GUI-MCP)** is the MCP server: a Windows program that
  starts the script, presses its buttons and reads the result.

### Recording across MCP commands

**Save JSON** and **Save TXT** include accumulated command segments in the current session.
Each movement starts a fresh working block. Refresh and Page preserve it.
Enable **Backup** before tracing to keep the current block and subsequent recorded steps
on disk. MCP writes ACE parts every 1000 recorded positions and at command boundaries.
File numbering continues across commands and includes the initial position of each trace.
Earlier segments remain available through Save JSON and Save TXT.
**Restore** opens ACE files read-only. Select all consecutive parts starting at 1.
The MCP Save JSON segment array uses a separate format.

For synchronous RFC calls, MCP tries to set a temporary breakpoint after the call
and steps through the RFC return frame. If it cannot secure a return position,
it steps over the call.

### Recording profile

A profile tells the recorder what to keep for the rest of the session, so a run spends no time and no
context on code outside the part being examined. It is a JSON file; VERTEX Smart Debugger builds one from a
recorded run or from its static analysis and saves it (**DIAG recording** → **Save…**). Every script loads
the same file:

- `Z_SMART_DEBUGGER`: press **Profile** and choose the file. Without a file, **Profile** offers to drop
  the active profile.
- `Z_SMART_DEBUGGER_MCP`: put the file name, or the JSON itself, in the panel's request field and press
  **Profile**; an empty request switches it off.
- `Z_SMART_DEBUGGER_DIAG`: send `PROFILE <local file>`; `PROFILE OFF` switches it off.

Names are in lower case:

```json
{
  "record": ["ZCL_FREIGHT*", "ZFG_CALC"],
  "skip": ["ZCL_LOGGER"],
  "depth": 3,
  "skip_rfc": true,
  "table_rows": 10,
  "variables": [{ "routine": "CALCULATE_BASE", "name": "LS_RESULT" }]
}
```

- `record` — the objects whose code is recorded: class, local class, program, include, function group,
  function module or a routine (`CLASS=>METHOD`, `PROGRAM=>FORM`), as `CP` patterns. None means all.
- `skip` — objects never recorded. Like `record`, it also takes a routine as `CLASS=>METHOD` (a local
  class by its own name), `PROGRAM=>FORM` or `GROUP=>FORM`, and a local class by its name.
- `skip_events` — event blocks passed without recording, together with everything they call, also when
  the recording starts in one. Each entry is the place of the block's code: `include`, `line_from`,
  `line_to`, and `name`, which is only shown. The last statement of the block is still recorded: the
  recording stops there because the next step may end the program. The lines are those of the source the
  profile was made from, so make it again after changing the program.
- `depth` — how many levels below the starting one are recorded; 0 means all.
- `skip_rfc` — calls with `DESTINATION` are stepped over (F6).
- `table_rows` — internal tables with more rows are not read; the snapshot gives such a table its row
  count and an issue, and the history keeps what was recorded of it. A table inside a table row is read
  with its row. `0` reads no tables; leaving it out reads every table. In `Z_SMART_DEBUGGER` it sets
  **Table rows** in Settings.
- `form_globals` — `true` reads the global variables in `FORM` routines too, so a change is attributed to
  the line of the `FORM` that made it. Every call of a `FORM` then records its globals anew, which makes
  the recording larger and slower: combine it with `table_rows`, or name the globals in `variables`
  instead.
- `variables` — the only values read, each where its `program` and `routine` (method, form,
  function module, event; patterns, empty is any) match. None means every local and global, as
  without a profile.

`Z_SMART_DEBUGGER` reads every value and has its own handling of RFC calls: it refuses a profile with
`variables`, `skip_rfc`, `skip_events` or `form_globals`, and keeps the one it had.

Code the profile leaves out is not stepped through: the step that enters it steps out again (F7). In the
agent scripts a breakpoint of yours there still stops; `Z_SMART_DEBUGGER` steps out as **Only Z code**
does. The starting level and the code above it are always
recorded. Every snapshot says which profile is in force (`PROFILE`) and what it left out (`SKIPPED`:
the routine, why, and how often).

### Step timings in the MCP panel

Click **Stat** next to **MCP | Refresh** after F5, F6, F7, F8 Trace, F8 Prompt or Rec steps.
The report shows the most recent command without moving the debugger. Step numbers
match the export. The initial snapshot (step 0) is excluded. **Vars** includes
reading and recording variables. **Rec steps** skips variables. The MCP report
shows the first source line and leaves the structure phase columns blank.
Flow, Run to and Continue do not record per-step timings.

### Set up

1. Get the script into the SAP system, in one of two ways:
   - with [abapGit](#option-b--abapgit): it comes with the repository and uses the installed `ZCL_SMD_*`
     classes;
   - without installing the classes: paste
     [`src/z_smd_mcp_standalone.prog.abap`](src/z_smd_mcp_standalone.prog.abap) into the debugger
     `Script` tab and press **Save script**. Save it in the database under the name
     `Z_SMART_DEBUGGER_MCP`: that is the name SAP-GUI-MCP loads. For another name, set
     `vertex.chat.sapGuiMcpScript` in VERTEX, or the environment variable `SMD_MCP_SCRIPT` in the
     configuration of another MCP client.
2. Enable SAP GUI Scripting on the SAP system and in SAP GUI.
3. Download [`sap-gui-mcp.exe`](https://github.com/ysichov/SAP-GUI-MCP/releases/latest/download/sap-gui-mcp.exe) from
   [SAP-GUI-MCP](https://github.com/ysichov/SAP-GUI-MCP) (64-bit Windows, .NET Framework 4.8).
4. Register the server in your MCP client:

   ```json
   {"mcpServers":{"sap-gui":{"command":"C:\\path\\to\\sap-gui-mcp.exe"}}}
   ```

   In the VERTEX chat for VS Code, set `vertex.chat.sapGuiMcpPath` to the path of the program and choose
   **MCP GUI** in the SAP tools list.

### Use

Stop your program in the ABAP Debugger and ask the assistant about it. Or let it run a report itself.

| Tools | What they do |
|---|---|
| `smd_discover`, `smd_start` | Find the open debugger and start the script in it |
| `smd_state` | Read the current stop |
| `smd_step` | Step: into, over, out, trace to the next break-point, run to a line, or continue without recording |
| `sap_run_report` | Start a report, fill in its selection screen, run it and record it |
| `smd_history`, `smd_source` | Read a recorded run: the values at each stop and the source |
| `sap_sessions`, `sap_transaction`, `sap_screen`, `sap_fill`, `sap_press`, `sap_grid`, `sap_open_row` | Operate any SAP GUI screen |

The [SAP-GUI-MCP documentation](https://github.com/ysichov/SAP-GUI-MCP#readme) describes the arguments.

### Good to know

- **The program really runs**, including its database changes.
- The assistant sees the source code and the values of the variables. SAP-GUI-MCP also keeps the
  recordings as files under `%LOCALAPPDATA%\SAP-GUI-MCP`; delete them when you no longer need them.
- One trace command records up to 1,000 stops and pauses earlier when the values it adds get large (the
  values at its start do not count). The assistant continues with the next command. A table row is
  written as `{"FIELD":"value"}`, an elementary line as its value.
- Standard SAP code called by yours is stepped out of, not traced.
- Break-points are compared by line; conditions of conditional break-points are not evaluated.
- Local variables are recorded everywhere, global ones only in event blocks such as
  `START-OF-SELECTION`; `form_globals` in the [profile](#recording-profile) adds the `FORM` routines.
  Structures and tables are read down to their fields; object references are not.

---

## Performance tips

Recording everything on every step costs time. When a run feels slow:

1. Keep **`Only Z code`** on — with it off, standard SAP code is recorded as well and multiplies the volume.
2. Keep **`Beta engine`** off, and switch it on only when you suspect a change was missed.
3. Keep **`Include standard object instances`** off.
4. Switch **`Variables history`** off when you only need the call flow, not the values.
5. Use **`Visualization`** deliberately: it is useful to *watch* the execution, but it costs a frontend
   round trip per step.

---

## Repositories

| Repository | What it is |
|---|---|
| [ysichov/Smart-Debugger](https://github.com/ysichov/Smart-Debugger) | This one: the debugger window and the MCP script, in ABAP |
| [ysichov/SAP-GUI-MCP](https://github.com/ysichov/SAP-GUI-MCP) | The MCP server that connects AI assistants to the MCP script and to SAP GUI |
| [ysichov/VERTEX](https://github.com/ysichov/VERTEX) | ABAP tools for VS Code and Eclipse ADT, VERTEX Smart Debugger among them |
| [WegnerDan/abapMermaid](https://github.com/WegnerDan/abapMermaid) | Mermaid diagrams in SAP GUI, for `Debug History` |

---

## Repository layout

```
src/
  z_smart_debugger.prog.abap             thin debugger script (entry point)
  z_smart_debugger_standalone.prog.abap  single-file variant (see Installation)
  z_smart_debugger_mcp.prog.abap         debugger script for AI assistants
  z_smd_mcp_standalone.prog.abap         single-file variant of it
  zcl_smd_debugger_base.clas.abap        step engine, history, watchpoints
  zcl_smd_rfc_stack.clas.abap            stack levels across an RFC
  zcl_smd_window.clas.abap               main window, toolbar, source viewer, export
  zcl_smd_settings.clas.abap             settings window
  zcl_smd_rtti_tree.clas.abap            variable trees (RTTI based)
  zcl_smd_hist_search.clas.abap          history search and watchpoint criteria
  zcl_smd_table_viewer.clas.abap         table popups + select-options
  zcl_smd_sel_opt.clas.abap              select-options control
  zcl_smd_source_parser.clas.abap        statement/keyword scanner
  zcl_smd_flow_view.clas.abap            flow panel left of the source
  zcl_smd_flow_model.clas.abap           flow trees: call graph and control structure
  zcl_smd_value_origin.clas.abap         where a value comes from, read off the source
  zcl_smd_rec_formula.clas.abap          where a value comes from, read off the recording
  zcl_smd_sql.clas.abap                  SELECT replay
  zcl_smd_sql_viewer.clas.abap           SELECT replay window
  zcl_smd_mermaid.clas.abap              Debug History window
  zcl_smd_code_scheme.clas.abap          control-structure diagram of a routine
  zcl_smd_*.clas.abap                    text viewer, popups, RTTI, helpers
docs/                                    code review and analysis documents
tests/                                   local tests without a SAP system
```

## For developers

- [`DEVELOPMENT.md`](DEVELOPMENT.md) — architecture invariants, coding conventions, common patterns
- [`STANDALONE.md`](STANDALONE.md) — how the single-file variant is generated
- [`docs/CODE_REVIEW_2026-07-15.md`](docs/CODE_REVIEW_2026-07-15.md) — full audit with verification scenarios

All fixes and features go into the `ZCL_SMD_*` classes.

## Links and credits

Written by **Yurii Sychov** — [blog](https://ysychov.wordpress.com/blog/) ·
[LinkedIn](https://www.linkedin.com/in/ysychov/) · ysichov@gmail.com

- RU description: <https://ysychov.wordpress.com/2020/07/27/abap-simple-debugger-data-explorer/>
- [Wiki](https://github.com/ysichov/Smart-Debugger/wiki). The project was formerly called SDDE

External resources and inspiration:

- [abapMermaid](https://github.com/WegnerDan/abapMermaid) by WegnerDan
- [Data object visualizer](https://gist.github.com/AtomKrieg/7f4ec2e2f49b82def162e85904b7e25b) by AtomKrieg
- [ABAP-Object-Visualizer](https://github.com/larshp/ABAP-Object-Visualizer) by larshp
- [Simple Data Explorer](https://github.com/ysichov/Simple-Data-Explorer)
- <https://habr.com/ru/articles/504908/>

Example used in the screenshots — iterator pattern:
<http://zevolving.com/2012/01/iterator-design-pattern-to-access-linked-list/>

<img width="1743" height="881" alt="Iterators example" src="https://github.com/user-attachments/assets/02a0666b-25bd-4904-ad2b-b648d0f08daf" />

## License

[MIT](LICENSE)
