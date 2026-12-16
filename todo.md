# TODO

- [ ] Remove the built-in AI Run integration with ABAP-AI-Code completely. Remove its agent, prompts, tool bindings, configuration, dependencies, AI Run and AI Log controls and related handlers. Remove setup and usage instructions, examples and references throughout the documentation. Check generation templates and tests for dependencies. Verify that manual replay, history navigation and search, file and clipboard export for external LLMs and MCP debugger scripting all work independently.

- [ ] Iterative root-cause search with minimal context: record shallow first, then go deeper only where the evidence points. Built without SAP GUI Scripting: `Stack depth`, the plan from the clipboard with `skip` and `deep` addresses, the rules for the assistant in every export. See "Recording plan" in README. Left:
  - Try it in SAP on real code.
  - **With SAP GUI Scripting / MCP** the agent does the loop by itself: restarts the scenario, stops at the suspected call and records only that part. The MCP script has its own stepping (`ADVANCE`) and does not know the depth or the plan yet; SAP-GUI-MCP has to pass them.
  - **Watchpoints and temporary break-points**: run without recording to the address, or until a variable gets the suspicious value, and start recording only there. This may settle the loop case, where an address holds for every pass.
  - Several calls in one statement: `deep` enters them one after another, `skip` skips them all.
  - A repeat run must reach the same state: changed database data, COMMIT, random values and time can give another result.
