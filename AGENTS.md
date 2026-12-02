# Agent instructions

## Generated standalone program

`src/z_smart_debugger_standalone.prog.abap` is a large generated artifact. Do not open, read, search, summarize, or diff its contents during unrelated tasks; avoid spending context on it. Make implementation changes in the source classes and interfaces (`src/zcl_smd_*.clas.abap` and `src/zif_smd_*.intf.abap`) or the generator scripts instead.

Inspect or modify the generated file only when the user explicitly asks about the standalone output, its generation, or a problem that cannot be diagnosed from its source inputs. When a change to source inputs affects the standalone build, regenerate the artifact only if the task calls for it.
