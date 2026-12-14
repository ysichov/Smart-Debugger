# Agent instructions

## Generated standalone program

`src/z_smart_debugger_standalone.prog.abap` is a large generated artifact. Do not open, read, search, summarize, or diff its contents during unrelated tasks; avoid spending context on it. Make implementation changes in the source classes and interfaces (`src/zcl_smd_*.clas.abap` and `src/zif_smd_*.intf.abap`) or the generator scripts instead.

Inspect or modify the generated file only when the user explicitly asks about the standalone output, its generation, or a problem that cannot be diagnosed from its source inputs. When a change to source inputs affects the standalone build, regenerate the artifact only if the task calls for it.

## ABAP 7.40 compatibility

Use only ABAP 7.40-compatible syntax and standard classes/methods (e.g., avoid 7.50+ features such as `int8` / `typekind_int8`, `cl_system_uuid=>create_uuid_c36_static`, `NEW`/`VALUE` enhancements or expressions introduced after 7.40).
