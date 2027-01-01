CLASS zcl_smd_debugger_base DEFINITION PUBLIC ABSTRACT INHERITING FROM cl_tpda_script_class_super CREATE PUBLIC.

  PUBLIC SECTION.
    TYPES: BEGIN OF t_obj,
             name TYPE string,
             obj  TYPE string,
           END OF t_obj,

           BEGIN OF t_sel_var,
             name   TYPE string,
             is_sel TYPE xfeld,
             refval TYPE REF TO data,
           END OF t_sel_var,

           "one search hit in the variables history: the step at which the
           "value of a variable / structure field / table cell was written
           BEGIN OF t_hist_hit,
             step      TYPE i,
             line      TYPE tpda_sc_line,
             program   TYPE tpda_program,
             include   TYPE tpda_include,
             event     TYPE string,
             variable  TYPE string,
             field     TYPE string,
             old_value TYPE string,
             value     TYPE string,
           END OF t_hist_hit,
           tt_hist_hits TYPE STANDARD TABLE OF t_hist_hit WITH EMPTY KEY,

           "criteria of the history search; when they are armed the search
           "doubles as a conditional watchpoint for the live run
           "one line of the criteria grid. Several lines for one variable are
           "combined the way select-options are: the I lines are OR-ed, an E
           "line that matches vetoes the hit. BT/NB use value..high.
           BEGIN OF t_hist_crit,
             sign     TYPE c LENGTH 1, "I include (default) / E exclude
             variable TYPE string,
             field    TYPE string,
             op       TYPE string,
             value    TYPE string,
             high     TYPE string,
           END OF t_hist_crit,
           tt_hist_crit TYPE STANDARD TABLE OF t_hist_crit WITH EMPTY KEY,

           BEGIN OF t_hist_leaf,
             path   TYPE string, "e.g. NETWR, [5]-NETWR, ITEMS[2]-QTY, [3]
             value  TYPE string,
             num    TYPE decfloat34,
             is_num TYPE xfeld,
           END OF t_hist_leaf,
           tt_hist_leaves TYPE STANDARD TABLE OF t_hist_leaf WITH EMPTY KEY,
           BEGIN OF t_origin,
             program TYPE progname,
             custom TYPE xfeld,
           END OF t_origin.

    DATA mt_origins TYPE HASHED TABLE OF t_origin WITH UNIQUE KEY program.

    TYPES: BEGIN OF t_activation,
             level TYPE i,
             act   TYPE i,
           END OF t_activation.

    "a break-point this script set to await a return to the frame of LEVEL
    TYPES: BEGIN OF ty_own_bp,
             id      TYPE i,
             include TYPE programm,
             line    TYPE i,
             level   TYPE i,
           END OF ty_own_bp.

    DATA: mt_obj            TYPE TABLE OF t_obj,
          mt_compo          TYPE TABLE OF scompo,
          mt_locals         TYPE tpda_scr_locals_it,
          mt_globals        TYPE tpda_scr_globals_it,
          mt_ret_exp        TYPE tpda_scr_locals_it,
          m_hide            TYPE x,
          m_counter         TYPE i,
          mt_steps          TYPE  TABLE OF zcl_smd_appl=>t_step_counter, "source code steps
          mt_var_step       TYPE  TABLE OF zcl_smd_appl=>var_table_h,
          m_step            TYPE i,
          m_is_find         TYPE xfeld,
          m_stop_stack      TYPE i,
          m_debug           TYPE x,
          m_refresh         TYPE xfeld, "to refactor
          m_update          TYPE xfeld,
          mv_snapshot_ready TYPE abap_bool,
          mv_unrecorded     TYPE abap_bool,
          is_step           TYPE xfeld,
          "the debuggee has ended while the debugger session and this window
          "stay: no further debugger call may be made, it would close both
          mv_ended          TYPE abap_bool,
          "includes whose event blocks got a break-point on their last statement,
          "and those statements: the step after one may end the program
          mt_event_armed    TYPE SORTED TABLE OF program WITH UNIQUE KEY table_line,
          mt_event_ends     TYPE SORTED TABLE OF tpda_scr_bp_srcline WITH UNIQUE KEY inclname line,
          "break-points set in the caller of the recorded block: the recording
          "stops there even when a call runs in one go
          mt_guard_bps      TYPE STANDARD TABLE OF i WITH EMPTY KEY,
          mt_own_bps        TYPE SORTED TABLE OF ty_own_bp WITH UNIQUE KEY id, "with the level each one awaits
          ms_stack_prev     TYPE   zcl_smd_appl=>t_stack,
          ms_stack          TYPE   zcl_smd_appl=>t_stack,
          "activation of the current frame, and the activation each stack level
          "is running - see NOTE_ACTIVATION
          m_activation      TYPE i,
          m_act_now         TYPE i,
          mt_activation     TYPE SORTED TABLE OF t_activation WITH UNIQUE KEY level,
          is_history        TYPE xfeld,
          m_hist_step       TYPE i,
          mt_vars_hist_view TYPE HASHED TABLE OF zcl_smd_appl=>var_table
                            WITH UNIQUE KEY name program stack activation eventtype eventname,
          mt_vars_hist      TYPE STANDARD TABLE OF zcl_smd_appl=>var_table,
          "hits the armed search produced during the live run - the search
          "strip picks them up at every stop and empties the table
          mt_live_hits      TYPE tt_hist_hits,
          "variables that caused the current stop - painted in the tree
          mt_stop_cause     TYPE string_table,
          "class attributes already read for this block; the CLASS-DATA
          "toggle clears it so they are read again
          mv_class_read     TYPE xfeld,
          mt_state          TYPE zcl_smd_appl=>variables,
          mv_recurse        TYPE i,
          mt_classes_types  TYPE TABLE OF zcl_smd_appl=>t_classes_types,
          mt_active_objects TYPE string_table,
          mt_expanded_objects TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line,
          mo_window         TYPE REF TO zcl_smd_window,
          mv_f7_stop        TYPE xfeld,
          m_f6_level        TYPE i,
          mo_plan           TYPE REF TO zcl_smd_record_plan, "places to skip or to record deeper
          mo_rfc_stack      TYPE REF TO zcl_smd_rfc_stack, "stack levels across a called session
          mt_rfc_log        TYPE string_table, "how the steps went through called sessions, for Copy TXT
          mv_last_command   TYPE string,
          mt_returns        TYPE zcl_smd_rfc_stack=>tt_guards,
          mv_return_hit     TYPE abap_bool,
          mv_rfc_bridge     TYPE abap_bool,
          mv_bridge_repeats TYPE i,
          m_depth_base      TYPE i,        "stack level the recorded depth is counted from, 0 - not known yet
          m_stop_base       TYPE i,        "the running command is over once the stack is above this level
          m_run_base        TYPE i,        "level the recording started at, kept while it is interrupted deeper
          mv_depth_keep     TYPE abap_bool, "Continue was cut short - the next one counts from the same level
          m_target_stack    TYPE i,
          mo_tree_imp       TYPE REF TO zcl_smd_rtti_tree,
          mo_tree_local     TYPE REF TO zcl_smd_rtti_tree,
          mo_tree_exp       TYPE REF TO zcl_smd_rtti_tree,
          mt_selected_var   TYPE TABLE OF t_sel_var,
          mv_stack_changed  TYPE xfeld,
          m_variable        TYPE REF TO data,
          m_quick           TYPE tpda_scr_quick_info,
          mo_live_graph        TYPE REF TO zcl_smd_mermaid, "live calls-flow graph popup
          mv_suppress_stack    TYPE xfeld, "skip the bottom stack ALV refresh during a multi-step run
          mv_vis_include       TYPE program, "include currently loaded in the code viewer during a visualization run
          mv_quiet_recording   TYPE abap_bool,
          mv_live_running      TYPE xfeld, "live_run auto-trace in progress - keep the main window untouched, only the graph updates
          m_action_start_step  TYPE i, "m_step captured when an F6/F8 command starts
          m_action_start_stack TYPE i, "stack level captured when an F6/F8 command starts
          mr_statements     TYPE RANGE OF string.

    "! The set of variables picked in the variables tree changed - one
    "! was added, taken away, or all of them were dropped. Raised by
    "! whoever changed MT_SELECTED_VAR, so a panel that follows the
    "! picks redraws without the two of them knowing about each other.
    EVENTS selection_changed.

    METHODS:
      "! Announces that MT_SELECTED_VAR changed.
      notify_selection,
      run_script,
      run_script_hist IMPORTING i_step  TYPE i OPTIONAL
                      EXPORTING es_stop TYPE xfeld
                      ,
      show_variables CHANGING it_var TYPE zcl_smd_appl=>variables RETURNING VALUE(stop) TYPE xfeld,
      set_selected_vars,
      save_hist IMPORTING
                  i_name              TYPE clike
                  i_fullname          TYPE string
                  i_type              TYPE string
                  i_cl_leaf           TYPE int4
                  i_parent_calculated TYPE string
                  ir_up               TYPE any OPTIONAL
                  i_instance          TYPE string OPTIONAL,

      "! I_INCLUDE: the include of the frame, so customer code in an include
      "! of a standard program (MV45AFZZ, ZX...) counts as custom too.
      is_z_or_custom_code IMPORTING i_program        TYPE clike
                                    i_include        TYPE clike OPTIONAL
                          RETURNING VALUE(rv_custom) TYPE abap_bool,
      "! READ_INCLUDE as the input of a scan.
      ci_include IMPORTING i_include         TYPE program
                 RETURNING VALUE(ro_include) TYPE REF TO cl_ci_source_include,
      f5 RETURNING VALUE(stop) TYPE xfeld,
      f6 RETURNING VALUE(stop) TYPE xfeld,
      f7 RETURNING VALUE(stop) TYPE xfeld,
      f8 RETURNING VALUE(stop) TYPE xfeld,
      make_step,
      "! The plan of the recording - always there, active once one was read.
      plan RETURNING VALUE(ro_plan) TYPE REF TO zcl_smd_record_plan,
      current_level RETURNING VALUE(rv_level) TYPE i,
      "! Gives the stack of a stop levels that go on across an RFC.
      join_stack IMPORTING i_call TYPE string OPTIONAL CHANGING ct_stack TYPE zcl_smd_appl=>tt_stack,
      "! Names the step last recorded when its line is a call with DESTINATION.
      remote_call RETURNING VALUE(rv_call) TYPE string,
      stop_before_rfc RETURNING VALUE(rv_stop) TYPE abap_bool,
      at_submit RETURNING VALUE(rv_submit) TYPE abap_bool,
      "! The end of a called session lets its caller run on: stepping goes on
      "! there only if a break-point stops it. These are removed on return.
      arm_return IMPORTING caller TYPE zcl_smd_appl=>t_stack
                           call_id TYPE i
                           statements TYPE zcl_smd_rfc_stack=>tt_statements
                 RETURNING VALUE(rv_safe) TYPE abap_bool,
      catch_return RETURNING VALUE(rv_safe) TYPE abap_bool,
      release_return IMPORTING i_last_only TYPE abap_bool DEFAULT abap_false,
      "! One debugger command. Sets IS_STEP when the debuggee advanced, and
      "! MV_ENDED instead when it ended with this command.
      debug_command IMPORTING i_command TYPE i,
      "! A walk along a path (ZCL_SMD_PATH_SEARCH) has moved: records the stop
      "! with its values, as a step of the recording. All values are read: they
      "! are the evidence, and a walk can have put some of them back.
      "! Returns the number of the step for the reader, 0 when not recorded.
      path_step RETURNING VALUE(rv_step) TYPE i,
      "! The debuggee ended: show the last recorded step and keep the window.
      program_ended,
      "! Leaves a block nobody wants to record. The bottom of a called session
      "! is stepped through: there is nothing to return to from it, and a step
      "! out would run the whole called function unrecorded.
      leave_block,
      cross_rfc_bridge,
      step_into,
      "! Distinguish functional calls from grouping and pure built-ins.
      "! A break-point on the last statement of every event block of the
      "! programs on the stack: a step past it may end the program, and a
      "! recording must stop before that step.
      arm_event_ends,
      "! Break-points after the call in the caller of the block a recording
      "! starts in, so that the recording never runs on above that block.
      arm_caller_guard,
      release_caller_guard,
      "! The block the recording started in is over: below M_DEPTH_BASE.
      left_base RETURNING VALUE(rv_left) TYPE abap_bool,
      may_call IMPORTING io_scan        TYPE REF TO cl_ci_scan
                         i_from         TYPE i
                         i_to           TYPE i
               RETURNING VALUE(rv_call) TYPE abap_bool,
      hndl_script_buttons IMPORTING i_stack_changed TYPE xfeld
                          RETURNING VALUE(stop)     TYPE xfeld,
      get_obj_index IMPORTING i_name TYPE any RETURNING VALUE(e_index) TYPE string,
      create_reference         IMPORTING i_name            TYPE string
                                         i_type            TYPE string
                                         i_shortname       TYPE string OPTIONAL
                                         i_quick           TYPE tpda_scr_quick_info
                                         i_parent          TYPE string OPTIONAL
                               RETURNING VALUE(e_root_key) TYPE salv_de_node_key,
      show_step,
      "Auto-open/refresh the live calls-flow graph after a long F6/F8 run.
      maybe_show_live_graph,
      "Every 1000 executed operations, ask the user whether to keep running.
      "Returns X when the user chose to stop here.
      checkpoint_1000 IMPORTING i_ops TYPE i RETURNING VALUE(r_stop) TYPE xfeld,
      "Live-debug auto-run: single-step (dive into Z, step out of standard),
      "refresh the calls graph on each stack change, stop at breakpoints/end.
      live_run,
      "Search the variables history oldest-first. One criteria line carries
      "variable (name/path, wildcards * +), field (structure field, table row
      "or cell: NETWR, [5], [5]-NETWR, ITEMS*-QTY; empty = whole value), the
      "operator (CHG = every change, EQ NE LT LE GT GE CP NP BT NB, or
      "= <> < <= > >=) and the value(s). Several lines for one variable work
      "like select-options: I lines are OR-ed, a matching E line vetoes.
      "For conditions a hit is reported each time a matching value is written.
      search_hist IMPORTING it_crit        TYPE tt_hist_crit
                  RETURNING VALUE(rt_hits) TYPE tt_hist_hits,
      "Jump to a recorded step: positions the source view AND replays the
      "history up to that step, so the trees show every variable as it was
      "there - not only the value that was searched for. Returns blank when
      "there is no such step in the recording.
      goto_hist_step IMPORTING i_step        TYPE i
                     RETURNING VALUE(r_done) TYPE xfeld,
      "Arm the search criteria as a watchpoint: from now on the live run
      "stops at the step where a recorded value matches any of them. Same
      "syntax as search_hist, CHG = stop on every change of the variable.
      arm_live_search IMPORTING it_crit TYPE tt_hist_crit,
      disarm_live_search,

      "! One step of the exported context: #step s<stack> unit:line, and the
      "! event only when the unit name does not already carry it - a
      "! method's name is part of the label, START-OF-SELECTION is not.
      ctx_step_text IMPORTING is_step       TYPE zcl_smd_appl=>t_step_counter
                    RETURNING VALUE(r_text) TYPE string,

      "! The label the trace uses for an include, so a source block and
      "! the steps inside it carry the same name. Empty when the recording
      "! never stopped in that include, or stopped in more than one routine
      "! of it - then only the technical include name is exact.
      ctx_include_label IMPORTING i_include      TYPE clike
                        RETURNING VALUE(r_label) TYPE string,

      "! The recording for the exported context: one line per step, the
      "! variables recorded at that step underneath it, oldest step first.
      ctx_trace_lines RETURNING VALUE(rt_lines) TYPE string_table.

    TYPES tt_name_range TYPE RANGE OF string.

    CLASS-METHODS:
      "! The system fields worth recording and worth exporting:
      "! the ones that decide a branch and the message a failed call left
      "! behind. Used both when the System variables snapshot is off - then
      "! these are recorded on their own - and as the filter of the
      "! exported context when it is on.
      ctx_syst_keep RETURNING VALUE(rt_keep) TYPE tt_name_range,

      "! Blank when the variable does not belong in the exported context. With
      "! the System variables snapshot on, the whole of SYST is recorded:
      "! 170 rows per frame change of printer parameters, window
      "! coordinates, ULINE, ABCDE and TVAR0..9 that say nothing about a
      "! defect. The debugger tree still shows all of them.
      ctx_in_context IMPORTING is_var        TYPE zcl_smd_appl=>var_table
                     RETURNING VALUE(r_keep) TYPE xfeld,
      "! A code unit as a short readable name: a class-pool method include
      "! becomes CLASS=>METHOD. SAP reports the pair as the same 30-character
      "! class name twice, padded with '=' - 70 characters of it on every
      "! step and every recorded value.
      ctx_unit_label IMPORTING i_program      TYPE clike
                               i_include      TYPE clike
                               i_eventtype    TYPE clike OPTIONAL
                               i_eventname    TYPE clike OPTIONAL
                     RETURNING VALUE(r_label) TYPE string,

      "! One variable of the exported context: leaf, name, short type, value.
      "! PATH is printed only when it differs from the name - for a plain
      "! variable it is the same string twice.
      ctx_var_text IMPORTING is_var        TYPE zcl_smd_appl=>var_table
                   RETURNING VALUE(r_text) TYPE string,

      "! The readable tail of a type's absolute name: \TYPE=CHAR10 is
      "! CHAR10, \INTERFACE=ZIF\TYPE=TY_X is ZIF=>TY_X. An absolute name
      "! that carries no \TYPE= is left as it is rather than guessed at.
      ctx_type_name IMPORTING i_type        TYPE clike
                    RETURNING VALUE(r_type) TYPE string,

      "! The value of a recorded variable on one line: an elementary value
      "! as it is, a table as its row count, a structure not at all - its
      "! components are recorded as variables of their own. A table in the
      "! history holds only the rows that changed, and that is what is
      "! written, instead of passing a delta off as the whole table.
      ctx_value_text IMPORTING is_var         TYPE zcl_smd_appl=>var_table
                     RETURNING VALUE(r_value) TYPE string.

    TYPES:
           "A variable a profile reads: its name where the program and the
           "routine (method, form, function module, event) match; patterns
           "as in CP, empty is any.
           BEGIN OF ty_profile_variable,
             program TYPE string,
             routine TYPE string,
             name TYPE string,
           END OF ty_profile_variable,
           "An event block a profile leaves out, by the place of its code: a
           "stack frame carries the event's name in another form than the
           "source does. NAME is only shown.
           BEGIN OF ty_profile_event,
             name TYPE string,
             include TYPE string,
             line_from TYPE i,
             line_to TYPE i,
           END OF ty_profile_event,
           "What a recording keeps, for the session: the PROFILE command of the
           "agent scripts, the Profile button of the interactive one.
           "RECORD: the objects whose code is recorded (class, local class,
           "program, include, function group, function module, a routine as
           "CLASS=>METHOD or PROGRAM=>FORM; CP patterns); none is
           "all. SKIP: objects never recorded. DEPTH: levels below the
           "starting one that are recorded; 0 is all. SKIP_RFC: calls with
           "DESTINATION are stepped over. VARIABLES: the only values read;
           "none is every local and global as before. TABLE_ROWS: tables with
           "more rows are not read; 0 is none, empty is all. Code left out is
           "not stepped through: the step that enters it steps out (F7).
           "SKIP_EVENTS: event blocks passed without recording, with all they
           "call, on the starting level too. FORM_GLOBALS: globals are read in
           "FORM routines too, not only in event blocks.
           BEGIN OF ty_profile,
             record TYPE string_table,
             skip TYPE string_table,
             skip_events TYPE STANDARD TABLE OF ty_profile_event WITH EMPTY KEY,
             depth TYPE i,
             skip_rfc TYPE abap_bool,
             table_rows TYPE string,
             form_globals TYPE abap_bool,
             variables TYPE STANDARD TABLE OF ty_profile_variable WITH EMPTY KEY,
           END OF ty_profile,
           "The parts of a stack frame a profile names.
           BEGIN OF ty_profile_frame,
             program TYPE string,
             include TYPE tpda_include,
             stacklevel TYPE i,
             eventtype TYPE string,
             eventname TYPE string,
           END OF ty_profile_frame.
    "The recording profile of the session.
    DATA profile TYPE ty_profile.
    "What every export tells an LLM about the recording: how to read it as
    "evidence and what the settings kept out of it.
    METHODS trace_rules RETURNING VALUE(rt_text) TYPE string_table.
    METHODS trace_stop_text RETURNING VALUE(text) TYPE string.
    "What to answer: the last lines of an export, after the data.
    METHODS trace_task RETURNING VALUE(rt_text) TYPE string_table.
    "Whether the program stands at a break-point to stop at. One this script set
    "to await a return is met too by a deeper call of the same code, such as a
    "BAdI called again from inside itself: that is not the awaited return.
    METHODS at_break RETURNING VALUE(rv_stop) TYPE abap_bool.
    "Sets the session's profile from JSON (ty_profile, names in lower case);
    "an empty text switches it off. DETAIL says what it holds now.
    METHODS apply_profile IMPORTING json TYPE string RETURNING VALUE(detail) TYPE string.
    "The profile from SOURCE: the JSON itself, a local file holding it, or
    "OFF or nothing to switch it off. A file that cannot be read leaves the
    "profile as it was, and DETAIL says so.
    METHODS load_profile IMPORTING source TYPE string RETURNING VALUE(detail) TYPE string.
    METHODS profile_text RETURNING VALUE(text) TYPE string.
    "Whether the profile keeps this frame: never the starting level or above.
    METHODS in_profile IMPORTING frame TYPE ty_profile_frame base TYPE i local_class TYPE csequence OPTIONAL
                       RETURNING VALUE(result) TYPE abap_bool.

  PROTECTED SECTION.
    "The local class the debugger names for the current stop, for the profile.
    DATA mv_stop_class TYPE string.
    METHODS start_timing.
    METHODS finish_timing.
    METHODS timing_arrived IMPORTING steps_only TYPE abap_bool.
    METHODS timing_read IMPORTING root TYPE string duration TYPE i.
    METHODS timing_saved.
    METHODS copy_trace_text IMPORTING iv_text TYPE string.
    DATA restore_view TYPE REF TO zcl_smd_restore.
    DATA backup_prefix TYPE string.
    DATA saved_step TYPE i.
    DATA saved_history TYPE i.
    "why the last run stopped, for the JSON; initial while it goes on
    DATA mv_stop_reason TYPE string.
    "the run left the block it started in: calls from this level on are over
    DATA mv_left_level TYPE i.
    "the source of one block with recorded steps, or of a whole include
    TYPES: BEGIN OF ts_trace_source,
             include   TYPE string,
             line_from TYPE i,
             line_to   TYPE i,
             note      TYPE string,
             lines     TYPE string_table,
           END OF ts_trace_source,
           tt_trace_sources TYPE STANDARD TABLE OF ts_trace_source WITH EMPTY KEY,
           "the METHODS statement of a recorded method
           BEGIN OF ts_trace_definition,
             owner     TYPE string,
             method    TYPE string,
             kind      TYPE string,
             include   TYPE string,
             line_from TYPE i,
             note      TYPE string,
             lines     TYPE string_table,
           END OF ts_trace_definition,
           tt_trace_definitions TYPE STANDARD TABLE OF ts_trace_definition WITH EMPTY KEY,
           BEGIN OF ts_trace_scan,
             include TYPE program,
             source  TYPE string_table,
             tokens  TYPE stokesx_tab,
             stmnts  TYPE sstmnt_tab,
             strucs  TYPE sstruc_tab,
           END OF ts_trace_scan,
           tt_trace_includes TYPE STANDARD TABLE OF program WITH EMPTY KEY,
           BEGIN OF ts_trace_open,
             activation TYPE i,
             stacklevel TYPE i,
             eventtype  TYPE string,
             eventname  TYPE string,
             include    TYPE string,
             line       TYPE i,
             step       TYPE i,
           END OF ts_trace_open,
           tt_trace_open TYPE STANDARD TABLE OF ts_trace_open WITH EMPTY KEY,
           BEGIN OF ts_trace_stop,
             reason         TYPE string,
             step           TYPE i,
             root_completed TYPE string,
             open           TYPE tt_trace_open,
           END OF ts_trace_stop.
    METHODS trace_sources IMPORTING first_step        TYPE i
                                    last_step         TYPE i
                          RETURNING VALUE(rt_sources) TYPE tt_trace_sources.
    "the includes one export has read
    DATA mt_trace_scans TYPE SORTED TABLE OF ts_trace_scan WITH UNIQUE KEY include.
    METHODS trace_scan IMPORTING i_include      TYPE program
                       RETURNING VALUE(rr_scan) TYPE REF TO ts_trace_scan.
    METHODS trace_definitions IMPORTING first_step            TYPE i
                                        last_step             TYPE i
                              RETURNING VALUE(rt_definitions) TYPE tt_trace_definitions.
    "! One method up the inheritance: every redefinition, down to the
    "! statement with the parameters.
    METHODS trace_definition IMPORTING i_owner        TYPE string
                                       i_method       TYPE string
                                       it_local       TYPE tt_trace_includes
                             CHANGING  ct_definitions TYPE tt_trace_definitions.
    "! I_SECTION: the includes are sections of the class, not a source with
    "! several classes in it.
    METHODS trace_find_method IMPORTING i_owner       TYPE string
                                        i_method      TYPE string
                                        it_includes   TYPE tt_trace_includes
                                        i_section     TYPE abap_bool
                              EXPORTING e_seen        TYPE abap_bool
                                        e_super       TYPE string
                                        e_redefined   TYPE abap_bool
                                        es_definition TYPE ts_trace_definition.
    METHODS trace_stop IMPORTING step_offset    TYPE i
                       RETURNING VALUE(rs_stop) TYPE ts_trace_stop.
    METHODS write_trace IMPORTING fcode TYPE syucomm lv_full TYPE string
                                  first_step TYPE i DEFAULT 1
                                  first_history TYPE i DEFAULT 1
                                  last_step TYPE i OPTIONAL
                        RETURNING VALUE(ok) TYPE abap_bool.
    DATA backup_offset TYPE i.
    METHODS trace_tools IMPORTING fcode TYPE ui_func parent TYPE REF TO cl_gui_dialogbox_container.
    METHODS backup_trace IMPORTING force_save TYPE abap_bool DEFAULT abap_false
                         RETURNING VALUE(failed) TYPE abap_bool.
    METHODS ace_value IMPORTING is_var TYPE zcl_smd_appl=>var_table
                                history_index TYPE i OPTIONAL
                      RETURNING VALUE(rv_text) TYPE string.

    "The source of an include. A generated program (%_T0000F of GENERATE
    "SUBROUTINE POOL) is not in the database: the debuggee is asked for it, as
    "the standard debugger does. Empty when neither has it.
    METHODS read_include IMPORTING i_include TYPE csequence
                         RETURNING VALUE(rt_source) TYPE string_table.

    "The caller supplies MS_STACK and MS_STACK_PREV. No GUI access here.
    METHODS record_step IMPORTING i_marker TYPE tpda_sc_line OPTIONAL
                                  i_last   TYPE xfeld OPTIONAL.

  PRIVATE SECTION.

    METHODS note_activation.
    "The text of programs that are not in the database, by include.
    TYPES: BEGIN OF ty_temp_source,
             include TYPE sycprog,
             lines TYPE string_table,
           END OF ty_temp_source.
    DATA mt_temp_sources TYPE HASHED TABLE OF ty_temp_source WITH UNIQUE KEY include.
    "Own controller for stepping: unlike DEBUGGER_CONTROLLER it does not end
    "the debugger session when the debuggee ends - see DEBUG_COMMAND.
    DATA mo_control TYPE REF TO cl_tpda_control.
    DATA: mv_timing_from TYPE i,
          mv_started TYPE timestampl,
          mv_editor TYPE timestampl,
          mv_arrived TYPE timestampl,
          mv_slider TYPE timestampl,
          mv_slider_done TYPE timestampl,
          mv_vars TYPE timestampl,
          mv_vars_done TYPE timestampl.
    TYPES: BEGIN OF ty_read_times,
             active TYPE abap_bool,
             fetch_us TYPE i,
             build_us TYPE i,
             walk_us TYPE i,
             history_us TYPE i,
           END OF ty_read_times.
    DATA: ms_read_times TYPE ty_read_times,
          ms_hot_times TYPE ty_read_times,
          mv_phase TYPE c LENGTH 1,
          mv_phase_start TYPE i,
          mv_reads TYPE i,
          mv_hot_name TYPE string,
          mv_hot_us TYPE i,
          mv_compare_us TYPE p LENGTH 12,
          mv_delta_us TYPE p LENGTH 12,
          mv_read_mode TYPE c LENGTH 8.
    CLASS-METHODS plan_reads IMPORTING it_words TYPE string_table
                             EXPORTING et_names TYPE tt_name_range ev_mode TYPE string.
    TYPES: BEGIN OF ty_caller,
             frame TYPE zcl_smd_appl=>t_stack,
             state TYPE STANDARD TABLE OF zcl_smd_appl=>var_table WITH EMPTY KEY,
           END OF ty_caller.
    DATA mt_callers TYPE STANDARD TABLE OF ty_caller WITH EMPTY KEY.
    METHODS read_phase IMPORTING i_next TYPE char1.
    METHODS elapsed_ms IMPORTING i_start TYPE timestampl i_end TYPE timestampl
                       RETURNING VALUE(rv_ms) TYPE i.

    CLASS-METHODS:
      "! Blank the '=' SAP pads a class name with up to 30 characters.
      ctx_strip_pad IMPORTING i_name        TYPE clike
                    RETURNING VALUE(r_name) TYPE string,

      "! X when the include is a section of a class/interface pool.
      ctx_is_pool_include IMPORTING i_include     TYPE clike
                          RETURNING VALUE(r_pool) TYPE xfeld.

    "pure: it works on the passed reference only, so the context
    "formatters - which are class-methods - can flatten a value too
    CLASS-METHODS collect_hist_leaves IMPORTING ir_data   TYPE REF TO data
                                                i_path    TYPE string
                                      CHANGING  ct_leaves TYPE tt_hist_leaves.

    METHODS:
      hist_leaf_matches IMPORTING is_leaf        TYPE t_hist_leaf
                                  i_operator     TYPE string
                                  i_value        TYPE string
                        RETURNING VALUE(r_match) TYPE xfeld,

      hist_text_matches IMPORTING i_text         TYPE string
                                  i_pattern      TYPE string
                                  i_is_field     TYPE xfeld OPTIONAL
                        RETURNING VALUE(r_match) TYPE xfeld,

      "evaluates the armed search criteria against a value that was just
      "recorded - this is what turns the search into a watchpoint
      live_srch_matches IMPORTING is_state       TYPE zcl_smd_appl=>var_table
                        RETURNING VALUE(r_match) TYPE xfeld,

      "what stopped the run, for the hit list and for painting the tree
      record_live_hit IMPORTING is_state TYPE zcl_smd_appl=>var_table
                                i_field  TYPE string OPTIONAL
                                i_value  TYPE string OPTIONAL,

      "value of a variable without flattening it: tables and structures are
      "only named, the way the History table does it
      short_value IMPORTING ir_data        TYPE REF TO data
                  RETURNING VALUE(r_value) TYPE string,

      "one criteria line against one leaf - BT/NB on top of the operators
      crit_cond_matches IMPORTING is_leaf        TYPE t_hist_leaf
                                  is_crit        TYPE t_hist_crit
                        RETURNING VALUE(r_match) TYPE xfeld,

      "all criteria lines that apply to one leaf, select-options style:
      "any I line is enough, any matching E line vetoes
      leaf_matches_crit IMPORTING is_leaf        TYPE t_hist_leaf
                                  it_crit        TYPE tt_hist_crit
                        RETURNING VALUE(r_match) TYPE xfeld,

      "upper-cases the patterns and maps = <> < <= > >= to the two-letter form
      normalize_crit IMPORTING it_crit        TYPE tt_hist_crit
                     RETURNING VALUE(rt_crit) TYPE tt_hist_crit.

    DATA: mt_live_srch   TYPE tt_hist_crit,
          m_live_srch_on TYPE xfeld.

    CONSTANTS: BEGIN OF c_kind,
                 struct LIKE cl_abap_typedescr=>kind_struct VALUE cl_abap_typedescr=>kind_struct,
                 table  LIKE cl_abap_typedescr=>kind_table VALUE cl_abap_typedescr=>kind_table,
                 elem   LIKE cl_abap_typedescr=>kind_elem VALUE cl_abap_typedescr=>kind_elem,
                 class  LIKE cl_abap_typedescr=>kind_class VALUE cl_abap_typedescr=>kind_class,
                 intf   LIKE cl_abap_typedescr=>kind_intf VALUE cl_abap_typedescr=>kind_intf,
                 ref    LIKE cl_abap_typedescr=>kind_ref VALUE cl_abap_typedescr=>kind_ref,
               END OF c_kind.

    "history delta handling: big tables are stored as deltas, not full copies
    METHODS: hist_same_var IMPORTING is_a          TYPE zcl_smd_appl=>var_table
                                     is_b          TYPE zcl_smd_appl=>var_table
                           RETURNING VALUE(r_same) TYPE xfeld,

      make_delta IMPORTING ir_old  TYPE REF TO data
                      CHANGING  cs_hist TYPE zcl_smd_appl=>var_table,
      build_tab_delta IMPORTING ir_old  TYPE REF TO data
                      CHANGING  cs_hist TYPE zcl_smd_appl=>var_table,

      "type-safe value comparison: same-named variables can have different
      "types in different blocks - comparing those directly dumps
      compare_values IMPORTING ir_old           TYPE REF TO data
                                   ir_new           TYPE REF TO data
                         RETURNING VALUE(r_changed) TYPE xfeld,
      hist_value_changed IMPORTING ir_old           TYPE REF TO data
                                   ir_new           TYPE REF TO data
                         RETURNING VALUE(r_changed) TYPE xfeld,

      restore_tab_hist IMPORTING is_hist       TYPE zcl_smd_appl=>var_table
                                 history_index TYPE i OPTIONAL
                       RETURNING VALUE(rr_tab) TYPE REF TO data.

    METHODS read_root IMPORTING i_name TYPE string
                                i_type TYPE string
                                i_shortname TYPE string OPTIONAL
                                i_parent_calculated TYPE string OPTIONAL.
    METHODS: transfer_variable IMPORTING i_name              TYPE string
                                         i_type              TYPE string
                                         i_shortname         TYPE string OPTIONAL
                                         i_value             TYPE string OPTIONAL
                                         i_parent_calculated TYPE string OPTIONAL
                                         i_cl_leaf           TYPE int4 OPTIONAL
                                         i_instance          TYPE string OPTIONAL,

      create_simple_var IMPORTING i_name        TYPE string
                        RETURNING VALUE(er_var) TYPE REF TO data,

      create_simple_string IMPORTING i_name          TYPE string
                           RETURNING VALUE(e_string) TYPE string,

      create_struc         IMPORTING  i_name          TYPE string
                           RETURNING  VALUE(er_struc) TYPE REF TO data
                           EXCEPTIONS type_not_found,

      create_struc2         IMPORTING i_name      TYPE string
                                      i_shortname TYPE string OPTIONAL,

      get_class_name   IMPORTING i_name        TYPE string
                       RETURNING VALUE(e_name) TYPE string,

      get_deep_struc       IMPORTING i_name TYPE string
                                     r_obj  TYPE REF TO data,

      get_table  IMPORTING i_name TYPE string
                 CHANGING  c_obj  TYPE REF TO data,

      read_class_globals.

    METHODS traverse
      IMPORTING
        io_type_descr       TYPE REF TO cl_abap_typedescr
        i_name              TYPE clike
        i_fullname          TYPE string OPTIONAL
        i_type              TYPE string
        ir_up               TYPE REF TO data OPTIONAL
        i_parent_calculated TYPE string OPTIONAL
        i_struc_name        TYPE string OPTIONAL
        i_instance          TYPE string OPTIONAL
        i_cl_leaf           TYPE int4
        i_ref               TYPE xfeld OPTIONAL
        i_suffix            TYPE string OPTIONAL.

    METHODS traverse_struct
      IMPORTING io_type_descr       TYPE REF TO cl_abap_typedescr
                i_name              TYPE clike
                i_fullname          TYPE string OPTIONAL
                i_type              TYPE string
                i_cl_leaf           TYPE int4
                ir_up               TYPE  REF TO data OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
                i_struc_name        TYPE string OPTIONAL
                i_instance          TYPE string OPTIONAL
                i_suffix            TYPE string OPTIONAL.

    METHODS traverse_elem
      IMPORTING
        i_name              TYPE clike
        i_fullname          TYPE string OPTIONAL
        i_type              TYPE string
        i_value             TYPE any OPTIONAL
        ir_up               TYPE  REF TO data OPTIONAL
        i_parent_calculated TYPE string OPTIONAL
        i_cl_leaf           TYPE int4
        i_instance          TYPE string OPTIONAL.

ENDCLASS.

CLASS zcl_smd_debugger_base IMPLEMENTATION.

  METHOD create_simple_var.

    DATA: lr_symbsimple TYPE REF TO tpda_sys_symbsimple,
          o_elem        TYPE REF TO cl_abap_elemdescr.

    CALL METHOD cl_tpda_script_data_descr=>get_quick_info
      EXPORTING
        p_var_name   = i_name
      RECEIVING
        p_symb_quick = DATA(quick).

    ASSIGN quick-quickdata TO FIELD-SYMBOL(<lv_value>).
    lr_symbsimple ?= <lv_value>.
    ASSIGN lr_symbsimple->* TO FIELD-SYMBOL(<simple>).

    CALL METHOD cl_abap_complexdescr=>describe_by_name
      EXPORTING
        p_name         = quick-abstypename
      RECEIVING
        p_descr_ref    = DATA(o_type)
      EXCEPTIONS
        type_not_found = 1.

    o_elem ?= o_type.
    CREATE DATA er_var TYPE HANDLE o_elem.
    ASSIGN er_var->* TO FIELD-SYMBOL(<new_elem>).
    <new_elem> = <simple>-valstring.

  ENDMETHOD.

  METHOD create_simple_string.

    DATA: lr_string TYPE REF TO tpda_sys_symbstring,
          lr_struc  TYPE REF TO data,
          o_elem    TYPE REF TO cl_abap_elemdescr,
          depth     TYPE i VALUE 0.

    FIELD-SYMBOLS: <string>   TYPE tpda_sys_symbstring,
                   <lv_value> TYPE any.

    e_string = 'Unknown'.  " Default value

    TRY.
        CALL METHOD cl_tpda_script_data_descr=>get_quick_info
          EXPORTING
            p_var_name   = i_name
          RECEIVING
            p_symb_quick = DATA(quick).

        ASSIGN quick-quickdata TO <lv_value>.

        " Handle only direct strings, not references
        IF quick-typid = 'g'. " Regular string
          lr_string ?= <lv_value>.
          ASSIGN lr_string->* TO <string>.
          e_string = <string>-valstring.
        ELSE.
          " For references and other types, just return a descriptive text
          e_string = |[{ quick-typid }:{ i_name }]|.
        ENDIF.

      CATCH cx_root.
        e_string = |Error: { i_name }|.
    ENDTRY.

  ENDMETHOD.

  METHOD create_struc.

    DATA: o_new_type    TYPE REF TO cl_abap_structdescr,
          comp_descr    TYPE abap_componentdescr,
          components    TYPE abap_component_tab,
          lr_symbsimple TYPE REF TO tpda_sys_symbsimple,
          o_struc_descr TYPE REF TO cl_tpda_script_structdescr,
          comp_full     TYPE  tpda_scr_struct_comp_it,
          comp_it       TYPE tpda_script_struc_componentsit.

    FIELD-SYMBOLS: <lv_value> TYPE any,
                   <simple>   TYPE tpda_sys_symbsimple.

    CLEAR er_struc.
    CALL METHOD cl_tpda_script_data_descr=>get_quick_info
      EXPORTING
        p_var_name   = i_name
      RECEIVING
        p_symb_quick = DATA(quick).

    o_struc_descr ?= cl_tpda_script_data_descr=>factory( i_name ).
    o_struc_descr->components( IMPORTING p_components_it = comp_it p_components_full_it = comp_full ).

    zcl_smd_rtti=>create_struc_handle( EXPORTING i_tname = CONV #( replace( val = quick-abstypename sub = '/TYPE=' with = '' ) ) IMPORTING e_handle = o_new_type ).
    IF o_new_type IS NOT INITIAL.
      CREATE DATA er_struc TYPE HANDLE o_new_type.
    ELSE.

      LOOP AT comp_full INTO DATA(comp).
        comp_descr-name = comp-compname.

        ASSIGN comp-symbquick-quickdata TO <lv_value>.
        lr_symbsimple ?= <lv_value>.
        ASSIGN lr_symbsimple->* TO <simple>.

        CALL METHOD cl_tpda_script_data_descr=>get_quick_info
          EXPORTING
            p_var_name   = |{ i_name }-{ comp-compname }|
          RECEIVING
            p_symb_quick = DATA(quick_sub).

        CALL METHOD cl_abap_complexdescr=>describe_by_name
          EXPORTING
            p_name         = quick_sub-abstypename
          RECEIVING
            p_descr_ref    = DATA(o_type)
          EXCEPTIONS
            type_not_found = 1.

        IF sy-subrc = 0.
          comp_descr-type ?= o_type.
          APPEND comp_descr TO components.
        ENDIF.
      ENDLOOP.
      o_new_type  = cl_abap_structdescr=>create( components ).
      CREATE DATA er_struc TYPE HANDLE o_new_type.
    ENDIF.

    ASSIGN er_struc->* TO FIELD-SYMBOL(<new_struc>).

    LOOP AT comp_full INTO comp.
      ASSIGN comp-symbquick-quickdata TO <lv_value>.
      lr_symbsimple ?= <lv_value>.
      ASSIGN COMPONENT comp-compname OF STRUCTURE <new_struc> TO FIELD-SYMBOL(<new>).
      <new> = lr_symbsimple->valstring.
    ENDLOOP.

  ENDMETHOD.

  METHOD get_deep_struc.

    DATA: lr_struc      TYPE REF TO data,
          o_struc_descr TYPE REF TO cl_tpda_script_structdescr,
          comp_full     TYPE  tpda_scr_struct_comp_it,
          comp_it       TYPE tpda_script_struc_componentsit,
          lr_symbsimple TYPE REF TO tpda_sys_symbsimple,
          lr_symbstring TYPE REF TO tpda_sys_symbstring,
          lr_symbstruc  TYPE REF TO tpda_sys_symbstruct,
          r_data        TYPE REF TO data.

    FIELD-SYMBOLS: <lv_value> TYPE any.

    ASSIGN r_obj->* TO FIELD-SYMBOL(<new_deep>).
    IF mv_phase = 'B'.
      read_phase( 'F' ).
    ENDIF.
    o_struc_descr ?= cl_tpda_script_data_descr=>factory( i_name ).
    o_struc_descr->components( IMPORTING p_components_it = comp_it p_components_full_it = comp_full ).

    IF mv_phase = 'F'.
      read_phase( 'B' ).
    ENDIF.
    LOOP AT comp_full INTO DATA(comp).
      CASE comp-symbquick-metatype.
        WHEN cl_tpda_script_data_descr=>mt_simple.
          ASSIGN comp-symbquick-quickdata TO <lv_value>.
          lr_symbsimple ?= <lv_value>.
          ASSIGN COMPONENT comp-compname OF STRUCTURE <new_deep> TO FIELD-SYMBOL(<new>).
          <new> = lr_symbsimple->valstring.

        WHEN cl_tpda_script_data_descr=>mt_string.
          ASSIGN comp-symbquick-quickdata TO <lv_value>.
          lr_symbstring ?= <lv_value>.
          ASSIGN COMPONENT comp-compname OF STRUCTURE <new_deep> TO <new>.
          <new> = lr_symbstring->valstring.

        WHEN cl_tpda_script_data_descr=>mt_struct.
          ASSIGN comp-symbquick-quickdata TO <lv_value>.
          ASSIGN COMPONENT comp-compname OF STRUCTURE <new_deep> TO <new>.
          GET REFERENCE OF <new> INTO lr_struc.
          lr_symbstruc ?= <lv_value>.
          get_deep_struc( EXPORTING i_name = |{ i_name }-{ comp-compname }|
                                    r_obj  = lr_struc ).

        WHEN cl_tpda_script_data_descr=>mt_tab.
          FIELD-SYMBOLS: <new_table> TYPE ANY TABLE.
          ASSIGN COMPONENT comp-compname OF STRUCTURE <new_deep> TO <new_table>.
          GET REFERENCE OF <new_table> INTO r_data.
          IF mv_phase = 'B'.
            read_phase( 'F' ).
          ENDIF.
          get_table( EXPORTING i_name = |{ i_name }-{ comp-compname }|
                     CHANGING  c_obj  = r_data ).
          IF mv_phase = 'F'.
            read_phase( 'B' ).
          ENDIF.
      ENDCASE.
    ENDLOOP.

  ENDMETHOD.

  METHOD get_table. "construct deep tables

    DATA: r_data        TYPE REF TO data,
          o_table_descr TYPE REF TO cl_tpda_script_tabledescr,
          table_clone   TYPE REF TO data,
          o_tabl        TYPE REF TO cl_abap_tabledescr,
          o_struc       TYPE REF TO cl_abap_structdescr,
          r_struc       TYPE REF TO data.

    FIELD-SYMBOLS: <f>         TYPE ANY TABLE,
                   <new_table> TYPE ANY TABLE.

    ASSIGN c_obj->* TO <new_table>.
    o_tabl ?= cl_abap_typedescr=>describe_by_data( <new_table> ).

    TRY.
        o_struc ?= o_tabl->get_table_line_type( ).


        CREATE DATA r_data TYPE HANDLE o_struc.
        ASSIGN r_data->* TO FIELD-SYMBOL(<new_line>).

        o_table_descr ?= cl_tpda_script_data_descr=>factory( i_name ).
        table_clone = o_table_descr->elem_clone( ).
        ASSIGN table_clone->* TO <f>.
        DATA: count TYPE i.

        LOOP AT <f> ASSIGNING FIELD-SYMBOL(<fs>).
          count = sy-tabix.
          CLEAR <new_line>.

          DO.
            ASSIGN COMPONENT sy-index OF STRUCTURE <fs> TO FIELD-SYMBOL(<from>).
            IF sy-subrc NE 0.
              EXIT.
            ENDIF.

            ASSIGN COMPONENT sy-index OF STRUCTURE <new_line> TO FIELD-SYMBOL(<to>).
            DESCRIBE FIELD <from> TYPE DATA(from_type).
            DESCRIBE FIELD   <to> TYPE DATA(to_type).

            IF from_type = to_type.
              <to> = <from>.
            ELSEIF to_type = 'h'.
              o_struc ?= cl_abap_typedescr=>describe_by_data( <fs> ).
              READ TABLE o_struc->components INDEX sy-index INTO DATA(comp_descr).
              GET REFERENCE OF <to> INTO r_data.
              get_table( EXPORTING i_name = |{ i_name }[ { count } ]-{ comp_descr-name }|
                         CHANGING  c_obj  = r_data ).
            ENDIF.
          ENDDO.
          INSERT <new_line> INTO TABLE <new_table>.
        ENDLOOP.
      CATCH cx_root.
        "DATA(cnt) = o_table_descr->linecnt( ).
        "DO cnt TIMES.
        "  r_struc = create_struc( i_name = |{ i_name }[{ sy-index }]| ).
        "  ASSIGN r_struc->* TO <new_line>.
        "  INSERT <new_line> INTO TABLE <new_table>.
        "ENDDO.
    ENDTRY.

  ENDMETHOD.

  METHOD read_phase.
    "Only one clock runs at a time, including recursive components.
    DATA lv_now TYPE i.
    GET RUN TIME FIELD lv_now.
    IF lv_now >= mv_phase_start.
      DATA(lv_us) = lv_now - mv_phase_start.
      CASE mv_phase.
        WHEN 'F'. ADD lv_us TO ms_read_times-fetch_us.
        WHEN 'B'. ADD lv_us TO ms_read_times-build_us.
        WHEN 'T'. ADD lv_us TO ms_read_times-walk_us.
        WHEN 'H'. ADD lv_us TO ms_read_times-history_us.
      ENDCASE.
    ENDIF.
    mv_phase_start = lv_now.
    mv_phase = i_next.
  ENDMETHOD.

  METHOD read_root.
    "Time only roots. Recursive attributes belong to the enclosing read.
    DATA: lv_start TYPE i, lv_end TYPE i.
    CLEAR ms_read_times.
    mv_phase = 'F'.
    GET RUN TIME FIELD lv_start.
    mv_phase_start = lv_start.
    transfer_variable( i_name = i_name i_type = i_type i_shortname = i_shortname
                       i_parent_calculated = i_parent_calculated ).
    read_phase( space ).
    lv_end = mv_phase_start.
    ADD 1 TO mv_reads.
    IF lv_end >= lv_start AND lv_end - lv_start > mv_hot_us.
      mv_hot_us = lv_end - lv_start.
      mv_hot_name = i_name.
      ms_hot_times = ms_read_times.
    ENDIF.
  ENDMETHOD.

  METHOD transfer_variable.

    DATA: lr_struc      TYPE REF TO data,
          o_table_descr TYPE REF TO cl_tpda_script_tabledescr,
          table_clone   TYPE REF TO data,
          name          TYPE string,
          full_name     TYPE string,
          o_deep_handle TYPE REF TO cl_abap_datadescr,
          deep_ref      TYPE REF TO cl_abap_typedescr,
          o_tabl        TYPE REF TO cl_abap_tabledescr,
          o_struc       TYPE REF TO cl_abap_structdescr,
          r_header      TYPE REF TO data,
          r_elem        TYPE REF TO data.

    DATA: len TYPE i.
    FIELD-SYMBOLS: <lv_value> TYPE any.

    full_name = i_name.

    IF i_name NE '{A:initial}'.
      TRY.
          CALL METHOD cl_tpda_script_data_descr=>get_quick_info
            EXPORTING
              p_var_name   = i_name
            RECEIVING
              p_symb_quick = m_quick.
        CATCH cx_tpda_varname .

          mo_tree_local->del_variable( EXPORTING i_full_name = i_name i_state = 'X' ).
          RETURN.
      ENDTRY.
    ELSE.
      m_quick-typid = 'g'.
    ENDIF.

    IF mv_phase = 'F'.
      IF m_quick-typid = 'v' OR m_quick-typid = 'u'.
        ms_read_times-active = abap_true.
        read_phase( 'B' ).
      ELSE.
        CLEAR mv_phase.
      ENDIF.
    ENDIF.
    IF i_shortname IS NOT INITIAL.
      name = i_shortname.
    ELSE.
      name = i_name.
    ENDIF.

    TRY.
        IF i_name NE '{A:initial}'.
          ASSIGN m_quick-quickdata->* TO <lv_value>.
        ENDIF.

        IF m_quick-typid = 'h'."internal table
          READ TABLE mo_window->mt_source WITH KEY include = ms_stack-include INTO DATA(source).
          READ TABLE source-tt_tabs WITH KEY name = i_name INTO DATA(var).


          o_table_descr ?= cl_tpda_script_data_descr=>factory( i_name ).
          "Table rows in Settings: a table over the limit is not read, and
          "what was recorded of it stays as it was
          IF mo_window->mv_table_rows >= 0 AND o_table_descr->linecnt( ) > mo_window->mv_table_rows.
            RETURN.
          ENDIF.

*          DATA(comp_tpda) = o_table_descr->components( ).
*
*          DATA: comp TYPE abap_component_tab,
*                comp_descr TYPE abap_componentdescr.
*
*          LOOP AT comp_tpda INTO DATA(comp_descr_tpda).
*            REPLACE ALL OCCURRENCES OF '\TYPE-POOL=ABAP\TYPE=' IN comp_descr_tpda-abstypename WITH ''.
*            REPLACE ALL OCCURRENCES OF '\TYPE=' IN comp_descr_tpda-abstypename WITH ''.
*            REPLACE ALL OCCURRENCES OF '\TYPE-POOL=' IN comp_descr_tpda-abstypename WITH ''.
*
*            IF comp_descr_tpda-abstypename+0(3) = '%_T' OR
*              comp_descr_tpda-abstypename+0(11) = '\INTERFACE=' OR
*              comp_descr_tpda-abstypename+0(7) = '\CLASS='.
*              DATA(old_generation) = abap_true.
*              EXIT.
*            ENDIF.
*
*            DATA(o_descr) = cl_abap_typedescr=>describe_by_name( comp_descr_tpda-abstypename ).
*            IF o_descr IS INSTANCE OF cl_abap_elemdescr.
*              DATA(o_elem) = CAST cl_abap_elemdescr( o_descr ).
*              CLEAR comp_descr.
*              comp_descr-name = comp_descr_tpda-compname.
*              comp_descr-type = o_elem.
*              APPEND comp_descr TO comp.
*            ENDIF.
*          ENDLOOP.
*
*          old_generation = abap_true.
*          IF old_generation IS INITIAL.
*            "--- Create a structure based on component_tab
*            DATA(o_struct) = cl_abap_structdescr=>create( comp ).
*
*            "--- Create a table type for this structure
*            DATA(o_table)  = cl_abap_tabledescr=>create( o_struct ).
*
*            "--- Create the actual table object
*            DATA lr_table TYPE REF TO data.
*            CREATE DATA lr_table TYPE HANDLE o_table.
*
*            ASSIGN lr_table->* TO FIELD-SYMBOL(<lt_dyn>).
*          ENDIF.

          table_clone = o_table_descr->elem_clone( ).


          "ASSIGN table_clone->* TO FIELD-SYMBOL(<f>).

*          IF old_generation IS INITIAL.
*            MOVE-CORRESPONDING <f> TO <lt_dyn>.
*          ELSE.
          ASSIGN table_clone->* TO FIELD-SYMBOL(<lt_dyn>).
*          ENDIF.

          "check header area
          DATA td       TYPE sydes_desc.
          DESCRIBE FIELD <lt_dyn> INTO td.

          READ TABLE td-names INTO DATA(names) INDEX 1.
          IF sy-subrc = 0.
            TRY.
                CALL METHOD cl_tpda_script_data_descr=>get_quick_info
                  EXPORTING
                    p_var_name   = |{ i_name }-{ names-name }|
                  RECEIVING
                    p_symb_quick = DATA(quick).

                o_tabl ?= cl_abap_typedescr=>describe_by_data( <lt_dyn> ).

                o_struc ?= o_tabl->get_table_line_type( ).
                CREATE DATA r_header TYPE HANDLE o_struc.
                ASSIGN r_header->* TO FIELD-SYMBOL(<header>).

                traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( r_header )
                          i_name        = name
                          i_fullname    = i_name
                          i_type        = i_type
                          i_parent_calculated = i_parent_calculated
                          i_instance     = i_instance
                          i_cl_leaf      = i_cl_leaf
                          ir_up          = r_header ).

                name = name && '[]'.
                full_name = i_name && '[]'.
              CATCH cx_tpda_varname .
            ENDTRY.
          ENDIF.
          GET REFERENCE OF <lt_dyn> INTO lr_struc.

          traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( lr_struc )
                    i_name        = name
                    i_fullname    = full_name
                    i_type        = i_type
                    i_instance     = i_instance
                    i_parent_calculated = i_parent_calculated
                    i_cl_leaf      = i_cl_leaf
                    ir_up          = lr_struc ).

        ELSEIF m_quick-typid = 'l'. "data ref

          DATA: info TYPE tpda_scr_quick_info.

          FIELD-SYMBOLS: <symbdatref> TYPE tpda_sys_symbdatref.
          info = cl_tpda_script_data_descr=>get_quick_info( i_name ).
          ASSIGN info-quickdata->* TO <symbdatref>.

          " Check if the referenced object exists
          IF <symbdatref>-instancename IS NOT INITIAL AND
             <symbdatref>-instancename <> '{R:initial}' AND
             <symbdatref>-instancename <> '{A:initial}'.

            TRY." Try to get info about the referenced object
                DATA(ref_info) = cl_tpda_script_data_descr=>get_quick_info( <symbdatref>-instancename  ).

                " Handle string references specially
                IF ref_info-typid = 'g'. "string
                  " Create a string variable directly on the heap - garbage
                  " collected once no history entry references it anymore
                  DATA lr_new_string TYPE REF TO data.
                  FIELD-SYMBOLS <m_string_ref> TYPE string.
                  CREATE DATA lr_new_string TYPE string.
                  ASSIGN lr_new_string->* TO <m_string_ref>.
                  <m_string_ref> = create_simple_string( <symbdatref>-instancename ).
                  m_variable = lr_new_string.

                  traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( m_variable )
                            i_name        = name
                            i_type        = i_type
                            i_fullname    = i_name
                            i_parent_calculated = i_parent_calculated
                            i_instance     = i_instance
                            i_cl_leaf      = i_cl_leaf
                            ir_up          = m_variable ).
                ELSE.
                  " Handle other reference types as before
                  transfer_variable( EXPORTING i_name =  <symbdatref>-instancename
                                               i_type = i_type
                                               i_shortname = i_name
                                               i_parent_calculated = i_parent_calculated
                                               i_cl_leaf = i_cl_leaf
                                               i_instance = <symbdatref>-instancename ).
                ENDIF.
              CATCH cx_tpda_varname.
                " Handle error - show as unresolved reference
                CREATE DATA lr_new_string TYPE string.
                ASSIGN lr_new_string->* TO <m_string_ref>.
                <m_string_ref> = |Unresolved reference: { <symbdatref>-instancename }|.
                m_variable = lr_new_string.

                traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( m_variable )
                          i_name        = name
                          i_type        = i_type
                          i_fullname    = i_name
                          i_parent_calculated = i_parent_calculated
                          i_instance     = i_instance
                          i_cl_leaf      = i_cl_leaf
                          ir_up          = m_variable ).
            ENDTRY.
          ENDIF.

        ELSEIF m_quick-typid = 'r'. "reference
          FIELD-SYMBOLS: <symobjref> TYPE tpda_sys_symbobjref.
          ASSIGN m_quick-quickdata->* TO <symobjref>.

          save_hist( EXPORTING i_fullname    = i_name
                               i_name        = i_shortname
                               i_parent_calculated = i_parent_calculated
                               i_type        = i_type
                               i_cl_leaf     = i_cl_leaf
                               i_instance     = <symobjref>-instancename ).

          create_reference( EXPORTING i_name      = name
                                      i_type      = i_type
                                      i_shortname = name
                                      i_parent    = i_parent_calculated
                                      i_quick     = m_quick ).

        ELSEIF m_quick-typid = 'v' OR m_quick-typid = 'u'."deep structure or structure

          CALL METHOD cl_abap_complexdescr=>describe_by_name
            EXPORTING
              p_name         = m_quick-abstypename
            RECEIVING
              p_descr_ref    = deep_ref
            EXCEPTIONS
              type_not_found = 1.

          IF sy-subrc = 0.
            o_deep_handle ?= deep_ref.
            CREATE DATA lr_struc TYPE HANDLE o_deep_handle.
            get_deep_struc( EXPORTING i_name = i_name r_obj = lr_struc ).
            IF mv_phase = 'B'.
              read_phase( 'T' ).
            ENDIF.
            ASSIGN lr_struc->* TO FIELD-SYMBOL(<new_deep>).

            traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( lr_struc )
                      i_name        = name
                      i_fullname    = i_name
                      i_type        = i_type
                      i_parent_calculated = i_parent_calculated
                      i_instance     = i_instance
                      i_cl_leaf      = i_cl_leaf
                      ir_up          = lr_struc ).
          ELSE.
            create_struc2( EXPORTING i_name = i_name i_shortname = name ).
          ENDIF.

        ELSEIF m_quick-typid = 'g'."string
          CREATE DATA lr_new_string TYPE string.
          ASSIGN lr_new_string->* TO <m_string_ref>.
          IF i_name NE '{A:initial}'.
            <m_string_ref> = create_simple_string( i_name ).
          ELSE.
            <m_string_ref> = '{A:initial}'.
          ENDIF.
          m_variable = lr_new_string.
          traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( m_variable )
                    i_name        = name
                    i_type        = i_type
                    i_fullname    = i_name
                    i_parent_calculated = i_parent_calculated
                    i_instance     = i_instance
                    i_cl_leaf      = i_cl_leaf
                    ir_up          = m_variable ).
        ELSE.
          lr_struc = create_simple_var( i_name ).
          ASSIGN lr_struc->* TO FIELD-SYMBOL(<new_elem>).

          traverse( io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( lr_struc )
                    i_name        = name
                    i_fullname    = i_name
                    i_type        = i_type
                    i_parent_calculated = i_parent_calculated
                    ir_up          = lr_struc
                    i_cl_leaf      = i_cl_leaf
                    i_instance     = i_instance ).
        ENDIF.
      CATCH cx_root.
    ENDTRY.

  ENDMETHOD.

  METHOD get_class_name.

    DATA: o_object TYPE REF TO cl_tpda_script_objectdescr,
          o_descr  TYPE REF TO cl_tpda_script_data_descr.

    FIELD-SYMBOLS: <symobjref> TYPE tpda_sys_symbobjref.

    TRY.
        CALL METHOD cl_tpda_script_data_descr=>get_quick_info
          EXPORTING
            p_var_name   = i_name
          RECEIVING
            p_symb_quick = DATA(quick).

        ASSIGN quick-quickdata->* TO <symobjref>.
        IF <symobjref>-instancename <> '{O:initial}'.

          o_descr = cl_tpda_script_data_descr=>factory( <symobjref>-instancename ).
          o_object ?= o_descr.

          e_name = o_object->classname( ).
        ENDIF.
      CATCH cx_tpda_varname .
    ENDTRY.

  ENDMETHOD.

  METHOD create_reference.

    DATA: obj        LIKE LINE OF mt_obj,
          lr_struc   TYPE REF TO data,
          o_object   TYPE REF TO cl_tpda_script_objectdescr,
          o_descr    TYPE REF TO cl_tpda_script_data_descr,
          attributes TYPE tpda_script_object_attribut_it.

    FIELD-SYMBOLS: <symobjref> TYPE tpda_sys_symbobjref.
    ASSIGN i_quick-quickdata->* TO <symobjref>.
    IF <symobjref>-instancename <> '{O:initial}'.

      "Object graphs may contain cycles (for example, a GUI control points
      "back to its parent). Keep the reference, but do not expand it twice
      "on the current recursion path.
      READ TABLE mt_active_objects WITH KEY table_line = <symobjref>-instancename
        TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        RETURN.
      ENDIF.
      IF lines( mt_active_objects ) >= 16.
        RETURN.
      ENDIF.
      "The same instance can be reached through several local variables.
      "Read its attributes once per debugger step, while retaining each link.
      READ TABLE mt_expanded_objects WITH TABLE KEY table_line = <symobjref>-instancename
        TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        RETURN.
      ENDIF.
      INSERT <symobjref>-instancename INTO TABLE mt_expanded_objects.
      APPEND <symobjref>-instancename TO mt_active_objects.

      obj-name = i_name.
      obj-obj = <symobjref>-instancename.
      COLLECT obj INTO mt_obj.

      TRY.
          o_descr = cl_tpda_script_data_descr=>factory( <symobjref>-instancename ).
          o_object ?= o_descr.

          DATA(name) = o_object->classname( ).
          IF mo_window->m_include_std_objects IS INITIAL.
            DATA(lv_class_program) = CONV string( name ).
            IF lv_class_program+0(1) = '\'.
              lv_class_program = ms_stack-program.
            ELSEIF lv_class_program+0(1) = '/'.
              lv_class_program = lv_class_program && '='.
            ENDIF.
            IF is_z_or_custom_code( lv_class_program ) = abap_false.
              DELETE mt_active_objects WHERE table_line = <symobjref>-instancename.
              RETURN.
            ENDIF.
          ENDIF.

          attributes = o_object->attributes( ).
          DELETE attributes WHERE instantiation = 1.
          SORT attributes BY acckind name.

          DATA(obj_ind) =  get_obj_index( <symobjref>-instancename ).

          READ TABLE mt_classes_types WITH KEY full = obj_ind TRANSPORTING NO FIELDS.
          IF sy-subrc NE 0.
            LOOP AT attributes ASSIGNING FIELD-SYMBOL(<attribute>).
              AT NEW acckind.
                APPEND INITIAL LINE TO mt_classes_types ASSIGNING FIELD-SYMBOL(<cl_type>).
                <cl_type>-name = i_name.
                <cl_type>-full = obj_ind.
                <cl_type>-type = <attribute>-acckind.
              ENDAT.
            ENDLOOP.
          ENDIF.

          DATA: parent TYPE string.
          IF i_parent IS NOT INITIAL.
            parent = |{ i_parent }-{ i_name }|.
          ELSE.
            parent = i_name.
          ENDIF.

          LOOP AT attributes ASSIGNING <attribute>.

            transfer_variable( EXPORTING i_name        = |{ <symobjref>-instancename  }-{ <attribute>-name }|
                                         i_shortname   = <attribute>-name
                                         i_type       = i_type
                                         i_instance    = <symobjref>-instancename
                                         i_cl_leaf     = <attribute>-acckind
                                         i_parent_calculated = parent ).

            READ TABLE mt_state WITH KEY path = |{ parent  }-{ <attribute>-name }| ASSIGNING FIELD-SYMBOL(<state>).
            IF sy-subrc = 0.
              <state>-cl_leaf = <attribute>-acckind.
            ENDIF.
          ENDLOOP.
        CATCH cx_tpda_varname.
      ENDTRY.
      DELETE mt_active_objects WHERE table_line = <symobjref>-instancename.
    ENDIF.

  ENDMETHOD.

  METHOD create_struc2.

    DATA: o_struc_descr TYPE REF TO cl_tpda_script_structdescr,
          components    TYPE abap_component_tab,
          comp_full     TYPE  tpda_scr_struct_comp_it,
          comp_descr    TYPE abap_componentdescr,
          comp_it       TYPE tpda_script_struc_componentsit,
          structdescr   TYPE REF TO cl_abap_structdescr,
          r_data        TYPE REF TO data.

    FIELD-SYMBOLS: <str> TYPE any.

    o_struc_descr ?= cl_tpda_script_data_descr=>factory( i_name ).
    o_struc_descr->components( IMPORTING p_components_it = comp_it p_components_full_it = comp_full ).

    LOOP AT comp_it INTO DATA(comp).
      comp_descr-name = comp-compname.
      IF comp-typid = 'u'.
        r_data = create_struc( EXPORTING i_name = |{ comp-longname }| ).
      ELSE.
        r_data = create_simple_var( EXPORTING i_name = |{ comp-longname }| ).
      ENDIF.
      ASSIGN r_data->* TO FIELD-SYMBOL(<item>).

      CALL METHOD cl_abap_complexdescr=>describe_by_data
        EXPORTING
          p_data      = <item>
        RECEIVING
          p_descr_ref = DATA(o_type).

      comp_descr-type ?= o_type.
      APPEND comp_descr TO components.
    ENDLOOP.

    structdescr = cl_abap_structdescr=>create( components ).
    CREATE DATA r_data TYPE HANDLE structdescr.
    ASSIGN r_data->* TO <str>.

    get_deep_struc( EXPORTING i_name = i_name r_obj = r_data ).
    ASSIGN r_data->* TO FIELD-SYMBOL(<new_deep>).

  ENDMETHOD.

  METHOD run_script_hist.

    DATA: vars_history TYPE zcl_smd_appl=>variables,
          hist_step    TYPE i,
          old_step     TYPE i.

    CLEAR mv_recurse.
    is_history = abap_true.
    IF m_debug IS NOT INITIAL. BREAK-POINT. ENDIF.
    IF i_step IS NOT INITIAL.
      hist_step = i_step.
      READ TABLE mt_steps WITH KEY step = i_step INTO DATA(steps).

    ELSE.
      IF ( mo_window->m_debug_button = 'F6BEG' OR mo_window->m_debug_button = 'F6END' ) AND m_target_stack IS INITIAL.
        READ TABLE mt_steps INTO steps INDEX m_hist_step.
        m_target_stack = steps-stacklevel.
      ENDIF.

      IF mo_window->m_direction IS NOT INITIAL AND m_hist_step = 1 AND mo_window->m_debug_button IS NOT INITIAL.
        es_stop = abap_true.
      ENDIF.

      IF mo_window->m_direction IS INITIAL AND m_hist_step = m_step AND mo_window->m_debug_button IS NOT INITIAL.
        es_stop = abap_true.
      ENDIF.

      old_step = m_hist_step.
      IF mo_window->m_direction IS NOT INITIAL AND m_hist_step > 1 AND mo_window->m_debug_button IS NOT INITIAL.
        SUBTRACT 1 FROM m_hist_step.
      ENDIF.

      IF mo_window->m_direction IS INITIAL AND m_hist_step < m_step AND mo_window->m_debug_button IS NOT INITIAL.
        ADD 1  TO m_hist_step.
      ENDIF.

      hist_step = m_hist_step.

      READ TABLE mt_steps INTO steps WITH KEY step =  m_hist_step.
      READ TABLE mt_steps INTO DATA(step_old) WITH KEY step =  old_step.

      IF steps-stacklevel <> step_old-stacklevel.
        m_refresh = abap_true.
      ENDIF.

      mo_window->set_program( steps-include ).
      mo_window->set_program_line( steps-line ).

      IF ( mo_window->m_debug_button = 'F6BEG' OR mo_window->m_debug_button = 'F6END' ) AND m_target_stack =  steps-stacklevel.
        CLEAR m_target_stack.
        es_stop = abap_true.
      ENDIF.

      READ TABLE mo_window->mt_stack INTO DATA(stack) INDEX 1.

      MOVE-CORRESPONDING stack TO mo_window->m_prg.

      IF mo_window->m_debug_button = 'F6' AND m_stop_stack IS INITIAL.
        m_stop_stack = stack-stacklevel.
      ENDIF.

    ENDIF.

    IF mo_window->m_debug_button = 'F5'.
      es_stop = abap_true.
    ENDIF.

    IF mo_window->m_debug_button = 'F6' AND m_stop_stack = stack-stacklevel.

      es_stop = abap_true.
      CLEAR m_stop_stack.
    ENDIF.

    IF ( mo_window->m_debug_button = 'F6BEG' AND steps-first = abap_true AND m_target_stack = stack-stacklevel ) OR
       ( mo_window->m_debug_button = 'F6END' AND steps-last = abap_true  AND m_target_stack = stack-stacklevel ).
      CLEAR m_target_stack.
      es_stop = abap_true.
    ENDIF.

    IF i_step IS INITIAL.
      READ TABLE mo_window->mt_breaks WITH KEY inclnamesrc = steps-include linesrc = steps-line INTO DATA(break).
      IF sy-subrc = 0.

        es_stop = abap_true.
      ENDIF.
    ENDIF.

    IF  i_step IS NOT INITIAL.
      es_stop = abap_true.
    ENDIF.

    IF es_stop = abap_true.

      "history state find refactoring
      DATA(vars_hist) = mt_vars_hist.
      SORT vars_hist STABLE BY step ASCENDING first DESCENDING.

      CLEAR vars_history.

      DATA(lv_cursor) = 1.
      LOOP AT mt_steps INTO DATA(hist_steps) WHERE step <= hist_step.
        IF hist_steps-stacklevel < steps-stacklevel.
          DELETE vars_history WHERE leaf = 'LOCAL'.
        ENDIF.
        LOOP AT vars_hist INTO DATA(hist) FROM lv_cursor.
          IF hist-step > hist_steps-step.
            EXIT.
          ENDIF.
          lv_cursor = sy-tabix + 1.
          CHECK hist-step = hist_steps-step.
          IF m_debug IS NOT INITIAL. BREAK-POINT. ENDIF.
          IF  mo_tree_local->m_globals IS INITIAL AND hist-leaf = 'GLOBAL' OR hist-program <> steps-program.
            CONTINUE.
          ENDIF.
          IF  mo_tree_local->m_class_data IS INITIAL AND hist-leaf = 'CLASS'.
            CONTINUE.
          ENDIF.
          IF ( hist-leaf = 'LOCAL' OR hist-leaf = 'IMP' OR hist-leaf = 'EXP' ) AND hist-stack <> steps-stacklevel.
            CONTINUE.
          ENDIF.

          "The rows of this stop are this stop's state: SAVE_HIST dates a row
          "by the stop its value was read at, and the debugger reads before
          "the line runs - so the row holds what the line before produced.
          "Skipping them is left from the days a row was dated one stop back,
          "and it put the whole panel a stop behind: a value appeared only at
          "the stop after the one that wrote it. What a routine wrote with
          "its last statement was never shown at all - that row belongs to
          "the closing stop, and the stop after it is already the caller's
          "frame, where the stack test above drops it. FIRST was the patch
          "that kept the values a routine is entered with visible, and it
          "goes with the skip.
          IF hist-del IS INITIAL.
            READ TABLE vars_history WITH KEY by_name COMPONENTS name = hist-name ASSIGNING FIELD-SYMBOL(<hist>).
            IF sy-subrc = 0.
              <hist> = hist.
              CLEAR <hist>-done.
            ELSE.
              "check initial.
              IF m_hide IS NOT INITIAL.
                IF hist-is_delta IS NOT INITIAL.
                  "the initial-check below needs the real table, not the delta block
                  hist-ref = restore_tab_hist( hist ).
                  CLEAR: hist-is_delta, hist-delta_from, hist-delta_del.
                  IF hist-ref IS INITIAL.
                    CONTINUE. "snapshot chain broken - skip rather than dump
                  ENDIF.
                ENDIF.
                ASSIGN hist-ref->* TO FIELD-SYMBOL(<new>).
                IF <new> IS NOT INITIAL.
                  APPEND INITIAL LINE TO vars_history ASSIGNING <hist>.
                  <hist> = hist.
                  CLEAR <hist>-done.
                ENDIF.
              ELSE.
                APPEND INITIAL LINE TO vars_history ASSIGNING <hist>.
                <hist> = hist.
                CLEAR <hist>-done.
              ENDIF.
            ENDIF.
          ENDIF.
        ENDLOOP.
      ENDLOOP.
      IF m_debug IS NOT INITIAL. BREAK-POINT. ENDIF.

      SORT vars_history BY name.

      "rebuild full table states for the delta entries that survived the loop -
      "this runs once per displayed variable instead of once per history record
      LOOP AT vars_history ASSIGNING FIELD-SYMBOL(<delta_var>) WHERE is_delta IS NOT INITIAL.
        <delta_var>-ref = restore_tab_hist( <delta_var> ).
        CLEAR: <delta_var>-is_delta, <delta_var>-delta_from, <delta_var>-delta_del.
        IF <delta_var>-ref IS INITIAL.
          DELETE vars_history. "snapshot chain broken - hide rather than dump
        ENDIF.
      ENDLOOP.

      IF step_old-stacklevel <> steps-stacklevel OR m_refresh = abap_true.
        mo_tree_local->clear( ).
        mo_tree_exp->clear( ).
        mo_tree_imp->clear( ).
      ENDIF.


      show_variables( CHANGING it_var = vars_history ).
      set_selected_vars( ).
      CLEAR m_refresh.

    ENDIF.

  ENDMETHOD.

  METHOD notify_selection.

    RAISE EVENT selection_changed.

  ENDMETHOD.


  METHOD record_step.
    note_activation( ).
    GET TIME.
    IF i_marker IS NOT INITIAL.
      ADD 1 TO m_step.
      APPEND INITIAL LINE TO mt_steps ASSIGNING FIELD-SYMBOL(<marker>).
      MOVE-CORRESPONDING ms_stack TO <marker>.
      <marker>-activation = m_act_now.
      <marker>-line = i_marker.
      <marker>-time = sy-uzeit.
      <marker>-step = m_step.
    ENDIF.

    ADD 1 TO m_step.
    m_hist_step = m_step.
    APPEND INITIAL LINE TO mt_steps ASSIGNING FIELD-SYMBOL(<step>).
    MOVE-CORRESPONDING ms_stack TO <step>.
    <step>-activation = m_act_now.
    <step>-time = sy-uzeit.
    <step>-step = m_step.
    IF mv_stack_changed = abap_true AND ms_stack_prev-stacklevel < ms_stack-stacklevel.
      <step>-first = abap_true.
    ENDIF.
    <step>-last = i_last.
    CLEAR is_step.
  ENDMETHOD.

  METHOD start_timing.
    CLEAR: ms_hot_times, mv_reads, mv_hot_name, mv_hot_us, mv_compare_us, mv_delta_us, mv_read_mode.
    mv_timing_from = m_step.
    CLEAR: mv_editor, mv_slider, mv_slider_done, mv_vars, mv_vars_done.
    GET TIME STAMP FIELD mv_started.
  ENDMETHOD.

  METHOD timing_arrived.
    GET TIME STAMP FIELD mv_arrived.
    IF steps_only = abap_true.
      mv_read_mode = 'Skip'.
    ELSE.
      mv_read_mode = 'Full'.
      mv_vars = mv_arrived.
    ENDIF.
  ENDMETHOD.

  METHOD timing_read.
    ADD 1 TO mv_reads.
    IF mv_reads = 1 OR duration > mv_hot_us.
      mv_hot_us = duration.
      mv_hot_name = root.
    ENDIF.
  ENDMETHOD.

  METHOD timing_saved.
    IF mv_vars IS NOT INITIAL.
      GET TIME STAMP FIELD mv_vars_done.
    ENDIF.
    finish_timing( ).
  ENDMETHOD.

  METHOD elapsed_ms.
    IF i_start IS NOT INITIAL AND i_end > i_start.
      rv_ms = cl_abap_tstmp=>subtract( tstmp1 = i_end tstmp2 = i_start ) * 1000.
    ENDIF.
  ENDMETHOD.

  METHOD finish_timing.
    DATA lv_end TYPE timestampl.
    GET TIME STAMP FIELD lv_end.
    CHECK m_step > mv_timing_from.
    READ TABLE mt_steps INDEX lines( mt_steps ) ASSIGNING FIELD-SYMBOL(<row>).
    CHECK sy-subrc = 0 AND <row>-step = m_step AND <row>-timed IS INITIAL.
    IF mv_editor IS INITIAL.
      mv_editor = mv_arrived.
    ENDIF.
    <row>-advance_ms = elapsed_ms( i_start = mv_started i_end = mv_editor ).
    <row>-editor_ms = elapsed_ms( i_start = mv_editor i_end = mv_arrived ).
    <row>-slider_ms = elapsed_ms( i_start = mv_slider i_end = mv_slider_done ).
    <row>-vars_ms = elapsed_ms( i_start = mv_vars i_end = mv_vars_done ).
    <row>-total_ms = elapsed_ms( i_start = mv_started i_end = lv_end ).
    <row>-other_ms = <row>-total_ms - <row>-advance_ms - <row>-editor_ms
                     - <row>-slider_ms - <row>-vars_ms.
    IF <row>-other_ms < 0.
      CLEAR <row>-other_ms. "individual phases round independently
    ENDIF.
    <row>-from_inc = ms_stack_prev-include.
    <row>-from_line = ms_stack_prev-line.
    <row>-read_mode = mv_read_mode.
    <row>-reads = mv_reads.
    <row>-hot_name = mv_hot_name.
    <row>-hot_ms = mv_hot_us / 1000.
    <row>-hot_struct = ms_hot_times-active.
    <row>-fetch_ms = ms_hot_times-fetch_us / 1000.
    <row>-build_ms = ms_hot_times-build_us / 1000.
    <row>-walk_ms = ms_hot_times-walk_us / 1000.
    <row>-history_ms = ms_hot_times-history_us / 1000.
    <row>-compare_ms = mv_compare_us / 1000.
    <row>-delta_ms = mv_delta_us / 1000.
    <row>-timed = abap_true.
  ENDMETHOD.

  METHOD run_script.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.

    DATA: type TYPE string.
    CLEAR mt_expanded_objects.
    ADD 1 TO m_counter.
    TRY.
        cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = mo_window->m_prg ).
        DATA(stack) = cl_tpda_script_abapdescr=>get_abap_stack( ).
        CLEAR mv_stop_class.
        READ TABLE stack INDEX 1 ASSIGNING FIELD-SYMBOL(<ls_stop>).
        IF sy-subrc = 0.
          mv_stop_class = <ls_stop>-locclassname.
        ENDIF.
        READ TABLE mo_window->mt_stack INDEX 1 INTO ms_stack_prev.

        MOVE-CORRESPONDING stack TO mo_window->mt_stack.
        join_stack( CHANGING ct_stack = mo_window->mt_stack ).
        READ TABLE mo_window->mt_stack INDEX 1 ASSIGNING FIELD-SYMBOL(<stack>).
        <stack>-step = m_step.
        ms_stack = <stack>.

        CALL METHOD cl_tpda_script_bp_services=>get_all_bps RECEIVING p_bps_it = mo_window->mt_breaks.

        IF mv_unrecorded = abap_true AND is_step IS INITIAL.
          RETURN.
        ENDIF.
        IF is_step = abap_true.
          "Only the interactive source viewer supplies synthetic control-flow lines.
          DATA marker_line TYPE tpda_sc_line.
          IF m_step >= 2 AND mv_unrecorded IS INITIAL.
            READ TABLE mt_steps INDEX m_step INTO DATA(one_step).

            IF ms_stack-line > one_step-line.
              READ TABLE mo_window->mt_source WITH KEY include = ms_stack-include INTO DATA(source).
              READ TABLE source-t_keytokens WITH KEY line = ms_stack-line INTO DATA(key).
              READ TABLE source-t_keytokens INDEX sy-tabix - 1 INTO key.
              READ TABLE source-t_keytokens WITH KEY line = one_step-line INTO DATA(key_prev).

              IF key_prev-name <> 'DO' AND key_prev-name <> 'LOOP' AND key_prev-name <> 'WHILE'.

                IF key-name = 'ELSE' OR key-name = 'ENDIF' OR key-name = 'ENDCASE'.

                  marker_line = key-line.
                ENDIF.
              ENDIF.
            ENDIF.
          ENDIF.

          IF mv_unrecorded = abap_true.
            CLEAR mt_state. "Rebuild the variable baseline after a recording gap.
          ENDIF.
          record_step( i_marker = marker_line i_last = mo_window->m_prg-flag_eoev ).
          CLEAR mv_unrecorded.
        ELSE.
          note_activation( ).
        ENDIF.

        "Show the exact step before variable collection, which may itself
        "take a long time for a large object or table.
        IF mo_window->m_history IS NOT INITIAL AND is_step IS INITIAL.
          GET TIME STAMP FIELD mv_slider.
          mo_window->update_history_slider( ).
          cl_gui_cfw=>flush( ).
          GET TIME STAMP FIELD mv_slider_done.
        ENDIF.

        IF mo_window->m_prg-program NE mo_tree_local->m_prg_info-program OR
          mo_window->m_prg-event-eventname NE mo_tree_local->m_prg_info-event-eventname OR
          mo_window->m_prg-event-eventtype NE mo_tree_local->m_prg_info-event-eventtype OR
          ms_stack_prev-stacklevel <> ms_stack-stacklevel.

          CLEAR: mt_ret_exp,
                 mt_obj,
                 mt_ret_exp.

          mv_stack_changed = abap_true.
          CLEAR mv_class_read. "another block - its class attributes again

          DATA: step TYPE i.
          step = m_step - 1.
          IF mo_window->m_varhist IS NOT INITIAL.
            DATA(ls_origin) = ms_stack_prev.
            DATA(lv_returned) = abap_false.
            IF mo_window->m_version IS INITIAL AND mv_snapshot_ready = abap_true AND m_update IS INITIAL.
              IF ms_stack-stacklevel > ms_stack_prev-stacklevel.
                DELETE mt_callers WHERE frame-stacklevel >= ms_stack_prev-stacklevel.
                APPEND VALUE #( frame = ms_stack_prev state = mt_state ) TO mt_callers.
              ELSEIF ms_stack-stacklevel < ms_stack_prev-stacklevel.
                READ TABLE mt_callers INTO DATA(ls_saved) WITH KEY frame-stacklevel = ms_stack-stacklevel
                  frame-program = ms_stack-program frame-include = ms_stack-include frame-eventname = ms_stack-eventname.
                IF sy-subrc = 0.
                  ls_origin = ls_saved-frame.
                  lv_returned = abap_true.
                ENDIF.
                DELETE mt_callers WHERE frame-stacklevel >= ms_stack-stacklevel.
              ENDIF.
            ELSE.
              CLEAR mt_callers.
            ENDIF.
            mo_tree_local->clear( ).
            mo_tree_exp->clear( ).
            mo_tree_imp->clear( ).
            IF lv_returned = abap_true.
              mt_state = ls_saved-state.
            ELSEIF ms_stack_prev-program <> ms_stack-program.
              CLEAR mt_state.
            ELSE.
              "SYST is not a variable of the frame being left: it is one
              "structure for the whole session. Deleting it here made every
              "one of its ~170 fields look new in the next frame, and the
              "whole structure was written to the history again
              DELETE mt_state WHERE leaf NE 'GLOBAL' AND leaf NE 'SYST'.
            ENDIF.
          ENDIF.
        ELSE.
          CLEAR mv_stack_changed.
        ENDIF.
      CATCH cx_tpda_src_info INTO DATA(lo_no_source).
        IF lines( mt_rfc_log ) < 300.
          APPEND |after #{ m_step } { mv_last_command }: not recorded, { lo_no_source->get_text( ) }| TO mt_rfc_log.
        ENDIF.
    ENDTRY.

    CHECK mv_unrecorded IS INITIAL.
    mo_tree_local->m_prg_info = mo_window->m_prg.

    DATA: optimize TYPE xfeld, lv_reuse TYPE abap_bool, lv_mode TYPE string,
          lt_targets TYPE tt_name_range, lt_words TYPE string_table.
    IF lv_returned IS INITIAL.
      ls_origin = ms_stack_prev.
    ENDIF.
    IF mo_window->m_version IS NOT INITIAL OR mo_window->m_varhist IS INITIAL OR m_update IS NOT INITIAL.
      CLEAR mt_callers.
    ELSE.
      READ TABLE mo_window->mt_source WITH KEY include = ls_origin-include INTO source.
      IF sy-subrc <> 0.
        zcl_smd_source_parser=>parse_tokens( i_program = mo_window->m_prg-include io_debugger = me ).
        READ TABLE mo_window->mt_source WITH KEY include = ls_origin-include INTO source.
      ENDIF.
      IF sy-subrc = 0 AND source-scan IS BOUND AND mv_snapshot_ready = abap_true
         AND ( mv_stack_changed IS INITIAL OR lv_returned = abap_true )
         AND ls_origin-include = ms_stack-include.
        LOOP AT source-t_clear INTO DATA(ls_clear) WHERE line = ls_origin-line.
          APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_clear-name ) TO lt_targets.
          lv_mode = 'Write'.
        ENDLOOP.
        READ TABLE source-t_keytokens WITH KEY line = ls_origin-line INTO DATA(oper).
        IF lv_mode IS INITIAL AND sy-subrc = 0 AND oper-from > 0 AND oper-to >= oper-from AND oper-to <= lines( source-scan->tokens ).
          DATA(ls_op) = oper.
          IF oper-loop_head > 0.
            READ TABLE source-t_keytokens INDEX oper-loop_head INTO ls_op.
          ENDIF.
          LOOP AT source-scan->tokens INTO DATA(ls_tok) FROM ls_op-from TO ls_op-to.
            IF ls_tok-type = 'C' OR ls_tok-str CP '"*'.
              CONTINUE.
            ENDIF.
            APPEND CONV string( ls_tok-str ) TO lt_words.
          ENDLOOP.
          plan_reads( EXPORTING it_words = lt_words IMPORTING et_names = lt_targets ev_mode = lv_mode ).
          IF ( lv_mode = 'Reuse' OR lv_mode = 'Write' ) AND may_call( io_scan = source-scan i_from = ls_op-from i_to = ls_op-to ) = abap_true.
            lv_mode = 'Call'.
          ENDIF.
          IF lv_returned = abap_true AND lv_mode IS INITIAL.
            lv_mode = 'Call'.
          ENDIF.
          CASE oper-name.
            WHEN 'COMPUTE' OR 'SELECT' OR 'CLEAR' OR 'LOOP' OR 'SORT' OR 'DELETE' OR 'READ'
              OR 'CONCATENATE' OR 'CONDENSE' OR 'APPEND' OR 'MODIFY' OR 'CREATE' OR 'SHIFT'
              OR 'ASSIGN' OR 'UNASSIGN' OR 'TRANSLATE' OR 'REPLACE' OR 'ADD' OR 'SUBTRACT'.
              optimize = abap_true.
          ENDCASE.
        ENDIF.
      ENDIF.
      "A miss within an existing frame must not trigger a new snapshot.
      IF mv_snapshot_ready = abap_true AND ( mv_stack_changed IS INITIAL OR lv_returned = abap_true ).
        IF lv_mode IS INITIAL AND optimize = abap_true.
          LOOP AT source-t_calculated INTO DATA(param) WHERE line = ls_origin-line.
            DATA(lv_name) = condense( CONV string( param-name ) ).
            CHECK lv_name IS NOT INITIAL AND lv_name <> 'CORRESPONDING'.
            SPLIT lv_name AT '-' INTO DATA(lv_head) DATA(lv_rest).
            APPEND VALUE #( sign = 'I' option = 'EQ' low = lv_head ) TO lt_targets.
          ENDLOOP.
        ENDIF.
        IF lv_mode IS INITIAL.
          lv_mode = COND string( WHEN lt_targets IS INITIAL THEN 'Skip' ELSE 'Filtered' ).
        ENDIF.
      ENDIF.
    ENDIF.
    mv_read_mode = 'Off'.
    IF mo_window->m_varhist IS NOT INITIAL.
      mv_read_mode = 'Full'.
      IF lv_mode IS NOT INITIAL.
        mv_read_mode = lv_mode.
        IF lt_targets IS INITIAL AND lv_returned IS INITIAL.
          lv_reuse = abap_true.
        ENDIF.
      ENDIF.
    ENDIF.
    GET TIME STAMP FIELD mv_vars.
    mv_snapshot_ready = boolc( mo_window->m_varhist IS NOT INITIAL ).
    IF mo_window->m_varhist IS NOT INITIAL AND lv_reuse IS INITIAL.
      IF mo_tree_local->m_globals IS NOT INITIAL AND mo_tree_local->m_ldb IS NOT INITIAL.
        DATA: name(40),
              inc       TYPE TABLE OF  d010inc.
        name = abap_source->program( ).

        CALL FUNCTION 'RS_PROGRAM_INDEX'
          EXPORTING
            pg_name      = name
          TABLES
            compo        = mt_compo
            inc          = inc
          EXCEPTIONS
            syntax_error = 1
            OTHERS       = 2.
      ENDIF.

      "The variable lists of a block used to be determined on a stack change
      "only. Switching Locals/Globals on later, or just stepping without them
      "ever having been collected, then left the tree empty for good - there
      "is no second stack change in the same block. So they are also
      "determined whenever they are still missing; mt_locals_set /
      "mt_globals_set make the repeated entry cheap.
      IF mv_stack_changed = abap_true OR mt_locals IS INITIAL OR mt_globals IS INITIAL.
        IF mo_tree_local->m_locals IS NOT INITIAL
       AND ( mv_stack_changed = abap_true OR mt_locals IS INITIAL ).
          READ TABLE mo_window->mt_locals_set WITH KEY program = ms_stack-program
                                                       eventname = ms_stack-eventname
                                                       eventtype = ms_stack-eventtype
             INTO DATA(local_set).

          IF sy-subrc = 0 AND local_set-loc_fill = abap_true.
            mt_locals = local_set-locals_tab.
          ELSE.

            CALL METHOD cl_tpda_script_data_descr=>locals RECEIVING p_locals_it = mt_locals.

            IF ms_stack-eventtype = 'METHOD'.
              APPEND INITIAL LINE TO mt_locals ASSIGNING FIELD-SYMBOL(<loc>).
              <loc>-name = 'ME'.
            ENDIF.
            IF ms_stack-eventtype = 'FUNCTION'.
              DATA: fname              TYPE rs38l_fnam,
                    exception_list     TYPE TABLE OF  rsexc,
                    export_parameter   TYPE TABLE OF  rsexp,
                    import_parameter   TYPE TABLE OF  rsimp,
                    changing_parameter TYPE TABLE OF    rscha,
                    tables_parameter   TYPE TABLE OF    rstbl.

              fname = ms_stack-eventname.
              CALL FUNCTION 'FUNCTION_IMPORT_INTERFACE'
                EXPORTING
                  funcname           = fname
                TABLES
                  exception_list     = exception_list
                  export_parameter   = export_parameter
                  import_parameter   = import_parameter
                  changing_parameter = changing_parameter
                  tables_parameter   = tables_parameter
                EXCEPTIONS
                  error_message      = 1
                  function_not_found = 2
                  invalid_name       = 3
                  OTHERS             = 4.
              IF sy-subrc = 0.
                LOOP AT export_parameter INTO DATA(exp).
                  APPEND INITIAL LINE TO mt_locals ASSIGNING <loc>.
                  <loc>-name = exp-parameter.
                  <loc>-parkind = 2.
                ENDLOOP.
                LOOP AT import_parameter INTO DATA(imp).
                  APPEND INITIAL LINE TO mt_locals ASSIGNING <loc>.
                  <loc>-name = imp-parameter.
                  <loc>-parkind = 1.
                ENDLOOP.
                LOOP AT changing_parameter INTO DATA(change).
                  APPEND INITIAL LINE TO mt_locals ASSIGNING <loc>.
                  <loc>-name = change-parameter.
                  <loc>-parkind = 2.
                ENDLOOP.
                LOOP AT tables_parameter INTO DATA(table).
                  APPEND INITIAL LINE TO mt_locals ASSIGNING <loc>.
                  <loc>-name = table-parameter.
                  <loc>-parkind = 2.
                ENDLOOP.
              ENDIF.
            ENDIF.

            IF mo_window->m_prg-event-eventtype = 'FORM'.
              LOOP AT source-t_params INTO DATA(params) WHERE name = mo_window->m_prg-event-eventname AND class IS INITIAL.
                READ TABLE mt_locals WITH KEY name = params-param ASSIGNING FIELD-SYMBOL(<local>).
                IF sy-subrc = 0.
                  IF params-type = 'I'.
                    <local>-parkind = '1'.
                  ELSEIF params-type = 'E'.
                    <local>-parkind = '2'.
                  ENDIF.
                ENDIF.
              ENDLOOP.
              "get_form_parameters( i_prg = mo_window->m_prg i_form = ms_stack-eventname ).
            ENDIF.

            SORT mt_locals.

            local_set-program = ms_stack-program.
            local_set-eventname = ms_stack-eventname.
            local_set-eventtype = ms_stack-eventtype.
            local_set-loc_fill = abap_true.
            local_set-locals_tab = mt_locals.
            APPEND local_set TO mo_window->mt_locals_set.
          ENDIF.
        ENDIF.

        IF ( mo_tree_local->m_globals IS NOT INITIAL OR  mo_tree_local->m_ldb IS NOT INITIAL )
       AND ( ms_stack_prev-program <> ms_stack-program OR mt_globals IS INITIAL ).

          READ TABLE mo_window->mt_globals_set WITH KEY program = ms_stack-program INTO DATA(global_set).

          IF sy-subrc = 0 AND global_set-glob_fill = abap_true.
            mt_globals = global_set-globals_tab.
          ELSE.

            CALL METHOD cl_tpda_script_data_descr=>globals RECEIVING p_globals_it = mt_globals.
            SORT mt_globals.
            IF mo_tree_local->m_globals IS NOT INITIAL AND  mo_tree_local->m_ldb IS NOT INITIAL.
              LOOP AT mt_globals ASSIGNING FIELD-SYMBOL(<global>).
                READ TABLE mt_compo WITH KEY name = <global>-name TRANSPORTING NO FIELDS.
                IF sy-subrc NE 0.
                  <global>-parisval = 'L'.
                ENDIF.
              ENDLOOP.
            ENDIF.
            global_set-program = ms_stack-program.
            global_set-globals_tab = mt_globals.
            global_set-glob_fill = abap_true.
            APPEND global_set TO mo_window->mt_globals_set.
          ENDIF.
        ENDIF.

        "re-reading the class attributes is expensive, so it happens on a
        "stack change and once after CLASS-DATA was switched on - the toggle
        "clears mv_class_read
        IF mo_tree_local->m_class_data IS NOT INITIAL
       AND ( mv_stack_changed = abap_true OR mv_class_read IS INITIAL ).
          read_class_globals( ).
          mv_class_read = abap_true.
        ENDIF.

      ENDIF.

      DATA(globals) = mt_globals.
      DATA(locals) = mt_locals.
      IF lv_mode IS NOT INITIAL.
        IF lt_targets IS INITIAL.
          CLEAR: globals, locals.
        ELSE.
          DELETE globals WHERE name NOT IN lt_targets.
          DELETE locals WHERE name NOT IN lt_targets.
        ENDIF.
      ENDIF.

      IF mo_tree_local->m_locals IS NOT INITIAL.
        "BREAK-POINT.
        LOOP AT locals INTO DATA(local).

          CASE local-parkind.
            WHEN 0.
              type = 'LOCAL'.
            WHEN 1.
              type = 'IMP'.
            WHEN OTHERS.
              type = 'EXP'.
          ENDCASE.

          read_root( EXPORTING i_name = local-name i_type = type ).
        ENDLOOP.

        READ TABLE mo_window->mt_locals_set
         WITH KEY program = ms_stack-program eventtype = ms_stack-eventtype eventname = ms_stack-eventname
         INTO DATA(locals_set).
        LOOP AT locals_set-mt_fs INTO DATA(fs).
          CHECK lv_mode IS INITIAL OR ( lt_targets IS NOT INITIAL AND fs-name IN lt_targets ).
          read_root( EXPORTING i_name = fs-name i_type = 'LOCAL' ).
        ENDLOOP.
      ENDIF.

      IF mo_tree_local->m_globals IS NOT INITIAL.

        LOOP AT globals INTO DATA(global)  WHERE parisval NE 'L'.
          read_root( EXPORTING i_name = global-name i_type = 'GLOBAL' ).
        ENDLOOP.
        READ TABLE mo_window->mt_globals_set WITH KEY program = ms_stack-program INTO DATA(globals_set).
        LOOP AT globals_set-mt_fs INTO fs.
          CHECK lv_mode IS INITIAL OR ( lt_targets IS NOT INITIAL AND fs-name IN lt_targets ).
          read_root( EXPORTING i_name = fs-name i_type = 'GLOBAL' ).
        ENDLOOP.

      ENDIF.
    ENDIF.

    "SYST / LDB variable snapshots are also heavy transfer_variable calls -
    "skip them too when Vars History is off, so the run does no per-step
    "variable value computation at all (this is the residual cost that made
    "the visualization run slow even with history switched off)
    IF mo_window->m_varhist IS NOT INITIAL.
      IF lv_mode = 'Reuse' OR lv_mode = 'Write' OR lv_mode = 'Skip'.
        "Plain conditions and assignments preserve the system fields.
      ELSEIF lv_mode = 'Call' OR lv_mode = 'Delete'.
        read_root( i_name = 'SYST-SUBRC' i_type = 'SYST' ).
      ELSEIF lv_mode = 'Do'.
        read_root( i_name = 'SYST-INDEX' i_type = 'SYST' ).
      ELSEIF lv_mode = 'Loop'.
        "Keep all other SYST entries from the baseline, including displayed ones.
        read_root( i_name = 'SYST-TABIX' i_type = 'SYST' ).
        read_root( i_name = 'SYST-SUBRC' i_type = 'SYST' ).
      ELSEIF mo_tree_local->m_syst IS NOT INITIAL.
        read_root( EXPORTING i_name = 'SYST' i_type = 'SYST' ).
      ELSE.
        "the System variables snapshot is off, but a few system fields are
        "the evidence itself: SY-SUBRC decides the branch after every
        "SELECT, READ, call and authority check, SY-DBCNT how many rows the
        "last database statement touched, SY-TABIX which row a READ or LOOP
        "is on, SY-INDEX which pass a DO/WHILE is in, and the message
        "fields carry what a failed call returned. Without them an
        "IF sy-subrc <> 0 in the source cannot be answered from the
        "recording, so they are recorded on their own. The tree still hides
        "them with the rest of SYST - this is about what is recorded, not
        "about what is displayed
        DATA(lr_syst_keep) = ctx_syst_keep( ).

        DELETE mo_tree_local->mt_vars WHERE leaf = 'SYST' AND name NOT IN lr_syst_keep.
        DELETE mt_state WHERE leaf = 'SYST' AND name NOT IN lr_syst_keep.

        LOOP AT lr_syst_keep INTO DATA(ls_syst_keep).
          read_root( EXPORTING i_name = ls_syst_keep-low i_type = 'SYST' ).
        ENDLOOP.
      ENDIF.

      IF mo_tree_local->m_ldb IS NOT INITIAL AND lv_reuse IS INITIAL.
        LOOP AT globals INTO global WHERE parisval = 'L'.
          read_root( EXPORTING i_name = global-name i_type = 'LDB' ).
        ENDLOOP.
      ENDIF.
      "A requested refresh has now been served.
      CLEAR m_update.
    ENDIF.

    GET TIME STAMP FIELD mv_vars_done.
    "check dependents variables.
    IF mt_selected_var IS NOT INITIAL.
      READ TABLE source-t_keytokens WITH KEY line = ms_stack_prev-line INTO DATA(keyword).
      LOOP AT keyword-tt_calls INTO DATA(call) WHERE event = 'FORM' AND name =  ms_stack-eventname.
        READ TABLE mt_selected_var WITH KEY name = call-outer TRANSPORTING NO FIELDS.
        IF sy-subrc = 0.
          APPEND INITIAL LINE TO mt_selected_var ASSIGNING FIELD-SYMBOL(<selected>).
          <selected>-name = call-inner.
        ENDIF.
      ENDLOOP.
    ENDIF.

    CLEAR: mo_window->m_show_step.
    mo_tree_imp->m_prg_info = mo_window->m_prg.

  ENDMETHOD.

  METHOD show_variables.
    FIELD-SYMBOLS: <hist> TYPE any,
                   <new>  TYPE any.

    DATA: rel     TYPE salv_de_node_relation,
          key     TYPE salv_de_node_key,
          o_tree  TYPE REF TO  zcl_smd_rtti_tree,
          var     TYPE zcl_smd_appl=>var_table,
          is_skip TYPE xfeld.
    IF mv_recurse = 0.
      "A history jump can remove variables that were visible at the previous stop.
      DATA lt_visible TYPE HASHED TABLE OF zcl_smd_appl=>var_table
                      WITH UNIQUE KEY leaf name.
      LOOP AT it_var ASSIGNING FIELD-SYMBOL(<reset>).
        CLEAR <reset>-done.
        INSERT <reset> INTO TABLE lt_visible.
      ENDLOOP.

      DATA lt_trees TYPE STANDARD TABLE OF REF TO zcl_smd_rtti_tree WITH EMPTY KEY.
      lt_trees = VALUE #( ( mo_tree_local ) ( mo_tree_exp ) ( mo_tree_imp ) ).
      LOOP AT lt_trees INTO DATA(lo_tree).
        DATA(lt_nodes) = lo_tree->mt_vars.
        LOOP AT lt_nodes INTO DATA(ls_node).
          READ TABLE lt_visible WITH TABLE KEY leaf = ls_node-leaf name = ls_node-name
            TRANSPORTING NO FIELDS.
          IF sy-subrc <> 0.
            lo_tree->delete_node( ls_node-key ).
          ENDIF.
        ENDLOOP.
      ENDLOOP.
    ENDIF.
    ADD 1 TO mv_recurse.

    mo_tree_imp->m_leaf =  'IMP'.
    mo_tree_exp->m_leaf =  'EXP'.

    rel = if_salv_c_node_relation=>last_child.

    LOOP AT it_var ASSIGNING FIELD-SYMBOL(<var>) WHERE done = abap_false.

      CASE <var>-leaf.

        WHEN 'LOCAL'.
          IF mo_tree_local->m_locals IS NOT INITIAL.
            mo_tree_local->m_leaf =  'LOCAL'.
            IF mo_tree_local->m_locals_key IS INITIAL.
              mo_tree_local->add_node( i_name = 'Locals' i_icon = CONV #( icon_life_events ) ).
            ELSE.
              mo_tree_local->main_node_key = mo_tree_local->m_locals_key.
            ENDIF.
          ELSE.
            CONTINUE.
          ENDIF.

        WHEN 'GLOBAL'.
          IF mo_tree_local->m_globals IS NOT INITIAL.
            mo_tree_local->m_leaf =  'GLOBAL'.
            IF mo_tree_local->m_globals_key IS INITIAL.
              mo_tree_local->add_node( i_name = 'Globals' i_icon = CONV #( icon_life_events ) ).
            ELSE.
              mo_tree_local->main_node_key = mo_tree_local->m_globals_key.
            ENDIF.
          ELSE.
            CONTINUE.
          ENDIF.

        WHEN 'LDB'.
          IF mo_tree_local->m_ldb IS NOT INITIAL.
            mo_tree_local->m_leaf =  'LDB'.
            IF mo_tree_local->m_ldb_key IS INITIAL.
              mo_tree_local->add_node( i_name = 'LDB' i_icon = CONV #( icon_life_events ) ).
            ELSE.
              mo_tree_local->main_node_key = mo_tree_local->m_ldb_key.
            ENDIF.
          ELSE.
            CONTINUE.
          ENDIF.

        WHEN 'SYST'.
          IF mo_tree_local->m_syst IS NOT INITIAL.
            mo_tree_local->m_leaf =  'SYST'.
            IF mo_tree_local->m_syst_key IS INITIAL.
              mo_tree_local->add_node( i_name = 'System variables' i_icon = CONV #( icon_life_events ) ).
             ELSE.
               mo_tree_local->main_node_key = mo_tree_local->m_syst_key.
            ENDIF.
          ELSE.
            CONTINUE.
          ENDIF.
        WHEN 'CLASS'.
          IF mo_tree_local->m_class_data IS NOT INITIAL.
            mo_tree_local->m_leaf =  'CLASS'.
            IF mo_tree_local->m_class_key IS INITIAL.
              mo_tree_local->add_node( i_name = 'Class-data global variables' i_icon = CONV #( icon_life_events ) ).
             ELSE.
               mo_tree_local->main_node_key = mo_tree_local->m_class_key.
            ENDIF.
          ELSE.
            CONTINUE.
          ENDIF.
      ENDCASE.

      READ TABLE mt_selected_var WITH KEY name = <var>-name ASSIGNING FIELD-SYMBOL(<sel>).
      IF sy-subrc = 0.

        IF <sel>-refval IS BOUND.
          ASSIGN <sel>-refval->* TO <hist>.
          ASSIGN <var>-ref->* TO <new>.

          IF <new> <> <hist>.
            <sel>-refval = <var>-ref.
            stop = abap_true.
          ENDIF.
        ELSE.
          <sel>-refval = <var>-ref.
        ENDIF.
      ENDIF.

      CASE <var>-leaf.
        WHEN 'IMP'.
          o_tree = mo_tree_imp.
        WHEN 'EXP'.
          o_tree = mo_tree_exp.
        WHEN OTHERS.
          o_tree = mo_tree_local.
      ENDCASE.

      IF <var>-parent IS NOT INITIAL.
        READ TABLE o_tree->mt_vars WITH KEY path = <var>-parent TRANSPORTING NO FIELDS.
        IF sy-subrc = 0.
          <var>-done = abap_true.
        ELSE.
          IF m_hide IS INITIAL.

            is_skip = abap_true.
            CONTINUE.
          ENDIF.
        ENDIF.
      ELSE.
        <var>-done = abap_true.
      ENDIF.

      READ TABLE o_tree->mt_vars WITH KEY path = <var>-parent INTO var.
      IF sy-subrc = 0.
        key = var-key.
      ELSE.
        key = o_tree->main_node_key.
      ENDIF.

      IF <var>-ref IS NOT INITIAL.
        o_tree->traverse(
          io_type_descr  = cl_abap_typedescr=>describe_by_data_ref( <var>-ref )
          i_parent_key  = key
          i_rel         = rel
          is_var         = <var>
          ir_up          = <var>-ref
          i_parent_calculated = CONV #( <var>-name ) ).
      ELSE.
        o_tree->traverse_obj(
          i_parent_key  = key
          i_rel         = rel
          is_var         = <var>
          ir_up          = <var>-ref
          i_parent_calculated = CONV #( <var>-name ) ).
      ENDIF.

    ENDLOOP.

    IF is_skip = abap_true.
      CLEAR is_skip.
      IF mv_recurse < 5.
        show_variables( CHANGING it_var = it_var ).
      ENDIF.
      set_selected_vars( ).
    ENDIF.
    SUBTRACT 1 FROM mv_recurse.
  ENDMETHOD.

  METHOD set_selected_vars.

    "the tree paints by variable name now - no walk over the control's nodes
    LOOP AT mt_selected_var INTO DATA(sel).
      mo_tree_local->paint_var( i_name  = sel-name
                                i_style = cl_gui_column_tree=>style_emphasized_b ).
    ENDLOOP.

    "the variable that stopped the run wins over a plain selection
    LOOP AT mt_stop_cause INTO DATA(cause).
      mo_tree_local->paint_var( i_name  = cause
                                i_style = cl_gui_column_tree=>style_emphasized_negative ).
    ENDLOOP.

  ENDMETHOD.

  METHOD hndl_script_buttons.

    IF m_is_find = abap_true.
      stop = abap_true.
      CLEAR m_is_find.
      IF mv_stop_reason IS INITIAL.
        mv_stop_reason = |a searched value or a selected variable changed { concat_lines_of( table = mt_stop_cause sep = `, ` ) }|.
      ENDIF.
      RETURN.
    ENDIF.

    "a break-point stops every recording, whatever button runs it
    IF mo_window->m_debug_button IS NOT INITIAL AND mo_window->m_debug_button <> 'F5'
   AND at_break( ) = abap_true.
      APPEND |#{ m_step } stop: breakpoint { mo_window->m_prg-include }:{ mo_window->m_prg-line }| TO mt_rfc_log.
      mv_stop_reason = |break-point at { mo_window->m_prg-include }:{ mo_window->m_prg-line }|.
      CLEAR: m_target_stack, m_f6_level.
      stop = abap_true.
      IF line_exists( mt_event_ends[ inclname = mo_window->m_prg-include line = mo_window->m_prg-line ] ).
        mv_stop_reason = |last statement of an event block, { mo_window->m_prg-include }:{ mo_window->m_prg-line }|.
        MESSAGE 'Last statement of the event: the next step may end the program and the debugger session' TYPE 'I'.
      ENDIF.
      RETURN.
    ENDIF.

    IF mo_window->m_debug_button = 'F5'.
      stop = abap_true.

    ELSEIF mo_window->m_debug_button = 'F6'.
      IF m_f6_level IS NOT INITIAL AND m_f6_level = ms_stack-stacklevel OR mo_window->m_history IS INITIAL.
        CLEAR m_f6_level.
        stop = abap_true.
      ENDIF.

    ELSEIF mo_window->m_debug_button = 'F6END'.
      IF mo_window->m_prg-flag_eoev IS NOT INITIAL AND m_target_stack = ms_stack-stacklevel.
        stop = abap_true.
      ENDIF.
    ELSEIF mo_window->m_debug_button = 'F7'.

      IF m_target_stack = ms_stack-stacklevel.
        CLEAR m_target_stack.
        stop = abap_true.
      ENDIF.

    ELSEIF mo_window->m_debug_button IS NOT INITIAL.
      IF mo_window->m_debug_button = 'F6BEG' AND m_target_stack = ms_stack-stacklevel.
        stop = abap_true.
      ENDIF.
    ELSE.
      stop = abap_true.
    ENDIF.

  ENDMETHOD.

  METHOD at_break.

    CHECK line_exists( mo_window->mt_breaks[ inclnamesrc = mo_window->m_prg-include
                                             linesrc     = mo_window->m_prg-line ] ).
    rv_stop = abap_true.
    LOOP AT mt_own_bps INTO DATA(ls_own) WHERE include = mo_window->m_prg-include
                                           AND line = mo_window->m_prg-line.
      IF ms_stack-stacklevel <= ls_own-level.
        rv_stop = abap_true.
        RETURN.
      ENDIF.
      rv_stop = abap_false.
    ENDLOOP.

  ENDMETHOD.

  METHOD is_z_or_custom_code.

    DATA lv_program TYPE progname.
    DATA lv_object TYPE tadir-obj_name.
    DATA lv_type TYPE tadir-object.
    DATA lv_component TYPE tdevc-dlvunit.

    rv_custom = boolc(    i_program+0(1) = 'Z'
                        OR i_program+0(1) = 'Y'
                        OR i_program+0(5) = 'SAPLZ'
                        OR i_program+0(5) = 'SAPLY' ).

    "user exits are includes of standard programs: Z*, Y* (ZX* of CMOD too)
    "and the *ZZ includes SAP leaves to the customer, such as MV45AFZZ. Not the
    "numbered ones: class pools (CL_X===CM0ZZ), generated code (/1BCWDY/S_...ZZ)
    IF rv_custom = abap_false AND i_include IS NOT INITIAL.
      DATA(lv_include) = to_upper( condense( CONV string( i_include ) ) ).
      rv_custom = boolc( lv_include CP 'Z*' OR lv_include CP 'Y*'
                        OR ( lv_include CP '*ZZ' AND lv_include NA '/=' ) ).
    ENDIF.
    IF rv_custom = abap_true.
      RETURN.
    ENDIF.

    lv_program = i_program.
    IF lv_program+0(1) <> '/' AND lv_program+0(5) <> 'SAPL/'.
      RETURN.
    ENDIF.

    READ TABLE mt_origins WITH TABLE KEY program = lv_program INTO DATA(ls_origin).
    IF sy-subrc = 0.
      rv_custom = ls_origin-custom.
      RETURN.
    ENDIF.

    "Function pools start with SAPL; class pools have '=' padding.
    IF lv_program+0(5) = 'SAPL/'.
      lv_object = lv_program+4.
      lv_type = 'FUGR'.
    ELSEIF lv_program CS '='.
      SPLIT lv_program AT '=' INTO lv_object DATA(lv_suffix).
      lv_type = 'CLAS'.
    ELSE.
      lv_object = lv_program.
      lv_type = 'PROG'.
    ENDIF.
    SELECT SINGLE p~dlvunit FROM tadir AS o
      INNER JOIN tdevc AS p ON p~devclass = o~devclass
      INTO lv_component
      WHERE o~pgmid = 'R3TR' AND o~object = lv_type AND o~obj_name = lv_object.
    IF sy-subrc = 0 AND lv_component = 'HOME'.
      rv_custom = abap_true.
    ENDIF.
    INSERT VALUE #( program = lv_program custom = rv_custom ) INTO TABLE mt_origins.

  ENDMETHOD.

  METHOD apply_profile.
    CLEAR profile.
    IF json IS NOT INITIAL.
      /ui2/cl_json=>deserialize( EXPORTING json        = json
      "PRETTY_NAME left out: old releases of /UI2/CL_JSON have no PRETTY_MODE
                                 CHANGING  data        = profile ).
    ENDIF.
    LOOP AT profile-record ASSIGNING FIELD-SYMBOL(<record>).
      <record> = to_upper( condense( <record> ) ).
    ENDLOOP.
    DELETE profile-record WHERE table_line IS INITIAL.
    LOOP AT profile-skip ASSIGNING FIELD-SYMBOL(<skip>).
      <skip> = to_upper( condense( <skip> ) ).
    ENDLOOP.
    DELETE profile-skip WHERE table_line IS INITIAL.
    LOOP AT profile-skip_events ASSIGNING FIELD-SYMBOL(<event>).
      <event>-name = to_upper( condense( <event>-name ) ).
      <event>-include = to_upper( condense( <event>-include ) ).
      IF <event>-include IS INITIAL OR <event>-line_from <= 0 OR <event>-line_to < <event>-line_from.
        CLEAR profile.
        detail = `Profile not taken: SKIP_EVENTS needs INCLUDE, LINE_FROM and LINE_TO; no profile is active`.
        RETURN.
      ENDIF.
    ENDLOOP.
    LOOP AT profile-variables ASSIGNING FIELD-SYMBOL(<variable>).
      <variable>-program = to_upper( condense( <variable>-program ) ).
      <variable>-routine = to_upper( condense( <variable>-routine ) ).
      <variable>-name = to_upper( condense( <variable>-name ) ).
    ENDLOOP.
    DELETE profile-variables WHERE name IS INITIAL.
    IF profile-depth < 0.
      CLEAR profile-depth.
    ENDIF.
    profile-table_rows = condense( profile-table_rows ).
    IF profile-table_rows IS NOT INITIAL AND profile-table_rows CN '0123456789'.
      CLEAR profile.
      detail = `Profile not taken: TABLE_ROWS must be a whole number; no profile is active`.
      RETURN.
    ENDIF.
    detail = profile_text( ).
  ENDMETHOD.

  METHOD profile_text.
    IF profile IS INITIAL.
      text = `no profile: everything recorded`.
      RETURN.
    ENDIF.
    DATA(recorded) = COND string( WHEN profile-record IS INITIAL THEN `all`
                                  ELSE concat_lines_of( table = profile-record sep = `, ` ) ).
    text = |profile: record { recorded }|.
    IF profile-skip IS NOT INITIAL.
      text = |{ text }; skip { concat_lines_of( table = profile-skip sep = `, ` ) }|.
    ENDIF.
    IF profile-skip_events IS NOT INITIAL.
      text = |{ text }; events passed|.
      LOOP AT profile-skip_events INTO DATA(event).
        text = |{ text } { event-name } { event-include }:{ event-line_from }-{ event-line_to }|.
      ENDLOOP.
    ENDIF.
    IF profile-depth > 0.
      text = |{ text }; depth { profile-depth }|.
    ENDIF.
    IF profile-skip_rfc = abap_true.
      text = |{ text }; RFC calls stepped over|.
    ENDIF.
    IF profile-table_rows IS NOT INITIAL.
      text = COND #( WHEN CONV i( profile-table_rows ) = 0 THEN |{ text }; no tables read|
                     ELSE |{ text }; tables of at most { profile-table_rows } rows read| ).
    ENDIF.
    IF profile-form_globals = abap_true.
      text = |{ text }; globals read in FORM routines too|.
    ENDIF.
    IF profile-variables IS NOT INITIAL.
      text = |{ text }; { lines( profile-variables ) } variables read, no others|.
    ENDIF.
  ENDMETHOD.

  METHOD trace_rules.

    rt_text = VALUE #(
      ( `Analyse the trace first. It is runtime evidence; the source is not. Compare the code with the ordered` )
      ( `value transitions and look for the first wrong value or broken invariant.` )
      ( `The values of a step are those BEFORE its line ran. What a line changed is listed at a later step, as a` )
      ( `rule the next one of the same call. What the last recorded line did is not in the recording.` )
      ( `Only changes are listed: carry the last listed value forward within the same call.` )
      ( `A value you work out yourself by re-reading the ABAP is source-reading, not evidence. Name the step, the` )
      ( `variable and the value that prove what you claim, or say that the recording does not prove it.` )
      ( `The recording can be partial: code that is not listed may still have run. Its limits, as set at export:` ) ).
    DATA(lv_fixed) = lines( rt_text ).

    IF mo_window IS BOUND.
      IF mo_window->m_zcode IS NOT INITIAL.
        APPEND `- only custom code is recorded; standard SAP code between the steps ran without being listed` TO rt_text.
      ENDIF.
      IF mo_window->mv_stack_depth >= 0.
        APPEND |- calls more than { mo_window->mv_stack_depth } levels below the block a run started in are not recorded| TO rt_text.
      ENDIF.
      IF mo_window->m_skip_rfc IS NOT INITIAL.
        APPEND `- calls with DESTINATION are stepped over` TO rt_text.
      ENDIF.
      IF mo_window->m_skip_submit IS NOT INITIAL.
        APPEND `- reports started with SUBMIT are stepped over` TO rt_text.
      ENDIF.
      IF mo_window->m_varhist IS INITIAL.
        APPEND `- variables are not recorded` TO rt_text.
      ELSEIF mo_window->m_version IS INITIAL.
        APPEND `- values are read by the fast engine, which can miss changes` TO rt_text.
      ENDIF.
      IF mo_window->mv_table_rows >= 0.
        APPEND |- tables with more than { mo_window->mv_table_rows } rows are not read: their last listed value may be out of date| TO rt_text.
      ENDIF.
    ENDIF.
    IF profile IS NOT INITIAL.
      APPEND |- { profile_text( ) }| TO rt_text.
    ENDIF.
    IF plan( )->is_active( ) = abap_true.
      APPEND `- a recording plan is active, see below` TO rt_text.
    ENDIF.
    IF lines( rt_text ) = lv_fixed.
      APPEND `- none known` TO rt_text.
    ENDIF.

  ENDMETHOD.

  METHOD trace_stop_text.

    DATA(ls_stop) = trace_stop( 0 ).
    text = |Recording stopped at step { ls_stop-step }: { ls_stop-reason }.|.

  ENDMETHOD.

  METHOD trace_task.

    rt_text = VALUE #(
      ( `## Task` )
      ( `Problem: <not given: ask the user what is wrong and what was expected, or report the first inconsistency>` )
      ( `Answer with:` )
      ( `1. the cause: routine and line` )
      ( `2. the evidence: step, variable, value` )
      ( `3. the fix you suggest` )
      ( `4. what the recording does not prove` ) ).

  ENDMETHOD.

  METHOD in_profile.
    DATA objects TYPE string_table.
    result = abap_true.
    CHECK frame-stacklevel > base.
    IF profile-depth > 0 AND frame-stacklevel > base + profile-depth.
      result = abap_false.
      RETURN.
    ENDIF.
    CHECK profile-record IS NOT INITIAL OR profile-skip IS NOT INITIAL.
    DATA(program) = to_upper( frame-program ).
    APPEND program TO objects.
    APPEND to_upper( frame-include ) TO objects.
    "a class pool ZCL_X=====...CP gives the class, SAPLZFG the function group
    IF strlen( program ) = 32 AND substring( val = program off = 30 len = 2 ) = `CP`.
      DATA(class_name) = substring_before( val = program sub = `=` ).
      IF class_name IS INITIAL.
        class_name = substring( val = program len = 30 ).
      ENDIF.
      APPEND class_name TO objects.
    ELSEIF strlen( program ) > 4 AND substring( val = program len = 4 ) = `SAPL`.
      DATA(group) = substring( val = program off = 4 ).
      APPEND group TO objects.
    ENDIF.
    IF frame-eventtype = 'FUNCTION'.
      APPEND to_upper( frame-eventname ) TO objects.
    ENDIF.
    "a routine by its owner: CLASS=>METHOD (a local class by its own name,
    "a global one by its pool), PROGRAM=>FORM, GROUP=>FORM for a function
    "group; a local class alone too
    DATA(owner) = to_upper( local_class ).
    IF owner IS NOT INITIAL.
      APPEND owner TO objects.
    ELSEIF class_name IS NOT INITIAL.
      owner = class_name.
    ELSEIF group IS NOT INITIAL.
      owner = group.
    ELSE.
      owner = program.
    ENDIF.
    IF ( frame-eventtype = 'METHOD' OR frame-eventtype = 'FORM' ) AND frame-eventname IS NOT INITIAL.
      APPEND |{ owner }=>{ to_upper( frame-eventname ) }| TO objects.
    ENDIF.
    LOOP AT profile-skip INTO DATA(skip_mask).
      LOOP AT objects TRANSPORTING NO FIELDS WHERE table_line CP skip_mask.
        result = abap_false.
        RETURN.
      ENDLOOP.
    ENDLOOP.
    CHECK profile-record IS NOT INITIAL.
    LOOP AT profile-record INTO DATA(record_mask).
      LOOP AT objects TRANSPORTING NO FIELDS WHERE table_line CP record_mask.
        RETURN.
      ENDLOOP.
    ENDLOOP.
    result = abap_false.
  ENDMETHOD.

  METHOD load_profile.
    DATA lines TYPE string_table.
    DATA(text) = condense( source ).
    IF text IS INITIAL OR to_upper( text ) = `OFF`.
      detail = apply_profile( `` ).
      RETURN.
    ENDIF.
    IF text(1) = `{`.
      detail = apply_profile( text ).
      RETURN.
    ENDIF.
    cl_gui_frontend_services=>gui_upload(
      EXPORTING filename = text filetype = 'ASC' codepage = '4110'
      CHANGING data_tab = lines
      EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      detail = |Profile { text } not read; the profile is unchanged|.
      RETURN.
    ENDIF.
    detail = apply_profile( concat_lines_of( table = lines sep = ` ` ) ).
  ENDMETHOD.

  METHOD plan.

    IF mo_plan IS NOT BOUND.
      mo_plan = NEW #( ).
    ENDIF.
    ro_plan = mo_plan.

  ENDMETHOD.

  METHOD join_stack.

    DATA lt_frames TYPE zcl_smd_rfc_stack=>tt_frames.

    MOVE-CORRESPONDING ct_stack TO lt_frames.

    IF mo_rfc_stack IS NOT BOUND.
      mo_rfc_stack = NEW #( ).
    ENDIF.
    DATA(lv_call) = i_call.
    IF mo_window IS BOUND AND i_call IS NOT SUPPLIED.
      lv_call = remote_call( ).
    ENDIF.
    DATA(lv_called) = mo_rfc_stack->is_called( ).
    mo_rfc_stack->follow( it_stack = lt_frames i_call = lv_call ).

    "only the ways in and out, the steps between them are in the recording
    IF ( lv_call IS NOT INITIAL OR mo_rfc_stack->is_called( ) <> lv_called OR mo_rfc_stack->is_bottom( ) = abap_true )
   AND lines( mt_rfc_log ) < 300.
      READ TABLE ct_stack INDEX 1 INTO DATA(ls_top).
      APPEND |after #{ m_step } { mv_last_command }: level { ls_top-stacklevel } as { mo_rfc_stack->level( CONV i( ls_top-stacklevel ) ) }| &&
             | { ls_top-eventtype } { ls_top-eventname } { ls_top-program } { ls_top-include }:{ ls_top-line }| TO mt_rfc_log.
    ENDIF.
    LOOP AT ct_stack ASSIGNING FIELD-SYMBOL(<frame>).
      <frame>-stacklevel = mo_rfc_stack->level( CONV i( <frame>-stacklevel ) ).
    ENDLOOP.

    IF mv_rfc_bridge = abap_true AND ct_stack IS NOT INITIAL.
      DATA(ls_after) = ct_stack[ 1 ].
      APPEND |RFC bridge { mv_last_command } -> { ls_after-eventtype } { ls_after-include }:{ ls_after-line }| TO mt_rfc_log.
    ENDIF.
    mv_rfc_bridge = zcl_smd_rfc_stack=>bridge_pair( lt_frames ).
    IF mt_returns IS NOT INITIAL AND ct_stack IS NOT INITIAL.
      DATA(ls_guard) = mt_returns[ lines( mt_returns ) ].
      DATA(ls_here) = ct_stack[ 1 ].
      IF mv_rfc_bridge = abap_false.
        "Some kernels expose only the RFC frame at the caller's level.
        mv_rfc_bridge = zcl_smd_rfc_stack=>at_bridge( guard = ls_guard top = CORRESPONDING #( ls_here )
                                                     line = CONV i( ls_here-line ) ).
      ENDIF.
      IF zcl_smd_rfc_stack=>returned( guard = ls_guard top = CORRESPONDING #( ls_here )
                                     line = CONV i( ls_here-line ) ) = abap_true.
        CLEAR mv_rfc_bridge.
        mv_return_hit = abap_true.
        APPEND |RFC #{ ls_guard-step } returned via { mv_last_command } to { ls_here-include }:{ ls_here-line }| TO mt_rfc_log.
        release_return( i_last_only = abap_true ).
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD remote_call.
    CHECK mv_rfc_bridge = abap_false. "The waiting caller is not a new call.

    DATA ls_step TYPE zcl_smd_appl=>t_step_counter.
    IF mv_unrecorded = abap_true.
      MOVE-CORRESPONDING ms_stack TO ls_step.
      ls_step-step = m_step.
    ELSE.
      READ TABLE mt_steps INDEX lines( mt_steps ) INTO ls_step.
      CHECK sy-subrc = 0.
    ENDIF.
    READ TABLE mo_window->mt_source WITH KEY include = ls_step-include INTO DATA(ls_source).
    CHECK sy-subrc = 0 AND ls_source-scan IS BOUND.
    READ TABLE ls_source-t_keytokens WITH KEY line = ls_step-line INTO DATA(ls_call).
    CHECK sy-subrc = 0 AND ls_call-name = 'CALL' AND ls_call-from > 0.
    READ TABLE ls_source-scan->tokens INDEX ls_call-from + 1 INTO DATA(ls_kind).
    CHECK sy-subrc = 0 AND ls_kind-str = 'FUNCTION'.
    "Skip the function name and ignore parameters named DESTINATION.
    DATA(lv_start) = ls_call-from + 3.
    LOOP AT ls_source-scan->tokens INTO DATA(ls_token) FROM lv_start TO ls_call-to.
      CASE ls_token-str.
        WHEN 'EXPORTING' OR 'IMPORTING' OR 'CHANGING' OR 'TABLES' OR 'EXCEPTIONS'
          OR 'PARAMETER-TABLE' OR 'EXCEPTION-TABLE'.
          EXIT.
      ENDCASE.
      IF ls_token-str = 'DESTINATION'.
        rv_call = |{ ls_step-step }|.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD at_submit.

    "the statement the program stands at, not yet executed, starts another report
    READ TABLE mo_window->mt_source WITH KEY include = ms_stack-include INTO DATA(ls_source).
    CHECK sy-subrc = 0.
    READ TABLE ls_source-t_keytokens WITH KEY line = ms_stack-line INTO DATA(ls_statement).
    rv_submit = boolc( sy-subrc = 0 AND ls_statement-name = 'SUBMIT' ).

  ENDMETHOD.

  METHOD stop_before_rfc.
    CHECK mo_window->m_stop_rfc IS NOT INITIAL.
    CHECK remote_call( ) IS NOT INITIAL.
    rv_stop = abap_true.
  ENDMETHOD.

  METHOD catch_return.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.
    DATA lt_statements TYPE zcl_smd_rfc_stack=>tt_statements.
    rv_safe = abap_true.
    CHECK remote_call( ) IS NOT INITIAL.
    "Use the existing F6 fallback without installing a return breakpoint.
    IF mo_window->m_skip_rfc IS NOT INITIAL AND
       ( mo_window->m_stop_rfc IS INITIAL OR mo_window->m_debug_button <> 'F5' OR mv_live_running = abap_true ).
      rv_safe = abap_false.
      RETURN.
    ENDIF.
    READ TABLE mo_window->mt_source WITH KEY include = ms_stack-include INTO DATA(ls_source).
    MOVE-CORRESPONDING ls_source-t_keytokens TO lt_statements.
    rv_safe = arm_return( caller = ms_stack call_id = m_step statements = lt_statements ).
  ENDMETHOD.

  METHOD arm_return.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.
    DATA ls_target TYPE tpda_scr_bp_srcline.
    rv_safe = abap_true.
    CHECK NOT line_exists( mt_returns[ step = call_id ] ).
    CLEAR rv_safe.
    DATA ls_guard TYPE zcl_smd_rfc_stack=>ts_guard.
    ls_guard-step = call_id.
    ls_guard-caller = CORRESPONDING #( caller ).
    ls_guard-call_line = caller-line.
    DATA(lt_lines) = zcl_smd_rfc_stack=>next_lines( it_statements = statements i_line = CONV i( caller-line ) ).
    LOOP AT lt_lines INTO DATA(lv_line).
      TRY.
          DATA(lt_breaks) = cl_tpda_script_bp_services=>get_all_bps( ).
          "a break-point of the user there does the same and stays
          IF line_exists( lt_breaks[ inclnamesrc = caller-include linesrc = lv_line ] ).
            APPEND lv_line TO ls_guard-targets.
            APPEND |RFC #{ call_id } existing breakpoint at { caller-include }:{ lv_line }| TO mt_rfc_log.
            CONTINUE.
          ENDIF.
          ls_target-progname = caller-program.
          ls_target-inclname = caller-include.
          ls_target-line = lv_line.
          DATA(lv_id) = cl_tpda_script_bp_services=>set_bp_source(
            p_source = ls_target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
          IF lv_id > 0.
            APPEND lv_id TO ls_guard-owned.
            INSERT VALUE #( id = lv_id include = caller-include line = lv_line level = caller-stacklevel ) INTO TABLE mt_own_bps.
            APPEND lv_line TO ls_guard-targets.
          ENDIF.
          APPEND |return of #{ call_id } is awaited at { caller-include }:{ lv_line }, break-point { lv_id }| TO mt_rfc_log.
        CATCH cx_root INTO DATA(lo_error).
          APPEND |return of #{ call_id }: no break-point at { caller-include }:{ lv_line }, { lo_error->get_text( ) }| TO mt_rfc_log.
      ENDTRY.
    ENDLOOP.

    IF ls_guard-targets IS NOT INITIAL.
      APPEND ls_guard TO mt_returns.
      rv_safe = abap_true.
    ELSE.
      APPEND |RFC #{ call_id }: no return breakpoint, stepping over with F6| TO mt_rfc_log.
    ENDIF.
  ENDMETHOD.

  METHOD release_return.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.
    WHILE mt_returns IS NOT INITIAL.
      DATA(lv_last) = lines( mt_returns ).
      DATA(ls_guard) = mt_returns[ lv_last ].
      LOOP AT ls_guard-owned INTO DATA(lv_id).
        DELETE mt_own_bps WHERE id = lv_id.
        TRY.
            cl_tpda_script_bp_services=>delete_bp( lv_id ).
          CATCH cx_root INTO DATA(lo_error).
            APPEND |RFC #{ ls_guard-step } breakpoint { lv_id }: { lo_error->get_text( ) }| TO mt_rfc_log.
        ENDTRY.
      ENDLOOP.
      DELETE mt_returns INDEX lv_last.
      IF i_last_only = abap_true.
        EXIT.
      ENDIF.
    ENDWHILE.
  ENDMETHOD.

  METHOD leave_block.

    CHECK mv_ended = abap_false.
    current_level( ). "where the last step led to, recorded or not
    CHECK mv_return_hit = abap_false.
    IF mv_rfc_bridge = abap_true.
      cross_rfc_bridge( ).
      RETURN.
    ENDIF.
    IF mo_rfc_stack IS BOUND AND mo_rfc_stack->is_bottom( ) = abap_true.
      step_into( ).
    ELSE.
      f7( ).
    ENDIF.

  ENDMETHOD.

  METHOD cross_rfc_bridge.
    "The RFC pseudo-frame can remain visible for another debugger stop.
    "Let the normal recording loop count each advance and check breakpoints.
    IF mv_bridge_repeats >= 4.
      APPEND |after #{ m_step } RFC frame unchanged after four F5 commands| TO mt_rfc_log.
      CLEAR: is_step, mv_bridge_repeats.
      RETURN.
    ENDIF.
    "Never step out of the suspended caller. Record the next stop before
    "the Only-Z loop can issue another command against a different stack.
    APPEND |after #{ m_step } RFC bridge: sending F5| TO mt_rfc_log.
    CLEAR is_step.
    step_into( ).
    IF is_step = abap_true.
      current_level( ).
      IF mv_rfc_bridge = abap_true.
        ADD 1 TO mv_bridge_repeats.
      ELSE.
        CLEAR mv_bridge_repeats.
      ENDIF.
    ELSE.
      APPEND |RFC bridge F5 did not advance| TO mt_rfc_log.
    ENDIF.
    mv_return_hit = abap_true.
  ENDMETHOD.

  METHOD step_into.

    mv_last_command = `F5`.
    debug_command( cl_tpda_script_debugger_ctrl=>debug_step_into ).

  ENDMETHOD.

  METHOD debug_command.

    "DEBUGGER_CONTROLLER->DEBUG_STEP ends the debugger session as soon as the
    "debuggee ends, and this window and the unsaved recording go with it. The
    "same kernel call through an own controller raises instead, so the last
    "recorded step stays on screen to be saved. The MCP script does the same.
    CHECK mv_ended = abap_false.
    IF mo_control IS NOT BOUND.
      CREATE OBJECT mo_control.
    ENDIF.
    TRY.
        mo_control->if_tpda_control~debug_step( cmd = i_command ).
        is_step = abap_true.
      CATCH cx_tpda_sys_comm_dbgsessionend.
        CLEAR is_step.
        mv_ended = abap_true.
        mv_stop_reason = `the program ended, by its last statement or a short dump: the debugger does not say which`.
        APPEND |after #{ m_step } { mv_last_command }: the program ended| TO mt_rfc_log.
        RETURN.
      CATCH cx_tpda_sys_rtctrl_status.
        "raised only after a command that succeeded: it says why the program
        "stopped, such as a break-point, which can be on the same line again
        is_step = abap_true.
      CATCH cx_static_check cx_dynamic_check INTO DATA(lo_failure).
        CLEAR is_step.
        APPEND |after #{ m_step } { mv_last_command }: { lo_failure->get_text( ) }| TO mt_rfc_log.
        RETURN.
    ENDTRY.
    cl_tpda_ctrl_handler=>raise_event_script_action( p_cmd = i_command ).

  ENDMETHOD.

  METHOD path_step.

    CHECK mv_ended = abap_false AND mo_window->mv_rec_paused = abap_false.
    GET TIME STAMP FIELD mv_arrived.
    CLEAR mv_snapshot_ready.
    mv_last_command = `PATH`.
    is_step = abap_true.
    run_script( ).
    finish_timing( ).
    "set again where SAP names no source for the stop: then it is not in the recording
    IF is_step IS INITIAL.
      rv_step = m_step.
    ENDIF.
    start_timing( ).

  ENDMETHOD.

  METHOD program_ended.

    "The debuggee is gone, the session is not. Everything here works on the
    "recording: a call to the debugger, breakpoints included, would end the
    "session and close the window.
    CLEAR: mv_suppress_stack, mv_live_running, m_target_stack, m_f6_level, m_depth_base, m_stop_base, m_run_base.
    IF mt_steps IS INITIAL.
      MESSAGE 'The program has ended. Nothing was recorded.' TYPE 'I'.
      RETURN.
    ENDIF.
    DATA(lv_last) = lines( mt_steps ).
    READ TABLE mt_steps INDEX lv_last ASSIGNING FIELD-SYMBOL(<ls_last>).
    "the last statement is a stop of its own: history replay ends on it
    <ls_last>-last = abap_true.
    backup_trace( force_save = abap_true ).
    goto_hist_step( <ls_last>-step ).
    DATA(lv_text) = |The program has ended. Step { <ls_last>-step }, { <ls_last>-include } line { <ls_last>-line }, | &&
                    |was its last statement and is shown now. This window stays open until you close it: | &&
                    |save the trace first (Save ACE JSON or Save TXT).|.
    MESSAGE lv_text TYPE 'I'.

  ENDMETHOD.

  METHOD current_level.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.

    DATA lt_stack TYPE zcl_smd_appl=>tt_stack.

    TRY.
        DATA(lt_frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
        MOVE-CORRESPONDING lt_frames TO lt_stack.
        join_stack( CHANGING ct_stack = lt_stack ).
        READ TABLE lt_stack INDEX 1 INTO DATA(ls_top).
        IF sy-subrc = 0.
          rv_level = ls_top-stacklevel.
        ENDIF.
      CATCH cx_root.
        CLEAR rv_level.
    ENDTRY.

  ENDMETHOD.

  METHOD plan_reads.
    "Tokens of one executed statement, or the header of a loop back edge.
    CLEAR: et_names, ev_mode.
    CHECK it_words IS NOT INITIAL.
    DATA(lv_first) = it_words[ 1 ].
    DATA lv_target TYPE string.
    DATA lv_prev TYPE string.
    DATA lv_kind TYPE string.
    DATA lv_next TYPE string.
    "A stepped-over call can also have explicit results inside an expression.
    DATA lv_outputs TYPE abap_bool.

    DATA lv_bind TYPE string.
    LOOP AT it_words INTO DATA(lv_arg).
      CASE lv_arg.
        WHEN 'IMPORTING' OR 'CHANGING' OR 'RECEIVING' OR 'TABLES'.
          lv_outputs = abap_true.
        WHEN 'EXPORTING' OR 'EXCEPTIONS' OR ')'.
          CLEAR lv_outputs.
        WHEN OTHERS.
          IF lv_outputs = abap_true AND lv_prev = '='.
            lv_bind = lv_arg.
            IF lv_bind CP 'DATA(*)'.
              REPLACE FIRST OCCURRENCE OF 'DATA(' IN lv_bind WITH ''.
              REPLACE FIRST OCCURRENCE OF ')' IN lv_bind WITH ''.
            ENDIF.
            SPLIT lv_bind AT '-' INTO lv_target lv_next.
            APPEND VALUE #( sign = 'I' option = 'EQ' low = lv_target ) TO et_names.
          ENDIF.
      ENDCASE.
      lv_prev = lv_arg.
    ENDLOOP.
    CLEAR lv_prev.
    CASE lv_first.
      WHEN 'IF' OR 'ELSEIF' OR 'ELSE' OR 'ENDIF' OR 'ENDCASE' OR 'CHECK'.
        ev_mode = 'Reuse'.
        RETURN.
      WHEN 'LOOP'.
        CHECK lines( it_words ) >= 5 AND it_words[ 2 ] = 'AT'.
        CHECK it_words[ 4 ] = 'ASSIGNING' OR it_words[ 4 ] = 'INTO'.
        CHECK lines( it_words ) = 5 OR it_words[ 6 ] = 'WHERE'.
        LOOP AT it_words INTO DATA(lv_word) FROM 6.
          CHECK lv_word = 'GROUP' OR lv_word = 'REFERENCE' OR lv_word = 'ASSIGNING' OR lv_word = 'INTO'.
          RETURN.
        ENDLOOP.
        lv_target = it_words[ 5 ].
        lv_kind = 'Loop'.
      WHEN 'DO'.
        "ENDDO and EXIT also use this header. Fast recording deliberately
        "omits implicit writes back to FROM/NEXT; Beta reads the full state.
        CLEAR et_names.
        LOOP AT it_words INTO lv_word.
          IF lv_prev = 'VARYING'.
            IF lv_word CN 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-' OR lv_word CS '--'.
              CLEAR et_names.
              RETURN.
            ENDIF.
            SPLIT lv_word AT '-' INTO lv_target lv_next.
            READ TABLE et_names WITH KEY low = lv_target TRANSPORTING NO FIELDS.
            IF sy-subrc <> 0.
              APPEND VALUE #( sign = 'I' option = 'EQ' low = lv_target ) TO et_names.
            ENDIF.
          ENDIF.
          lv_prev = lv_word.
        ENDLOOP.
        ev_mode = 'Do'.
        RETURN.
      WHEN 'CLEAR' OR 'UNASSIGN'.
        CHECK lines( it_words ) >= 2.
        lv_target = it_words[ 2 ].
        lv_kind = 'Write'.
      WHEN 'DELETE'.
        CHECK lines( it_words ) >= 3 AND it_words[ 3 ] = 'WHERE'.
        lv_target = it_words[ 2 ].
        lv_kind = 'Delete'.
      WHEN 'MOVE-CORRESPONDING' OR 'MOVE'.
        CHECK lines( it_words ) = 4 AND it_words[ 3 ] = 'TO'.
        lv_target = it_words[ 4 ].
        lv_kind = 'Write'.
      WHEN OTHERS.
        IF lines( it_words ) < 3 OR it_words[ 2 ] <> '='.
          IF lv_first = 'CALL' OR lv_first CS '->' OR lv_first CS '=>' OR lv_first CP '*('.
            ev_mode = 'Call'.
          ENDIF.
          RETURN.
        ENDIF.
        lv_target = lv_first.
        lv_kind = 'Write'.
    ENDCASE.
    IF lv_target CP 'DATA(*)'.
      REPLACE FIRST OCCURRENCE OF 'DATA(' IN lv_target WITH ''.
      REPLACE FIRST OCCURRENCE OF ')' IN lv_target WITH ''.
    ENDIF.
    IF lv_first = 'UNASSIGN' OR ( lv_kind = 'Loop' AND it_words[ 4 ] = 'ASSIGNING' ).
      CHECK lv_target CP '<*>'.
    ELSE.
      CHECK lv_target CO 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-' AND lv_target NS '->'.
      lv_bind = lv_target.
      SPLIT lv_bind AT '-' INTO lv_target lv_next.
    ENDIF.
    CHECK lv_target IS NOT INITIAL AND lv_target <> 'SY' AND lv_target <> 'SYST'.
    APPEND VALUE #( sign = 'I' option = 'EQ' low = lv_target ) TO et_names.
    ev_mode = lv_kind.
  ENDMETHOD.

  METHOD left_base.

    "a crossing of an RFC bridge or a confirmed return can show a stack that
    "SAP numbered anew; the break-points of ARM_CALLER_GUARD cover those
    CHECK m_stop_base > 0 AND mv_ended = abap_false
      AND mv_rfc_bridge = abap_false AND mv_return_hit = abap_false.
    DATA(lv_level) = current_level( ).
    CHECK lv_level > 0 AND lv_level < m_stop_base.
    APPEND |after #{ m_step } stop: left starting level { m_stop_base } at { lv_level }| TO mt_rfc_log.
    mv_stop_reason = `the block the run started in is over`.
    mv_left_level = m_stop_base.
    release_caller_guard( ).
    CLEAR: m_target_stack, m_f6_level, m_depth_base, m_stop_base.
    rv_left = abap_true.

  ENDMETHOD.

  METHOD arm_caller_guard.

    DATA ls_target TYPE tpda_scr_bp_srcline.
    DATA lt_statements TYPE zcl_smd_rfc_stack=>tt_statements.

    CHECK mv_ended = abap_false AND m_stop_base > 1.
    release_caller_guard( ).
    READ TABLE mo_window->mt_stack WITH KEY stacklevel = m_stop_base - 1 INTO DATA(ls_caller).
    CHECK sy-subrc = 0.
    READ TABLE mo_window->mt_source WITH KEY include = ls_caller-include INTO DATA(ls_source).
    IF sy-subrc <> 0.
      zcl_smd_source_parser=>parse_tokens( i_program = ls_caller-include io_debugger = me ).
      READ TABLE mo_window->mt_source WITH KEY include = ls_caller-include INTO ls_source.
    ENDIF.
    IF sy-subrc <> 0.
      APPEND |caller guard { ls_caller-include }: source not available| TO mt_rfc_log.
      RETURN.
    ENDIF.
    MOVE-CORRESPONDING ls_source-t_keytokens TO lt_statements.
    DATA(lt_lines) = zcl_smd_rfc_stack=>next_lines( it_statements = lt_statements i_line = CONV i( ls_caller-line ) ).
    DATA(lt_breaks) = cl_tpda_script_bp_services=>get_all_bps( ).
    LOOP AT lt_lines INTO DATA(lv_line).
      "a break-point of the user there does the same and stays
      CHECK NOT line_exists( lt_breaks[ inclnamesrc = ls_caller-include linesrc = lv_line ] ).
      CLEAR ls_target.
      ls_target-progname = ls_caller-program.
      ls_target-inclname = ls_caller-include.
      ls_target-line = lv_line.
      TRY.
          DATA(lv_id) = cl_tpda_script_bp_services=>set_bp_source(
            p_source = ls_target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
          IF lv_id > 0.
            APPEND lv_id TO mt_guard_bps.
            INSERT VALUE #( id = lv_id include = ls_caller-include line = lv_line level = ls_caller-stacklevel ) INTO TABLE mt_own_bps.
          ENDIF.
          APPEND |caller guard { ls_caller-include }:{ lv_line }, break-point { lv_id }| TO mt_rfc_log.
        CATCH cx_root INTO DATA(lo_error).
          APPEND |caller guard { ls_caller-include }:{ lv_line }: { lo_error->get_text( ) }| TO mt_rfc_log.
      ENDTRY.
    ENDLOOP.

  ENDMETHOD.

  METHOD release_caller_guard.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.
    LOOP AT mt_guard_bps INTO DATA(lv_id).
      DELETE mt_own_bps WHERE id = lv_id.
      TRY.
          cl_tpda_script_bp_services=>delete_bp( lv_id ).
        CATCH cx_root INTO DATA(lo_error).
          APPEND |caller guard break-point { lv_id }: { lo_error->get_text( ) }| TO mt_rfc_log.
      ENDTRY.
    ENDLOOP.
    CLEAR mt_guard_bps.

  ENDMETHOD.

  METHOD arm_event_ends.

    DATA ls_target TYPE tpda_scr_bp_srcline.

    CHECK mv_ended = abap_false.
    LOOP AT mo_window->mt_stack INTO DATA(ls_frame) WHERE eventtype = 'EVENT'.
      CHECK NOT line_exists( mt_event_armed[ table_line = ls_frame-include ] ).
      INSERT ls_frame-include INTO TABLE mt_event_armed.
      READ TABLE mo_window->mt_source WITH KEY include = ls_frame-include INTO DATA(ls_source).
      IF sy-subrc <> 0.
        zcl_smd_source_parser=>parse_tokens( i_program = ls_frame-include io_debugger = me ).
        READ TABLE mo_window->mt_source WITH KEY include = ls_frame-include INTO ls_source.
      ENDIF.
      IF sy-subrc <> 0 OR ls_source-scan IS NOT BOUND.
        APPEND |event ends of { ls_frame-include }: source not available| TO mt_rfc_log.
        CONTINUE.
      ENDIF.
      DATA(lt_breaks) = cl_tpda_script_bp_services=>get_all_bps( ).
      "structure type E: an event block, from its keyword to its last statement
      LOOP AT ls_source-scan->structures INTO DATA(ls_struc) WHERE type = 'E'.
        CHECK ls_struc-stmnt_to > ls_struc-stmnt_from.
        READ TABLE ls_source-scan->statements INDEX ls_struc-stmnt_to INTO DATA(ls_stmnt).
        CHECK sy-subrc = 0.
        READ TABLE ls_source-scan->tokens INDEX ls_stmnt-from INTO DATA(ls_token).
        CHECK sy-subrc = 0.
        CLEAR ls_target.
        ls_target-progname = ls_frame-program.
        ls_target-inclname = ls_frame-include.
        ls_target-line = ls_token-row.
        INSERT ls_target INTO TABLE mt_event_ends.
        "a break-point of the user there does the same and stays
        CHECK NOT line_exists( lt_breaks[ inclnamesrc = ls_target-inclname linesrc = ls_target-line ] ).
        TRY.
            DATA(lv_id) = cl_tpda_script_bp_services=>set_bp_source(
              p_source = ls_target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
            APPEND |event end { ls_target-inclname }:{ ls_target-line }, break-point { lv_id }| TO mt_rfc_log.
          CATCH cx_root INTO DATA(lo_error).
            APPEND |event end { ls_target-inclname }:{ ls_target-line }: { lo_error->get_text( ) }| TO mt_rfc_log.
        ENDTRY.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.

  METHOD may_call.

    IF io_scan IS NOT BOUND OR i_from < 1.
      rv_call = abap_true.
      RETURN.
    ENDIF.
    LOOP AT io_scan->tokens INTO DATA(ls_token) FROM i_from TO i_to.
      CHECK ls_token-type <> 'C' AND ls_token-str NP '"*'.
      IF ls_token-str CA '(' AND ls_token-str <> '(' AND ls_token-str <> 'LINES('
         AND ls_token-str <> 'LINE_EXISTS(' AND ls_token-str <> 'LINE_INDEX('
         AND ls_token-str <> 'XSDBOOL(' AND ls_token-str <> 'BOOLC('
         AND ls_token-str <> '#(' AND ls_token-str NP 'DATA(*)'.
        rv_call = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD f5.
    CLEAR mv_return_hit.
    IF mv_rfc_bridge IS INITIAL.
      CLEAR mv_bridge_repeats.
    ENDIF.
    IF mv_rfc_bridge = abap_true.
      cross_rfc_bridge( ).
      RETURN.
    ENDIF.

    READ TABLE mo_window->mt_stack INTO DATA(stack) INDEX 1.

    "Stack depth: from the block the run started in so many calls down are
    "recorded, everything deeper runs in one go. A plan names single calls to
    "skip or to record deeper. F5 itself always steps in.
    DATA lv_limited TYPE abap_bool.
    DATA lv_step TYPE string VALUE 'F5'.
    "The block the run starts in is also the highest one it records, whatever
    "the depth: once it is over the recording stops in its caller.
    IF mo_window->m_debug_button <> 'F5' AND mo_window->m_history IS NOT INITIAL.
      "standard code that is left at once under Only Z code is not the block
      "to record: the count starts at the first block that is
      IF m_depth_base = 0 AND ( mo_window->m_zcode IS INITIAL
                             OR is_z_or_custom_code( i_program = stack-program i_include = stack-include ) = abap_true ).
        m_depth_base = stack-stacklevel.
        IF m_stop_base = 0.
          m_stop_base = m_depth_base.
          arm_caller_guard( ).
        ENDIF.
        IF m_run_base = 0.
          m_run_base = m_stop_base.
        ENDIF.
      ELSEIF stack-stacklevel < m_depth_base.
        "the block an interrupted recording went on in is over: the depth
        "counts from the block the recording started in again
        m_depth_base = m_stop_base.
      ENDIF.
      IF mo_window->mv_stack_depth >= 0 OR plan( )->is_active( ) = abap_true.
        lv_limited = boolc( m_depth_base > 0 ).
      ENDIF.
    ENDIF.

    IF mo_window->m_debug_button NE 'F5' AND mo_window->m_zcode IS NOT INITIAL.
      IF is_z_or_custom_code( i_program = stack-program i_include = stack-include ) = abap_false AND m_f6_level <> stack-stacklevel.
        leave_block( ).
        stop = mv_ended.
        RETURN.
      ENDIF.
    ENDIF.

    "code the profile leaves out is stepped out of unrecorded, as Only Z code
    "leaves standard code; the block the recording started in always stays
    IF mo_window->m_debug_button NE 'F5' AND m_depth_base > 0 AND m_f6_level <> stack-stacklevel
       AND ( profile-record IS NOT INITIAL OR profile-skip IS NOT INITIAL OR profile-depth > 0 )
       AND in_profile( frame = CORRESPONDING #( stack ) base = m_depth_base local_class = mv_stop_class ) = abap_false.
      leave_block( ).
      stop = mv_ended.
      RETURN.
    ENDIF.

*    IF ( mo_window->m_debug_button = 'F6BEG' OR mo_window->m_debug_button = 'F6END' ) AND m_target_stack IS INITIAL.
*      m_target_stack = stack-stacklevel.
*    ENDIF.

    IF mo_window->m_debug_button = 'F7' AND m_target_stack IS INITIAL.
      m_target_stack = stack-stacklevel - 1.
    ENDIF.

    IF lv_limited = abap_true.
      lv_step = plan( )->decide( i_include = stack-include
                                 i_line    = CONV i( stack-line )
                                 i_level   = CONV i( stack-stacklevel )
                                 i_base    = m_depth_base
                                 i_depth   = mo_window->mv_stack_depth ).
    ENDIF.
    IF mo_window->m_skip_submit IS NOT INITIAL AND mo_window->m_debug_button <> 'F5'
       AND lv_step <> 'F7' AND at_submit( ) = abap_true.
      f6( ).
    ELSEIF lv_step = 'F5' AND catch_return( ) = abap_false.
      f6( ).
    ELSEIF mo_rfc_stack IS BOUND AND mo_rfc_stack->is_bottom( ) = abap_true.
      step_into( ).
    ELSEIF lv_step = 'F7'.
      leave_block( ).
    ELSEIF lv_step = 'F6'.
      f6( ).
    ELSE.
      step_into( ).
    ENDIF.
    IF mv_ended = abap_true.
      stop = abap_true.
      RETURN.
    ENDIF.

    IF is_step = abap_true AND ( lv_limited = abap_true OR mt_returns IS NOT INITIAL
                              OR ms_stack-eventtype = 'FUNCTION' ).
      DATA(lv_level) = current_level( ).
      IF mv_rfc_bridge = abap_true.
        "A manual F5 must still be a single debugger command.
        IF mo_window->m_debug_button <> 'F5' AND mv_return_hit = abap_false.
          cross_rfc_bridge( ).
        ENDIF.
        RETURN.
      ENDIF.
      IF mv_return_hit = abap_true.
        "A confirmed return belongs to this recording, even if SAP renumbered the stack.
        RETURN.
      ENDIF.
      IF lv_limited = abap_true AND lv_level > 0 AND lv_level < m_stop_base.
        APPEND |after #{ m_step } stop: left starting level { m_stop_base } at { lv_level }| TO mt_rfc_log.
        mv_stop_reason = `the block the run started in is over`.
        mv_left_level = m_stop_base.
        "the block is over: stop in its caller, before Only Z code runs on
        release_caller_guard( ).
        CLEAR: m_target_stack, m_f6_level, m_depth_base, m_stop_base.
        m_is_find = abap_true.
        stop = abap_true.
        RETURN.
      ENDIF.
    ENDIF.

    "step out and not save history for standard code if it is swithed off
    IF  mo_window->m_zcode IS NOT INITIAL.

      cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = mo_window->m_prg ).
      "bounded: without a cap this spins forever/dumps if the whole call
      "stack above us is non-Z (e.g. a customer-namespace entry point that
      "used to be misclassified as "standard") - a real call stack never
      "gets anywhere near this deep, so hitting the cap just means "give up
      "stepping out, stay where we are" instead of crashing.
      DO 200 TIMES.
        IF mv_return_hit = abap_true.
          EXIT.
        ENDIF.
        IF is_z_or_custom_code( i_program = mo_window->m_prg-program i_include = mo_window->m_prg-include ) = abap_false.
          "a step out from here would leave the block the recording started in
          IF m_stop_base > 0 AND mv_rfc_bridge = abap_false.
            DATA(lv_here) = current_level( ).
            IF lv_here > 0 AND lv_here <= m_stop_base.
              APPEND |after #{ m_step } stop: standard code at level { lv_here }, recording started at { m_stop_base }| TO mt_rfc_log.
              mv_stop_reason = `the block the run started in is over, standard code called it`.
              mv_left_level = m_stop_base.
              release_caller_guard( ).
              CLEAR: m_target_stack, m_f6_level, m_depth_base, m_stop_base.
              m_is_find = abap_true.
              stop = abap_true.
              RETURN.
            ENDIF.
          ENDIF.
          leave_block( ).
          IF mv_ended = abap_true.
            stop = abap_true.
            RETURN.
          ENDIF.
        ELSE.
          EXIT.
        ENDIF.
        cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = mo_window->m_prg ).
      ENDDO.
    ENDIF.

    IF mv_f7_stop = abap_true.
      CLEAR m_counter.
      stop = abap_true.
      m_is_find = abap_true.
    ENDIF.
    IF m_counter >= 50000 AND ( mo_window->m_varhist IS NOT INITIAL OR mo_window->m_visualization IS NOT INITIAL ).
      CLEAR m_counter.
      stop = abap_true.
    ENDIF.

    "visualization: when the VIS button is on, follow execution with only a
    "LIGHT per-step update - move the code view to the current line. The full
    "show_step (variables, cl_salv_tree, stack ALV, live graph) must NOT run on
    "every step: during a continuous run it is far too slow and, worse, mutating
    "the debugger's own GUI controls while the debuggee is creating GUI controls
    "(CREATE OBJECT cl_gui_*) deadlocks the frontend -> the "hang" on F8.
    IF mo_window->m_visualization IS NOT INITIAL.
      GET TIME STAMP FIELD mv_editor.
      cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = mo_window->m_prg ).
      "reload the whole source into the editor (SET_TEXT) ONLY when the include
      "changed - doing it every step was the ST12 hot spot; within the same
      "include just move the current line.
      IF mo_window->m_prg-include <> mv_vis_include.
        mo_window->set_program( mo_window->m_prg-include ).
        mv_vis_include = mo_window->m_prg-include.
      ENDIF.
      mo_window->set_program_line( mo_window->m_prg-line ).
      cl_gui_cfw=>flush( ).
    ELSEIF m_counter MOD 10000 = 0 AND mv_live_running IS INITIAL
      AND mv_quiet_recording IS INITIAL.
      "periodic full refresh - but NOT during a live_run: there the graph is the
      "visualization and the main window (variables, trees, stack ALV) must stay
      "untouched until the run stops
      show_step( ).
    ENDIF.

    IF mo_window->m_debug_button = 'F5'.
      stop = abap_true.
    ENDIF.

  ENDMETHOD.

  METHOD f6.

    mv_last_command = `F6`.
    debug_command( cl_tpda_script_debugger_ctrl=>debug_step_over ).

  ENDMETHOD.

  METHOD f7.

    mv_last_command = `F7`.
    debug_command( cl_tpda_script_debugger_ctrl=>debug_step_out ).

  ENDMETHOD.

  METHOD f8.

    mv_last_command = `F8`.
    APPEND |after #{ m_step }: sending DEBUG_CONTINUE (F8), history disabled| TO mt_rfc_log.
    debug_command( cl_tpda_script_debugger_ctrl=>debug_continue ).

  ENDMETHOD.

  METHOD make_step.

    DATA: stop    TYPE xfeld,
          lv_ops  TYPE i,
          lv_checkpoint TYPE i VALUE 1000.

    IF mo_window->m_varhist IS INITIAL.
      lv_checkpoint = 10000.
    ENDIF.

    IF mv_ended = abap_true.
      MESSAGE 'The program has ended. The recording can be replayed and saved, not continued.' TYPE 'S'.
      RETURN.
    ENDIF.
    CLEAR: mt_stop_cause, mv_stop_reason. "a new run - the previous stop reason is history
    IF mo_window->mv_rec_paused = abap_true OR mo_window->m_debug_button = 'SKIPONCE'.
      CLEAR: is_step, mv_depth_keep, m_depth_base, m_stop_base, m_f6_level, m_target_stack.
      IF mo_window->mv_rec_paused = abap_true.
        CLEAR m_run_base.
      ENDIF.
      CASE mo_window->m_debug_button.
        WHEN 'F5'.
          step_into( ).
        WHEN 'F6' OR 'SKIPONCE'.
          f6( ).
        WHEN 'F7'.
          f7( ).
        WHEN 'F8'.
          f8( ).
        WHEN OTHERS.
          RETURN.
      ENDCASE.
      IF mv_ended = abap_true.
        program_ended( ).
        RETURN.
      ENDIF.
      IF is_step IS INITIAL.
        MESSAGE 'Debugger step did not advance' TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      ENDIF.
      "Refresh only the live position. Keep the last recorded step immutable.
      CLEAR: is_step, mv_snapshot_ready, mt_callers, mv_class_read.
      mv_unrecorded = abap_true.
      mv_stop_reason = `recording paused: the program went on unrecorded after the last step`.
      run_script( ).
      show_step( ).
      MESSAGE 'Step not recorded. Variables show the last recorded values.' TYPE 'S'.
      me->break( ).
      RETURN.
    ENDIF.

    READ TABLE mo_window->mt_stack INDEX 1 INTO DATA(stack).
    IF mo_window->m_debug_button = 'F6' AND mo_window->m_history IS NOT INITIAL.
      m_f6_level = stack-stacklevel.
    ENDIF.

    IF stack-stacklevel < m_run_base.
      CLEAR m_run_base.
    ENDIF.
    DATA(lv_new_run) = boolc( m_run_base = 0 ).

    "the depth is counted from here, unless this Continue goes on with one
    "that the step limit or the question interrupted
    IF mo_window->m_debug_button <> 'F8' OR mv_depth_keep IS INITIAL
    OR stack-stacklevel < m_stop_base.
      release_caller_guard( ).
      CLEAR: m_depth_base, m_stop_base.
      plan( )->reset( ).
      "Continue goes on with the interrupted recording up to the end of the
      "block that one started in. Step over and Step out have their own target
      IF mo_window->m_debug_button = 'F8' AND mo_window->m_history IS NOT INITIAL AND m_run_base > 0.
        m_stop_base = m_run_base.
        arm_caller_guard( ).
      ENDIF.
    ENDIF.
    CLEAR: mv_depth_keep, mv_left_level.

    "allow the stack ALV to refresh when the call stack changes during the run;
    "show_stack compares the current and displayed stack and skips same-stack steps.
    CLEAR mv_suppress_stack.
    DATA lv_displayed_stack TYPE i.
    IF mo_window->mt_stack IS NOT INITIAL.
      lv_displayed_stack = mo_window->mt_stack[ 1 ]-stacklevel.
    ENDIF.

    WHILE stop IS INITIAL.

      start_timing( ).
      "Step methods set this flag only after debug_step succeeds.
      CLEAR is_step.

      CASE mo_window->m_debug_button.

        WHEN 'F5' OR 'F6END' OR 'F6BEG'.
          stop = f5( ).
        WHEN 'F6'.
          IF mo_window->m_history IS INITIAL.
            stop = f6( ).
          ELSE.
            stop = f5( ).
          ENDIF.

        WHEN 'F7'.
          IF mo_window->m_history IS INITIAL.
            stop = f7( ).
          ELSE.
            stop = f5( ).
          ENDIF.

        WHEN 'F8'.
          IF mo_window->m_history IS INITIAL.
            stop = f8( ).
          ELSE.
            "always dive with F5 (which itself steps OUT of standard code via
            "F7 only). The former depth cap did F6 (step over) beyond
            "its limit, which stepped over - and thus dropped - Z methods
            "deeper than the limit, leaving gaps in the call graph.
            stop = f5( ).
          ENDIF.

      ENDCASE.
      IF mv_ended = abap_true.
        program_ended( ).
        RETURN.
      ENDIF.
      IF is_step IS INITIAL.
        CLEAR mv_suppress_stack.
        mv_stop_reason = `the debugger step did not advance`.
        MESSAGE 'Debugger step did not advance; automatic stepping stopped' TYPE 'I' DISPLAY LIKE 'E'.
        RETURN.
      ENDIF.
      GET TIME STAMP FIELD mv_arrived.
      run_script( ).
      arm_event_ends( ).
      stop = hndl_script_buttons( mv_stack_changed ).
      IF stop IS INITIAL AND left_base( ) = abap_true.
        stop = abap_true.
      ENDIF.
      IF stop_before_rfc( ) = abap_true.
        stop = abap_true.
        IF mv_stop_reason IS INITIAL.
          mv_stop_reason = `before a function called with DESTINATION`.
        ENDIF.
        CLEAR m_f6_level.
        IF mo_window->m_debug_button = 'F8'.
          mv_depth_keep = abap_true.
        ENDIF.
      ENDIF.
      READ TABLE mo_window->mt_stack INDEX 1 INTO stack.
      IF mo_window->m_visualization IS NOT INITIAL AND stack-stacklevel <> lv_displayed_stack.
        mo_window->show_stack( ).
        lv_displayed_stack = stack-stacklevel.
      ENDIF.

      finish_timing( ).
      "long uninterrupted runs (F6/F8) can spin through huge numbers of
      "statements; pause less often when variable history is disabled
      ADD 1 TO lv_ops.
      DATA(lv_flush_backup) = COND abap_bool( WHEN mo_window->m_debug_button = 'F8'
        AND ( stop = abap_true OR ( mo_window->mv_stop_steps > 0 AND lv_ops >= mo_window->mv_stop_steps ) )
        THEN abap_true ELSE abap_false ).
      "before the backup, whose last part names the reason
      IF lv_flush_backup = abap_true AND mv_stop_reason IS INITIAL.
        mv_stop_reason = COND #( WHEN stop = abap_true THEN `the command finished`
                                 ELSE |step limit: { lv_ops } steps| ).
      ENDIF.
      IF backup_trace( force_save = lv_flush_backup ) = abap_true.
        mv_stop_reason = `the backup could not be written`.
        stop = mv_depth_keep = abap_true.
        EXIT.
      ENDIF.
      "Continue only: Step over and Step out have a target of their own, and
      "a stop on the way to it would leave them inside the called routine
      IF mo_window->m_debug_button = 'F8' AND mo_window->m_history IS NOT INITIAL
     AND mo_window->mv_stop_steps > 0.
        IF stop IS INITIAL AND lv_ops >= mo_window->mv_stop_steps.
          stop = mv_depth_keep = abap_true.
          DATA(lv_limit_text) = |Stopped after { lv_ops } steps - press Continue to go on|.
          MESSAGE lv_limit_text TYPE 'S'.
        ENDIF.
      ELSEIF mo_window->m_varhist IS INITIAL AND mo_window->m_visualization IS INITIAL.
        IF lv_ops >= 100000.
          stop = abap_true.
          mv_stop_reason = |step limit: { lv_ops } steps|.
          CLEAR m_counter.
        ENDIF.
      ELSEIF stop IS INITIAL AND lv_ops MOD lv_checkpoint = 0.
        stop = checkpoint_1000( lv_ops ).
        mv_depth_keep = stop.
        IF stop = abap_true.
          mv_stop_reason = |stopped by the user after { lv_ops } steps|.
        ENDIF.
      ENDIF.

    ENDWHILE.
    "the recording is over with its starting block, or with the Step over or
    "Step out that started it; stopped deeper it is only interrupted
    IF ( mv_left_level > 0 AND mv_left_level <= m_run_base )
    OR ( lv_new_run = abap_true AND mo_window->m_debug_button <> 'F8' AND ms_stack-stacklevel <= m_run_base ).
      CLEAR m_run_base.
    ENDIF.
    IF mv_stop_reason IS INITIAL.
      mv_stop_reason = `the command finished`.
    ENDIF.
    CLEAR mv_suppress_stack. "final stop: allow the stack ALV to refresh
    show_step( ).
    me->break( ).

  ENDMETHOD.

  METHOD get_obj_index.

    FIND FIRST OCCURRENCE OF '*' IN i_name MATCH OFFSET DATA(offset).
    e_index =  i_name+0(offset).

  ENDMETHOD.

  METHOD show_step.

    "when the Vars History (VARHIST) button is off, do not touch the variable
    "trees at all - neither recompute them nor refresh the cl_salv_tree controls
    IF mo_window->m_varhist IS NOT INITIAL AND mv_unrecorded IS INITIAL.
      show_variables( CHANGING it_var = mt_state ).
      set_selected_vars( ).
    ENDIF.
    mo_window->set_program( mo_window->m_prg-include ).
    mo_window->set_program_line( mo_window->m_prg-line ).
    mo_window->show_stack( ).
    IF mo_window->m_varhist IS NOT INITIAL AND mv_unrecorded IS INITIAL.
      mo_tree_imp->display( ).
      mo_tree_local->display( ).
      mo_tree_exp->display( ).
    ENDIF.
    IF mo_window->m_debug_button NE 'F5'.
      mo_window->m_show_step = abap_true.
    ENDIF.
    mo_window->raise_navigated( ). "let open table popups refresh their content
    maybe_show_live_graph( ).

    "the armed search stopped the run: hand what it found to the strip
    IF mt_live_hits IS NOT INITIAL AND mo_window->mo_hist_search IS BOUND.
      mo_window->mo_hist_search->refresh_live_hits( ).
    ENDIF.

  ENDMETHOD.

  METHOD maybe_show_live_graph.
    "Live Debug is a replay window opened explicitly by its toolbar button.
    "A normal debugger stop must not open or reset the playback diagram.
  ENDMETHOD.

  METHOD live_run.

    IF mv_ended = abap_true.
      MESSAGE 'The program has ended. The recording can be replayed and saved, not continued.' TYPE 'S'.
      RETURN.
    ENDIF.
    IF mo_window->mv_rec_paused = abap_true.
      MESSAGE 'Turn REC ON to start a live trace' TYPE 'S'.
      RETURN.
    ENDIF.

    DATA: stop        TYPE xfeld,
          lv_last_key TYPE string,
          guard       TYPE i.

    "force "dive into Z only" behaviour so f5() steps into custom code and
    "steps out of standard code; restore the user's setting afterwards
    DATA(save_zcode) = mo_window->m_zcode.
    mo_window->m_zcode = 'X'.
    mo_window->m_debug_button = 'F5'.
    CLEAR: mv_stop_reason, mv_left_level.
    mv_live_running = abap_true. "keep the main window quiet during the trace

    WHILE stop IS INITIAL.
      start_timing( ).
      f5( ).          "advance one logical step (dive Z / step out standard)

      "f5 sets is_step only when debug_step actually advanced; if it stays
      "initial the debugger raised (end of program) - stop without recording
      IF is_step IS INITIAL.
        IF mv_stop_reason IS INITIAL.
          mv_stop_reason = `the debugger step did not advance`.
        ENDIF.
        stop = abap_true.
        EXIT.
      ENDIF.

      GET TIME STAMP FIELD mv_arrived.
      run_script( ).  "read the new position/stack and record the step

      ADD 1 TO guard.

      IF stop_before_rfc( ) = abap_true.
        stop = abap_true.
        mv_stop_reason = `before a function called with DESTINATION`.
      ENDIF.
      "stop when we land on a user breakpoint
      IF at_break( ) = abap_true.
        stop = abap_true.
        mv_stop_reason = |break-point at { mo_window->m_prg-include }:{ mo_window->m_prg-line }|.
      ENDIF.

      "refresh only when the CURRENT Z/custom method changes (the graph's green
      "active node). Wandering inside the same method, or in/through standard
      "code (filtered out of the graph), leaves the active node unchanged - so
      "we skip those refreshes/flushes. Entering a new method or returning to a
      "different one changes the key and updates the graph.
      IF mo_live_graph IS NOT INITIAL AND is_z_or_custom_code( i_program = ms_stack-program i_include = ms_stack-include ) = abap_true.
        DATA(lv_key) = |{ ms_stack-program }\|{ ms_stack-eventtype }\|{ ms_stack-eventname }|.
        IF lv_key <> lv_last_key.
          mo_live_graph->refresh( ).
          cl_gui_cfw=>flush( ).
          lv_last_key = lv_key.
        ENDIF.
      ENDIF.

      finish_timing( ).
      "hard guard against a runaway trace
      IF guard >= 100000.
        stop = abap_true.
        IF mv_stop_reason IS INITIAL.
          mv_stop_reason = |step limit: { guard } steps|.
        ENDIF.
      ENDIF.
    ENDWHILE.

    mo_window->m_zcode = save_zcode.
    CLEAR mv_live_running. "run finished - allow the final full refresh
    IF mv_ended = abap_true.
      program_ended( ).
      RETURN.
    ENDIF.
    show_step( ).
    me->break( ).

  ENDMETHOD.

  METHOD checkpoint_1000.

    DATA: lv_answer TYPE c LENGTH 1,
          lv_q      TYPE string,
          lv_title  TYPE char70,
          lv_loc    TYPE string,
          lv_parts  TYPE TABLE OF string.

    READ TABLE mo_window->mt_stack INDEX 1 INTO DATA(stack).

    "current class->method (or program:event) for the title/question
    IF stack-eventtype = 'METHOD'.
      SPLIT stack-program AT '=' INTO TABLE lv_parts.
      lv_loc = |{ lv_parts[ 1 ] }->{ stack-eventname }|.
    ELSEIF stack-eventtype = 'FUNCTION'.
      lv_loc = |FUNCTION { stack-eventname }|.
    ELSE.
      lv_loc = |{ stack-program }:{ stack-eventname }|.
    ENDIF.

    lv_title = |step { m_step }, stack { stack-stacklevel }, { lv_loc }|.

    lv_q = |Executed { i_ops } operations.\n|
        && |Now in { lv_loc }, line { mo_window->m_prg-line } (stack level { stack-stacklevel }).\n|
        && |Continue running?|.

    CALL FUNCTION 'POPUP_TO_CONFIRM'
      EXPORTING
        titlebar              = lv_title
        text_question         = lv_q
        text_button_1         = 'Continue'
        text_button_2         = 'Stop here'
        default_button        = '1'
        display_cancel_button = space
      IMPORTING
        answer                = lv_answer
      EXCEPTIONS
        text_not_found        = 1
        OTHERS                = 2.

    "anything other than an explicit "Continue" stops the run at the current line
    IF sy-subrc = 0 AND lv_answer <> '1'.
      r_stop = abap_true.
    ENDIF.

  ENDMETHOD.

  METHOD read_class_globals.

    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.

    DATA: compo_tmp TYPE TABLE OF scompo,
          class     TYPE seu_name.

    mo_tree_local->m_leaf = 'Class-data global variables'.
    IF mo_tree_local->m_class_data IS NOT INITIAL.

      "global classes
      CALL METHOD cl_tpda_script_abapdescr=>get_loaded_programs
        IMPORTING
          p_progs_it = DATA(progs).

      DELETE progs WHERE sys = abap_true.

      LOOP AT progs INTO DATA(prog) WHERE name+30(2) = 'CP' AND ( name+0(1) = 'Z' OR name+0(1) = 'Y' OR name+0(1) = '/' ) .

        CLEAR prog-name+30(2).
        REPLACE ALL OCCURRENCES OF '=' IN prog-name WITH ''.

        DATA refc TYPE REF TO cl_abap_objectdescr.
        CALL METHOD cl_abap_classdescr=>describe_by_name
          EXPORTING
            p_name         = prog-name
          RECEIVING
            p_descr_ref    = DATA(ref)
          EXCEPTIONS
            type_not_found = 1
            OTHERS         = 2.
        IF sy-subrc <> 0 OR ref IS INITIAL.
          CONTINUE. "class not describable - accessing attributes would dump
        ENDIF.

        TRY.
            refc ?= ref.
          CATCH cx_sy_move_cast_error.
            CONTINUE.
        ENDTRY.

        READ TABLE mt_obj WITH KEY name = prog-name TRANSPORTING NO FIELDS.
        IF sy-subrc NE 0.
          APPEND INITIAL LINE TO mt_obj ASSIGNING FIELD-SYMBOL(<obj>).
          <obj>-name = prog-name.
        ENDIF.

        save_hist( EXPORTING i_fullname    = CONV #( prog-name )
                             i_name        = CONV #( prog-name )
                             i_parent_calculated = ''
                             i_type        = 'CLASS'
                             i_cl_leaf     = 0
                             i_instance     = CONV #( prog-name ) ).


        LOOP AT refc->attributes INTO DATA(atr).
          read_root( EXPORTING i_name =  CONV #( |{ prog-name }=>{ atr-name }| )
                             i_shortname = CONV #( atr-name )
                             i_parent_calculated = CONV #( prog-name )
                              i_type = 'CLASS' ).
        ENDLOOP.
      ENDLOOP.

    ENDIF.

    compo_tmp = mt_compo.
    DELETE compo_tmp WHERE  type NE 'D'.

  ENDMETHOD.

  METHOD save_hist.

    DATA: add        TYPE xfeld,
          add_hist   TYPE xfeld,
          full_name  TYPE string.

    CHECK m_hist_step = m_step.
    CHECK mv_unrecorded IS INITIAL.
    IF mo_window IS BOUND.
      CHECK mo_window->mv_rec_paused IS INITIAL.
      CHECK mo_window->m_direction IS INITIAL.
    ENDIF.
    IF ir_up IS SUPPLIED.
      ASSIGN ir_up->* TO FIELD-SYMBOL(<ir_up>).
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
    ENDIF.

    DATA(lv_timed_history) = boolc( mv_phase = 'T' ).
    IF lv_timed_history = abap_true.
      read_phase( 'H' ).
    ENDIF.
    IF i_instance IS INITIAL.
      full_name = i_fullname.
    ELSE.
      IF i_parent_calculated IS INITIAL.
        IF i_name IS NOT INITIAL.
          full_name = i_name.
        ELSE.
          full_name = i_fullname.
        ENDIF.
      ELSE.
        IF i_fullname+0(3) = '{O:'.
          full_name = i_fullname.
        ELSE.
          full_name =  |{ i_parent_calculated }-{ i_name }|.
        ENDIF.
      ENDIF.
    ENDIF.
    "ms_stack instead of mt_stack[ 1 ]: the window's stack table is replaced by
    "a pseudo-stack while the coverage view is active and dumps when empty
    IF i_type = 'SYST'.
      "the virtual scope of SYST: one row per field for the whole session,
      "whatever program or class we are in. Keyed by program as well, it
      "got a second row in every class pool and every field looked new
      READ TABLE mt_state
           WITH KEY by_name COMPONENTS name = full_name
            ASSIGNING FIELD-SYMBOL(<state>).
    ELSEIF i_instance IS INITIAL.
      READ TABLE mt_state
           WITH KEY by_name COMPONENTS name = full_name
                    program = ms_stack-program
            ASSIGNING <state>.
    ELSE.
      READ TABLE mt_state
          WITH KEY by_name COMPONENTS name = full_name
                   program = ms_stack-program
                   instance = i_instance
           ASSIGNING <state>.
    ENDIF.

    IF sy-subrc <> 0.
      APPEND INITIAL LINE TO mt_state ASSIGNING <state>.
      <state>-stack = ms_stack-stacklevel.
      <state>-step  = m_step.
      "the frame the variable belongs to, from the stack - the same source the
      "READ TABLE above looks it up by, and the same one MT_STEPS is filled
      "from. Taken from M_PRG, the window's current program, it did not match
      "either: inside a method the row was never found again, so a new one was
      "appended at every step, and MT_STEPS and MT_VARS_HIST disagreed about
      "the routine a recorded value came from.
      <state>-program   = ms_stack-program.
      <state>-eventtype = ms_stack-eventtype.
      <state>-eventname = ms_stack-eventname.
      "the run of that routine - see NOTE_ACTIVATION
      <state>-activation = m_act_now.
      <state>-name = full_name.

      IF i_name IS NOT INITIAL.
        <state>-short = i_name.
      ELSE.
        <state>-short = i_fullname.
      ENDIF.

      <state>-leaf = i_type.
      <state>-is_appear = abap_true.
      <state>-parent = i_parent_calculated.
      <state>-instance = i_instance.

      IF i_parent_calculated IS NOT INITIAL.
        IF i_name IS NOT INITIAL.
          <state>-path =  |{ i_parent_calculated }-{ i_name }|.
        ELSE.
          <state>-path =  |{ i_parent_calculated }-{ i_fullname }|.
        ENDIF.
      ELSE.
        IF i_instance IS INITIAL.
          <state>-path = i_fullname.
        ELSE.
          IF i_parent_calculated IS INITIAL.
            IF i_name IS NOT INITIAL.
              <state>-path = i_name.
            ELSE.
              <state>-path = i_fullname.
            ENDIF.
          ELSE.

            IF i_name IS NOT INITIAL.
              <state>-path =  |{ i_parent_calculated }-{ i_name }|.
            ELSE.
              <state>-path =  |{ i_parent_calculated }-{ i_fullname }|.
            ENDIF.
          ENDIF.
        ENDIF.
      ENDIF.
    ENDIF.

    "the stop the value was read at, not the one before it. The record and
    "MT_STEPS must agree on what a step number means: the frame is taken from
    "MS_STACK of this stop, so the step must be this stop too. "The statement
    "before made it" is the reader's rule (CHANGE_OF), and applying it here as
    "well shifted every value by one into the previous stop - on a frame
    "boundary into another routine altogether.
    <state>-step = m_hist_step.
    <state>-instance = i_instance.

    "the SYST row outlives the frame it was created in, and its frame is
    "not part of its identity any more - so the frame it was observed in
    "is refreshed, or the recorded value would name the wrong one
    IF i_type = 'SYST'.
      <state>-stack     = ms_stack-stacklevel.
      <state>-eventtype = ms_stack-eventtype.
      <state>-eventname = ms_stack-eventname.
    ENDIF.

    IF ir_up IS SUPPLIED.
      <state>-ref = ir_up.

      "Normalize the lookup key without changing the recorded frame.
      DATA ls_key LIKE LINE OF mt_vars_hist_view.
      ls_key-name = <state>-name.
      IF <state>-name(3) <> '{O:'.
        ls_key-program = <state>-program.
        IF <state>-leaf <> 'GLOBAL' AND <state>-leaf <> 'CLASS' AND <state>-leaf <> 'SYST'.
          ls_key-stack = <state>-stack.
          ls_key-activation = <state>-activation.
          ls_key-eventtype = <state>-eventtype.
          ls_key-eventname = <state>-eventname.
        ENDIF.
      ENDIF.
      DATA lr_previous TYPE REF TO data.
      READ TABLE mt_vars_hist_view FROM ls_key ASSIGNING FIELD-SYMBOL(<latest>).
      IF sy-subrc = 0.
        lr_previous = <latest>-ref.
        add_hist = add = hist_value_changed( ir_old = lr_previous ir_new = <state>-ref ).
      ELSE.
        INSERT ls_key INTO TABLE mt_vars_hist_view ASSIGNING <latest>.
        add_hist = add = abap_on.
      ENDIF.
      IF mv_stack_changed = abap_true.
        add = abap_on.
      ENDIF.

      DATA(o_elem) = cl_abap_typedescr=>describe_by_data_ref( <state>-ref ).
      "always refresh: mt_state rows are reused by name, so a re-appearing
      "same-named variable of another block would otherwise keep the old type
      <state>-type = o_elem->absolute_name.

      IF add = abap_on.

        CLEAR <state>-first.

        IF  ms_stack_prev-stacklevel IS INITIAL OR
         ms_stack-stacklevel > ms_stack_prev-stacklevel.
          <state>-first = 'X'.
        ENDIF.

        <state>-cl_leaf = i_cl_leaf.

        "Keep the full value here even when the log only stores a delta.
        <latest>-ref = <state>-ref.

        IF  add_hist = abap_true.
          DATA(hist_entry) = <state>.
          "for tables store only the changed block on top of the previous value
          "instead of a full copy per step; lr_previous holds the previous full value
          IF lr_previous IS NOT INITIAL AND o_elem->kind = cl_abap_typedescr=>kind_table.
            build_tab_delta( EXPORTING ir_old  = lr_previous
                             CHANGING  cs_hist = hist_entry ).
          ENDIF.
          APPEND hist_entry TO mt_vars_hist.

          "stop condition of the live run: with armed search criteria the
          "search itself is the watchpoint - it stops only when the value
          "just written matches them; otherwise the old behaviour applies
          "and any change of a selected variable stops the run
          IF m_live_srch_on = abap_true.
            IF live_srch_matches( <state> ) = abap_true.
              m_is_find = abap_true.
            ENDIF.
          ELSE.
            READ TABLE mt_selected_var WITH KEY name = <state>-name TRANSPORTING NO FIELDS.
            IF sy-subrc = 0.
              m_is_find = abap_true.
            ENDIF.
          ENDIF.
        ENDIF.

      ENDIF.
    ELSE. "main node without data
      IF m_hist_step > 1.
        <state>-step = m_hist_step - 1.
      ELSE.
        <state>-step = m_hist_step.
      ENDIF.

      DATA(lv_last) = lines( mt_vars_hist ).
      WHILE lv_last > 0.
        READ TABLE mt_vars_hist INDEX lv_last ASSIGNING FIELD-SYMBOL(<prior_node>).
        IF <prior_node>-name = <state>-name.
          EXIT.
        ENDIF.
        SUBTRACT 1 FROM lv_last.
      ENDWHILE.
      IF lv_last > 0.
        IF <state>-instance <> <prior_node>-instance.
          <state>-del = abap_true.
          APPEND <state> TO mt_vars_hist.
        ENDIF.
      ELSE.
        <state>-first = 'X'.
        APPEND <state> TO mt_vars_hist.
      ENDIF.
    ENDIF.

    IF lv_timed_history = abap_true.
      read_phase( 'T' ).
    ENDIF.
  ENDMETHOD.

  METHOD hist_same_var.

    "identity must mirror the previous-value lookup in save_hist: object
    "instances and globals are unique by name, everything else lives per
    "stack frame/event - otherwise delta chains of different frames get mixed
    r_same = abap_true.
    IF is_a-name(3) = '{O:'.
      RETURN. "object instance handles are globally unique
    ENDIF.
    IF is_a-program <> is_b-program.
      CLEAR r_same. "same name in another program = another variable
      RETURN.
    ENDIF.
    IF is_a-type IS NOT INITIAL AND is_b-type IS NOT INITIAL
    AND is_a-type <> is_b-type.
      CLEAR r_same. "same name but different type = another variable
      RETURN.
    ENDIF.
    IF is_a-leaf = 'GLOBAL' OR is_a-leaf = 'CLASS'.
      RETURN.
    ENDIF.
    IF is_a-stack      <> is_b-stack
    OR is_a-activation <> is_b-activation
    OR is_a-eventtype  <> is_b-eventtype
    OR is_a-eventname  <> is_b-eventname.
      CLEAR r_same. "another run of the routine = another local
    ENDIF.

  ENDMETHOD.

  METHOD hist_value_changed.
    DATA: lv_start TYPE i, lv_end TYPE i.
    GET RUN TIME FIELD lv_start.
    r_changed = compare_values( ir_old = ir_old ir_new = ir_new ).
    GET RUN TIME FIELD lv_end.
    IF lv_end >= lv_start.
      mv_compare_us = mv_compare_us + ( lv_end - lv_start ).
    ENDIF.
  ENDMETHOD.

  METHOD compare_values.

    FIELD-SYMBOLS: <old> TYPE any,
                   <new> TYPE any.

    IF ir_old IS INITIAL OR ir_new IS INITIAL.
      r_changed = abap_true.
      RETURN.
    ENDIF.

    TRY.
        DATA(o_old_type) = cl_abap_typedescr=>describe_by_data_ref( ir_old ).
        DATA(o_new_type) = cl_abap_typedescr=>describe_by_data_ref( ir_new ).

        "different actual types = different variable incarnation = changed;
        "never compare the values themselves in that case (dump!).
        "Internal tables are the exception: elem_clone( ) builds its own
        "anonymous type (%_T...) for every snapshot, so two snapshots of the
        "SAME table never share an absolute_name. Comparing the names there
        "reported a change on every single step and filled the history with
        "identical copies - for tables compare the contents instead.
        IF o_old_type->kind <> o_new_type->kind
          OR ( o_old_type->kind <> cl_abap_typedescr=>kind_table
               AND o_old_type->absolute_name <> o_new_type->absolute_name ).
          r_changed = abap_true.
          RETURN.
        ENDIF.

        ASSIGN ir_old->* TO <old>.
        ASSIGN ir_new->* TO <new>.
        IF <old> NE <new>.
          r_changed = abap_true.
        ENDIF.
      CATCH cx_root.
        "comparison not possible - treat as changed, correctness over dumps
        r_changed = abap_true.
    ENDTRY.

  ENDMETHOD.

  METHOD build_tab_delta.
    DATA: lv_start TYPE i, lv_end TYPE i.
    GET RUN TIME FIELD lv_start.
    make_delta( EXPORTING ir_old = ir_old CHANGING cs_hist = cs_hist ).
    GET RUN TIME FIELD lv_end.
    IF lv_end >= lv_start.
      mv_delta_us = mv_delta_us + ( lv_end - lv_start ).
    ENDIF.
  ENDMETHOD.

  METHOD make_delta.

    "replaces cs_hist-ref (full table copy) with only the changed block of rows,
    "described by delta_from/delta_del. On any doubt the full copy is kept.
    CONSTANTS c_max_chain TYPE i VALUE 20. "full checkpoint every n deltas

    FIELD-SYMBOLS: <old>   TYPE STANDARD TABLE,
                   <new>   TYPE STANDARD TABLE,
                   <delta> TYPE STANDARD TABLE.

    IF ir_old IS INITIAL OR cs_hist-ref IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        DATA(o_new_descr) = cl_abap_typedescr=>describe_by_data_ref( cs_hist-ref ).
        DATA(o_old_descr) = cl_abap_typedescr=>describe_by_data_ref( ir_old ).
        IF o_new_descr->kind <> cl_abap_typedescr=>kind_table
        OR o_old_descr->kind <> cl_abap_typedescr=>kind_table.
          RETURN.
        ENDIF.
        "different table types (same-named variable of another block) -
        "row-wise comparison would dump, keep the full copy
        IF o_new_descr->absolute_name <> o_old_descr->absolute_name.
          RETURN.
        ENDIF.
        DATA(o_tab_descr) = CAST cl_abap_tabledescr( o_new_descr ).
        IF o_tab_descr->table_kind <> cl_abap_tabledescr=>tablekind_std.
          RETURN.
        ENDIF.

        "keep a full snapshot every c_max_chain deltas so replay stays cheap
        DATA(chain) = 0.
        DATA(lv_pos) = lines( mt_vars_hist ).
        WHILE lv_pos > 0.
          READ TABLE mt_vars_hist INDEX lv_pos ASSIGNING FIELD-SYMBOL(<prev>).
          SUBTRACT 1 FROM lv_pos.
          CHECK <prev>-name = cs_hist-name.
          IF hist_same_var( is_a = <prev> is_b = cs_hist ) IS INITIAL.
            CONTINUE.
          ENDIF.
          IF <prev>-is_delta IS INITIAL.
            EXIT.
          ENDIF.
          ADD 1 TO chain.
          IF chain >= c_max_chain.
            RETURN.
          ENDIF.
        ENDWHILE.

        ASSIGN ir_old->* TO <old>.
        ASSIGN cs_hist-ref->* TO <new>.
        DATA(n) = lines( <old> ).
        DATA(m) = lines( <new> ).

        "common prefix
        DATA(p) = 0.
        WHILE p < n AND p < m.
          READ TABLE <old> INDEX p + 1 ASSIGNING FIELD-SYMBOL(<o_row>).
          READ TABLE <new> INDEX p + 1 ASSIGNING FIELD-SYMBOL(<n_row>).
          IF <o_row> <> <n_row>.
            EXIT.
          ENDIF.
          p = p + 1.
        ENDWHILE.

        "common suffix (not overlapping the prefix)
        DATA(s) = 0.
        WHILE s < n - p AND s < m - p.
          READ TABLE <old> INDEX n - s ASSIGNING <o_row>.
          READ TABLE <new> INDEX m - s ASSIGNING <n_row>.
          IF <o_row> <> <n_row>.
            EXIT.
          ENDIF.
          s = s + 1.
        ENDWHILE.

        DATA(changed) = m - s - p. "rows the delta has to carry
        IF changed >= m.
          RETURN. "delta would not be smaller than the full copy
        ENDIF.

        DATA lr_delta TYPE REF TO data.
        CREATE DATA lr_delta LIKE <new>.
        ASSIGN lr_delta->* TO <delta>.
        IF changed > 0.
          APPEND LINES OF <new> FROM p + 1 TO m - s TO <delta>.
        ENDIF.

        cs_hist-is_delta   = abap_true.
        cs_hist-delta_from = p + 1.
        cs_hist-delta_del  = n - p - s.
        cs_hist-ref        = lr_delta.

      CATCH cx_root.
        "anything unexpected -> keep the full copy, correctness over memory
        CLEAR: cs_hist-is_delta, cs_hist-delta_from, cs_hist-delta_del.
    ENDTRY.

  ENDMETHOD.

  METHOD restore_tab_hist.

    "rebuilds the full table state for a delta history entry: walks back to the
    "nearest full snapshot and re-applies the deltas on a fresh copy
    DATA lt_chain TYPE STANDARD TABLE OF zcl_smd_appl=>var_table.

    FIELD-SYMBOLS: <tab> TYPE STANDARD TABLE,
                   <ins> TYPE STANDARD TABLE.

    DATA(lv_pos) = lines( mt_vars_hist ).
    IF history_index > 0 AND history_index <= lv_pos.
      lv_pos = history_index.
    ENDIF.
    WHILE lv_pos > 0.
      READ TABLE mt_vars_hist INDEX lv_pos ASSIGNING FIELD-SYMBOL(<past>).
      SUBTRACT 1 FROM lv_pos.
      IF <past>-name <> is_hist-name OR <past>-step > is_hist-step OR <past>-del IS NOT INITIAL.
        CONTINUE.
      ENDIF.
      IF hist_same_var( is_a = <past> is_b = is_hist ) IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND <past> TO lt_chain.
      IF <past>-is_delta IS INITIAL.
        EXIT. "reached the full snapshot
      ENDIF.
    ENDWHILE.

    DATA(base_idx) = lines( lt_chain ).
    IF base_idx = 0.
      RETURN.
    ENDIF.
    READ TABLE lt_chain INDEX base_idx INTO DATA(base).
    IF base-is_delta IS NOT INITIAL OR base-ref IS INITIAL.
      RETURN. "no full snapshot found - cannot reconstruct
    ENDIF.

    TRY.
        ASSIGN base-ref->* TO FIELD-SYMBOL(<base>).
        CREATE DATA rr_tab LIKE <base>.
        ASSIGN rr_tab->* TO <tab>.
        <tab> = <base>.

        DATA(idx) = base_idx - 1. "apply deltas from oldest to newest
        WHILE idx >= 1.
          READ TABLE lt_chain INDEX idx INTO DATA(delta).
          IF delta-delta_del > 0.
            DELETE <tab> FROM delta-delta_from TO delta-delta_from + delta-delta_del - 1.
          ENDIF.
          IF delta-ref IS NOT INITIAL.
            ASSIGN delta-ref->* TO <ins>.
            IF lines( <ins> ) > 0.
              INSERT LINES OF <ins> INTO <tab> INDEX delta-delta_from.
            ENDIF.
          ENDIF.
          idx = idx - 1.
        ENDWHILE.
      CATCH cx_root.
        CLEAR rr_tab.
    ENDTRY.

  ENDMETHOD.

  METHOD normalize_crit.

    LOOP AT it_crit INTO DATA(ls_crit).

      DATA(ls_out) = VALUE t_hist_crit(
        sign     = to_upper( condense( CONV string( ls_crit-sign ) ) )
        variable = to_upper( condense( ls_crit-variable ) )
        field    = to_upper( condense( ls_crit-field ) )
        op       = to_upper( condense( ls_crit-op ) )
        value    = condense( ls_crit-value )
        high     = condense( ls_crit-high ) ).

      IF ls_out-variable IS INITIAL.
        ls_out-variable = `*`.
      ENDIF.
      IF ls_out-sign <> `E`.
        ls_out-sign = `I`.
      ENDIF.
      CASE ls_out-op.
        WHEN ``.           ls_out-op = `CHG`.
        WHEN `=` OR `==`.  ls_out-op = `EQ`.
        WHEN `<>` OR `!=`. ls_out-op = `NE`.
        WHEN `<`.          ls_out-op = `LT`.
        WHEN `<=`.         ls_out-op = `LE`.
        WHEN `>`.          ls_out-op = `GT`.
        WHEN `>=`.         ls_out-op = `GE`.
      ENDCASE.
      IF ls_out-op = `BT` OR ls_out-op = `NB`.
        IF ls_out-high IS INITIAL. "no upper bound - a range of one value
          ls_out-high = ls_out-value.
        ENDIF.
      ENDIF.

      APPEND ls_out TO rt_crit.
    ENDLOOP.

  ENDMETHOD.


  METHOD crit_cond_matches.

    CASE is_crit-op.
      WHEN `CHG`.
        r_match = abap_true. "the caller only asks for changed values

      WHEN `BT` OR `NB`.
        "xsdbool, not boolc: boolc returns a STRING, and a blank string is
        "not INITIAL - the NB branch below would never have matched
        DATA(lv_in) = COND abap_bool( WHEN hist_leaf_matches( is_leaf    = is_leaf
                                                  i_operator = `GE`
                                                  i_value    = is_crit-value ) = abap_true
                           AND hist_leaf_matches( is_leaf    = is_leaf
                                                  i_operator = `LE`
                                                  i_value    = is_crit-high ) = abap_true THEN abap_true ELSE abap_false ).
        r_match = COND #( WHEN is_crit-op = `BT` THEN lv_in
                          ELSE COND abap_bool( WHEN lv_in IS INITIAL THEN abap_true ELSE abap_false ) ).

      WHEN OTHERS.
        r_match = hist_leaf_matches( is_leaf    = is_leaf
                                     i_operator = is_crit-op
                                     i_value    = is_crit-value ).
    ENDCASE.

  ENDMETHOD.


  METHOD leaf_matches_crit.

    DATA: lv_has_include TYPE xfeld,
          lv_included    TYPE xfeld.

    LOOP AT it_crit INTO DATA(ls_crit).
      DATA(lv_hit) = crit_cond_matches( is_leaf = is_leaf is_crit = ls_crit ).

      IF ls_crit-sign = `E`.
        IF lv_hit = abap_true.
          RETURN. "excluded - no match whatever the include lines say
        ENDIF.
      ELSE.
        lv_has_include = abap_true.
        IF lv_hit = abap_true.
          lv_included = abap_true.
        ENDIF.
      ENDIF.
    ENDLOOP.

    "only exclusions given = everything that is not excluded matches
    r_match = boolc( lv_has_include IS INITIAL OR lv_included = abap_true ).

  ENDMETHOD.


  METHOD arm_live_search.

    mt_live_srch   = normalize_crit( it_crit ).
    m_live_srch_on = boolc( mt_live_srch IS NOT INITIAL ).

  ENDMETHOD.


  METHOD disarm_live_search.

    CLEAR: mt_live_srch, m_live_srch_on, mt_live_hits, mt_stop_cause.

  ENDMETHOD.


  METHOD live_srch_matches.

    DATA: lt_leaves   TYPE tt_hist_leaves,
          lt_var_crit TYPE tt_hist_crit,
          lt_appl     TYPE tt_hist_crit.

    IF is_state-ref IS NOT BOUND.
      RETURN.
    ENDIF.

    "the criteria lines that address this variable
    LOOP AT mt_live_srch INTO DATA(ls_crit).
      IF hist_text_matches( i_text = CONV string( is_state-name ) i_pattern = ls_crit-variable ) IS INITIAL
     AND hist_text_matches( i_text = is_state-path i_pattern = ls_crit-variable ) IS INITIAL
     AND hist_text_matches( i_text = is_state-short i_pattern = ls_crit-variable ) IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND ls_crit TO lt_var_crit.
    ENDLOOP.
    IF lt_var_crit IS INITIAL.
      RETURN. "not watched - this is all a step pays for an unrelated variable
    ENDIF.

    "A plain "stop on every change" needs no look inside the value at all:
    "save_hist only calls us when the value has already changed. Flattening
    "the variable into leaves is only needed to evaluate a real condition -
    "doing it unconditionally made every step pay for the search.
    LOOP AT lt_var_crit TRANSPORTING NO FIELDS
         WHERE op <> `CHG` OR field IS NOT INITIAL.
      EXIT.
    ENDLOOP.
    IF sy-subrc <> 0.
      r_match = abap_true.
      record_live_hit( is_state = is_state
                       i_value  = short_value( is_state-ref ) ).
      RETURN.
    ENDIF.

    TRY.
        collect_hist_leaves( EXPORTING ir_data   = is_state-ref
                                       i_path    = ``
                             CHANGING  ct_leaves = lt_leaves ).
      CATCH cx_root.
        RETURN.
    ENDTRY.

    LOOP AT lt_leaves INTO DATA(ls_leaf).

      "of those, the ones that address this leaf
      CLEAR lt_appl.
      LOOP AT lt_var_crit INTO ls_crit.
        IF ls_crit-field IS NOT INITIAL
       AND hist_text_matches( i_text     = ls_leaf-path
                              i_pattern  = ls_crit-field
                              i_is_field = abap_true ) IS INITIAL.
          CONTINUE.
        ENDIF.
        APPEND ls_crit TO lt_appl.
      ENDLOOP.
      IF lt_appl IS INITIAL.
        CONTINUE.
      ENDIF.

        "save_hist only gets here when the value really changed, so a CHG
        "line needs no further check
        IF leaf_matches_crit( is_leaf = ls_leaf it_crit = lt_appl ) = abap_true.
          r_match = abap_true.
          record_live_hit( is_state = is_state
                           i_field  = ls_leaf-path
                           i_value  = ls_leaf-value ).
          RETURN.
        ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD record_live_hit.

    "the strip adds this to the hit list, the tree paints the variable
    READ TABLE mt_steps INTO DATA(ls_step) WITH KEY step = is_state-step.

    APPEND VALUE #( step     = is_state-step
                    line     = ls_step-line
                    program  = COND #( WHEN ls_step-program IS NOT INITIAL THEN ls_step-program
                                       ELSE CONV tpda_program( is_state-program ) )
                    include  = ls_step-include
                    event    = condense( |{ is_state-eventtype } { is_state-eventname }| )
                    variable = condense( CONV string( is_state-name ) )
                    field    = i_field
                    value    = i_value ) TO mt_live_hits.

    APPEND condense( CONV string( is_state-name ) ) TO mt_stop_cause.
    IF is_state-short IS NOT INITIAL.
      APPEND condense( is_state-short ) TO mt_stop_cause. "tree shows the short name
    ENDIF.

  ENDMETHOD.


  METHOD short_value.

    IF ir_data IS NOT BOUND.
      RETURN.
    ENDIF.

    TRY.
        CASE cl_abap_typedescr=>describe_by_data_ref( ir_data )->kind.
          WHEN cl_abap_typedescr=>kind_table.
            r_value = 'Table'.
          WHEN cl_abap_typedescr=>kind_struct.
            r_value = 'Structure'.
          WHEN OTHERS.
            ASSIGN ir_data->* TO FIELD-SYMBOL(<any>).
            IF sy-subrc = 0.
              r_value = |{ <any> }|.
            ENDIF.
        ENDCASE.
      CATCH cx_root.
    ENDTRY.

  ENDMETHOD.


  METHOD ctx_syst_keep.

    "the names are the ones the recording carries: a component of SYST is
    "recorded as SYST-SUBRC, not as SY-SUBRC
    rt_keep = VALUE #( sign = 'I' option = 'EQ'
                       ( low = `SYST-SUBRC` )
                       ( low = `SYST-DBCNT` )
                       ( low = `SYST-TABIX` )
                       ( low = `SYST-INDEX` )
                       ( low = `SYST-MSGTY` )
                       ( low = `SYST-MSGID` )
                       ( low = `SYST-MSGNO` )
                       ( low = `SYST-MSGV1` )
                       ( low = `SYST-MSGV2` )
                       ( low = `SYST-MSGV3` )
                       ( low = `SYST-MSGV4` )
                       ( low = `SYST-MANDT` ) ).

  ENDMETHOD.


  METHOD ctx_in_context.

    r_keep = abap_true.

    IF is_var-leaf = 'SYST'.
      DATA(lr_keep) = ctx_syst_keep( ).
      DATA(lv_name) = condense( CONV string( is_var-name ) ).
      IF lv_name NOT IN lr_keep.
        CLEAR r_keep.
        RETURN.
      ENDIF.
    ENDIF.

    "what is left out is only a row that has no value of its own: a
    "structure and a reference carry none, their components and values are
    "recorded separately. An empty elementary value is kept and written as
    "'' - see CTX_VALUE_TEXT
    IF ctx_value_text( is_var ) IS INITIAL.
      CLEAR r_keep.
    ENDIF.

  ENDMETHOD.


  METHOD ctx_strip_pad.

    r_name = condense( CONV string( i_name ) ).
    WHILE r_name CP '*='.
      r_name = substring( val = r_name len = strlen( r_name ) - 1 ).
    ENDWHILE.

  ENDMETHOD.


  METHOD ctx_is_pool_include.

    DATA(lv_include) = condense( CONV string( i_include ) ).

    "a class/interface pool include is the class name padded to 30
    "characters plus the section: CM002 a method, CCIMP the local classes
    IF strlen( lv_include ) > 30
   AND substring( val = lv_include off = 30 len = 1 ) = 'C'.
      r_pool = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD ctx_unit_label.

    DATA(lv_include) = condense( CONV string( i_include ) ).
    DATA(lv_program) = condense( CONV string( i_program ) ).

    IF ctx_is_pool_include( lv_include ) = abap_true.
      r_label = ctx_strip_pad( substring( val = lv_include off = 0 len = 30 ) ).
      IF i_eventtype = 'METHOD' AND i_eventname IS NOT INITIAL.
        r_label = |{ r_label }=>{ condense( CONV string( i_eventname ) ) }|.
      ELSE.
        "no method name for this include - name the section instead of
        "borrowing the name of another routine of the same pool
        r_label = |{ r_label }=>{ substring( val = lv_include off = 30 ) }|.
      ENDIF.
      RETURN.
    ENDIF.

    "everything else is addressed by its include; the main program is only
    "worth naming when it is another object
    r_label = lv_include.
    IF lv_program IS NOT INITIAL AND lv_program <> lv_include.
      r_label = |{ ctx_strip_pad( lv_program ) }/{ lv_include }|.
    ENDIF.

  ENDMETHOD.


  METHOD ctx_step_text.

    "the activation is the identity of this run of the routine - the same
    "method called twice, or recursively, is two activations at the same
    "stack level, and values of one must not be read as the other's
    r_text = |#{ is_step-step } s{ is_step-stacklevel } a{ is_step-activation } | &&
             |{ ctx_unit_label( i_program   = is_step-program
                                i_include   = is_step-include
                                i_eventtype = is_step-eventtype
                                i_eventname = is_step-eventname ) }| &&
             |:{ is_step-line }|.

    "the method name is already in the label - any other event is not, and
    "neither is a method of a local class, whose include names the section
    IF is_step-eventname IS NOT INITIAL
   AND ( is_step-eventtype <> 'METHOD'
      OR ctx_is_pool_include( is_step-include ) = abap_false ).
      r_text = |{ r_text } { condense( is_step-eventname ) }|.
    ENDIF.
    IF is_step-timed = abap_true.
      r_text = r_text && | [ms total={ is_step-total_ms } advance={ is_step-advance_ms }| &&
               | editor={ is_step-editor_ms } slider={ is_step-slider_ms }| &&
               | vars={ is_step-vars_ms } other={ is_step-other_ms } mode={ is_step-read_mode }]|.
    ENDIF.

  ENDMETHOD.


  METHOD ctx_include_label.

    DATA(lv_include) = condense( CONV string( i_include ) ).

    LOOP AT mt_steps INTO DATA(ls_step).
      IF condense( CONV string( ls_step-include ) ) <> lv_include.
        CONTINUE.
      ENDIF.

      DATA(lv_label) = ctx_unit_label( i_program   = ls_step-program
                                       i_include   = ls_step-include
                                       i_eventtype = ls_step-eventtype
                                       i_eventname = ls_step-eventname ).
      IF r_label IS INITIAL.
        r_label = lv_label.
      ELSEIF r_label <> lv_label.
        "more than one routine of that include was stepped through - a
        "single label would name the wrong one
        CLEAR r_label.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD ctx_type_name.

    DATA lv_owner TYPE string.
    DATA lv_name  TYPE string.
    DATA lt_part  TYPE string_table.

    r_type = condense( CONV string( i_type ) ).
    IF r_type IS INITIAL OR r_type NS '\'.
      RETURN.
    ENDIF.

    SPLIT r_type AT '\' INTO TABLE lt_part.
    LOOP AT lt_part INTO DATA(lv_part) WHERE table_line IS NOT INITIAL.
      SPLIT lv_part AT '=' INTO DATA(lv_key) DATA(lv_value).
      CASE lv_key.
        WHEN 'TYPE'.
          lv_name = lv_value.
        WHEN 'CLASS' OR 'INTERFACE'.
          lv_owner = lv_value.
        WHEN OTHERS.
          "TYPE-POOL and the METHOD a local type lives in add nothing
      ENDCASE.
    ENDLOOP.

    IF lv_name IS INITIAL.
      RETURN. "nothing recognised - leave the absolute name alone
    ENDIF.

    IF lv_owner IS INITIAL.
      r_type = lv_name.
    ELSE.
      r_type = |{ lv_owner }=>{ lv_name }|.
    ENDIF.

  ENDMETHOD.


  METHOD copy_trace_text.
    "Same frontend path as ACE Run. CLPB_EXPORT internally uses C(8022).
    TYPES ty_clip_line TYPE c LENGTH 8000.
    DATA lt_clip TYPE STANDARD TABLE OF ty_clip_line WITH EMPTY KEY.
    DATA lv_pos TYPE i.
    DATA lv_cut TYPE i.
    DATA lv_string TYPE abap_bool.
    DATA lv_escape TYPE abap_bool.
    DATA lv_parts TYPE abap_bool.
    CHECK iv_text IS NOT INITIAL.
    DATA(lv_size) = strlen( iv_text ).
    IF iv_text(1) = '{' OR iv_text(1) = '['.
      "Insert GUI line breaks only between JSON tokens.
      DATA lv_start TYPE i.
      WHILE lv_size - lv_start > 8000.
        WHILE lv_pos - lv_start < 8000.
          DATA(lv_char) = iv_text+lv_pos(1).
          ADD 1 TO lv_pos.
          IF lv_escape = abap_true.
            CLEAR lv_escape.
          ELSEIF lv_string = abap_true AND lv_char = '\'.
            lv_escape = abap_true.
          ELSEIF lv_char = '"'.
            lv_string = boolc( lv_string IS INITIAL ).
          ELSEIF lv_string IS INITIAL AND lv_char CA ',:{}[]'.
            lv_cut = lv_pos.
          ENDIF.
        ENDWHILE.
        IF lv_cut <= lv_start.
          "A single token exceeds the GUI width. Keep a lossless JSON envelope.
          CLEAR lt_clip.
          APPEND '{"join":"Concatenate parts without a separator, then parse as JSON","parts":[' TO lt_clip.
          lv_parts = abap_true.
          CLEAR lv_pos.
          WHILE lv_pos < lv_size.
            DATA(lv_len) = nmin( val1 = 1200 val2 = lv_size - lv_pos ).
            DATA(lv_piece) = iv_text+lv_pos(lv_len).
            ADD lv_len TO lv_pos.
            DATA(lv_encoded) = escape( val = lv_piece format = cl_abap_format=>e_json_string ).
            IF lv_pos < lv_size.
              APPEND |"{ lv_encoded }",| TO lt_clip.
            ELSE.
              APPEND |"{ lv_encoded }"| TO lt_clip.
            ENDIF.
          ENDWHILE.
          APPEND ']}' TO lt_clip.
          EXIT.
        ENDIF.
        DATA(lv_width) = lv_cut - lv_start.
        APPEND iv_text+lv_start(lv_width) TO lt_clip.
        lv_start = lv_cut.
      ENDWHILE.
      IF lv_parts IS INITIAL.
        APPEND iv_text+lv_start TO lt_clip.
      ENDIF.
    ELSE.
      DATA lt_lines TYPE string_table.
      SPLIT iv_text AT cl_abap_char_utilities=>cr_lf INTO TABLE lt_lines.
      LOOP AT lt_lines INTO DATA(lv_line).
        CLEAR lv_pos.
        WHILE strlen( lv_line ) - lv_pos > 8000.
          APPEND lv_line+lv_pos(8000) TO lt_clip.
          ADD 8000 TO lv_pos.
        ENDWHILE.
        APPEND lv_line+lv_pos TO lt_clip.
      ENDLOOP.
    ENDIF.
    CALL FUNCTION 'CLPB_EXPORT'
      TABLES data_tab = lt_clip
      EXCEPTIONS clpb_error = 1 OTHERS = 2.
    IF sy-subrc <> 0.
      MESSAGE |CLPB_EXPORT failed (rc={ sy-subrc }, rows={ lines( lt_clip ) }, chars={ lv_size })| TYPE 'S' DISPLAY LIKE 'E'.
    ELSEIF lv_parts = abap_true.
      MESSAGE 'Copied long JSON as parts. Join parts without separators to restore.' TYPE 'S'.
    ELSE.
      MESSAGE |Trace copied ({ lv_size } characters)| TYPE 'S'.
    ENDIF.
  ENDMETHOD.

  METHOD backup_trace.
    CHECK backup_prefix IS NOT INITIAL.
    WHILE saved_step < lines( mt_steps ).
      IF force_save = abap_false AND lines( mt_steps ) - saved_step < 1000.
        RETURN.
      ENDIF.
      DATA(first) = saved_step + 1.
      DATA(last) = nmin( val1 = saved_step + 1000 val2 = lines( mt_steps ) ).
      DATA(path) = |{ backup_prefix }.{ backup_offset + first }-{ backup_offset + last }.json|.
      failed = abap_true.
      TRY.
          IF write_trace( fcode = 'ACE_BACKUP' lv_full = path first_step = first
                          first_history = saved_history + 1 last_step = last ) = abap_false.
            MESSAGE 'Backup failed. Recording paused. Check the destination and retry Backup.' TYPE 'I'.
            RETURN.
          ENDIF.
        CATCH cx_root INTO DATA(problem).
          DATA(reason) = problem->get_text( ).
          MESSAGE reason TYPE 'I' DISPLAY LIKE 'E'.
          RETURN.
      ENDTRY.
      saved_step = last.
      failed = abap_false.
    ENDWHILE.
  ENDMETHOD.

  METHOD trace_tools.
    IF fcode = 'ACE_RESTORE'.
      TRY.
          IF restore_view IS NOT BOUND.
            CREATE OBJECT restore_view.
          ENDIF.
          restore_view->show( parent ).
        CATCH cx_root INTO DATA(restore_error).
          DATA(restore_message) = restore_error->get_text( ).
          MESSAGE restore_message TYPE 'I' DISPLAY LIKE 'E'.
      ENDTRY.
      RETURN.
    ENDIF.
    IF fcode = 'ACE_BACKUP'.
      IF backup_prefix IS NOT INITIAL.
        IF backup_trace( force_save = abap_true ) = abap_false.
          CLEAR: backup_prefix, saved_step, saved_history, backup_offset.
          MESSAGE 'Backup complete and switched off' TYPE 'S'.
        ENDIF.
        RETURN.
      ENDIF.
      DATA: base TYPE string, folder TYPE string, chosen TYPE string, action TYPE i.
      GET TIME.
      cl_gui_frontend_services=>file_save_dialog(
        EXPORTING window_title = 'Backup including variable values - choose local file prefix'
                  default_file_name = |ACE-{ sy-datum }-{ sy-uzeit }|
        CHANGING filename = base path = folder fullpath = chosen user_action = action
        EXCEPTIONS OTHERS = 1 ).
      CHECK sy-subrc = 0 AND action = cl_gui_frontend_services=>action_ok AND chosen IS NOT INITIAL.
      backup_prefix = chosen.
      IF backup_trace( force_save = abap_true ) = abap_false.
        MESSAGE 'Backup on. Saving every 1000 steps. Click Backup again to save the tail and stop.' TYPE 'S'.
      ENDIF.
      RETURN.
    ENDIF.
  ENDMETHOD.

  METHOD write_trace.
    TYPES BEGIN OF ty_stop.
    INCLUDE TYPE zcl_smd_appl=>t_step_counter.
    TYPES code TYPE string.
    TYPES END OF ty_stop.
    TYPES: BEGIN OF ty_change,
             step TYPE i,
             name TYPE string,
             scope TYPE string,
             instance TYPE string,
             value TYPE string,
             removed TYPE xfeld,
           END OF ty_change,
           BEGIN OF ty_session,
             format TYPE string,
             system TYPE string,
             client TYPE string,
             guide TYPE string_table,
             plan TYPE string_table,
             stop TYPE ts_trace_stop,
             log TYPE string_table,
             definitions TYPE tt_trace_definitions,
             sources TYPE tt_trace_sources,
             steps TYPE STANDARD TABLE OF ty_stop WITH EMPTY KEY,
             changes TYPE STANDARD TABLE OF ty_change WITH EMPTY KEY WITH NON-UNIQUE SORTED KEY by_step COMPONENTS step,
           END OF ty_session.
    DATA ls_session TYPE ty_session.
    ls_session-format = 'ace-session/1'.
    ls_session-system = sy-sysid.
    ls_session-client = sy-mandt.
    ls_session-guide = trace_rules( ).
    APPEND LINES OF zcl_smd_record_plan=>guide( ) TO ls_session-guide.
    ls_session-plan = plan( )->mt_text.
    DATA lt_source TYPE string_table.
    DATA lv_include TYPE program.
    DATA(offset_steps) = COND i( WHEN fcode = 'ACE_BACKUP' THEN backup_offset ELSE 0 ).
    DATA(limit) = lines( mt_steps ).
    IF last_step > 0.
      limit = last_step.
    ENDIF.
    LOOP AT mt_steps INTO DATA(ls_step) FROM first_step TO limit.
      APPEND INITIAL LINE TO ls_session-steps ASSIGNING FIELD-SYMBOL(<stop>).
      MOVE-CORRESPONDING ls_step TO <stop>.
      ADD offset_steps TO <stop>-step.
      IF ls_step-include <> lv_include.
        lv_include = ls_step-include.
        CLEAR lt_source.
        IF lv_include IS NOT INITIAL.
          lt_source = read_include( lv_include ).
        ENDIF.
      ENDIF.
      IF ls_step-line > 0.
        READ TABLE lt_source INDEX ls_step-line INTO <stop>-code.
      ENDIF.
    ENDLOOP.
    DATA(history_end) = first_history - 1.
    LOOP AT mt_vars_hist ASSIGNING FIELD-SYMBOL(<history>) FROM first_history.
      IF <history>-step > limit.
        EXIT.
      ENDIF.
      history_end = sy-tabix.
      CHECK <history>-name IS NOT INITIAL.
      APPEND INITIAL LINE TO ls_session-changes ASSIGNING FIELD-SYMBOL(<change>).
      <change>-step = <history>-step + offset_steps.
      <change>-name = <history>-name.
      <change>-scope = <history>-leaf.
      <change>-instance = <history>-instance.
      <change>-removed = <history>-del.
      <change>-value = ace_value( is_var = <history> history_index = history_end ).
    ENDLOOP.

    DATA lv_bytes TYPE xstring.
    IF fcode = 'ACE_TEXT' OR fcode = 'COPY_TXT'.
      DATA lt_lines TYPE string_table.
      APPEND |ACE { sy-sysid }/{ sy-mandt } - values before execution of each line; changes only| TO lt_lines.
      APPEND LINES OF ls_session-guide TO lt_lines.
      IF ls_session-plan IS NOT INITIAL.
        APPEND `Plan of this recording:` TO lt_lines.
        APPEND LINES OF ls_session-plan TO lt_lines.
      ENDIF.
      LOOP AT ls_session-steps ASSIGNING <stop>.
        APPEND |#{ <stop>-step } depth={ <stop>-stacklevel } call={ <stop>-activation } { <stop>-eventtype } { <stop>-eventname }| TO lt_lines.
        APPEND |  { <stop>-program } { <stop>-include }:{ <stop>-line }  { <stop>-code }| TO lt_lines.
        LOOP AT ls_session-changes ASSIGNING <change> USING KEY by_step WHERE step = <stop>-step.
          APPEND |    { <change>-scope } { <change>-instance } { <change>-name } = { <change>-value }| TO lt_lines.
        ENDLOOP.
      ENDLOOP.
      IF mt_rfc_log IS NOT INITIAL.
        APPEND `Steps through called sessions, as the debugger gave them:` TO lt_lines.
        APPEND LINES OF mt_rfc_log TO lt_lines.
      ENDIF.
      APPEND trace_stop_text( ) TO lt_lines.
      APPEND LINES OF trace_task( ) TO lt_lines.
      DATA(lv_text) = concat_lines_of( table = lt_lines sep = cl_abap_char_utilities=>cr_lf ).
      IF fcode = 'COPY_TXT'.
        copy_trace_text( lv_text ).
        RETURN.
      ENDIF.
      lv_bytes = cl_abap_codepage=>convert_to( source = lv_text ).
    ELSE.
      APPEND LINES OF VALUE string_table(
        ( `STEPS, CHANGES: the recorded positions, and the values under the number of their step.` )
        ( `SOURCES: every METHOD, FORM, FUNCTION, MODULE or event a step stood in, whole, as it is active now in this` )
        ( `system. The numbers are the LINE of the steps. Read there the full statement and the branches not taken.` )
        ( `DEFINITIONS: the METHODS statement of each recorded method, with its parameters. For a redefined method also` )
        ( `those of the superclasses up to the one that has the parameters.` )
        ( `STOP: why the recording stopped. OPEN: the calls not finished at the last recorded step, with the line each` )
        ( `stands at. ROOT_COMPLETED: whether the first recorded call ended. LOG: the ways through called sessions.` )
        ) TO ls_session-guide.
      APPEND LINES OF trace_task( ) TO ls_session-guide.
      CLEAR mt_trace_scans.
      ls_session-sources = trace_sources( first_step = first_step last_step = limit ).
      ls_session-definitions = trace_definitions( first_step = first_step last_step = limit ).
      CLEAR mt_trace_scans.
      IF limit = lines( mt_steps ).
        ls_session-stop = trace_stop( offset_steps ).
        ls_session-log = mt_rfc_log.
      ELSE.
        ls_session-stop-reason = `none: the recording goes on in the next part`.
        ls_session-stop-root_completed = 'unknown'.
      ENDIF.
      DATA(lo_writer) = cl_sxml_string_writer=>create( type = if_sxml=>co_xt_json ).
      CALL TRANSFORMATION id SOURCE session = ls_session RESULT XML lo_writer.
      lv_bytes = lo_writer->get_output( ).
      IF fcode = 'COPY_JSON'.
        copy_trace_text( cl_abap_codepage=>convert_from( source = lv_bytes ) ).
        RETURN.
      ENDIF.
    ENDIF.
    DATA lt_bin TYPE solix_tab.
    CALL FUNCTION 'SCMS_XSTRING_TO_BINARY'
      EXPORTING buffer = lv_bytes
      TABLES binary_tab = lt_bin.
    cl_gui_frontend_services=>gui_download(
      EXPORTING filename = lv_full filetype = 'BIN' bin_filesize = xstrlen( lv_bytes )
                confirm_overwrite = COND abap_bool( WHEN fcode = 'ACE_BACKUP' THEN abap_true ELSE abap_false )
      CHANGING data_tab = lt_bin
      EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not save ACE recording' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    ok = abap_true.
    IF fcode = 'ACE_BACKUP'.
      saved_history = history_end.
    ENDIF.
  ENDMETHOD.

  METHOD trace_sources.

    TYPES: BEGIN OF ts_place,
             include TYPE program,
             line    TYPE i,
           END OF ts_place.
    DATA: lt_places  TYPE SORTED TABLE OF ts_place WITH UNIQUE KEY include line,
          lr_scan    TYPE REF TO ts_trace_scan,
          lv_include TYPE program,
          ls_unit    TYPE ts_trace_source.

    LOOP AT mt_steps INTO DATA(ls_step) FROM first_step TO last_step
         WHERE include IS NOT INITIAL AND line > 0.
      INSERT VALUE #( include = ls_step-include line = ls_step-line ) INTO TABLE lt_places.
    ENDLOOP.

    LOOP AT lt_places INTO DATA(ls_place).
      IF ls_place-include <> lv_include.
        lv_include = ls_place-include.
        CLEAR ls_unit.
        lr_scan = trace_scan( lv_include ).
        IF lr_scan->source IS INITIAL.
          APPEND VALUE #( include = lv_include note = `source not available in this system` ) TO rt_sources.
        ENDIF.
      ENDIF.
      CHECK lr_scan->source IS NOT INITIAL.
      "the places are sorted: a block taken already is the last one
      CHECK ls_unit IS INITIAL OR ls_place-line > ls_unit-line_to.

      CLEAR ls_unit.
      "structure type R: FORM, FUNCTION, MODULE, METHOD; E: an event block
      LOOP AT lr_scan->strucs INTO DATA(ls_struc) WHERE type = 'R' OR type = 'E'.
        READ TABLE lr_scan->stmnts INDEX ls_struc-stmnt_from INTO DATA(ls_first).
        CHECK sy-subrc = 0.
        READ TABLE lr_scan->tokens INDEX ls_first-from INTO DATA(ls_token).
        CHECK sy-subrc = 0 AND ls_token-row <= ls_place-line.
        READ TABLE lr_scan->stmnts INDEX ls_struc-stmnt_to INTO DATA(ls_last).
        CHECK sy-subrc = 0 AND ls_last-trow >= ls_place-line.
        ls_unit-line_from = ls_token-row.
        ls_unit-line_to = ls_last-trow.
        EXIT.
      ENDLOOP.
      IF ls_unit IS INITIAL.
        DELETE rt_sources WHERE include = lv_include.
        ls_unit-line_from = 1.
        ls_unit-line_to = lines( lr_scan->source ).
        ls_unit-note = `whole include: the line stands in no block of its own`.
      ENDIF.
      ls_unit-include = lv_include.
      LOOP AT lr_scan->source INTO DATA(lv_code) FROM ls_unit-line_from TO ls_unit-line_to.
        APPEND |{ sy-tabix }: { lv_code }| TO ls_unit-lines.
      ENDLOOP.
      APPEND ls_unit TO rt_sources.
    ENDLOOP.

  ENDMETHOD.

  METHOD trace_scan.

    READ TABLE mt_trace_scans WITH TABLE KEY include = i_include ASSIGNING FIELD-SYMBOL(<scan>).
    IF sy-subrc = 0.
      GET REFERENCE OF <scan> INTO rr_scan.
      RETURN.
    ENDIF.
    INSERT VALUE #( include = i_include ) INTO TABLE mt_trace_scans REFERENCE INTO rr_scan.
    DATA(lo_include) = ci_include( CONV #( i_include ) ).
    LOOP AT lo_include->lines INTO DATA(lv_line).
      APPEND lv_line TO rr_scan->source.
    ENDLOOP.
    CHECK rr_scan->source IS NOT INITIAL.
    DATA(lo_scan) = NEW cl_ci_scan( p_include = lo_include ).
    rr_scan->tokens = lo_scan->tokens.
    rr_scan->stmnts = lo_scan->statements.
    rr_scan->strucs = lo_scan->structures.

    "CL_CI_SCAN expands includes, macros and enhancements and keeps the comments.
    "The rows of expanded code count in another source, so only the statements of
    "this include stay readable. The others lose their tokens but not their place:
    "the structures point at statements by index.
    DATA(lv_own) = line_index( lo_scan->levels[ type = 'P' name = i_include ] ).
    LOOP AT rr_scan->stmnts ASSIGNING FIELD-SYMBOL(<stmnt>)
         WHERE level <> lv_own OR type = 'P' OR type = 'S'.
      <stmnt>-from = 1.
      <stmnt>-to = 0.
    ENDLOOP.
    LOOP AT rr_scan->strucs ASSIGNING FIELD-SYMBOL(<struc>).
      DATA(lv_struc) = sy-tabix.
      "a block starts and ends with a statement of this include
      LOOP AT rr_scan->stmnts INTO DATA(ls_stmnt) FROM <struc>-stmnt_from TO <struc>-stmnt_to.
        IF ls_stmnt-type <> 'P' AND ls_stmnt-type <> 'S'.
          <struc>-stmnt_from = sy-tabix.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF ls_stmnt-level <> lv_own.
        DELETE rr_scan->strucs INDEX lv_struc.
        CONTINUE.
      ENDIF.
      WHILE <struc>-stmnt_to > <struc>-stmnt_from.
        READ TABLE rr_scan->stmnts INDEX <struc>-stmnt_to INTO ls_stmnt.
        IF ls_stmnt-level = lv_own AND ls_stmnt-type <> 'P' AND ls_stmnt-type <> 'S'.
          EXIT.
        ENDIF.
        <struc>-stmnt_to = <struc>-stmnt_to - 1.
      ENDWHILE.
    ENDLOOP.

  ENDMETHOD.

  METHOD trace_definitions.

    TYPES: BEGIN OF ts_method,
             program TYPE program,
             include TYPE program,
             name    TYPE string,
             line    TYPE i,
           END OF ts_method.
    DATA: lt_methods TYPE SORTED TABLE OF ts_method WITH UNIQUE KEY program include name,
          lt_local   TYPE tt_trace_includes,
          lv_owner   TYPE string,
          lv_name    TYPE string,
          lv_pool    TYPE seoclsname,
          lv_program TYPE program.

    LOOP AT mt_steps INTO DATA(ls_step) FROM first_step TO last_step
         WHERE eventtype = 'METHOD' AND include IS NOT INITIAL AND eventname IS NOT INITIAL.
      INSERT VALUE #( program = ls_step-program include = ls_step-include
                      name = to_upper( condense( ls_step-eventname ) ) line = ls_step-line ) INTO TABLE lt_methods.
    ENDLOOP.

    LOOP AT lt_methods INTO DATA(ls_method).
      CLEAR: lt_local, lv_owner.
      DATA(lv_in_pool) = ctx_is_pool_include( ls_method-include ).
      IF lv_in_pool = abap_true.
        lv_pool = ctx_strip_pad( ls_method-include(30) ).
      ENDIF.
      IF lv_in_pool = abap_true AND ls_method-include+30(2) = 'CM'.
        lv_owner = lv_pool.
      ELSE.
        "a method of a local class: the CLASS ... IMPLEMENTATION around the line
        DATA(lr_scan) = trace_scan( ls_method-include ).
        LOOP AT lr_scan->strucs INTO DATA(ls_struc) WHERE type = 'L' AND stmnt_type = 'Y'.
          READ TABLE lr_scan->stmnts INDEX ls_struc-stmnt_from INTO DATA(ls_first).
          CHECK sy-subrc = 0.
          READ TABLE lr_scan->stmnts INDEX ls_struc-stmnt_to INTO DATA(ls_last).
          CHECK sy-subrc = 0 AND ls_last-trow >= ls_method-line.
          READ TABLE lr_scan->tokens INDEX ls_first-from INTO DATA(ls_token).
          CHECK sy-subrc = 0 AND ls_token-row <= ls_method-line.
          READ TABLE lr_scan->tokens INDEX ls_first-from + 1 INTO ls_token.
          lv_owner = ls_token-str.
          EXIT.
        ENDLOOP.
        IF lv_owner IS INITIAL.
          APPEND VALUE #( method = ls_method-name include = ls_method-include
                          note = `the class of this method was not found` ) TO rt_definitions.
          CONTINUE.
        ENDIF.
        APPEND ls_method-include TO lt_local.
        IF lv_in_pool = abap_true.
          APPEND cl_oo_classname_service=>get_ccdef_name( lv_pool ) TO lt_local.
          APPEND cl_oo_classname_service=>get_ccimp_name( lv_pool ) TO lt_local.
          APPEND cl_oo_classname_service=>get_ccau_name( lv_pool ) TO lt_local.
        ELSE.
          DATA lt_includes TYPE STANDARD TABLE OF program WITH EMPTY KEY.
          CLEAR lt_includes.
          lv_program = ls_method-program.
          CALL FUNCTION 'RS_GET_ALL_INCLUDES'
            EXPORTING program    = lv_program
            TABLES    includetab = lt_includes
            EXCEPTIONS OTHERS    = 1.
          IF sy-subrc <> 0.
            CLEAR lt_includes.
          ENDIF.
          APPEND lv_program TO lt_local.
          APPEND LINES OF lt_includes TO lt_local.
        ENDIF.
      ENDIF.
      "a method of an interface is declared there, whoever implements it
      lv_name = ls_method-name.
      IF lv_name CS '~'.
        SPLIT ls_method-name AT '~' INTO lv_owner lv_name.
      ENDIF.
      trace_definition( EXPORTING i_owner = lv_owner i_method = lv_name it_local = lt_local
                        CHANGING  ct_definitions = rt_definitions ).
    ENDLOOP.

  ENDMETHOD.

  METHOD trace_definition.

    DATA: lv_owner    TYPE string,
          lv_class    TYPE seoclsname,
          lt_sections TYPE tt_trace_includes.

    lv_owner = i_owner.
    "bounded as a safeguard: no inheritance is that deep
    DO 50 TIMES.
      IF line_exists( ct_definitions[ owner = lv_owner method = i_method ] ).
        RETURN.
      ENDIF.
      trace_find_method( EXPORTING i_owner = lv_owner i_method = i_method it_includes = it_local i_section = abap_false
                         IMPORTING e_seen = DATA(lv_seen) e_super = DATA(lv_super)
                                   e_redefined = DATA(lv_redefined) es_definition = DATA(ls_definition) ).
      IF lv_seen = abap_false.
        lv_class = lv_owner.
        CLEAR lt_sections.
        APPEND cl_oo_classname_service=>get_pubsec_name( lv_class ) TO lt_sections.
        APPEND cl_oo_classname_service=>get_prosec_name( lv_class ) TO lt_sections.
        APPEND cl_oo_classname_service=>get_prisec_name( lv_class ) TO lt_sections.
        APPEND cl_oo_classname_service=>get_intfsec_name( lv_class ) TO lt_sections.
        trace_find_method( EXPORTING i_owner = lv_owner i_method = i_method it_includes = lt_sections i_section = abap_true
                           IMPORTING e_super = lv_super e_redefined = lv_redefined es_definition = ls_definition ).
      ENDIF.
      IF ls_definition IS NOT INITIAL.
        APPEND ls_definition TO ct_definitions.
        IF lv_redefined = abap_false.
          RETURN.
        ENDIF.
      ENDIF.
      IF lv_super IS INITIAL.
        EXIT.
      ENDIF.
      lv_owner = lv_super.
    ENDDO.
    APPEND VALUE #( owner = lv_owner method = i_method
                    note = `definition not found in this system` ) TO ct_definitions.

  ENDMETHOD.

  METHOD trace_find_method.

    DATA: lv_inside  TYPE abap_bool,
          lv_keyword TYPE string,
          lv_name    TYPE string,
          lv_third   TYPE string,
          lv_fourth  TYPE string.

    CLEAR: e_seen, e_super, e_redefined, es_definition.
    LOOP AT it_includes INTO DATA(lv_include).
      DATA(lr_scan) = trace_scan( lv_include ).
      lv_inside = i_section.
      LOOP AT lr_scan->stmnts INTO DATA(ls_stmnt).
        CLEAR: lv_keyword, lv_name, lv_third, lv_fourth.
        LOOP AT lr_scan->tokens INTO DATA(ls_token) FROM ls_stmnt-from TO ls_stmnt-to.
          CASE sy-tabix - ls_stmnt-from.
            WHEN 0.
              lv_keyword = ls_token-str.
            WHEN 1.
              lv_name = ls_token-str.
              DATA(lv_row) = ls_token-row.
            WHEN 2.
              lv_third = ls_token-str.
            WHEN 3.
              lv_fourth = ls_token-str.
            WHEN OTHERS.
              EXIT.
          ENDCASE.
        ENDLOOP.
        CASE lv_keyword.
          WHEN 'CLASS' OR 'INTERFACE'.
            "announcements and implementations declare nothing
            IF lv_name <> i_owner OR lv_third = 'IMPLEMENTATION' OR lv_third = 'DEFERRED' OR lv_third = 'LOAD'
            OR lv_fourth = 'DEFERRED' OR lv_fourth = 'LOAD' OR lv_fourth = 'LOCAL'.
              CONTINUE.
            ENDIF.
            e_seen = lv_inside = abap_true.
            LOOP AT lr_scan->tokens INTO ls_token FROM ls_stmnt-from TO ls_stmnt-to WHERE str = 'INHERITING'.
              READ TABLE lr_scan->tokens INDEX sy-tabix + 2 INTO ls_token.
              e_super = ls_token-str.
              EXIT.
            ENDLOOP.
          WHEN 'ENDCLASS' OR 'ENDINTERFACE'.
            lv_inside = i_section.
          WHEN 'METHODS' OR 'CLASS-METHODS'.
            CHECK lv_inside = abap_true AND lv_name = i_method AND es_definition IS INITIAL.
            es_definition-owner = i_owner.
            es_definition-method = i_method.
            es_definition-kind = lv_keyword.
            es_definition-include = lv_include.
            es_definition-line_from = lv_row.
            LOOP AT lr_scan->tokens TRANSPORTING NO FIELDS FROM ls_stmnt-from + 2 TO ls_stmnt-to
                 WHERE str = 'REDEFINITION'.
              e_redefined = abap_true.
              EXIT.
            ENDLOOP.
            LOOP AT lr_scan->source INTO DATA(lv_code) FROM lv_row TO ls_stmnt-trow.
              APPEND |{ sy-tabix }: { lv_code }| TO es_definition-lines.
            ENDLOOP.
        ENDCASE.
      ENDLOOP.
      IF es_definition IS NOT INITIAL.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD trace_stop.

    rs_stop-step = step_offset + lines( mt_steps ).
    rs_stop-reason = mv_stop_reason.
    IF rs_stop-reason IS INITIAL.
      rs_stop-reason = `none: the recording was still going on, or no run was started`.
    ENDIF.
    READ TABLE mt_steps INDEX 1 INTO DATA(ls_root).
    CHECK sy-subrc = 0.

    "nobody is left to ask, and a dump looks the same as a normal end
    IF mv_ended = abap_true OR mv_stop_reason = 'ended'.
      rs_stop-root_completed = 'unknown'.
      RETURN.
    ENDIF.

    LOOP AT mt_activation INTO DATA(ls_act) WHERE act > 0.
      CHECK mv_left_level = 0 OR ls_act-level < mv_left_level.
      APPEND VALUE #( activation = ls_act-act stacklevel = ls_act-level ) TO rs_stop-open.
    ENDLOOP.
    rs_stop-root_completed = COND #( WHEN line_exists( rs_stop-open[ activation = ls_root-activation ] )
                                     THEN 'no' ELSE 'yes' ).
    LOOP AT rs_stop-open ASSIGNING FIELD-SYMBOL(<open>).
      LOOP AT mt_steps INTO DATA(ls_step) WHERE activation = <open>-activation.
        <open>-step = step_offset + ls_step-step.
        <open>-line = ls_step-line.
        <open>-include = ls_step-include.
        <open>-eventtype = ls_step-eventtype.
        <open>-eventname = ls_step-eventname.
      ENDLOOP.
    ENDLOOP.
    "a call that was passed without a recorded step says nothing here
    DELETE rs_stop-open WHERE step = 0.

  ENDMETHOD.

  METHOD ace_value.
    "Export only. Never expand table deltas during recording.
    IF is_var-del IS NOT INITIAL.
      rv_text = '<removed>'.
      RETURN.
    ENDIF.
    DATA(lr_value) = is_var-ref.
    IF is_var-is_delta IS NOT INITIAL.
      lr_value = restore_tab_hist( is_hist = is_var history_index = history_index ).
      IF lr_value IS NOT BOUND.
        rv_text = '<table snapshot unavailable>'.
        RETURN.
      ENDIF.
    ELSEIF lr_value IS NOT BOUND.
      rv_text = ctx_value_text( is_var ).
      RETURN.
    ENDIF.
    ASSIGN lr_value->* TO FIELD-SYMBOL(<value>).
    TRY.
        DATA(lo_writer) = cl_sxml_string_writer=>create( type = if_sxml=>co_xt_json ).
        CALL TRANSFORMATION id SOURCE content = <value> RESULT XML lo_writer.
        DATA(lv_json) = cl_abap_codepage=>convert_from( source = lo_writer->get_output( ) ).
        "Keep VALUE a string for existing ACE viewers. Drop the transformation root.
        FIND FIRST OCCURRENCE OF ':' IN lv_json MATCH OFFSET DATA(lv_start).
        IF sy-subrc = 0.
          ADD 1 TO lv_start.
          DATA(lv_len) = strlen( lv_json ) - lv_start - 1.
          rv_text = lv_json+lv_start(lv_len).
        ELSE.
          rv_text = lv_json.
        ENDIF.
      CATCH cx_root INTO DATA(lx_value).
        rv_text = |<export error: { lx_value->get_text( ) }>|.
    ENDTRY.
  ENDMETHOD.

  METHOD ctx_value_text.

    CONSTANTS c_max_len   TYPE i VALUE 200.
    CONSTANTS c_max_pairs TYPE i VALUE 12.

    FIELD-SYMBOLS <tab> TYPE ANY TABLE.

    DATA lt_leaves TYPE tt_hist_leaves.
    DATA lt_part   TYPE string_table.
    DATA lv_pairs  TYPE i.
    DATA lv_row    TYPE i.
    DATA lv_offset TYPE i.
    "a row of an ANY TABLE is generic - it cannot be declared inline from
    DATA lr_row    TYPE REF TO data.

    "a reference holds no value of its own, so the debugger records the
    "instance it points to - and that one string carries all three things
    "a polymorphism or object-reuse bug needs: whether it is bound, the
    "class the instance really has, and which instance it is. Only where
    "there is no value: a member of an object carries the instance too,
    "and there the value is the point
    IF is_var-ref IS NOT BOUND.
      IF is_var-instance IS INITIAL.
        RETURN.
      ENDIF.

      DATA(lv_inst) = condense( is_var-instance ).
      REPLACE ALL OCCURRENCES OF '{' IN lv_inst WITH ``.
      REPLACE ALL OCCURRENCES OF '}' IN lv_inst WITH ``.
      REPLACE ALL OCCURRENCES OF '*' IN lv_inst WITH ``.

      IF lv_inst = 'O:initial' OR lv_inst = 'A:initial' OR lv_inst = 'R:initial'.
        r_value = `<unbound>`.
        RETURN.
      ENDIF.

      "{O:24*\CLASS=ZCL_CALC_LOG} - the same shape the variables tree shows
      REPLACE ALL OCCURRENCES OF '\CLASS' IN lv_inst WITH ``.
      REPLACE ALL OCCURRENCES OF '\PROGRAM' IN lv_inst WITH ``.
      SPLIT lv_inst AT '=' INTO TABLE lt_part.
      IF lines( lt_part ) > 1.
        r_value = |<{ lt_part[ lines( lt_part ) ] } { lt_part[ 1 ] }>|.
      ELSE.
        r_value = |<{ lv_inst }>|.
      ENDIF.
      RETURN.
    ENDIF.

    TRY.
        CASE cl_abap_typedescr=>describe_by_data_ref( is_var-ref )->kind.
          WHEN cl_abap_typedescr=>kind_table.
            ASSIGN is_var-ref->* TO <tab>.
            IF sy-subrc <> 0.
              r_value = `<value unreadable>`.
              RETURN.
            ENDIF.
            IF is_var-is_delta = abap_true.
              r_value = |<{ lines( <tab> ) } row(s) replace { is_var-delta_del } | &&
                        |from row { is_var-delta_from }>|.
              lv_offset = is_var-delta_from - 1.
            ELSE.
              r_value = |<table, { lines( <tab> ) } row(s)>|.
            ENDIF.

            "the row count alone cannot show a data-processing bug, so the
            "rows themselves follow - capped, and the cap is on the values
            "written, so neither a long table nor a wide row runs away
            LOOP AT <tab> ASSIGNING FIELD-SYMBOL(<row>).
              lv_row = lv_row + 1.
              GET REFERENCE OF <row> INTO lr_row.
              CLEAR lt_leaves.
              collect_hist_leaves( EXPORTING ir_data   = lr_row
                                             i_path    = |[{ lv_offset + lv_row }]|
                                   CHANGING  ct_leaves = lt_leaves ).

              LOOP AT lt_leaves INTO DATA(ls_leaf).
                IF lv_pairs >= c_max_pairs.
                  r_value = |{ r_value } ...(more)|.
                  RETURN.
                ENDIF.
                lv_pairs = lv_pairs + 1.
                DATA(lv_leaf) = condense( ls_leaf-value ).
                IF strlen( lv_leaf ) > 40.
                  lv_leaf = |{ lv_leaf(40) }...|.
                ENDIF.
                r_value = |{ r_value } { ls_leaf-path }={ lv_leaf }|.
              ENDLOOP.
            ENDLOOP.

          WHEN cl_abap_typedescr=>kind_elem.
            ASSIGN is_var-ref->* TO FIELD-SYMBOL(<any>).
            IF sy-subrc <> 0.
              r_value = `<value unreadable>`.
              RETURN.
            ENDIF.
            r_value = condense( |{ <any> }| ).
            IF r_value IS INITIAL.
              "an empty value is evidence as much as any other: a reader
              "has to tell a field that was never filled, or that was just
              "cleared, from one the step never recorded
              r_value = `''`.
              RETURN.
            ENDIF.
            IF strlen( r_value ) > c_max_len.
              r_value = |{ r_value(c_max_len) }...[{ strlen( r_value ) } chars]|.
            ENDIF.

          WHEN OTHERS.
            "a structure is written as its components, each recorded as a
            "variable of its own; a reference is identified by its name
            RETURN.
        ENDCASE.
      CATCH cx_root.
        r_value = `<value unreadable>`.
    ENDTRY.

  ENDMETHOD.


  METHOD ctx_var_text.

    DATA(lv_name) = condense( CONV string( is_var-name ) ).

    r_text = |{ condense( is_var-leaf ) } { lv_name }|.

    DATA(lv_type) = ctx_type_name( is_var-type ).
    IF lv_type IS NOT INITIAL.
      r_text = |{ r_text } : { lv_type }|.
    ENDIF.

    DATA(lv_value) = ctx_value_text( is_var ).
    IF lv_value IS NOT INITIAL.
      r_text = |{ r_text } = { lv_value }|.
    ENDIF.

    "PATH says something only where NAME cannot: a component of an object
    "is recorded under the instance handle
    DATA(lv_path) = condense( is_var-path ).
    IF lv_path IS NOT INITIAL AND lv_path <> lv_name.
      r_text = |{ r_text } path={ lv_path }|.
    ENDIF.

  ENDMETHOD.


  METHOD ctx_trace_lines.

    TYPES tt_by_step TYPE SORTED TABLE OF zcl_smd_appl=>var_table
                       WITH NON-UNIQUE KEY step.

    DATA lt_hist   TYPE tt_by_step.
    DATA lt_known  TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
    DATA lv_line   TYPE string.
    DATA lv_orphan TYPE xfeld.

    INSERT LINES OF mt_vars_hist INTO TABLE lt_hist.

    LOOP AT mt_steps INTO DATA(ls_step).
      INSERT ls_step-step INTO TABLE lt_known.

      APPEND ctx_step_text( ls_step ) TO rt_lines.

      LOOP AT lt_hist INTO DATA(ls_hist) WHERE step = ls_step-step.
        IF ctx_in_context( ls_hist ) = abap_false.
          CONTINUE.
        ENDIF.

        lv_line = |  { ctx_var_text( ls_hist ) }|.
        "one step can record what the caller and the callee see - then the
        "value belongs to another frame than the step's own
        IF ls_hist-stack <> ls_step-stacklevel.
          lv_line = |  s{ ls_hist-stack } { ctx_var_text( ls_hist ) }|.
        ENDIF.
        APPEND lv_line TO rt_lines.
      ENDLOOP.
    ENDLOOP.

    "a value recorded at a step the recording has no line for would drop
    "out of a trace built per step - it is listed instead of lost
    LOOP AT lt_hist INTO ls_hist.
      IF line_exists( lt_known[ table_line = ls_hist-step ] )
      OR ctx_in_context( ls_hist ) = abap_false.
        CONTINUE.
      ENDIF.
      IF lv_orphan = abap_false.
        APPEND `values recorded at steps the trace has no line for:` TO rt_lines.
        lv_orphan = abap_true.
      ENDIF.
      APPEND |  #{ ls_hist-step } s{ ls_hist-stack } { ctx_var_text( ls_hist ) }| TO rt_lines.
    ENDLOOP.

  ENDMETHOD.


  METHOD goto_hist_step.

    READ TABLE mt_steps INTO DATA(ls_step) WITH KEY step = i_step.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    "continue stepping from here when the user presses F5/F8 afterwards
    m_hist_step = i_step.
    MOVE-CORRESPONDING ls_step TO mo_window->m_prg.
    MOVE-CORRESPONDING ls_step TO ms_stack.

    "rebuilds the complete variable state of that step and fills the trees
    run_script_hist( i_step ).

    mo_window->set_program( ls_step-include ).
    mo_window->set_program_line( ls_step-line ).

    IF mo_window->mt_coverage IS NOT INITIAL.
      mo_window->show_coverage( ). "keep the painted lines on the new include
    ENDIF.

    mo_tree_imp->display( ).
    mo_tree_local->display( ).
    mo_tree_exp->display( ).

    "Reconstruct the recorded call stack for history navigation. The live
    "debugger stack still describes the actual stopped execution point.
    DATA lt_frames LIKE mo_window->mt_stack.
    LOOP AT mt_steps INTO DATA(ls_frame_step) WHERE step <= i_step.
      DELETE lt_frames WHERE stacklevel >= ls_frame_step-stacklevel.
      APPEND INITIAL LINE TO lt_frames ASSIGNING FIELD-SYMBOL(<frame>).
      MOVE-CORRESPONDING ls_frame_step TO <frame>.
    ENDLOOP.
    CLEAR mo_window->mt_stack.
    DO lines( lt_frames ) TIMES.
      DATA(lv_frame_index) = lines( lt_frames ) - sy-index + 1.
      READ TABLE lt_frames INDEX lv_frame_index INTO DATA(ls_frame).
      APPEND ls_frame TO mo_window->mt_stack.
    ENDDO.
    mo_window->show_stack( ).
    mo_window->raise_navigated( ). "open table popups follow the jump

    r_done = abap_true.

  ENDMETHOD.


  METHOD search_hist.

    CONSTANTS c_max_hits TYPE i VALUE 2000.

    TYPES: BEGIN OF t_track,
             key   TYPE string,
             value TYPE string,
             match TYPE xfeld,
           END OF t_track.

    DATA: lt_track  TYPE HASHED TABLE OF t_track WITH UNIQUE KEY key,
          lt_leaves TYPE tt_hist_leaves,
          lr_full   TYPE REF TO data,
          lv_varkey TYPE string,
          lv_match  TYPE xfeld,
          lv_hit    TYPE xfeld,
          lv_known  TYPE xfeld,
          lv_old    TYPE string,
          lv_oldm   TYPE xfeld,
          ls_step   TYPE zcl_smd_appl=>t_step_counter.

    DATA: lt_var_crit TYPE tt_hist_crit,
          lt_appl     TYPE tt_hist_crit.

    DATA(lt_crit) = normalize_crit( it_crit ).
    IF lt_crit IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT mt_vars_hist INTO DATA(ls_hist).
      IF ls_hist-del IS NOT INITIAL OR ls_hist-ref IS NOT BOUND.
        CONTINUE.
      ENDIF.
      "the criteria lines that address this variable
      CLEAR lt_var_crit.
      LOOP AT lt_crit INTO DATA(ls_crit).
        IF hist_text_matches( i_text = CONV string( ls_hist-name ) i_pattern = ls_crit-variable ) IS INITIAL
       AND hist_text_matches( i_text = ls_hist-path i_pattern = ls_crit-variable ) IS INITIAL
       AND hist_text_matches( i_text = ls_hist-short i_pattern = ls_crit-variable ) IS INITIAL.
          CONTINUE.
        ENDIF.
        APPEND ls_crit TO lt_var_crit.
      ENDLOOP.
      IF lt_var_crit IS INITIAL.
        CONTINUE.
      ENDIF.

      IF ls_hist-is_delta IS NOT INITIAL.
        lr_full = restore_tab_hist( ls_hist ).
      ELSE.
        lr_full = ls_hist-ref.
      ENDIF.
      IF lr_full IS NOT BOUND.
        CONTINUE.
      ENDIF.

      CLEAR lt_leaves.
      TRY.
          collect_hist_leaves( EXPORTING ir_data = lr_full i_path = ``
                               CHANGING  ct_leaves = lt_leaves ).
        CATCH cx_root.
          CONTINUE.
      ENDTRY.

      "identity of the variable - mirrors hist_same_var
      IF ls_hist-leaf = 'GLOBAL' OR ls_hist-leaf = 'CLASS' OR ls_hist-name(3) = '{O:'.
        lv_varkey = |{ ls_hist-name }/{ ls_hist-program }|.
      ELSE.
        lv_varkey = |{ ls_hist-name }/{ ls_hist-program }/{ ls_hist-stack }/{ ls_hist-activation }/{ ls_hist-eventtype }/{ ls_hist-eventname }|.
      ENDIF.

      LOOP AT lt_leaves INTO DATA(ls_leaf).

        "of those, the lines that address this leaf
        CLEAR lt_appl.
        LOOP AT lt_var_crit INTO ls_crit.
          IF ls_crit-field IS NOT INITIAL
         AND hist_text_matches( i_text     = ls_leaf-path
                                i_pattern  = ls_crit-field
                                i_is_field = abap_true ) IS INITIAL.
            CONTINUE.
          ENDIF.
          APPEND ls_crit TO lt_appl.
        ENDLOOP.
        IF lt_appl IS INITIAL.
          CONTINUE.
        ENDIF.

        "nothing but CHG lines = report every change of the leaf
        DATA(lv_all_chg) = abap_true.
        LOOP AT lt_appl INTO ls_crit WHERE op <> `CHG`.
          CLEAR lv_all_chg.
          EXIT.
        ENDLOOP.

        DATA(lv_key) = lv_varkey && '/' && ls_leaf-path.
        READ TABLE lt_track WITH TABLE KEY key = lv_key ASSIGNING FIELD-SYMBOL(<track>).
        IF sy-subrc = 0.
          lv_known = abap_true.
        ELSE.
          lv_known = abap_false.
          INSERT VALUE t_track( key = lv_key ) INTO TABLE lt_track ASSIGNING <track>.
        ENDIF.
        lv_old  = <track>-value.
        lv_oldm = <track>-match.

        IF lv_all_chg = abap_true.
          lv_match = abap_true.
          lv_hit = boolc( lv_known = abap_false OR lv_old <> ls_leaf-value ).
        ELSE.
          lv_match = leaf_matches_crit( is_leaf = ls_leaf it_crit = lt_appl ).
          "report every write of a matching value: first match or changed value
          lv_hit = boolc( lv_match = abap_true
                      AND ( lv_known = abap_false OR lv_oldm = abap_false OR lv_old <> ls_leaf-value ) ).
        ENDIF.
        <track>-value = ls_leaf-value.
        <track>-match = lv_match.

        IF lv_hit = abap_true.
          CLEAR ls_step.
          READ TABLE mt_steps INTO ls_step WITH KEY step = ls_hist-step.
          APPEND VALUE #( step      = ls_hist-step
                          line      = ls_step-line
                          program   = COND #( WHEN ls_step-program IS NOT INITIAL THEN ls_step-program
                                              ELSE CONV tpda_program( ls_hist-program ) )
                          include   = ls_step-include
                          event     = condense( |{ ls_hist-eventtype } { ls_hist-eventname }| )
                          variable  = condense( ls_hist-name )
                          field     = ls_leaf-path
                          old_value = COND #( WHEN lv_known = abap_true THEN lv_old )
                          value     = ls_leaf-value ) TO rt_hits.
          IF lines( rt_hits ) >= c_max_hits.
            RETURN.
          ENDIF.
        ENDIF.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.

  METHOD collect_hist_leaves.

    FIELD-SYMBOLS: <data> TYPE any,
                   <tab>  TYPE ANY TABLE,
                   <sub>  TYPE any.
    DATA: lr_sub TYPE REF TO data,
          lv_row TYPE i.

    IF ir_data IS NOT BOUND.
      RETURN.
    ENDIF.
    ASSIGN ir_data->* TO <data>.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    DATA(o_descr) = cl_abap_typedescr=>describe_by_data( <data> ).
    CASE o_descr->kind.
      WHEN cl_abap_typedescr=>kind_elem.
        APPEND INITIAL LINE TO ct_leaves ASSIGNING FIELD-SYMBOL(<leaf>).
        <leaf>-path = i_path.
        TRY.
            <leaf>-value = |{ <data> }|.
          CATCH cx_root.
        ENDTRY.
        CASE o_descr->type_kind.
          WHEN cl_abap_typedescr=>typekind_int OR cl_abap_typedescr=>typekind_int1
            OR cl_abap_typedescr=>typekind_int2
            "'8' is cl_abap_typedescr=>typekind_int8, which exists only from 7.50 on
            OR '8'
            OR cl_abap_typedescr=>typekind_packed OR cl_abap_typedescr=>typekind_float
            OR cl_abap_typedescr=>typekind_decfloat16 OR cl_abap_typedescr=>typekind_decfloat34
            OR cl_abap_typedescr=>typekind_num.
            TRY.
                <leaf>-num = <data>.
                <leaf>-is_num = abap_true.
              CATCH cx_root.
                CLEAR <leaf>-is_num.
            ENDTRY.
        ENDCASE.

      WHEN cl_abap_typedescr=>kind_struct.
        DATA(o_struct) = CAST cl_abap_structdescr( o_descr ).
        LOOP AT o_struct->components INTO DATA(ls_comp).
          ASSIGN COMPONENT ls_comp-name OF STRUCTURE <data> TO <sub>.
          IF sy-subrc <> 0.
            CONTINUE.
          ENDIF.
          GET REFERENCE OF <sub> INTO lr_sub.
          collect_hist_leaves( EXPORTING ir_data = lr_sub
                                         i_path  = COND #( WHEN i_path IS INITIAL THEN CONV string( ls_comp-name )
                                                           ELSE |{ i_path }-{ ls_comp-name }| )
                               CHANGING  ct_leaves = ct_leaves ).
        ENDLOOP.

      WHEN cl_abap_typedescr=>kind_table.
        ASSIGN <data> TO <tab>.
        LOOP AT <tab> ASSIGNING <sub>.
          lv_row = lv_row + 1.
          GET REFERENCE OF <sub> INTO lr_sub.
          collect_hist_leaves( EXPORTING ir_data = lr_sub
                                         i_path  = |{ i_path }[{ lv_row }]|
                               CHANGING  ct_leaves = ct_leaves ).
        ENDLOOP.

      WHEN OTHERS. "references/objects are tracked as separate history entries
    ENDCASE.

  ENDMETHOD.

  METHOD hist_leaf_matches.

    DATA lv_num TYPE decfloat34.

    CASE i_operator.
      WHEN `CP`.
        r_match = boolc( is_leaf-value CP i_value ).
        RETURN.
      WHEN `NP`.
        r_match = boolc( is_leaf-value NP i_value ).
        RETURN.
    ENDCASE.

    IF is_leaf-is_num = abap_true.
      TRY.
          lv_num = i_value.
        CATCH cx_root.
          RETURN. "value is not a number - no numeric match
      ENDTRY.
      CASE i_operator.
        WHEN `EQ`. r_match = boolc( is_leaf-num = lv_num ).
        WHEN `NE`. r_match = boolc( is_leaf-num <> lv_num ).
        WHEN `LT`. r_match = boolc( is_leaf-num < lv_num ).
        WHEN `LE`. r_match = boolc( is_leaf-num <= lv_num ).
        WHEN `GT`. r_match = boolc( is_leaf-num > lv_num ).
        WHEN `GE`. r_match = boolc( is_leaf-num >= lv_num ).
      ENDCASE.
    ELSE.
      DATA(lv_text) = condense( is_leaf-value ).
      CASE i_operator.
        WHEN `EQ`. r_match = boolc( lv_text = i_value ).
        WHEN `NE`. r_match = boolc( lv_text <> i_value ).
        WHEN `LT`. r_match = boolc( lv_text < i_value ).
        WHEN `LE`. r_match = boolc( lv_text <= i_value ).
        WHEN `GT`. r_match = boolc( lv_text > i_value ).
        WHEN `GE`. r_match = boolc( lv_text >= i_value ).
      ENDCASE.
    ENDIF.

  ENDMETHOD.

  METHOD hist_text_matches.

    "i_pattern is upper case; with * or + it is a CP pattern, otherwise an
    "exact name. For fields an exact name also matches a path segment:
    "NETWR -> [5]-NETWR, ITEMS[2]-NETWR; [5] -> [5]-NETWR
    DATA(lv_text) = to_upper( condense( i_text ) ).
    IF lv_text IS INITIAL.
      RETURN.
    ENDIF.
    IF i_pattern CA '*+'.
      r_match = boolc( lv_text CP i_pattern ).
      RETURN.
    ENDIF.
    IF lv_text = i_pattern.
      r_match = abap_true.
      RETURN.
    ENDIF.
    IF i_is_field = abap_true.
      r_match = boolc( lv_text CP |*-{ i_pattern }|
                    OR lv_text CP |{ i_pattern }-*|
                    OR lv_text CP |*-{ i_pattern }-*|
                    OR lv_text CP |*]-{ i_pattern }| ).
    ENDIF.

  ENDMETHOD.

  METHOD traverse.

    "ir_up already points to a fresh per-step copy built by transfer_variable
    "(create_simple_var / elem_clone / get_deep_struc). The former code here
    "pretended to deep-copy tables, but DESCRIBE FIELD on a REF TO data always
    "returns 'l', so the table branch was dead and the rest just re-derived
    "the same reference.
    m_variable = ir_up.

    CASE io_type_descr->kind.
      WHEN c_kind-struct.
        IF i_struc_name IS SUPPLIED.
          traverse_struct( io_type_descr  = io_type_descr
                           i_name        = i_name
                           i_fullname    = i_fullname
                           i_type        = i_type
                           ir_up          = ir_up
                           i_parent_calculated = i_parent_calculated
                           i_instance     = i_instance
                           i_cl_leaf      = i_cl_leaf
                           i_struc_name  = i_struc_name
                           i_suffix       = i_suffix ).
        ELSE.
          traverse_struct( io_type_descr  = io_type_descr
                           i_name        = i_name
                           i_fullname    = i_fullname
                           i_type        = i_type
                           ir_up          = ir_up
                           i_instance     = i_instance
                           i_cl_leaf      = i_cl_leaf
                           i_parent_calculated = i_parent_calculated ).
        ENDIF.

      WHEN c_kind-elem.
        traverse_elem( i_name        = i_name
                       i_fullname    = i_fullname
                       i_type        = i_type
                       ir_up          = ir_up
                       i_instance     = i_instance
                       i_cl_leaf      = i_cl_leaf
                       i_parent_calculated = i_parent_calculated ).

      WHEN c_kind-table.
        traverse_elem( i_name        = i_name
                       i_fullname    = i_fullname
                       i_type        = i_type
                       ir_up          = ir_up
                       i_instance     = i_instance
                       i_cl_leaf      = i_cl_leaf
                       i_parent_calculated = i_parent_calculated ).
    ENDCASE.

  ENDMETHOD.

  METHOD traverse_struct.

    DATA: component       TYPE abap_component_tab,
          comp_descronent LIKE LINE OF component,
          o_struct_descr  TYPE REF TO cl_abap_structdescr,
          string          TYPE string,
          parent          TYPE string.

    o_struct_descr ?= io_type_descr.

    IF  ( i_struc_name IS SUPPLIED AND i_struc_name IS NOT INITIAL ) OR i_struc_name IS NOT SUPPLIED.
      IF i_name IS NOT INITIAL.
        save_hist( EXPORTING ir_up          = ir_up
                             i_fullname    = i_fullname
                             i_name        = i_name
                             i_type        = i_type
                             i_parent_calculated = i_parent_calculated
                             i_cl_leaf     = i_cl_leaf
                             i_instance     = i_instance ).

      ENDIF.
    ENDIF.

    component = o_struct_descr->get_components( ).

    LOOP AT component INTO comp_descronent.
      IF comp_descronent-name IS INITIAL AND comp_descronent-suffix IS NOT INITIAL.
        DATA(suffix) =  comp_descronent-suffix.
      ENDIF.

      IF i_suffix IS NOT INITIAL.
        comp_descronent-name = comp_descronent-name && i_suffix.
      ENDIF.
      DATA: lr_new_struc TYPE REF TO data.
      ASSIGN ir_up->* TO FIELD-SYMBOL(<up>).
      IF comp_descronent-name IS INITIAL.
        lr_new_struc = ir_up.
      ELSE.
        ASSIGN COMPONENT comp_descronent-name OF STRUCTURE <up> TO FIELD-SYMBOL(<new>).
        IF sy-subrc <> 0.
          CONTINUE. "component not reachable - skip it instead of dumping
        ENDIF.
        GET REFERENCE OF <new> INTO lr_new_struc.
      ENDIF.

      IF comp_descronent-name IS NOT INITIAL.
        string = |{ i_fullname }-{ comp_descronent-name }|.
      ELSE.
        string = i_fullname.
      ENDIF.

      "The snapshot already contains the field values. Only object handles
      "need the debugger's instance identity, unavailable in the local copy.
      IF comp_descronent-type->type_kind = cl_abap_typedescr=>typekind_oref.
        TRY.
            DATA(quick) = cl_tpda_script_data_descr=>get_quick_info( string ).
          CATCH cx_tpda_varname.
            CONTINUE.
        ENDTRY.
        CHECK quick-typid = 'r' AND quick-quickdata IS BOUND.
        DATA: lr_variable TYPE REF TO data. "need to refaktor
        lr_variable = m_variable.

        FIELD-SYMBOLS: <symobjref> TYPE tpda_sys_symbobjref.
        ASSIGN quick-quickdata->* TO <symobjref>.

        save_hist( EXPORTING i_fullname    = string
                             i_name        = comp_descronent-name
                             i_parent_calculated = i_fullname
                             i_type        = i_type
                             i_cl_leaf     = i_cl_leaf
                             i_instance     = <symobjref>-instancename ).

        create_reference( EXPORTING i_name      = string
                                    i_type      = i_type
                                    i_shortname = comp_descronent-name
                                    i_quick     = quick ).

        m_variable = lr_variable.
      ELSE.
        IF i_name IS NOT INITIAL.
          IF i_parent_calculated IS NOT INITIAL.
            parent = |{ i_parent_calculated }-{ i_name }|.
          ELSE.
            parent = i_name.
          ENDIF.
        ELSE.
          parent = i_parent_calculated.
        ENDIF.
        traverse( io_type_descr  = comp_descronent-type
                  i_name        = comp_descronent-name
                  i_fullname    = string
                  i_type        = i_type
                  ir_up          = lr_new_struc
                  i_parent_calculated = parent
                  i_struc_name  = comp_descronent-name
                  i_cl_leaf      = i_cl_leaf
                  i_instance     = i_instance
                  i_suffix       = suffix ).
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD traverse_elem.

    save_hist( EXPORTING ir_up          = ir_up
                         i_fullname    = i_fullname
                         i_name        = i_name
                         i_parent_calculated = i_parent_calculated
                         i_type        = i_type
                         i_cl_leaf     = i_cl_leaf
                         i_instance     = i_instance ).

  ENDMETHOD.

  METHOD read_include.

    DATA lv_include TYPE sycprog.
    DATA lt_text TYPE tpda_sys_srctab_t.

    lv_include = i_include.
    CHECK lv_include IS NOT INITIAL.
    READ TABLE mt_temp_sources WITH TABLE KEY include = lv_include INTO DATA(ls_temp).
    IF sy-subrc = 0.
      rt_source = ls_temp-lines.
      RETURN.
    ENDIF.
    READ REPORT lv_include INTO rt_source.
    "not SY-SUBRC: the ATC build reads the source through a method
    CHECK rt_source IS INITIAL.
    "the program has ended: the debugger may not be asked any more (it would end the session)
    CHECK mv_ended = abap_false.
    TRY.
        DATA(lo_control) = NEW cl_tpda_control( ).
        lo_control->if_tpda_control~get_srctext( EXPORTING inclname = lv_include
                                                 IMPORTING srctab   = lt_text ).
      CATCH cx_static_check cx_dynamic_check INTO DATA(lo_error).
        APPEND |source of { lv_include }: { lo_error->get_text( ) }| TO mt_rfc_log.
        RETURN.
    ENDTRY.
    LOOP AT lt_text INTO DATA(lv_line).
      APPEND lv_line TO rt_source.
    ENDLOOP.
    "kept: the text is gone with the debuggee, the recording is not
    INSERT VALUE #( include = lv_include lines = rt_source ) INTO TABLE mt_temp_sources.

  ENDMETHOD.

  METHOD ci_include.

    DATA lt_lines TYPE sci_include.

    ro_include = cl_ci_source_include=>create( p_name = i_include ).
    CHECK ro_include->lines IS INITIAL.
    LOOP AT read_include( i_include ) INTO DATA(lv_line).
      APPEND lv_line TO lt_lines.
    ENDLOOP.
    CHECK lt_lines IS NOT INITIAL.
    ro_include = cl_ci_source_include=>feed( p_include = lt_lines ).

  ENDMETHOD.

  METHOD note_activation.
    "A local belongs to one run of its routine. The stack level alone does not
    "say which run: the same routine called twice in a row at the same level
    "has the same program, eventtype, eventname and stacklevel, and the locals
    "of the two calls would become one variable with one shared history.
    "So every entry into a routine gets a number of its own, and the level it
    "runs at remembers it.
    "Going deeper is a call, and so is another routine appearing at the same
    "level. Coming back is not: the caller's activation goes on, and the number
    "kept for its level is the one it was entered with.
    READ TABLE mt_activation ASSIGNING FIELD-SYMBOL(<act>)
         WITH TABLE KEY level = ms_stack-stacklevel.
    IF sy-subrc <> 0.
      INSERT VALUE #( level = ms_stack-stacklevel ) INTO TABLE mt_activation
             ASSIGNING <act>.
    ENDIF.

    DATA(lv_new) = abap_false.
    IF <act>-act = 0.
      lv_new = abap_true.
    ELSEIF ms_stack-stacklevel > ms_stack_prev-stacklevel.
      lv_new = abap_true.
    ELSEIF ms_stack-stacklevel = ms_stack_prev-stacklevel
       AND ( ms_stack-program   <> ms_stack_prev-program
          OR ms_stack-eventtype <> ms_stack_prev-eventtype
          OR ms_stack-eventname <> ms_stack_prev-eventname ).
      lv_new = abap_true.
    ENDIF.

    IF lv_new = abap_true.
      ADD 1 TO m_activation.
      <act>-act = m_activation.
    ENDIF.

    m_act_now = <act>-act.

    "levels below the current one belong to calls that have returned - their
    "numbers must not be reused when a new call reaches the same depth
    DELETE mt_activation WHERE level > ms_stack-stacklevel.
  ENDMETHOD.

ENDCLASS.
