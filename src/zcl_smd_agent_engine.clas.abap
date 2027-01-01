CLASS zcl_smd_agent_engine DEFINITION PUBLIC ABSTRACT INHERITING FROM zcl_smd_debugger_base CREATE PUBLIC.

  "The recording engine of the agent scripts: steps, run-to, flow, stops,
  "values and history, without any window. The scripts Z_SMART_DEBUGGER_MCP
  "(its own window, read through SAP GUI scripting) and Z_SMART_DEBUGGER_DIAG
  "(the debugger tool Script Wrapper, read through DIAG) are thin shells on it.

  PUBLIC SECTION.
    TYPES: BEGIN OF ty_variable,
             name TYPE string,
             type_name TYPE string,
             value TYPE string,
             available TYPE abap_bool,
             issue TYPE string,
             is_table TYPE abap_bool,
             rows_json TYPE string_table,
           END OF ty_variable,
           ty_variables TYPE STANDARD TABLE OF ty_variable WITH EMPTY KEY,
           BEGIN OF ty_frame,
             activation TYPE i,
             program TYPE string,
             include TYPE tpda_include,
             line TYPE i,
             stacklevel TYPE i,
             eventtype TYPE string,
             eventname TYPE string,
           END OF ty_frame,
           ty_frames TYPE STANDARD TABLE OF ty_frame WITH EMPTY KEY,
           BEGIN OF ty_flow_change,
             removed TYPE i,
             pushed TYPE ty_frames,
           END OF ty_flow_change,
           ty_flow_changes TYPE STANDARD TABLE OF ty_flow_change WITH EMPTY KEY,
           BEGIN OF ty_change,
             step TYPE i,
             location TYPE ty_frame,
             name TYPE string,
             old_value TYPE string,
             new_value TYPE string,
           END OF ty_change,
           ty_changes TYPE STANDARD TABLE OF ty_change WITH EMPTY KEY,
           BEGIN OF ty_initial,
             step TYPE i,
             activation TYPE i,
             name TYPE string,
             value TYPE string,
           END OF ty_initial,
           BEGIN OF ty_table_event,
             step TYPE i,
             activation TYPE i,
             name TYPE string,
             is_delta TYPE abap_bool,
             delta_from TYPE i,
             delta_del TYPE i,
             rows_json TYPE string_table,
           END OF ty_table_event,
           BEGIN OF ty_trace_source,
             include TYPE progname,
             lines TYPE string_table,
           END OF ty_trace_source,
           "Code a recording left out because of the profile, by routine:
           "how often it was entered and stepped out of, or stepped over.
           BEGIN OF ty_skipped,
             program TYPE string,
             include TYPE tpda_include,
             eventtype TYPE string,
             eventname TYPE string,
             why TYPE string,
             entries TYPE i,
           END OF ty_skipped,
           "A walk along a path (ZCL_SMD_PATH_SEARCH): its end and what it saw.
           BEGIN OF ty_path_walk,
             end TYPE string,
             steps TYPE i,
             jumps TYPE i,
             stops TYPE i,
             log TYPE string_table,
             reasoning TYPE zcl_smd_path_search=>tt_thoughts,
             text TYPE string_table,
           END OF ty_path_walk,
           BEGIN OF ty_snapshot,
             tables TYPE STANDARD TABLE OF ty_table_event WITH EMPTY KEY,
             initial_values TYPE STANDARD TABLE OF ty_initial WITH EMPTY KEY,
             changes TYPE ty_changes,
             history_truncated TYPE abap_bool,
             trace_target_supported TYPE abap_bool,
             z_exit_supported TYPE abap_bool,
             breakpoint_supported TYPE abap_bool,
             flow_supported TYPE abap_bool,
             flow_changes TYPE ty_flow_changes,
             flow_steps TYPE i,
             recording_id TYPE string,
             recording_program TYPE progname,
             trace_sources TYPE STANDARD TABLE OF ty_trace_source WITH EMPTY KEY,
             protocol TYPE string,
             revision TYPE i,
             status TYPE string,
             message TYPE string,
             mcp_trace TYPE STANDARD TABLE OF ty_frame WITH EMPTY KEY,
             reason TYPE string,
             stack TYPE STANDARD TABLE OF ty_frame WITH EMPTY KEY,
             source_start TYPE i,
             source TYPE string_table,
             variables TYPE STANDARD TABLE OF ty_variable WITH EMPTY KEY,
             truncated TYPE abap_bool,
             profile TYPE string,
             skipped TYPE STANDARD TABLE OF ty_skipped WITH EMPTY KEY,
             path TYPE ty_path_walk,
           END OF ty_snapshot,
           BEGIN OF ty_rfc_source,
             incl TYPE tpda_include,
             calls TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line,
             statements TYPE zcl_smd_rfc_stack=>tt_statements,
           END OF ty_rfc_source.

    "A page is a transport unit. It never limits a debuggee value.
    CONSTANTS page_bytes TYPE i VALUE 196608.

    METHODS path_step REDEFINITION.

  PROTECTED SECTION.
    DATA snapshot TYPE ty_snapshot.
    DATA estimated_bytes TYPE p LENGTH 16 DECIMALS 0.
    DATA names TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    "Set by the shell for a run without a step limit (the MCP prompt).
    DATA offline TYPE abap_bool.
    "F5 n: how many steps into one F5 command takes, each recorded with its
    "values; 0 or 1 is one. A break-point, the last statement of an event
    "block or the end of the program stops it before.
    DATA step_count TYPE i.
    "What the profile left out of the current trace.
    DATA skipped TYPE STANDARD TABLE OF ty_skipped WITH EMPTY KEY.
    DATA steps_only TYPE abap_bool.
    DATA flow_changes TYPE ty_flow_changes.
    DATA flow_steps TYPE i.
    DATA flow_stack TYPE ty_frames.
    DATA recording_id TYPE string.
    DATA recording_program TYPE progname.
    DATA: BEGIN OF trace_target,
            progname TYPE progname,
            inclname TYPE progname,
            line TYPE i,
            stop_on_z_exit TYPE abap_bool,
          END OF trace_target.
    DATA sent_sources TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line.
    DATA rfc_sources TYPE HASHED TABLE OF ty_rfc_source WITH UNIQUE KEY incl.
    DATA rfc_serial TYPE i.
    DATA control TYPE REF TO cl_tpda_control.
    "The debuggee is gone. Any further debugger call would close the debugger.
    DATA ended TYPE abap_bool.
    DATA reason TYPE string.
    DATA clipped TYPE abap_bool.

    METHODS new_recording_id.
    "Before a movement command: saves the pending backup and starts a new
    "trace. False when the backup failed; nothing is discarded then.
    METHODS start_move IMPORTING action TYPE ui_func RETURNING VALUE(ok) TYPE abap_bool.
    "The movement command itself, after start_move. PAYLOAD is the JSON
    "target of F8_STEPS (trace target) and RUN_TO (breakpoint line).
    METHODS do_move IMPORTING action TYPE ui_func payload TYPE string OPTIONAL
                    RAISING cx_static_check cx_dynamic_check.
    "Fills SNAPSHOT for the stop STATE: stack, source, values, history.
    METHODS build_snapshot IMPORTING state TYPE string detail TYPE string OPTIONAL.
    "Walks along the path in SOURCE: a local file, or the lines themselves as
    "a JSON array. PATH_RECORD adds the values of this right run to the file,
    "or answers with the lines in PATH-TEXT. PATH_SEARCH looks for the cause
    "in a wrong run, PATH_NEXT goes on behind the difference found last.
    METHODS walk_path IMPORTING action TYPE string source TYPE string.
    METHODS load_path IMPORTING source TYPE string RETURNING VALUE(error) TYPE string.
    METHODS save_path IMPORTING target TYPE string RETURNING VALUE(error) TYPE string.
    METHODS capture_flow IMPORTING frames TYPE ty_frames.
    METHODS is_application_frame IMPORTING frame TYPE ty_frame RETURNING VALUE(result) TYPE abap_bool.
    METHODS collect RAISING cx_static_check cx_dynamic_check.
    METHODS run_to IMPORTING payload TYPE string resume TYPE abap_bool DEFAULT abap_true
                   RAISING cx_static_check cx_dynamic_check.
    METHODS prepare_rfc IMPORTING frame TYPE ty_frame RETURNING VALUE(token) TYPE string.
    METHODS advance IMPORTING action TYPE ui_func RAISING cx_static_check cx_dynamic_check.
    METHODS step IMPORTING command TYPE i RAISING cx_static_check cx_dynamic_check.
    METHODS capture_stop IMPORTING frame TYPE ty_frame.
    METHODS export_history.
    METHODS read_mcp_root IMPORTING var_name TYPE string.
    METHODS add_variable IMPORTING var_name TYPE string
                                   component_info TYPE tpda_scr_quick_info OPTIONAL.
    METHODS row_json IMPORTING cells TYPE ty_variables RETURNING VALUE(result) TYPE string.
    METHODS cell_json IMPORTING cell TYPE ty_variable RETURNING VALUE(result) TYPE string.
    METHODS read_values IMPORTING frame TYPE ty_frame.
    "A break-point on the last statement of every event block of the programs
    "on the stack (MT_EVENT_ENDS). A trace stops there: the step after it may
    "end the program, and the debugger with it, before the trace is saved.
    METHODS arm_event_stops IMPORTING frames TYPE ty_frames.
    "The event block of the profile's SKIP_EVENTS this stack runs in; empty when none.
    METHODS passed_event IMPORTING frames TYPE zcl_smd_appl=>tt_stack RETURNING VALUE(result) TYPE string.
    METHODS note_skipped IMPORTING frame TYPE ty_frame why TYPE string.

  PRIVATE SECTION.
    CONSTANTS path_step_limit TYPE i VALUE 10000.
    DATA path_search TYPE REF TO zcl_smd_path_search.
    "PATH_NEXT is possible only where the last walk stands behind a difference.
    DATA path_found TYPE abap_bool.
ENDCLASS.



CLASS zcl_smd_agent_engine IMPLEMENTATION.

  METHOD new_recording_id.
    TRY.
        "create_uuid_c36_static exists only from 7.50 on: format a C32 UUID the same way
        DATA(uuid) = cl_system_uuid=>create_uuid_c32_static( ).
        recording_id = |{ uuid(8) }-{ uuid+8(4) }-{ uuid+12(4) }-{ uuid+16(4) }-{ uuid+20(12) }|.
      CATCH cx_uuid_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD start_move.
    "Do not discard the previous block if a backup write failed.
    IF backup_trace( force_save = abap_true ) = abap_true.
      reason = 'backup_failed'.
      RETURN.
    ENDIF.
    ADD saved_step TO backup_offset.
    CLEAR: saved_step, saved_history, mv_stop_reason.
    "One trace per movement command. Refresh preserves the last trace.
    CLEAR: mt_steps, mt_vars_hist, mt_vars_hist_view, mt_state, mt_activation,
           ms_stack, ms_stack_prev, m_step, m_hist_step, m_act_now, clipped.
    CLEAR trace_target.
    CLEAR: flow_changes, flow_stack, flow_steps, skipped.
    steps_only = COND abap_bool( WHEN action = 'F8_STEPS' OR action = 'FLOW' THEN abap_true ELSE abap_false ).
    "the program moves on: the walk does not stand where it stopped any more
    CLEAR path_found.
    ok = abap_true.
  ENDMETHOD.

  METHOD walk_path.
    DATA error TYPE string.
    DATA outcome TYPE string.
    DATA(next) = path_found.
    DATA(state) = COND string( WHEN ended = abap_true THEN `ended` ELSE `stopped` ).

    CLEAR reason.
    IF action = 'PATH_NEXT'.
      IF next = abap_false.
        error = 'PATH_NEXT goes on behind a difference that PATH_SEARCH has just found; there is none'.
      ENDIF.
    ELSE.
      error = load_path( source ).
      IF error IS INITIAL AND action = 'PATH_SEARCH' AND path_search->has_good( ) = abap_false.
        error = 'The path holds no values of a right run. Send PATH_RECORD in the right run first'.
      ENDIF.
    ENDIF.
    IF error IS NOT INITIAL.
      build_snapshot( state = state detail = error ).
      RETURN.
    ENDIF.
    IF start_move( 'PATH' ) = abap_false.
      build_snapshot( state = state detail = 'Backup failed. Retry before moving.' ).
      RETURN.
    ENDIF.

    "the stop the walk starts at is the baseline of the trace, as in ADVANCE
    DATA(start_step) = path_step( ).
    DATA(told) = lines( path_search->mt_log ).
    DATA(explained) = lines( path_search->mt_reasoning ).
    CASE action.
      WHEN 'PATH_RECORD'.
        outcome = path_search->record( ).
      WHEN 'PATH_SEARCH'.
        outcome = path_search->search( ).
      WHEN OTHERS.
        outcome = path_search->go_on( start_step ).
    ENDCASE.
    ended = mv_ended.
    reason = |path_{ outcome }|.
    path_found = boolc( outcome = zcl_smd_path_search=>c_end-found AND ended = abap_false ).

    DATA(log) = path_search->mt_log.
    "the trace begins anew with every command, and so do its step numbers
    DATA(reasoning) = path_search->mt_reasoning.
    IF action = 'PATH_NEXT'.
      IF told > 0.
        DELETE log TO told.
      ENDIF.
      IF explained > 0.
        DELETE reasoning TO explained.
      ENDIF.
    ENDIF.
    DATA kept TYPE string_table.
    IF outcome = zcl_smd_path_search=>c_end-recorded AND source(1) = `[`.
      kept = path_search->text( ).
      APPEND |{ path_search->mv_stops } statements of the right run are in this answer| TO log.
    ELSEIF outcome = zcl_smd_path_search=>c_end-recorded.
      error = save_path( source ).
      IF error IS INITIAL.
        APPEND |{ path_search->mv_stops } statements of the right run are in { source }| TO log.
      ELSE.
        reason = 'path_not_saved'.
        APPEND error TO log.
      ENDIF.
    ELSEIF outcome = zcl_smd_path_search=>c_end-nothing.
      APPEND `No difference on the path in this block` TO log.
    ENDIF.
    READ TABLE log INDEX lines( log ) INTO DATA(last_line).
    build_snapshot( state = COND #( WHEN ended = abap_true THEN `ended` ELSE `stopped` ) detail = last_line ).
    snapshot-path = VALUE #( end = outcome steps = path_search->mv_steps jumps = path_search->mv_jumps
                             stops = path_search->mv_stops log = log reasoning = reasoning
                             text = kept ).
  ENDMETHOD.

  METHOD path_step.
    DATA logical TYPE zcl_smd_appl=>tt_stack.
    DATA frame TYPE ty_frame.
    CHECK mv_ended = abap_false.
    TRY.
        DATA(frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
      CATCH cx_static_check cx_dynamic_check INTO DATA(failure).
        APPEND |PATH: not recorded, { failure->get_text( ) }| TO mt_rfc_log.
        RETURN.
    ENDTRY.
    MOVE-CORRESPONDING frames TO logical.
    CHECK logical IS NOT INITIAL.
    join_stack( EXPORTING i_call = `` CHANGING ct_stack = logical ).
    MOVE-CORRESPONDING logical[ 1 ] TO frame.
    timing_arrived( steps_only ).
    CLEAR: snapshot-variables, snapshot-truncated, snapshot-message.
    read_values( frame ).
    capture_stop( frame ).
    timing_saved( ).
    start_timing( ).
    "the baseline is step 1 here and is not part of the trace that is sent
    rv_step = m_step - 1.
  ENDMETHOD.

  METHOD load_path.
    DATA lines TYPE string_table.
    DATA place TYPE string.
    IF source IS INITIAL.
      error = 'The command needs a path: its local file or its lines as a JSON array'.
      RETURN.
    ENDIF.
    IF source(1) = `[`.
      place = 'in the request'.
      /ui2/cl_json=>deserialize( EXPORTING json = source CHANGING data = lines ).
    ELSE.
      place = source.
      cl_gui_frontend_services=>gui_upload(
        EXPORTING filename = source filetype = 'ASC' codepage = '4110'
        CHANGING data_tab = lines
        EXCEPTIONS OTHERS = 1 ).
      IF sy-subrc <> 0.
        error = |Path { source } not read|.
        RETURN.
      ENDIF.
    ENDIF.
    path_search = NEW #( io_debugger = me
                         i_limit = path_step_limit
                         i_table_rows = COND i( WHEN profile-table_rows IS INITIAL THEN -1 ELSE profile-table_rows ) ).
    error = path_search->load( lines ).
    IF error IS NOT INITIAL.
      error = |Path { place } not taken. { error }|.
    ENDIF.
  ENDMETHOD.

  METHOD save_path.
    DATA(lines) = path_search->text( ).
    cl_gui_frontend_services=>gui_download(
      EXPORTING filename = target filetype = 'ASC' codepage = '4110'
      CHANGING data_tab = lines
      EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      error = |The right run was walked but { target } is not written|.
    ENDIF.
  ENDMETHOD.

  METHOD do_move.
    CASE action.
      WHEN 'PROMPT'.
        DATA(start_stack) = snapshot-stack.
        "Refresh after a steps-only command, which omits the baseline.
        CLEAR: snapshot-variables, snapshot-message, snapshot-truncated.
        read_values( start_stack[ 1 ] ).
        advance( 'F8' ).
      WHEN 'F8_STEPS'.
        IF payload IS NOT INITIAL.
          /ui2/cl_json=>deserialize( EXPORTING json = payload CHANGING data = trace_target ).
        ENDIF.
        advance( 'F8' ).
      WHEN 'FLOW'.
        flow_stack = snapshot-stack.
        advance( 'F8' ).
      WHEN 'RUN_TO'.
        run_to( payload ).
      WHEN 'FAST'.
        reason = 'continue'.
        step( cl_tpda_script_debugger_ctrl=>debug_continue ).
      WHEN OTHERS.
        advance( action ).
    ENDCASE.
    mv_stop_reason = reason.
    IF reason <> 'backup_failed' AND backup_trace( force_save = abap_true ) = abap_true.
      reason = 'backup_failed'.
    ENDIF.
  ENDMETHOD.

  METHOD build_snapshot.
    DATA(next_revision) = snapshot-revision + 1.
    snapshot = VALUE #( protocol = 'smd-mcp/1' revision = next_revision
                        trace_target_supported = abap_true z_exit_supported = abap_true breakpoint_supported = abap_true
                        flow_supported = abap_true flow_changes = flow_changes flow_steps = flow_steps
                        reason = reason status = state message = detail ).
    IF state = 'stopped'.
      TRY.
          collect( ).
        CATCH cx_root INTO DATA(error).
          snapshot-status = 'error'.
          snapshot-message = error->get_text( ).
      ENDTRY.
    ENDIF.
    IF recording_program IS INITIAL AND snapshot-stack IS NOT INITIAL.
      recording_program = snapshot-stack[ 1 ]-program.
    ENDIF.
    snapshot-recording_id = recording_id.
    snapshot-recording_program = recording_program.
    snapshot-profile = profile_text( ).
    snapshot-skipped = skipped.
    "the same warning the Smart Debugger window shows a user there; set
    "after COLLECT, which takes a message for values it could not read
    IF snapshot-status = 'stopped' AND reason = 'event_end' AND snapshot-message IS INITIAL.
      snapshot-message = 'Last statement of the event: the next step may end the program and the debugger session'.
    ENDIF.
    export_history( ).
    "Every include the recording names goes along once, with the first
    "snapshot that names it, read in this session at this moment: the
    "replay shows the code that ran, and needs no ADT.
    DATA(source_frames) = snapshot-mcp_trace.
    APPEND LINES OF snapshot-stack TO source_frames.
    LOOP AT snapshot-flow_changes INTO DATA(flow_change).
      APPEND LINES OF flow_change-pushed TO source_frames.
    ENDLOOP.
    LOOP AT source_frames INTO DATA(source_frame) WHERE include IS NOT INITIAL.
      IF line_exists( sent_sources[ table_line = source_frame-include ] ).
        CONTINUE.
      ENDIF.
      INSERT CONV progname( source_frame-include ) INTO TABLE sent_sources.
      DATA(source_entry) = VALUE ty_trace_source( include = source_frame-include ).
      source_entry-lines = read_include( source_entry-include ).
      IF source_entry-lines IS NOT INITIAL.
        APPEND source_entry TO snapshot-trace_sources.
      ENDIF.
    ENDLOOP.
    IF snapshot-stack IS NOT INITIAL AND mt_steps IS NOT INITIAL.
      snapshot-stack[ 1 ]-activation = m_act_now.
    ENDIF.
  ENDMETHOD.

  METHOD run_to.
    DATA target TYPE tpda_scr_bp_srcline.
    /ui2/cl_json=>deserialize( EXPORTING json = payload CHANGING data = target ).
    IF target-line <= 0 OR target-progname IS INITIAL OR target-inclname IS INITIAL.
      reason = 'invalid_target'.
      RETURN.
    ENDIF.
    DATA(existing) = cl_tpda_script_bp_services=>get_all_bps( ).
    "Never adopt or delete a breakpoint that already belongs to the user.
    IF line_exists( existing[ inclnamesrc = target-inclname linesrc = target-line ] ).
      reason = 'existing_breakpoint'.
      RETURN.
    ENDIF.
    DATA(owned_id) = cl_tpda_script_bp_services=>set_bp_source(
      p_source = target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
    IF owned_id <= 0.
      reason = 'breakpoint_failed'.
      RETURN.
    ENDIF.

    IF resume = abap_false.
      reason = 'breakpoint_set'.
      RETURN.
    ENDIF.

    reason = 'run_to'.
    TRY.
        step( cl_tpda_script_debugger_ctrl=>debug_continue ).
      CATCH cx_root INTO DATA(failure).
        cl_tpda_script_bp_services=>delete_bp( owned_id ).
        RAISE EXCEPTION failure.
    ENDTRY.
    CHECK ended = abap_false.
    cl_tpda_script_bp_services=>delete_bp( owned_id ).
  ENDMETHOD.

  METHOD step.
    "DEBUGGER_CONTROLLER->DEBUG_STEP closes the debugger window as soon as the
    "debuggee ends, and the unsent block goes with it. The same kernel call
    "through an own controller leaves the window open for the last block.
    IF control IS NOT BOUND.
      control = NEW #( ).
    ENDIF.
    TRY.
        control->if_tpda_control~debug_step( cmd = command ).
      CATCH cx_tpda_sys_comm_dbgsessionend.
        ended = mv_ended = abap_true.
        reason = 'ended'.
        RETURN.
      CATCH cx_tpda_sys_rtctrl_status ##NO_HANDLER.
        "Why the debuggee stopped, such as a breakpoint. The caller reads the stack.
    ENDTRY.
    cl_tpda_ctrl_handler=>raise_event_script_action( p_cmd = command ).
  ENDMETHOD.

  METHOD is_application_frame.
    result = COND abap_bool( WHEN frame-include IS NOT INITIAL AND frame-include <> '<SYSINI>'
      AND frame-eventname <> 'SYSTEM-EXIT' AND is_z_or_custom_code( i_program = frame-program i_include = frame-include ) = abap_true THEN abap_true ELSE abap_false ).
  ENDMETHOD.

  METHOD prepare_rfc.
    "No editor in MCP. Scan each include just once, ignoring comments and literals.
    CHECK frame-include IS NOT INITIAL AND frame-line > 0 AND frame-eventtype <> 'RFC'.
    READ TABLE rfc_sources WITH TABLE KEY incl = frame-include ASSIGNING FIELD-SYMBOL(<src>).
    IF sy-subrc <> 0.
      INSERT VALUE #( incl = frame-include ) INTO TABLE rfc_sources ASSIGNING <src>.
      DATA source_lines TYPE string_table.
      DATA tokens TYPE STANDARD TABLE OF stokes WITH EMPTY KEY.
      DATA statements TYPE STANDARD TABLE OF sstmnt WITH EMPTY KEY.
      TRY.
          source_lines = read_include( frame-include ).
          CHECK source_lines IS NOT INITIAL.
          SCAN ABAP-SOURCE source_lines TOKENS INTO tokens STATEMENTS INTO statements.
          CHECK sy-subrc = 0.
        CATCH cx_root.
          RETURN.
      ENDTRY.
      LOOP AT statements INTO DATA(stmt).
        CHECK stmt-from > 0.
        READ TABLE tokens INDEX stmt-from INTO DATA(head).
        CHECK sy-subrc = 0.
        APPEND VALUE #( line = head-row name = head-str ) TO <src>-statements.
        CHECK head-str = 'CALL' AND stmt-to >= stmt-from + 3.
        READ TABLE tokens INDEX stmt-from + 1 INTO DATA(kind).
        CHECK sy-subrc = 0 AND kind-str = 'FUNCTION'.
        LOOP AT tokens INTO DATA(word) FROM stmt-from + 3 TO stmt-to.
          IF word-str = 'DESTINATION'.
            INSERT CONV i( head-row ) INTO TABLE <src>-calls.
            EXIT.
          ENDIF.
          IF word-str = 'STARTING' OR word-str = 'BACKGROUND' OR word-str = 'EXPORTING'
             OR word-str = 'IMPORTING' OR word-str = 'TABLES' OR word-str = 'CHANGING'.
            EXIT.
          ENDIF.
        ENDLOOP.
      ENDLOOP.
    ENDIF.
    CHECK line_exists( <src>-calls[ table_line = frame-line ] ).
    IF profile-skip_rfc = abap_true.
      note_skipped( frame = frame why = 'rfc_stepped_over' ).
      token = 'OVER'.
      RETURN.
    ENDIF.
    ADD 1 TO rfc_serial.
    IF arm_return( caller = CORRESPONDING #( frame ) call_id = rfc_serial statements = <src>-statements ) = abap_true.
      token = |{ rfc_serial }|.
    ELSE.
      token = 'OVER'.
    ENDIF.
  ENDMETHOD.

  METHOD advance.
    CHECK action = 'F5' OR action = 'F6' OR action = 'F7' OR action = 'F8'.
    DATA breaks TYPE tpda_bp_persistent_it.
    DATA initial_depth TYPE i.
    DATA frame TYPE ty_frame.
    DATA skip TYPE abap_bool.
    DATA pass_over TYPE abap_bool.
    DATA event_passed TYPE string.
    DATA event_noted TYPE string.
    frame = snapshot-stack[ 1 ].
    initial_depth = frame-stacklevel.
    DATA logical TYPE zcl_smd_appl=>tt_stack.
    DATA call_token TYPE string.
    DATA bridge_steps TYPE i.
    DATA steps_taken TYPE i.
    breaks = cl_tpda_script_bp_services=>get_all_bps( ).

    reason = 'limit'.
    IF flow_stack IS INITIAL.
      capture_stop( snapshot-stack[ 1 ] ).
    ENDIF.
    "VOLUME limits what the block adds. The values at its start go into every
    "answer anyway; counted, a wide table there (a field catalog) used up the
    "limit before the first step, and every block recorded a single step.
    CLEAR estimated_bytes.
    arm_event_stops( snapshot-stack ).
    IF trace_target-line > 0 AND snapshot-stack[ 1 ]-program = trace_target-progname
       AND snapshot-stack[ 1 ]-include = trace_target-inclname AND snapshot-stack[ 1 ]-line = trace_target-line.
      reason = 'trace_target'.
      RETURN.
    ENDIF.
    DATA(saw_application) = abap_false.
    IF trace_target-stop_on_z_exit = abap_true.
      LOOP AT snapshot-stack INTO DATA(initial_frame).
        IF is_application_frame( initial_frame ) = abap_true.
          saw_application = abap_true.
          EXIT.
        ENDIF.
      ENDLOOP.
    ENDIF.
    DATA(flow_mode) = COND abap_bool( WHEN flow_stack IS NOT INITIAL THEN abap_true ELSE abap_false ).
    DATA flow_frames TYPE ty_frames.
    DATA(step_limit) = COND i( WHEN flow_mode = abap_true THEN 10000
                                WHEN steps_only = abap_true THEN 5000 ELSE 1000 ).
    DO.
      IF offline = abap_false AND sy-index > step_limit.
        RETURN.
      ENDIF.
      IF flow_mode = abap_true.
        flow_steps = flow_steps + 1.
      ELSE.
        start_timing( ).
      ENDIF.
      CLEAR: call_token, mv_return_hit.
      IF mv_rfc_bridge = abap_true.
        ADD 1 TO bridge_steps.
        IF bridge_steps > 4.
          reason = 'rfc_stalled'.
          RETURN.
        ENDIF.
      ELSE.
        CLEAR bridge_steps.
        IF skip = abap_false.
          call_token = prepare_rfc( frame ).
        ENDIF.
      ENDIF.
      IF skip = abap_true AND mv_rfc_bridge = abap_false AND mo_rfc_stack IS BOUND
         AND mo_rfc_stack->is_bottom( ) = abap_false.
        IF pass_over = abap_true.
          mv_last_command = 'F6'.
          step( cl_tpda_script_debugger_ctrl=>debug_step_over ).
        ELSE.
          mv_last_command = 'F7'.
          step( cl_tpda_script_debugger_ctrl=>debug_step_out ).
        ENDIF.
      ELSEIF call_token = 'OVER'.
        CLEAR call_token.
        mv_last_command = 'F6'.
        step( cl_tpda_script_debugger_ctrl=>debug_step_over ).
      ELSE.
        mv_last_command = 'F5'.
        step( cl_tpda_script_debugger_ctrl=>debug_step_into ).
      ENDIF.
      IF ended = abap_true.
        IF flow_mode = abap_true.
          CLEAR flow_frames.
          capture_flow( flow_frames ).
        ENDIF.
        RETURN.
      ENDIF.
      DATA(frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
      READ TABLE frames INDEX 1 INTO DATA(current).
      IF sy-subrc <> 0.
        reason = 'ended'.
        ended = mv_ended = abap_true.
        IF flow_mode = abap_true.
          CLEAR flow_frames.
          capture_flow( flow_frames ).
        ENDIF.
        RETURN.
      ENDIF.
      DATA event_frames TYPE ty_frames.
      MOVE-CORRESPONDING frames TO event_frames.
      arm_event_stops( event_frames ).
      MOVE-CORRESPONDING frames TO logical.
      join_stack( EXPORTING i_call = call_token CHANGING ct_stack = logical ).
      IF mv_return_hit = abap_true.
        "Drop released temporary breakpoints from the per-command snapshot.
        breaks = cl_tpda_script_bp_services=>get_all_bps( ).
      ENDIF.
      IF mv_rfc_bridge = abap_true AND action <> 'F5'
         AND NOT line_exists( breaks[ inclnamesrc = current-include linesrc = current-line ] ).
        CONTINUE.
      ENDIF.
      IF flow_mode = abap_false.
        timing_arrived( steps_only ).
      ENDIF.
      MOVE-CORRESPONDING logical[ 1 ] TO frame.
      "an event block the profile leaves out: its own statements one by one
      "with F6, for F7 there would run on into the next event; what it calls
      "is stepped out of. Its last statement is recorded all the same: the
      "step after it may end the program (ARM_EVENT_STOPS)
      CLEAR pass_over.
      event_passed = passed_event( logical ).
      IF event_passed IS NOT INITIAL
         AND NOT line_exists( breaks[ inclnamesrc = frame-include linesrc = frame-line ] )
         AND NOT line_exists( mt_event_ends[ inclname = frame-include line = frame-line ] ).
        IF event_passed <> event_noted.
          note_skipped( frame = frame why = 'event_passed' ).
          event_noted = event_passed.
        ENDIF.
        skip = abap_true.
        pass_over = boolc( frame-eventtype = 'EVENT' ).
        CONTINUE.
      ENDIF.
      IF event_passed IS INITIAL.
        CLEAR event_noted.
      ENDIF.
      "code the profile leaves out: step out of it unrecorded, unless a
      "break-point of the user's stops there
      "the local class the debugger names for the current frame, so a
      "profile can leave out LCL_X=>METHOD
      DATA(local_class) = COND string( WHEN current-include = frame-include AND current-line = frame-line
                                       THEN current-locclassname ).
      IF in_profile( frame = CORRESPONDING #( frame ) base = initial_depth local_class = local_class ) = abap_false
         AND NOT line_exists( breaks[ inclnamesrc = frame-include linesrc = frame-line ] ).
        note_skipped( frame = frame why = 'stepped_out' ).
        skip = abap_true.
        CONTINUE.
      ENDIF.
      CLEAR: snapshot-variables, snapshot-truncated, snapshot-message.
      IF steps_only = abap_false.
        read_values( frame ).
      ENDIF.
      IF flow_mode = abap_true.
        MOVE-CORRESPONDING logical TO flow_frames.
        capture_flow( flow_frames ).
      ELSE.
        capture_stop( frame ).
        timing_saved( ).
        IF backup_trace( ) = abap_true.
          reason = 'backup_failed'.
          RETURN.
        ENDIF.
      ENDIF.
      IF trace_target-line > 0 AND frame-program = trace_target-progname
         AND frame-include = trace_target-inclname AND frame-line = trace_target-line.
        reason = 'trace_target'.
        RETURN.
      ENDIF.
      "the last statement of an event block before a break-point: its own
      "break-point (ARM_EVENT_STOPS) would otherwise hide that the next step
      "may end the program
      IF line_exists( mt_event_ends[ inclname = frame-include line = frame-line ] ).
        reason = 'event_end'.
        RETURN.
      ENDIF.
      IF line_exists( breaks[ inclnamesrc = frame-include linesrc = frame-line ] ).
        reason = 'breakpoint'.
        RETURN.
      ENDIF.
      IF trace_target-stop_on_z_exit = abap_true.
        DATA(in_application) = abap_false.
        LOOP AT frames INTO DATA(active_frame).
          IF is_application_frame( CORRESPONDING #( active_frame ) ) = abap_true.
            in_application = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
        IF saw_application = abap_true AND in_application = abap_false.
          reason = 'left_z_code'.
          RETURN.
        ENDIF.
        saw_application = in_application.
      ENDIF.
      "F7 over a standard frame could miss a callback into custom code.
      skip = COND abap_bool( WHEN offline = abap_false AND steps_only = abap_false AND frame-stacklevel > initial_depth AND
                       is_z_or_custom_code( i_program = frame-program i_include = frame-include ) = abap_false THEN abap_true ELSE abap_false ).
      CHECK skip = abap_false.
      IF offline = abap_false AND action = 'F8' AND steps_only = abap_false AND estimated_bytes >= page_bytes.
        reason = 'volume'.
        RETURN.
      ENDIF.
      IF action = 'F5'.
        steps_taken = steps_taken + 1.
        IF steps_taken >= step_count.
          reason = 'step'.
          RETURN.
        ENDIF.
      ELSEIF ( action = 'F6' AND frame-stacklevel <= initial_depth )
          OR ( action = 'F7' AND frame-stacklevel < initial_depth ).
        reason = 'step'.
        RETURN.
      ENDIF.
    ENDDO.
  ENDMETHOD.

  METHOD capture_flow.
    "Stacks are innermost first. Retain the common caller suffix and ignore
    "line changes inside an invocation.
    DATA(previous) = lines( flow_stack ).
    DATA(current) = lines( frames ).
    WHILE previous > 0 AND current > 0.
      DATA(old_frame) = flow_stack[ previous ].
      DATA(new_frame) = frames[ current ].
      IF old_frame-program <> new_frame-program OR old_frame-include <> new_frame-include
         OR old_frame-stacklevel <> new_frame-stacklevel OR old_frame-eventtype <> new_frame-eventtype
         OR old_frame-eventname <> new_frame-eventname.
        EXIT.
      ENDIF.
      previous = previous - 1.
      current = current - 1.
    ENDWHILE.
    IF previous > 0 OR current > 0.
      DATA(change) = VALUE ty_flow_change( removed = previous ).
      IF current > 0.
        APPEND LINES OF frames FROM 1 TO current TO change-pushed.
      ENDIF.
      APPEND change TO flow_changes.
    ENDIF.
    flow_stack = frames.
  ENDMETHOD.

  METHOD capture_stop.
    ms_stack_prev = ms_stack.
    ms_stack = CORRESPONDING #( frame ).
    mv_stack_changed = COND abap_bool( WHEN ms_stack-stacklevel <> ms_stack_prev-stacklevel
      OR ms_stack-program <> ms_stack_prev-program OR ms_stack-eventtype <> ms_stack_prev-eventtype
      OR ms_stack-eventname <> ms_stack_prev-eventname THEN abap_true ELSE abap_false ).
    record_step( ).
    CHECK steps_only = abap_false.
    DATA(before) = lines( mt_vars_hist ).
    estimated_bytes = estimated_bytes + 160.

    "SAVE_HIST owns value identity, comparisons and snapshots. MT_STATE is
    "scratch space for this stop. Keep the caller's view while in a callee.
    CLEAR mt_state.
    DELETE mt_vars_hist_view WHERE stack > ms_stack-stacklevel
      OR ( stack = ms_stack-stacklevel AND activation <> m_act_now ).
    "not SNAPSHOT-MESSAGE: it also carries the profile text and the end of an event
    IF snapshot-truncated = abap_true.
      clipped = abap_true.
    ENDIF.
    LOOP AT snapshot-variables INTO DATA(item) WHERE available = abap_true.
      DATA value_ref TYPE REF TO data.
      IF item-is_table = abap_true.
        value_ref = NEW string_table( item-rows_json ).
      ELSE.
        value_ref = NEW string( item-value ).
      ENDIF.
      save_hist( i_name = item-name i_fullname = item-name i_type = 'LOCAL'
                 i_cl_leaf = 0 i_parent_calculated = '' ir_up = value_ref ).
    ENDLOOP.
    CHECK offline = abap_false.
    "Only account for new history entries. Never interrupt a partial step.
    DATA(added) = lines( mt_vars_hist ) - before.
    IF added > 0.
      LOOP AT mt_vars_hist ASSIGNING FIELD-SYMBOL(<new>) FROM before + 1.
        ASSIGN <new>-ref->* TO FIELD-SYMBOL(<value>).
        estimated_bytes = estimated_bytes + 160 + strlen( <new>-name ).
        IF cl_abap_typedescr=>describe_by_data_ref( <new>-ref )->kind = cl_abap_typedescr=>kind_table.
          FIELD-SYMBOLS <rows> TYPE string_table.
          ASSIGN <new>-ref->* TO <rows>.
          LOOP AT <rows> ASSIGNING FIELD-SYMBOL(<row>).
            estimated_bytes = estimated_bytes + strlen( <row> ).
          ENDLOOP.
        ELSE.
          estimated_bytes = estimated_bytes + strlen( <value> ).
        ENDIF.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD export_history.
    "The first observation is the pre-command baseline. A value at stop N
    "is attributed to the preceding statement in the SAME invocation.
    TYPES: BEGIN OF ty_seen,
             activation TYPE i,
             name TYPE string,
             value TYPE string,
           END OF ty_seen,
           BEGIN OF ty_position,
             activation TYPE i,
             position TYPE ty_frame,
           END OF ty_position.
    DATA seen TYPE SORTED TABLE OF ty_seen WITH UNIQUE KEY activation name.
    DATA positions TYPE HASHED TABLE OF ty_position WITH UNIQUE KEY activation.
    DATA cursor_index TYPE i.
    DATA frame TYPE ty_frame.
    FIELD-SYMBOLS <text> TYPE string.
    cursor_index = 1.
    snapshot-history_truncated = clipped.
    LOOP AT mt_steps INTO DATA(stop).
      frame = CORRESPONDING #( stop ).
      IF stop-step > 1.
        APPEND frame TO snapshot-mcp_trace.
      ENDIF.
      READ TABLE positions WITH TABLE KEY activation = stop-activation ASSIGNING FIELD-SYMBOL(<prior>).
      IF sy-subrc <> 0.
        INSERT VALUE #( activation = stop-activation ) INTO TABLE positions ASSIGNING <prior>.
      ENDIF.
      WHILE cursor_index <= lines( mt_vars_hist ).
        READ TABLE mt_vars_hist INDEX cursor_index ASSIGNING FIELD-SYMBOL(<entry>).
        IF <entry>-step > stop-step.
          EXIT.
        ENDIF.
        ADD 1 TO cursor_index.
        IF cl_abap_typedescr=>describe_by_data_ref( <entry>-ref )->kind = cl_abap_typedescr=>kind_table.
          FIELD-SYMBOLS <rows> TYPE string_table.
          ASSIGN <entry>-ref->* TO <rows>.
          APPEND VALUE #( step = stop-step - 1 activation = <entry>-activation name = <entry>-name
                          is_delta = <entry>-is_delta delta_from = <entry>-delta_from
                          delta_del = <entry>-delta_del rows_json = <rows> ) TO snapshot-tables.
          CONTINUE.
        ENDIF.
        ASSIGN <entry>-ref->* TO <text>.
        READ TABLE seen WITH TABLE KEY activation = <entry>-activation name = <entry>-name
          ASSIGNING FIELD-SYMBOL(<old>).
        IF sy-subrc <> 0.
          INSERT VALUE #( activation = <entry>-activation name = <entry>-name value = <text> ) INTO TABLE seen.
          APPEND VALUE #( step = stop-step - 1 activation = <entry>-activation
                          name = <entry>-name value = <text> ) TO snapshot-initial_values.
        ELSE.
          APPEND VALUE #( step = stop-step - 1 location = <prior>-position name = <entry>-name
                            old_value = <old>-value new_value = <text> ) TO snapshot-changes.
          <old>-value = <text>.
        ENDIF.
      ENDWHILE.
      <prior>-position = frame.
    ENDLOOP.
  ENDMETHOD.

  METHOD collect.
    DATA(frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
    DATA logical TYPE zcl_smd_appl=>tt_stack.
    MOVE-CORRESPONDING frames TO logical.
    IF logical IS NOT INITIAL.
      join_stack( EXPORTING i_call = `` CHANGING ct_stack = logical ).
    ENDIF.
    MOVE-CORRESPONDING logical TO snapshot-stack.
    READ TABLE snapshot-stack INDEX 1 INTO DATA(frame).
    IF sy-subrc <> 0.
      snapshot-status = 'ended'.
      RETURN.
    ENDIF.
    DATA lines_of_code TYPE string_table.
    IF steps_only = abap_false.
      lines_of_code = read_include( frame-include ).
    ENDIF.
    IF lines_of_code IS NOT INITIAL.
      snapshot-source_start = nmax( val1 = 1 val2 = frame-line - 3 ).
      DATA(last) = frame-line + 3.
      LOOP AT lines_of_code INTO DATA(code_line) FROM snapshot-source_start TO last.
        APPEND code_line TO snapshot-source.
      ENDLOOP.
    ENDIF.
    IF steps_only = abap_false.
      read_values( frame ).
    ENDIF.
  ENDMETHOD.

  METHOD read_values.
    CLEAR names.
    IF profile-variables IS NOT INITIAL.
      DATA(program) = to_upper( frame-program ).
      DATA(routine) = to_upper( frame-eventname ).
      LOOP AT profile-variables INTO DATA(wanted)
           WHERE name IS NOT INITIAL.
        CHECK ( wanted-program IS INITIAL OR program CP wanted-program )
          AND ( wanted-routine IS INITIAL OR routine CP wanted-routine ).
        read_mcp_root( wanted-name ).
      ENDLOOP.
      RETURN.
    ENDIF.
    "Read debuggee system fields explicitly; locals/globals omit SYST.
    "Keep the same names as the full Smart Debugger history.
    DATA(system_fields) = ctx_syst_keep( ).
    LOOP AT system_fields INTO DATA(system_field).
      read_mcp_root( system_field-low ).
    ENDLOOP.
    TRY.
        DATA(locals) = cl_tpda_script_data_descr=>locals( ).
        LOOP AT locals INTO DATA(local).
          read_mcp_root( local-name ).
        ENDLOOP.
        IF frame-eventtype = 'EVENT'
           OR ( frame-eventtype = 'FORM' AND profile-form_globals = abap_true ).
          DATA(globals) = cl_tpda_script_data_descr=>globals( ).
          LOOP AT globals INTO DATA(global).
            read_mcp_root( global-name ).
          ENDLOOP.
        ENDIF.
      CATCH cx_root INTO DATA(error).
        snapshot-message = error->get_text( ).
        snapshot-truncated = abap_true.
    ENDTRY.
  ENDMETHOD.

  METHOD read_mcp_root.
    DATA before TYPE i.
    DATA after TYPE i.
    DATA(count_before) = lines( names ).
    GET RUN TIME FIELD before.
    add_variable( var_name ).
    GET RUN TIME FIELD after.
    IF lines( names ) > count_before AND after >= before.
      timing_read( root = var_name duration = after - before ).
    ENDIF.
  ENDMETHOD.

  METHOD row_json.
    "A row of a table: a structure as {"FIELD":value,...} with the names
    "relative to the row, an elementary line as its value alone. Each cell
    "used to carry its name, type and flags, about 13 KB for a field catalog
    "row whose values are under 1 KB.
    IF lines( cells ) = 1 AND cells[ 1 ]-name IS INITIAL.
      result = cell_json( cells[ 1 ] ).
      RETURN.
    ENDIF.
    DATA fields TYPE string_table.
    LOOP AT cells INTO DATA(cell).
      "a structure's own line, and a substructure's, have no value of their own
      IF cell-name IS INITIAL OR ( cell-available = abap_false AND cell-issue IS INITIAL AND cell-is_table = abap_false ).
        CONTINUE.
      ENDIF.
      DATA(key) = cell-name.
      SHIFT key LEFT DELETING LEADING '-'.
      APPEND |{ /ui2/cl_json=>serialize( data = key ) }:{ cell_json( cell ) }| TO fields.
    ENDLOOP.
    result = |\{{ concat_lines_of( table = fields sep = `,` ) }\}|.
  ENDMETHOD.

  METHOD cell_json.
    "a value as a JSON string, a table as the array of its rows, and what
    "could not be read as {"#ISSUE":"why"} (no component is named so)
    IF cell-issue IS NOT INITIAL.
      result = |\{"#ISSUE":{ /ui2/cl_json=>serialize( data = cell-issue ) }\}|.
    ELSEIF cell-is_table = abap_true.
      result = |[{ concat_lines_of( table = cell-rows_json sep = `,` ) }]|.
    ELSE.
      result = /ui2/cl_json=>serialize( data = cell-value ).
    ENDIF.
  ENDMETHOD.

  METHOD add_variable.
    CHECK var_name IS NOT INITIAL.
    INSERT var_name INTO TABLE names.
    CHECK sy-subrc = 0.
    APPEND INITIAL LINE TO snapshot-variables ASSIGNING FIELD-SYMBOL(<var>).
    <var>-name = var_name.
    TRY.
        DATA info TYPE tpda_scr_quick_info.
        IF component_info IS SUPPLIED AND component_info-quickdata IS BOUND.
          info = component_info.
        ELSE.
          info = cl_tpda_script_data_descr=>get_quick_info( var_name ).
        ENDIF.
        <var>-type_name = info-abstypename.
        IF info-metatype = cl_tpda_script_data_descr=>mt_struct.
          DATA structure TYPE REF TO cl_tpda_script_structdescr.
          DATA parts TYPE tpda_script_struc_componentsit.
          DATA full_parts TYPE tpda_scr_struct_comp_it.
          structure ?= cl_tpda_script_data_descr=>factory( var_name ).
          structure->components( IMPORTING p_components_it = parts p_components_full_it = full_parts ).
          LOOP AT parts INTO DATA(part).
            DATA(child_name) = |{ var_name }-{ part-compname }|.
            READ TABLE full_parts INDEX sy-tabix ASSIGNING FIELD-SYMBOL(<full>).
            IF sy-subrc = 0 AND <full>-compname = part-compname.
              add_variable( var_name = child_name component_info = <full>-symbquick ).
            ELSE.
              add_variable( var_name = child_name ).
            ENDIF.
          ENDLOOP.
          RETURN.
        ELSEIF info-metatype = cl_tpda_script_data_descr=>mt_tab.
          DATA tab TYPE REF TO cl_tpda_script_tabledescr.
          tab ?= cl_tpda_script_data_descr=>factory( var_name ).
          DATA(count) = tab->linecnt( ).
          <var>-value = |{ count }|.
          <var>-is_table = abap_true.
          "TABLE_ROWS of the profile: a table over it is not read. It stays
          "unavailable, so the history keeps what was recorded of it. A table
          "inside a table row is read with its row.
          IF profile-table_rows IS NOT INITIAL AND var_name NS '[' AND count > CONV i( profile-table_rows ).
            <var>-issue = |{ count } rows, over the profile's TABLE_ROWS|.
            RETURN.
          ENDIF.
          <var>-available = abap_true.
          "Rows have relative names so an insertion does not rename the whole suffix.
          DATA cells LIKE snapshot-variables.
          DO count TIMES.
            DATA(path) = |{ var_name }[{ sy-index }]|.
            DATA(first) = lines( snapshot-variables ) + 1.
            add_variable( var_name = path ).
            CLEAR cells.
            LOOP AT snapshot-variables INTO DATA(cell) FROM first.
              cell-name = substring( val = cell-name off = strlen( path ) ).
              IF cell-issue IS NOT INITIAL.
                snapshot-truncated = abap_true.
              ENDIF.
              APPEND cell TO cells.
            ENDLOOP.
            DELETE snapshot-variables FROM first.
            APPEND row_json( cells ) TO <var>-rows_json.
          ENDDO.
          RETURN.
        ENDIF.
        IF info-metatype <> cl_tpda_script_data_descr=>mt_simple AND
           info-metatype <> cl_tpda_script_data_descr=>mt_string.
          <var>-issue = 'No scalar representation'.
          RETURN.
        ENDIF.
        ASSIGN info-quickdata TO FIELD-SYMBOL(<data>).
        DATA simple TYPE REF TO tpda_sys_symbsimple.
        DATA str TYPE REF TO tpda_sys_symbstring.
        TRY.
            simple ?= <data>.
            CHECK simple IS BOUND.
            <var>-value = simple->valstring.
          CATCH cx_sy_move_cast_error.
            str ?= <data>.
            CHECK str IS BOUND.
            <var>-value = str->valstring.
        ENDTRY.
        <var>-available = abap_true.
      CATCH cx_root INTO DATA(read_error).
        <var>-issue = read_error->get_text( ).
        snapshot-truncated = abap_true.
    ENDTRY.
  ENDMETHOD.

  METHOD passed_event.
    CHECK profile-skip_events IS NOT INITIAL.
    LOOP AT frames INTO DATA(frame) WHERE eventtype = 'EVENT'.
      LOOP AT profile-skip_events INTO DATA(event)
           WHERE include = frame-include AND line_from <= frame-line AND line_to >= frame-line.
        result = |{ event-include }:{ event-line_from }|.
        RETURN.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.

  METHOD note_skipped.
    READ TABLE skipped WITH KEY program = frame-program include = frame-include
                                eventname = frame-eventname why = why
         ASSIGNING FIELD-SYMBOL(<skipped>).
    IF sy-subrc <> 0.
      APPEND VALUE #( program = frame-program include = frame-include eventtype = frame-eventtype
                      eventname = frame-eventname why = why ) TO skipped ASSIGNING <skipped>.
    ENDIF.
    <skipped>-entries = <skipped>-entries + 1.
  ENDMETHOD.

  METHOD arm_event_stops.
    DATA target TYPE tpda_scr_bp_srcline.
    DATA scan TYPE REF TO cl_ci_scan.

    CHECK ended = abap_false.
    LOOP AT frames INTO DATA(event_frame) WHERE eventtype = 'EVENT' AND include IS NOT INITIAL.
      CHECK NOT line_exists( mt_event_armed[ table_line = event_frame-include ] ).
      INSERT event_frame-include INTO TABLE mt_event_armed.
      TRY.
          scan = NEW cl_ci_scan( p_include = ci_include( CONV #( event_frame-include ) ) ).
        CATCH cx_root INTO DATA(scan_error).
          APPEND |event ends of { event_frame-include }: { scan_error->get_text( ) }| TO mt_rfc_log.
          CONTINUE.
      ENDTRY.
      DATA(existing) = cl_tpda_script_bp_services=>get_all_bps( ).
      "structure type E: an event block, from its keyword to its last statement
      LOOP AT scan->structures INTO DATA(struc) WHERE type = 'E'.
        CHECK struc-stmnt_to > struc-stmnt_from.
        READ TABLE scan->statements INDEX struc-stmnt_to INTO DATA(stmnt).
        CHECK sy-subrc = 0.
        READ TABLE scan->tokens INDEX stmnt-from INTO DATA(token).
        CHECK sy-subrc = 0.
        CLEAR target.
        target-progname = event_frame-program.
        target-inclname = event_frame-include.
        target-line = token-row.
        INSERT target INTO TABLE mt_event_ends.
        "a break-point of the user there does the same and stays
        CHECK NOT line_exists( existing[ inclnamesrc = target-inclname linesrc = target-line ] ).
        TRY.
            DATA(id) = cl_tpda_script_bp_services=>set_bp_source(
              p_source = target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
            APPEND |event end { target-inclname }:{ target-line }, break-point { id }| TO mt_rfc_log.
          CATCH cx_root INTO DATA(bp_error).
            APPEND |event end { target-inclname }:{ target-line }: { bp_error->get_text( ) }| TO mt_rfc_log.
        ENDTRY.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
