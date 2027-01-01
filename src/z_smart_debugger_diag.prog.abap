*<SCRIPT:PERSISTENT>
REPORT rstpda_script_template.

*<SCRIPT:HEADER>
*<SCRIPTNAME>Z_SMART_DEBUGGER_DIAG</SCRIPTNAME>
*<SCRIPT_CLASS>LCL_DEBUGGER_SCRIPT</SCRIPT_CLASS>
*<SINGLE_RUN>X</SINGLE_RUN>
*</SCRIPT:HEADER>
*<SCRIPT:PRESETTINGS>
*</SCRIPT:PRESETTINGS>
*<SCRIPT:SCRIPT_CLASS>

"Smart Debugger for an agent that reads SAP GUI through DIAG, where there is
"no GUI scripting. Load it in the debugger tool Script Wrapper (Desktop ->
"New Tool -> Special Tools -> Script Wrapper). The wrapper shows the input
"parameter COMMAND as a plain screen field and the result as a plain table
"control, both readable and writable through DIAG; Start runs the command.
"
"Commands (one per Start):
"  STATE                          the current stop, nothing moves
"  F5 | F6 | F7                   step into, over, out
"  F5 <n>                         n steps into in one command (1-1000), each
"                                 recorded; a breakpoint, the last statement of
"                                 an event block or the program's end stops it
"                                 before, and REASON says which
"  F8                             trace on to the next stop: a breakpoint, the last
"                                 statement of an event block, the step limit
"  F8_STEPS                       as F8, but every line without its values
"  FLOW                           record the call flow only
"  FAST                           continue to the next breakpoint
"  RUN_TO <program> <include> <line>
"  BACKUP <file prefix>           write the history as ACE JSON parts there
"  BACKUP OFF                     write the tail and stop the backup
"  STATEFILE <local file>         after every command, write the snapshot there
"  STATEFILE OFF                  stop writing it
"  PROFILE <local file>           record by the profile in that JSON file for the
"                                 rest of the session (see ZCL_SMD_DEBUGGER_BASE
"                                 TY_PROFILE; names in lower case)
"  PROFILE OFF                    record everything again
"  PATH_RECORD <local file>       in a run with the right result: walk along the
"                                 path in the file (smd-path/1, see
"                                 ZCL_SMD_PATH_SEARCH) and write its values back
"                                 to the file
"  PATH_SEARCH <local file>       in the wrong run: find the first statement of the
"                                 path that gives another value. It puts variables
"                                 back and runs calls a second time, and what they
"                                 write to the database is written twice
"  PATH_NEXT                      that difference is as it should be: find the next
"
"The state file holds the whole snapshot as Z_SMART_DEBUGGER_MCP sends it
"(revision, status, reason, stack, trace, values), overwritten by every
"command. An agent reads it from disk: the wrapper's table shows only the
"rows that fit on the screen, and DIAG carries only those.
"
"The engine is ZCL_SMD_AGENT_ENGINE, the same as Z_SMART_DEBUGGER_MCP's. Each
"movement command starts a new trace; with BACKUP on, every trace goes to the
"ACE parts <prefix>.<first>-<last>.json, numbered across the commands.

CLASS lcl_debugger_script DEFINITION INHERITING FROM zcl_smd_agent_engine.
  PUBLIC SECTION.
    INTERFACES: if_tpda_script_w_input,
                if_tpda_script_w_output.
    METHODS prologue REDEFINITION.
    METHODS init REDEFINITION.
    METHODS script REDEFINITION.
    METHODS end REDEFINITION.
  PRIVATE SECTION.
    CONSTANTS c_command TYPE string VALUE `COMMAND`.
    DATA command TYPE string.
    DATA answered TYPE string.
    DATA state_file TYPE string.
    DATA state_failed TYPE string.
    METHODS run IMPORTING action TYPE string argument TYPE string
                RAISING cx_static_check cx_dynamic_check.
    METHODS backup IMPORTING argument TYPE string.
    METHODS stop_state RETURNING VALUE(state) TYPE string.
    METHODS state_file_command IMPORTING argument TYPE string.
    METHODS profile_command IMPORTING argument TYPE string.
    METHODS write_state.
ENDCLASS.

CLASS lcl_debugger_script IMPLEMENTATION.
  METHOD prologue.
    super->prologue( ).
  ENDMETHOD.

  METHOD init.
    new_recording_id( ).
  ENDMETHOD.

  METHOD if_tpda_script_w_input~get_parameters.
    "One parameter: the wrapper then shows a single input field.
    APPEND VALUE #( id = c_command ) TO p_parameters_it.
  ENDMETHOD.

  METHOD if_tpda_script_w_input~set_parameter_values.
    CLEAR command.
    READ TABLE p_parameter_values_it WITH KEY id = c_command INTO DATA(entry).
    IF sy-subrc = 0.
      command = condense( entry-value ).
    ENDIF.
  ENDMETHOD.

  METHOD script.
    DATA: action   TYPE string,
          argument TYPE string.

    answered = command.
    SPLIT command AT space INTO action argument.
    action = to_upper( action ).
    argument = condense( argument ).

    "advance( ) starts from the stop the snapshot holds: read it first
    IF snapshot-stack IS INITIAL AND ended = abap_false.
      CLEAR reason.
      build_snapshot( 'stopped' ).
    ENDIF.

    TRY.
        run( action = action argument = argument ).
      CATCH cx_root INTO DATA(error).
        build_snapshot( state = 'error' detail = error->get_text( ) ).
    ENDTRY.

    IF state_file IS NOT INITIAL.
      write_state( ).
    ENDIF.
  ENDMETHOD.

  METHOD run.
    CASE action.
      WHEN `` OR `STATE`.
        CLEAR reason.
        build_snapshot( stop_state( ) ).

      WHEN `BACKUP`.
        backup( argument ).

      WHEN `STATEFILE`.
        state_file_command( argument ).

      WHEN `PROFILE`.
        profile_command( argument ).

      WHEN `PATH_RECORD` OR `PATH_SEARCH` OR `PATH_NEXT`.
        IF ended = abap_true.
          build_snapshot( state = 'ended' detail = 'The program has ended' ).
          RETURN.
        ENDIF.
        walk_path( action = action source = argument ).

      WHEN `F5` OR `F6` OR `F7` OR `F8` OR `F8_STEPS` OR `FLOW` OR `FAST` OR `RUN_TO`.
        IF ended = abap_true.
          build_snapshot( state = 'ended' detail = 'The program has ended' ).
          RETURN.
        ENDIF.
        IF snapshot-status <> 'stopped'.
          build_snapshot( state = snapshot-status detail = |No movement from status { snapshot-status }; send STATE| ).
          RETURN.
        ENDIF.

        DATA payload TYPE string.
        CLEAR step_count.
        IF action = `F5` AND argument IS NOT INITIAL.
          IF argument CO '0123456789' AND strlen( argument ) <= 4.
            step_count = argument.
          ENDIF.
          IF step_count < 1 OR step_count > 1000.
            CLEAR step_count.
            build_snapshot( state  = stop_state( )
                            detail = |F5 takes a number of steps from 1 to 1000, not { argument }| ).
            RETURN.
          ENDIF.
        ENDIF.
        IF action = `RUN_TO`.
          DATA: target   TYPE tpda_scr_bp_srcline,
                lv_line  TYPE string.
          SPLIT argument AT space INTO target-progname target-inclname lv_line.
          TRANSLATE target-progname TO UPPER CASE.
          TRANSLATE target-inclname TO UPPER CASE.
          IF lv_line CO '0123456789' AND lv_line IS NOT INITIAL.
            target-line = lv_line.
          ENDIF.
          payload = /ui2/cl_json=>serialize( data = target ).
        ENDIF.

        IF start_move( CONV ui_func( action ) ) = abap_false.
          build_snapshot( state = 'stopped' detail = 'Backup failed. Retry before moving.' ).
          RETURN.
        ENDIF.
        do_move( action = CONV ui_func( action ) payload = payload ).
        CLEAR step_count.
        build_snapshot( stop_state( ) ).

      WHEN OTHERS.
        build_snapshot( state = stop_state( ) detail = |Unknown command { action }| ).
    ENDCASE.
  ENDMETHOD.

  METHOD backup.
    CLEAR reason.
    IF to_upper( argument ) = `OFF`.
      IF backup_prefix IS INITIAL.
        build_snapshot( state = stop_state( ) detail = 'Backup is off' ).
        RETURN.
      ENDIF.
      IF backup_trace( force_save = abap_true ) = abap_true.
        build_snapshot( state = stop_state( ) detail = 'Backup failed. Backup stays on; retry BACKUP OFF.' ).
        RETURN.
      ENDIF.
      CLEAR: backup_prefix, saved_step, saved_history, backup_offset.
      build_snapshot( state = stop_state( ) detail = 'Backup complete and switched off' ).
      RETURN.
    ENDIF.

    IF argument IS INITIAL.
      build_snapshot( state = stop_state( ) detail = 'BACKUP needs a local file prefix or OFF' ).
      RETURN.
    ENDIF.
    IF backup_prefix IS NOT INITIAL.
      build_snapshot( state = stop_state( ) detail = |Backup is already on to { backup_prefix }; send BACKUP OFF first| ).
      RETURN.
    ENDIF.
    backup_prefix = argument.
    IF backup_trace( force_save = abap_true ) = abap_true.
      CLEAR backup_prefix.
      build_snapshot( state = stop_state( ) detail = |Backup to { argument } failed; it is off| ).
      RETURN.
    ENDIF.
    build_snapshot( state = stop_state( ) detail = |Backup on to { argument }| ).
  ENDMETHOD.

  METHOD state_file_command.
    CLEAR reason.
    IF to_upper( argument ) = `OFF`.
      CLEAR state_file.
      build_snapshot( state = stop_state( ) detail = 'State file off' ).
    ELSEIF argument IS INITIAL.
      build_snapshot( state = stop_state( ) detail = 'STATEFILE needs a local file name or OFF' ).
    ELSE.
      state_file = argument.
      build_snapshot( state = stop_state( ) detail = |State file { argument }| ).
    ENDIF.
  ENDMETHOD.

  METHOD profile_command.
    CLEAR reason.
    IF argument IS INITIAL.
      build_snapshot( state = stop_state( ) detail = 'PROFILE needs a local file name or OFF' ).
      RETURN.
    ENDIF.
    build_snapshot( state = stop_state( ) detail = load_profile( argument ) ).
  ENDMETHOD.

  METHOD write_state.
    DATA lt_bin TYPE solix_tab.
    CLEAR state_failed.
    DATA(bytes) = cl_abap_codepage=>convert_to( source = /ui2/cl_json=>serialize( data = snapshot ) ).
    CALL FUNCTION 'SCMS_XSTRING_TO_BINARY'
      EXPORTING buffer = bytes
      TABLES binary_tab = lt_bin.
    cl_gui_frontend_services=>gui_download(
      EXPORTING filename = state_file filetype = 'BIN' bin_filesize = xstrlen( bytes )
      CHANGING data_tab = lt_bin
      EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      state_failed = |State file { state_file } not written|.
    ENDIF.
  ENDMETHOD.

  METHOD stop_state.
    state = COND #( WHEN ended = abap_true THEN `ended` ELSE `stopped` ).
  ENDMETHOD.

  METHOD if_tpda_script_w_output~get_parameter_values.
    "Short rows only: the wrapper shows them in a table control. The history
    "itself goes to the BACKUP files.
    DATA frame TYPE ty_frame.
    READ TABLE snapshot-stack INDEX 1 INTO frame.

    APPEND VALUE #( id = `command`      value = answered ) TO p_parameter_values_it.
    APPEND VALUE #( id = `status`       value = snapshot-status ) TO p_parameter_values_it.
    APPEND VALUE #( id = `reason`       value = snapshot-reason ) TO p_parameter_values_it.
    APPEND VALUE #( id = `message`      value = COND string( WHEN state_failed IS NOT INITIAL THEN state_failed ELSE snapshot-message ) )
           TO p_parameter_values_it.
    APPEND VALUE #( id = `program`      value = frame-program ) TO p_parameter_values_it.
    APPEND VALUE #( id = `include`      value = frame-include ) TO p_parameter_values_it.
    APPEND VALUE #( id = `line`         value = |{ frame-line }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `event`        value = |{ frame-eventtype } { frame-eventname }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `stack_level`  value = |{ frame-stacklevel }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `trace_steps`  value = |{ lines( snapshot-mcp_trace ) }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `backup`       value = COND string( WHEN backup_prefix IS INITIAL THEN `off` ELSE backup_prefix ) )
           TO p_parameter_values_it.
    APPEND VALUE #( id = `backup_steps` value = |{ backup_offset + saved_step }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `revision`     value = |{ snapshot-revision }| ) TO p_parameter_values_it.
    APPEND VALUE #( id = `state_file`   value = COND string( WHEN state_file IS INITIAL THEN `off` ELSE state_file ) )
           TO p_parameter_values_it.
  ENDMETHOD.

  METHOD end.
    "The wrapper calls end( ) when it unloads the script. A debuggee that
    "still runs keeps no temporary breakpoint of ours.
    IF ended = abap_false.
      release_return( ).
    ENDIF.
  ENDMETHOD.
ENDCLASS.
*</SCRIPT:SCRIPT_CLASS>
*</SCRIPT:PERSISTENT>
