*<SCRIPT:PERSISTENT>
REPORT rstpda_script_template.

*<SCRIPT:HEADER>
*<SCRIPTNAME>Z_SMART_DEBUGGER_MCP</SCRIPTNAME>
*<SCRIPT_CLASS>LCL_DEBUGGER_SCRIPT</SCRIPT_CLASS>
*<SINGLE_RUN>X</SINGLE_RUN>
*</SCRIPT:HEADER>
*<SCRIPT:PRESETTINGS>
*</SCRIPT:PRESETTINGS>
*<SCRIPT:SCRIPT_CLASS>

CLASS lcl_debugger_script DEFINITION INHERITING FROM zcl_smd_debugger_base.
  PUBLIC SECTION.
    METHODS prologue REDEFINITION.
    METHODS init REDEFINITION.
    METHODS script REDEFINITION.
    METHODS end REDEFINITION.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_variable,
             name TYPE string,
             type_name TYPE string,
             value TYPE string,
             available TYPE abap_bool,
           END OF ty_variable,
           BEGIN OF ty_frame,
             activation TYPE i,
             program TYPE string,
             include TYPE tpda_include,
             line TYPE i,
             stacklevel TYPE i,
             eventtype TYPE string,
             eventname TYPE string,
           END OF ty_frame,
           BEGIN OF ty_change,
             step TYPE i,
             location TYPE ty_frame,
             name TYPE string,
             old_value TYPE string,
             new_value TYPE string,
           END OF ty_change,
           ty_changes TYPE STANDARD TABLE OF ty_change WITH EMPTY KEY,
           BEGIN OF ty_snapshot,
             changes TYPE ty_changes,
             history_truncated TYPE abap_bool,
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
           END OF ty_snapshot.
    DATA snapshot TYPE ty_snapshot.
    DATA box TYPE REF TO cl_gui_dialogbox_container.
    DATA bar TYPE REF TO cl_gui_toolbar.
    DATA request TYPE REF TO cl_gui_textedit.
    DATA output TYPE REF TO cl_gui_textedit.
    DATA busy TYPE abap_bool.
    METHODS on_click FOR EVENT function_selected OF cl_gui_toolbar IMPORTING fcode.
    METHODS on_close FOR EVENT close OF cl_gui_dialogbox_container.
    METHODS publish IMPORTING state TYPE string detail TYPE string OPTIONAL.
    METHODS collect RAISING cx_root.
    METHODS run_to RAISING cx_root.
    METHODS advance IMPORTING action TYPE ui_func RAISING cx_root.
    METHODS capture_stop IMPORTING frame TYPE ty_frame.
    METHODS export_history.
    DATA reason TYPE string.
    METHODS add_variable IMPORTING var_name TYPE string depth TYPE i DEFAULT 0.
    METHODS read_values IMPORTING frame TYPE ty_frame.
    DATA clipped TYPE abap_bool.
ENDCLASS.

CLASS lcl_debugger_script IMPLEMENTATION.
  METHOD prologue.
    super->prologue( ).
  ENDMETHOD.

  METHOD init.
    CREATE OBJECT box EXPORTING width = 610 height = 150 top = 10 left = 10
      caption = 'Smart Debugger MCP' lifetime = 2.
    SET HANDLER on_close FOR box.
    DATA(split) = NEW cl_gui_splitter_container( parent = box rows = 3 columns = 1 ).
    split->set_row_height( id = 1 height = 24 ).
    DATA(top) = split->get_container( row = 1 column = 1 ).
    split->set_row_height( id = 2 height = 23 ).
    DATA(input) = split->get_container( row = 2 column = 1 ).
    CREATE OBJECT request EXPORTING parent = input wordwrap_mode = cl_gui_textedit=>wordwrap_off.
    request->set_toolbar_mode( toolbar_mode = 0 ).
    request->set_statusbar_mode( statusbar_mode = 0 ).
    DATA(bottom) = split->get_container( row = 3 column = 1 ).
    CREATE OBJECT bar EXPORTING parent = top.
    DATA buttons TYPE ttb_button.
    buttons = VALUE #( ( function = 'SMD_MCP_V1' text = 'MCP | Refresh' )
                       ( function = 'F5' text = 'F5 Into' )
                       ( function = 'F6' text = 'F6 Over' )
                       ( function = 'F7' text = 'F7 Out' )
                       ( function = 'F8' text = 'F8 Trace' )
                       ( function = 'RUN_TO' text = 'Run to' )
                       ( function = 'FAST' text = 'Continue' ) ).
    bar->add_button_group( buttons ).
    DATA events TYPE cntl_simple_events.
    APPEND VALUE #( eventid = bar->m_id_function_selected ) TO events.
    bar->set_registered_events( events = events ).
    SET HANDLER on_click FOR bar.
    CREATE OBJECT output EXPORTING parent = bottom
      wordwrap_mode = cl_gui_textedit=>wordwrap_off.
    output->set_toolbar_mode( toolbar_mode = 0 ).
    output->set_statusbar_mode( statusbar_mode = 0 ).
    output->set_readonly_mode( ).
  ENDMETHOD.

  METHOD script.
    publish( 'stopped' ).
    me->break( ).
  ENDMETHOD.

  METHOD on_click.
    CHECK busy = abap_false AND output IS BOUND.
    CHECK fcode = 'SMD_MCP_V1' OR snapshot-status = 'stopped'.
    busy = abap_true.
    TRY.
        IF fcode <> 'SMD_MCP_V1'.
          "One trace per movement command. Refresh preserves the last trace.
          CLEAR: mt_steps, mt_vars_hist, mt_vars_hist_view, mt_state, mt_activation,
                 ms_stack, ms_stack_prev, m_step, m_hist_step, m_act_now, clipped.
          CASE fcode.
            WHEN 'RUN_TO'.
              run_to( ).
            WHEN 'FAST'.
              reason = 'continue'.
              debugger_controller->debug_step( p_command = cl_tpda_script_debugger_ctrl=>debug_continue ).
            WHEN OTHERS.
              advance( fcode ).
          ENDCASE.
        ENDIF.
        IF fcode = 'SMD_MCP_V1' OR snapshot-status <> 'ended'.
          publish( 'stopped' ).
        ENDIF.
      CATCH cx_root INTO DATA(error).
        publish( state = 'error' detail = error->get_text( ) ).
    ENDTRY.
    CLEAR busy.
    IF snapshot-status = 'stopped'.
      me->break( ).
    ENDIF.
  ENDMETHOD.

  METHOD publish.
    CHECK output IS BOUND.
    DATA(next_revision) = snapshot-revision + 1.
    snapshot = VALUE #( protocol = 'smd-mcp/1' revision = next_revision
                        reason = reason status = state message = detail ).
    IF state = 'stopped'.
      TRY.
          collect( ).
        CATCH cx_root INTO DATA(error).
          snapshot-status = 'error'.
          snapshot-message = error->get_text( ).
      ENDTRY.
    ENDIF.
    export_history( ).
    IF snapshot-stack IS NOT INITIAL AND mt_steps IS NOT INITIAL.
      snapshot-stack[ 1 ]-activation = m_act_now.
    ENDIF.
    DATA title TYPE text100.
    title = |MCP #{ snapshot-revision } { snapshot-status } { snapshot-reason }|.
    READ TABLE snapshot-stack INDEX 1 INTO DATA(pos).
    IF sy-subrc = 0.
      title = |{ title } { pos-program }:{ pos-line } { pos-eventname }|.
    ENDIF.
    box->set_caption( title ).
    DATA(json) = /ui2/cl_json=>serialize( data = snapshot ).
    output->set_textstream( text = json ).
    cl_gui_cfw=>flush( ).
  ENDMETHOD.

  METHOD run_to.
    DATA target TYPE tpda_scr_bp_srcline.
    DATA payload TYPE string.
    request->get_textstream( IMPORTING text = payload ).
    cl_gui_cfw=>flush( ).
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

    reason = 'run_to'.
    TRY.
        debugger_controller->debug_step( p_command = cl_tpda_script_debugger_ctrl=>debug_continue ).
      CATCH cx_root INTO DATA(failure).
        cl_tpda_script_bp_services=>delete_bp( owned_id ).
        RAISE EXCEPTION failure.
    ENDTRY.
    cl_tpda_script_bp_services=>delete_bp( owned_id ).
  ENDMETHOD.

  METHOD advance.
    CHECK action = 'F5' OR action = 'F6' OR action = 'F7' OR action = 'F8'.
    DATA breaks TYPE tpda_bp_persistent_it.
    DATA initial_depth TYPE i.
    DATA frame TYPE ty_frame.
    DATA skip TYPE abap_bool.
    initial_depth = snapshot-stack[ 1 ]-stacklevel.
    breaks = cl_tpda_script_bp_services=>get_all_bps( ).

    reason = 'limit'.
    capture_stop( snapshot-stack[ 1 ] ).
    DO 1000 TIMES.
      IF skip = abap_true.
        debugger_controller->debug_step( p_command = cl_tpda_script_debugger_ctrl=>debug_step_out ).
      ELSE.
        debugger_controller->debug_step( p_command = cl_tpda_script_debugger_ctrl=>debug_step_into ).
      ENDIF.
      IF snapshot-status = 'ended'.
        RETURN.
      ENDIF.
      DATA(frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
      READ TABLE frames INDEX 1 INTO DATA(current).
      IF sy-subrc <> 0.
        reason = 'ended'.
        RETURN.
      ENDIF.
      MOVE-CORRESPONDING current TO frame.
      CLEAR: snapshot-variables, snapshot-truncated, snapshot-message.
      read_values( frame ).
      capture_stop( frame ).
      IF line_exists( breaks[ inclnamesrc = frame-include linesrc = frame-line ] ).
        reason = 'breakpoint'.
        RETURN.
      ENDIF.
      skip = xsdbool( frame-stacklevel > initial_depth AND
                       is_z_or_custom_code( frame-program ) = abap_false ).
      CHECK skip = abap_false.
      IF action = 'F5' OR ( action = 'F6' AND frame-stacklevel <= initial_depth )
                       OR ( action = 'F7' AND frame-stacklevel < initial_depth ).
        reason = 'step'.
        RETURN.
      ENDIF.
    ENDDO.
  ENDMETHOD.

  METHOD capture_stop.
    ms_stack_prev = ms_stack.
    ms_stack = CORRESPONDING #( frame ).
    mv_stack_changed = xsdbool( ms_stack-stacklevel <> ms_stack_prev-stacklevel
      OR ms_stack-program <> ms_stack_prev-program OR ms_stack-eventtype <> ms_stack_prev-eventtype
      OR ms_stack-eventname <> ms_stack_prev-eventname ).
    record_step( ).

    "SAVE_HIST owns value identity, comparisons and snapshots. MT_STATE is
    "scratch space for this stop. Keep the caller's view while in a callee.
    CLEAR mt_state.
    DELETE mt_vars_hist_view WHERE stack > ms_stack-stacklevel
      OR ( stack = ms_stack-stacklevel AND activation <> m_act_now ).
    IF snapshot-truncated = abap_true OR snapshot-message IS NOT INITIAL.
      clipped = abap_true.
    ENDIF.
    LOOP AT snapshot-variables INTO DATA(item) WHERE available = abap_true.
      "Each observed scalar needs a distinct allocation, including empty strings.
      DATA(value_ref) = NEW string( item-value ).
      save_hist( i_name = item-name i_fullname = item-name i_type = 'LOCAL'
                 i_cl_leaf = 0 i_parent_calculated = '' ir_up = value_ref ).
    ENDLOOP.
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
    cursor_index = lines( mt_vars_hist ).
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
      "The shared recorder stores newest first.
      WHILE cursor_index > 0.
        READ TABLE mt_vars_hist INDEX cursor_index ASSIGNING FIELD-SYMBOL(<entry>).
        IF <entry>-step > stop-step.
          EXIT.
        ENDIF.
        SUBTRACT 1 FROM cursor_index.
        ASSIGN <entry>-ref->* TO <text>.
        READ TABLE seen WITH TABLE KEY activation = <entry>-activation name = <entry>-name
          ASSIGNING FIELD-SYMBOL(<old>).
        IF sy-subrc <> 0.
          INSERT VALUE #( activation = <entry>-activation name = <entry>-name value = <text> ) INTO TABLE seen.
        ELSE.
          IF lines( snapshot-changes ) < 512.
            APPEND VALUE #( step = stop-step - 1 location = <prior>-position name = <entry>-name
                            old_value = <old>-value new_value = <text> ) TO snapshot-changes.
          ELSE.
            snapshot-history_truncated = abap_true.
          ENDIF.
          <old>-value = <text>.
        ENDIF.
      ENDWHILE.
      <prior>-position = frame.
    ENDLOOP.
  ENDMETHOD.

  METHOD collect.
    DATA(frames) = cl_tpda_script_abapdescr=>get_abap_stack( ).
    MOVE-CORRESPONDING frames TO snapshot-stack.
    READ TABLE snapshot-stack INDEX 1 INTO DATA(frame).
    IF sy-subrc <> 0.
      snapshot-status = 'ended'.
      RETURN.
    ENDIF.
    DATA lines_of_code TYPE string_table.
    READ REPORT frame-include INTO lines_of_code.
    IF sy-subrc = 0.
      snapshot-source_start = nmax( val1 = 1 val2 = frame-line - 3 ).
      DATA(last) = frame-line + 3.
      LOOP AT lines_of_code INTO DATA(code_line) FROM snapshot-source_start TO last.
        APPEND code_line TO snapshot-source.
      ENDLOOP.
    ENDIF.
    read_values( frame ).
  ENDMETHOD.

  METHOD read_values.
    TRY.
        DATA(locals) = cl_tpda_script_data_descr=>locals( ).
        LOOP AT locals INTO DATA(local).
          add_variable( local-name ).
          IF snapshot-truncated = abap_true.
            RETURN.
          ENDIF.
        ENDLOOP.
        IF frame-eventtype = 'EVENT'.
          DATA(globals) = cl_tpda_script_data_descr=>globals( ).
          LOOP AT globals INTO DATA(global).
            add_variable( global-name ).
            IF snapshot-truncated = abap_true.
              EXIT.
            ENDIF.
          ENDLOOP.
        ENDIF.
      CATCH cx_root INTO DATA(error).
        snapshot-message = error->get_text( ).
    ENDTRY.
  ENDMETHOD.

  METHOD add_variable.
    CHECK var_name IS NOT INITIAL.
    CHECK NOT line_exists( snapshot-variables[ name = var_name ] ).
    IF lines( snapshot-variables ) >= 64.
      snapshot-truncated = abap_true.
      RETURN.
    ENDIF.
    APPEND INITIAL LINE TO snapshot-variables ASSIGNING FIELD-SYMBOL(<var>).
    <var>-name = var_name.
    TRY.
        DATA(info) = cl_tpda_script_data_descr=>get_quick_info( var_name ).
        <var>-type_name = info-abstypename.
        IF depth < 2 AND info-metatype = cl_tpda_script_data_descr=>mt_struct.
          DATA structure TYPE REF TO cl_tpda_script_structdescr.
          DATA parts TYPE tpda_script_struc_componentsit.
          structure ?= cl_tpda_script_data_descr=>factory( var_name ).
          structure->components( IMPORTING p_components_it = parts ).
          LOOP AT parts INTO DATA(part).
            add_variable( var_name = |{ var_name }-{ part-compname }| depth = depth + 1 ).
            IF lines( snapshot-variables ) >= 64.
              snapshot-truncated = abap_true.
              EXIT.
            ENDIF.
          ENDLOOP.
          RETURN.
        ELSEIF depth = 0 AND info-metatype = cl_tpda_script_data_descr=>mt_tab.
          DATA tab TYPE REF TO cl_tpda_script_tabledescr.
          tab ?= cl_tpda_script_data_descr=>factory( var_name ).
          DATA(count) = tab->linecnt( ).
          <var>-value = |{ count }|.
          <var>-available = abap_true.
          IF count > 5.
            snapshot-truncated = abap_true.
          ENDIF.
          DATA(limit) = nmin( val1 = count val2 = 5 ).
          DO limit TIMES.
            add_variable( var_name = |{ var_name }[ { sy-index } ]| depth = 1 ).
          ENDDO.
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
        IF strlen( <var>-value ) > 512.
          <var>-value = substring( val = <var>-value len = 512 ).
          snapshot-truncated = abap_true.
        ENDIF.
        <var>-available = abap_true.
      CATCH cx_root.
        "Structures and references have no scalar preview.
    ENDTRY.
  ENDMETHOD.

  METHOD end.
    "SINGLE_RUN ends the script invocation after break( ), not the debuggee.
    "Keep the snapshot and toolbar alive. collect detects an empty stack.
  ENDMETHOD.

  METHOD on_close.
    box->free( ).
    CLEAR: output, bar, box.
  ENDMETHOD.
ENDCLASS.
*</SCRIPT:SCRIPT_CLASS>
*</SCRIPT:PERSISTENT>
