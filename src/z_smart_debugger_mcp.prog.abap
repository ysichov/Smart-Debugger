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
             program TYPE string,
             include TYPE tpda_include,
             line TYPE i,
             stacklevel TYPE i,
             eventtype TYPE string,
             eventname TYPE string,
           END OF ty_frame,
           BEGIN OF ty_snapshot,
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
    DATA mcp_trace TYPE STANDARD TABLE OF ty_frame WITH EMPTY KEY.
    DATA reason TYPE string.
    METHODS add_variable IMPORTING var_name TYPE string.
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
          CASE fcode.
            WHEN 'RUN_TO'.
              run_to( ).
            WHEN 'FAST'.
              CLEAR mcp_trace.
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
                        mcp_trace = mcp_trace reason = reason status = state message = detail ).
    IF state = 'stopped'.
      TRY.
          collect( ).
        CATCH cx_root INTO DATA(error).
          snapshot-status = 'error'.
          snapshot-message = error->get_text( ).
      ENDTRY.
    ENDIF.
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
    CLEAR mcp_trace.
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
    CLEAR mcp_trace.
    reason = 'limit'.
    "Collect only positions inside the loop. Never flush GUI controls here.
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
      APPEND frame TO mcp_trace.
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
