*<SCRIPT:PERSISTENT>
REPORT  rstpda_script_template.

*<SCRIPT:HEADER>
*<SCRIPTNAME>Z_SMD_TEST_WRAPPER</SCRIPTNAME>
*<SCRIPT_CLASS>LCL_DEBUGGER_SCRIPT</SCRIPT_CLASS>
*<SINGLE_RUN>X</SINGLE_RUN>

*</SCRIPT:HEADER>

*<SCRIPT:PRESETTINGS>

*</SCRIPT:PRESETTINGS>

*<SCRIPT:SCRIPT_CLASS>

"Test for the debugger tool "Script Wrapper" (Desktop -> New Tool ->
"Special Tools -> Script Wrapper). It answers three questions:
"  1. does the wrapper hand the script a container on the debugger desktop;
"  2. can a button in that container step the debuggee (own controller);
"  3. can the script read a variable and keep a history of the steps.
"Every lifecycle call is written to the log, so the order is visible too.

CLASS lcl_debugger_script DEFINITION INHERITING FROM cl_tpda_script_class_super.

  PUBLIC SECTION.
    INTERFACES: if_tpda_script_w_input_free,
                if_tpda_script_w_output_free.

    METHODS: prologue REDEFINITION,
             init     REDEFINITION,
             script   REDEFINITION,
             end      REDEFINITION.

  PRIVATE SECTION.
    TYPES: BEGIN OF ty_hist,
             step    TYPE i,
             program TYPE string,
             include TYPE string,
             line    TYPE i,
             tabix   TYPE string,
           END OF ty_hist.

    DATA: mo_toolbar TYPE REF TO cl_gui_toolbar,
          mo_log     TYPE REF TO cl_gui_textedit,
          mo_control TYPE REF TO cl_tpda_control,
          mt_hist    TYPE STANDARD TABLE OF ty_hist WITH DEFAULT KEY,
          mt_log     TYPE STANDARD TABLE OF string WITH DEFAULT KEY,
          mv_ended   TYPE abap_bool.

    METHODS: on_function FOR EVENT function_selected OF cl_gui_toolbar IMPORTING fcode,
             do_step RETURNING VALUE(rv_moved) TYPE abap_bool,
             record IMPORTING i_source TYPE string,
             read_simple IMPORTING i_name TYPE string RETURNING VALUE(rv_value) TYPE string,
             log IMPORTING i_text TYPE string,
             show_log.

ENDCLASS.

CLASS lcl_debugger_script IMPLEMENTATION.

  METHOD prologue.
    super->prologue( ).
    log( `prologue( )` ).
  ENDMETHOD.

  METHOD init.
    log( `init( )` ).
  ENDMETHOD.

  METHOD script.
    "called by the wrapper on START and, with the "debugger step" mode on,
    "after every step of the debugger itself
    record( `script( )` ).
  ENDMETHOD.

  METHOD end.
    log( `end( )` ).
  ENDMETHOD.

  METHOD if_tpda_script_w_input_free~set_input_container.

    DATA: lt_events TYPE cntl_simple_events,
          ls_event  TYPE cntl_simple_event.

    log( `set_input_container( )` ).

    CREATE OBJECT mo_toolbar
      EXPORTING
        parent = p_container
      EXCEPTIONS
        OTHERS = 1.
    IF sy-subrc <> 0.
      log( |cl_gui_toolbar failed, sy-subrc { sy-subrc }| ).
      RETURN.
    ENDIF.

    mo_toolbar->add_button( fcode = 'STEP'  icon = icon_debugger_step_into butn_type = cntb_btype_button
                            text = 'Step into' quickinfo = 'One step through an own controller' ).
    mo_toolbar->add_button( fcode = 'RUN20' icon = icon_execute_object butn_type = cntb_btype_button
                            text = '20 steps' quickinfo = 'Twenty steps in one click' ).
    mo_toolbar->add_button( fcode = 'HIST'  icon = icon_history butn_type = cntb_btype_button
                            text = 'History' quickinfo = 'Write the recorded history to the log' ).
    mo_toolbar->add_button( fcode = 'PING'  icon = icon_okay butn_type = cntb_btype_button
                            text = 'Ping' quickinfo = 'Only checks that the click reaches the script' ).

    ls_event-eventid = cl_gui_toolbar=>m_id_function_selected.
    ls_event-appl_event = space.  "a system event, as the Smart window uses
    APPEND ls_event TO lt_events.
    mo_toolbar->set_registered_events( events = lt_events ).
    SET HANDLER on_function FOR mo_toolbar.

  ENDMETHOD.

  METHOD if_tpda_script_w_input_free~before_input.
    log( `before_input( )` ).
  ENDMETHOD.

  METHOD if_tpda_script_w_input_free~after_input.
    log( `after_input( )` ).
  ENDMETHOD.

  METHOD if_tpda_script_w_output_free~set_output_container.

    log( `set_output_container( )` ).

    CREATE OBJECT mo_log
      EXPORTING
        parent = p_container
      EXCEPTIONS
        OTHERS = 1.
    IF sy-subrc <> 0.
      CLEAR mo_log.
      RETURN.
    ENDIF.
    mo_log->set_readonly_mode( 1 ).
    mo_log->set_toolbar_mode( 0 ).
    mo_log->set_statusbar_mode( 0 ).
    show_log( ).

  ENDMETHOD.

  METHOD if_tpda_script_w_output_free~before_output.
    show_log( ).
  ENDMETHOD.

  METHOD on_function.

    log( |click { fcode }| ).

    CASE fcode.
      WHEN 'STEP'.
        IF do_step( ) = abap_true.
          record( `STEP` ).
        ENDIF.

      WHEN 'RUN20'.
        DO 20 TIMES.
          IF do_step( ) = abap_false.
            EXIT.
          ENDIF.
          record( `RUN20` ).
        ENDDO.

      WHEN 'HIST'.
        log( |history: { lines( mt_hist ) } steps| ).
        LOOP AT mt_hist INTO DATA(ls_hist).
          log( |  #{ ls_hist-step } { ls_hist-include } { ls_hist-line } sy-tabix={ ls_hist-tabix }| ).
        ENDLOOP.

      WHEN 'PING'.
        log( `pong` ).
    ENDCASE.

    show_log( ).

  ENDMETHOD.

  METHOD do_step.

    IF mv_ended = abap_true.
      log( `the program has ended, no more steps` ).
      RETURN.
    ENDIF.

    IF mo_control IS NOT BOUND.
      CREATE OBJECT mo_control.
    ENDIF.

    TRY.
        mo_control->if_tpda_control~debug_step( cmd = cl_tpda_script_debugger_ctrl=>debug_step_into ).
        rv_moved = abap_true.
      CATCH cx_tpda_sys_comm_dbgsessionend.
        mv_ended = abap_true.
        log( `debug_step: the program ended` ).
      CATCH cx_tpda_sys_rtctrl_status INTO DATA(lo_status).
        "may only say why it stopped, such as a breakpoint
        rv_moved = abap_true.
        log( |debug_step status: { lo_status->get_text( ) }| ).
      CATCH cx_static_check cx_dynamic_check INTO DATA(lo_failure).
        log( |debug_step failed: { lo_failure->get_text( ) }| ).
    ENDTRY.

  ENDMETHOD.

  METHOD record.

    DATA: ls_prg  TYPE tpda_scr_prg_info,
          ls_hist TYPE ty_hist.

    TRY.
        cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = ls_prg ).
      CATCH cx_root INTO DATA(lo_error).
        log( |{ i_source }: get_abap_src_info failed: { lo_error->get_text( ) }| ).
        RETURN.
    ENDTRY.

    ls_hist-step    = lines( mt_hist ) + 1.
    ls_hist-program = ls_prg-program.
    ls_hist-include = ls_prg-include.
    ls_hist-line    = ls_prg-line.
    ls_hist-tabix   = read_simple( `SY-TABIX` ).
    APPEND ls_hist TO mt_hist.

    log( |{ i_source }: #{ ls_hist-step } { ls_hist-include } { ls_hist-line } sy-tabix={ ls_hist-tabix }| ).

  ENDMETHOD.

  METHOD read_simple.

    DATA lr_simple TYPE REF TO tpda_sys_symbsimple.

    TRY.
        DATA(ls_quick) = cl_tpda_script_data_descr=>get_quick_info( i_name ).
        lr_simple ?= ls_quick-quickdata.
        rv_value = lr_simple->valstring.
      CATCH cx_root INTO DATA(lo_error).
        rv_value = |<{ lo_error->get_text( ) }>|.
    ENDTRY.

  ENDMETHOD.

  METHOD log.
    APPEND |{ sy-uzeit TIME = USER } { i_text }| TO mt_log.
  ENDMETHOD.

  METHOD show_log.

    DATA lv_text TYPE string.

    CHECK mo_log IS BOUND.
    CONCATENATE LINES OF mt_log INTO lv_text SEPARATED BY cl_abap_char_utilities=>cr_lf.
    mo_log->set_textstream( lv_text ).
    mo_log->go_to_line( lines( mt_log ) ).
    cl_gui_cfw=>flush( ).

  ENDMETHOD.

ENDCLASS.                    "lcl_debugger_script IMPLEMENTATION


*</SCRIPT:SCRIPT_CLASS>

*</SCRIPT:PERSISTENT>
