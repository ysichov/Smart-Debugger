*<SCRIPT:PERSISTENT>
REPORT  rstpda_script_template.

*<SCRIPT:HEADER>
*<SCRIPTNAME>Z_SMART_DEBUGGER</SCRIPTNAME>
*<SCRIPT_CLASS>LCL_DEBUGGER_SCRIPT</SCRIPT_CLASS>
*<SINGLE_RUN>X</SINGLE_RUN>

*</SCRIPT:HEADER>

*<SCRIPT:PRESETTINGS>

*</SCRIPT:PRESETTINGS>

*<SCRIPT:SCRIPT_CLASS>

"REPORT smart_debugger_Script.
*  & Smart  Debugger (Project ARIADNA - Advanced Reverse Ingeneering Abap Debugger with New Analytycs )
*  & Multi-windows program for viewing all objects and data structures in debug
*  &---------------------------------------------------------------------*
*  & version: 2.0
*  & Git https://github.com/ysichov/SDDE
*  & RU description - https://ysychov.wordpress.com/2020/07/27/abap-simple-debugger-data-explorer/
*  & EN description - https://github.com/ysichov/SDDE/wiki

*  & Written by Yurii Sychov
*  & e-mail:   ysichov@gmail.com
*  & blog:     https://ysychov.wordpress.com/blog/
*  & LinkedIn: https://www.linkedin.com/in/ysychov/
*  &---------------------------------------------------------------------*

*  & External resources
*  & https://github.com/WegnerDan/abapMermaid
*  & https://github.com/ysichov/abapMermaid - should be used this fork with scroll enabled
*  & https://gist.github.com/AtomKrieg/7f4ec2e2f49b82def162e85904b7e25b - data object visualizer

*  & Inspired by
*  & https://habr.com/ru/articles/504908/
*  & https://github.com/larshp/ABAP-Object-Visualizer - Abap Object Visualizer
*  & https://github.com/ysichov/SDE_abapgit - Simple Data Explorer

CLASS lcl_debugger_script DEFINITION DEFERRED.

CLASS lcl_debugger_script DEFINITION INHERITING FROM zcl_smd_debugger_base.

  PUBLIC SECTION.
    METHODS: prologue  REDEFINITION,
             init      REDEFINITION,
             script    REDEFINITION,
             end       REDEFINITION,
             on_save_ace FOR EVENT function_selected OF cl_gui_toolbar IMPORTING fcode.

ENDCLASS.

CLASS lcl_debugger_script IMPLEMENTATION.

  METHOD prologue.
    super->prologue( ).
  ENDMETHOD.                    "prolog

  METHOD init.

    CONSTANTS: c_mask TYPE x VALUE '01'.

    is_step = abap_on.
    zcl_smd_appl=>check_mermaid( ).
    zcl_smd_appl=>init_lang( ).
    zcl_smd_appl=>init_icons_table( ).

    mv_quiet_recording = abap_true.
    mo_window = NEW zcl_smd_window( me ).
    CLEAR mo_window->m_visualization.
    mo_window->mo_toolbar->add_button_group( VALUE #(
      ( function = 'SAVE_ACE' text = 'Save ACE JSON' quickinfo = 'Save full history for ACE' )
      ( function = 'ACE_TEXT' text = 'Save TXT' quickinfo = 'Save readable steps and variable values' )
      ( function = 'COPY_JSON' text = 'Copy JSON' )
      ( function = 'COPY_TXT' text = 'Copy TXT' ) ) ).
    SET HANDLER on_save_ace FOR mo_window->mo_toolbar.

    mo_tree_imp = NEW zcl_smd_rtti_tree( i_header   = 'Importing parameters'
                                     i_type     = 'I'
                                     i_cont     = mo_window->mo_importing_container
                                     i_debugger = me ).

    mo_tree_local = NEW zcl_smd_rtti_tree( i_header   = 'Variables'
                                       i_type     = 'L'
                                       i_cont     = mo_window->mo_locals_container
                                       i_debugger = me ).

    mo_tree_exp = NEW zcl_smd_rtti_tree( i_header   = 'Exporting & Returning parameters'
                                     i_type     = 'E'
                                     i_cont     = mo_window->mo_exporting_container
                                     i_debugger = me ).

    mo_tree_local->m_locals = mo_tree_local->m_locals BIT-XOR c_mask.

  ENDMETHOD.

  METHOD on_save_ace.
    CHECK fcode = 'SAVE_ACE' OR fcode = 'ACE_TEXT' OR fcode = 'COPY_JSON' OR fcode = 'COPY_TXT'.
    IF mt_steps IS INITIAL.
      MESSAGE 'No recorded steps to save' TYPE 'S'.
      RETURN.
    ENDIF.
    IF fcode = 'SAVE_ACE' OR fcode = 'ACE_TEXT'.
      DATA(lv_ext) = COND string( WHEN fcode = 'ACE_TEXT' THEN 'txt' ELSE 'json' ).
      DATA: lv_name TYPE string, lv_path TYPE string, lv_full TYPE string, lv_action TYPE i.
      cl_gui_frontend_services=>file_save_dialog(
        EXPORTING window_title = 'Save ACE recording' default_extension = lv_ext
                  default_file_name = |ACE-{ sy-datum }-{ sy-uzeit }.{ lv_ext }|
        CHANGING filename = lv_name path = lv_path fullpath = lv_full user_action = lv_action
        EXCEPTIONS OTHERS = 1 ).
      CHECK sy-subrc = 0 AND lv_action = cl_gui_frontend_services=>action_ok.
    ENDIF.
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
             steps TYPE STANDARD TABLE OF ty_stop WITH EMPTY KEY,
             changes TYPE STANDARD TABLE OF ty_change WITH EMPTY KEY WITH NON-UNIQUE SORTED KEY by_step COMPONENTS step,
           END OF ty_session.
    DATA ls_session TYPE ty_session.
    ls_session-format = 'ace-session/1'.
    ls_session-system = sy-sysid.
    ls_session-client = sy-mandt.
    ls_session-guide = zcl_smd_record_plan=>guide( ).
    ls_session-plan = plan( )->mt_text.
    DATA lt_source TYPE string_table.
    DATA lv_include TYPE program.
    LOOP AT mt_steps INTO DATA(ls_step).
      APPEND INITIAL LINE TO ls_session-steps ASSIGNING FIELD-SYMBOL(<stop>).
      MOVE-CORRESPONDING ls_step TO <stop>.
      IF ls_step-include <> lv_include.
        lv_include = ls_step-include.
        CLEAR lt_source.
        IF lv_include IS NOT INITIAL.
          READ REPORT lv_include INTO lt_source.
        ENDIF.
      ENDIF.
      IF ls_step-line > 0.
        READ TABLE lt_source INDEX ls_step-line INTO <stop>-code.
      ENDIF.
    ENDLOOP.
    DATA(lv_index) = lines( mt_vars_hist ).
    WHILE lv_index > 0.
      READ TABLE mt_vars_hist INDEX lv_index ASSIGNING FIELD-SYMBOL(<history>).
      SUBTRACT 1 FROM lv_index.
      CHECK <history>-name IS NOT INITIAL.
      APPEND INITIAL LINE TO ls_session-changes ASSIGNING FIELD-SYMBOL(<change>).
      <change>-step = <history>-step.
      <change>-name = <history>-name.
      <change>-scope = <history>-leaf.
      <change>-instance = <history>-instance.
      <change>-removed = <history>-del.
      <change>-value = ace_value( <history> ).
    ENDWHILE.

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
      DATA(lv_text) = concat_lines_of( table = lt_lines sep = cl_abap_char_utilities=>cr_lf ).
      IF fcode = 'COPY_TXT'.
        copy_trace_text( lv_text ).
        RETURN.
      ENDIF.
      lv_bytes = cl_abap_codepage=>convert_to( source = lv_text ).
    ELSE.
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
      CHANGING data_tab = lt_bin
      EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not save ACE recording' TYPE 'S' DISPLAY LIKE 'E'.
    ENDIF.
  ENDMETHOD.

  METHOD script.

    run_script( ).
    show_step( ).
    me->break( ).

  ENDMETHOD.

  METHOD end.

    "the run is over, the recording is not: put the window back on the last
    "recorded step, which brings the history slider up with it
    IF mo_window IS BOUND AND mt_steps IS NOT INITIAL.
      DATA(ls_last) = mt_steps[ lines( mt_steps ) ].
      goto_hist_step( ls_last-step ).
    ENDIF.

  ENDMETHOD.

ENDCLASS.                    "lcl_debugger_script IMPLEMENTATION


*</SCRIPT:SCRIPT_CLASS>

*</SCRIPT:PERSISTENT>
