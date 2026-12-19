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
      ( function = 'ACE_BACKUP' text = 'Backup' quickinfo = 'Choose a local file prefix for 1000-step JSON parts. Click again to finish.' )
      ( function = 'ACE_RESTORE' text = 'Restore' quickinfo = 'View a saved ACE JSON or Backup parts without changing the current session' )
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
    IF fcode = 'ACE_RESTORE' OR fcode = 'ACE_BACKUP'.
      trace_tools( fcode = fcode parent = mo_window->mo_box ).
      RETURN.
    ENDIF.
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
    write_trace( fcode = fcode lv_full = lv_full ).
  ENDMETHOD.

  METHOD script.

    run_script( ).
    show_step( ).
    me->break( ).

  ENDMETHOD.

  METHOD end.

    "an ended program was saved and put on its last step when it ended
    CHECK mv_ended = abap_false.
    release_return( ).
    backup_trace( force_save = abap_true ).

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
