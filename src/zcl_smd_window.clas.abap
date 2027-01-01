CLASS zcl_smd_window DEFINITION PUBLIC INHERITING FROM zcl_smd_popup CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES: BEGIN OF ts_table,
             ref      TYPE REF TO data,
             kind(1),
             value    TYPE string,
             typename TYPE abap_abstypename,
             fullname TYPE string,
           END OF ts_table,

           BEGIN OF ts_calls,
             event TYPE string,
             type  TYPE string,
             name  TYPE string,
             outer TYPE string,
             inner TYPE string,
           END OF ts_calls,
           tt_calls TYPE STANDARD TABLE OF ts_calls WITH NON-UNIQUE KEY outer,

           BEGIN OF ts_calls_line,
             class     TYPE string,
             eventtype TYPE string,
             eventname TYPE string,
             index     TYPE i,
           END OF ts_calls_line,
           tt_calls_line TYPE STANDARD TABLE OF ts_calls_line WITH NON-UNIQUE EMPTY KEY,

           BEGIN OF ts_kword,
             index     TYPE i,
             loop_head TYPE i,
             line      TYPE i,
             name      TYPE string,
             from      TYPE i,
             to        TYPE i,
             tt_calls  TYPE tt_calls,
             to_evtype TYPE string,
             to_evname TYPE string,
           END OF ts_kword,

           BEGIN OF calculated_var ,
             line TYPE i,
             name TYPE string,
           END OF calculated_var ,

           BEGIN OF composed_vars,
             line TYPE i,
             name TYPE string,
           END OF composed_vars,

           tt_kword      TYPE STANDARD TABLE OF ts_kword WITH EMPTY KEY,
           tt_calculated TYPE STANDARD TABLE OF calculated_var  WITH EMPTY KEY,
           tt_composed   TYPE STANDARD TABLE OF composed_vars WITH EMPTY KEY,

           BEGIN OF ts_params,
             class     TYPE string,
             event     TYPE string,
             name      TYPE string,
             param     TYPE string,
             type      TYPE char1,
             direction TYPE char1, "I/E/C/R; TYPE keeps the legacy I/E grouping
             preferred TYPE char1,
           END OF ts_params,
           tt_params TYPE STANDARD TABLE OF ts_params WITH EMPTY KEY,

           BEGIN OF ts_int_tabs,
             eventtype TYPE string,
             eventname TYPE string,
             name      TYPE string,
             type      TYPE string,
           END OF ts_int_tabs,
           tt_tabs TYPE STANDARD TABLE OF ts_int_tabs WITH EMPTY KEY,

           BEGIN OF ts_progs,
             include       TYPE program,
             source        TYPE REF TO cl_ci_source_include,
             scan          TYPE REF TO cl_ci_scan,
             t_keytokens   TYPE tt_kword,
             t_calculated  TYPE tt_calculated,
             t_clear       TYPE tt_calculated,
             t_composed    TYPE tt_composed,
             t_params      TYPE tt_params,
             tt_tabs       TYPE tt_tabs,
             tt_calls_line TYPE tt_calls_line,
           END OF ts_progs,

           BEGIN OF ts_locals,
             program    TYPE tpda_program,
             eventtype  TYPE tpda_event_type,
             eventname  TYPE tpda_event,
             loc_fill   TYPE xfeld,
             locals_tab TYPE tpda_scr_locals_it,
             mt_fs      TYPE tpda_scr_locals_it,
           END OF ts_locals,

           BEGIN OF ts_globals,
             program     TYPE tpda_program,
             glob_fill   TYPE xfeld,
             globals_tab TYPE tpda_scr_globals_it,
             mt_fs       TYPE tpda_scr_locals_it,
           END OF ts_globals,

           BEGIN OF ts_watch,
             program TYPE string,
             line    TYPE i,
           END OF ts_watch,
           tt_watch TYPE STANDARD  TABLE OF ts_watch WITH EMPTY KEY,

           BEGIN OF ts_owned_bp,
             prog TYPE program,
             inc TYPE program,
             row_no TYPE i,
             bp_id TYPE i,
           END OF ts_owned_bp,
           BEGIN OF ts_bpoint,
             program TYPE string,
             include TYPE string,
             line    TYPE i,
             type    TYPE char1,
             del     TYPE char1,
           END OF ts_bpoint,
           tt_bpoints TYPE STANDARD TABLE OF ts_bpoint WITH EMPTY KEY.

    TYPES tt_table TYPE STANDARD TABLE OF ts_table
          WITH NON-UNIQUE DEFAULT KEY.

    DATA: m_version              TYPE x, " 0 - alpha, 01 - beta
          m_history              TYPE x,
          mv_rec_paused          TYPE abap_bool,
          m_visualization        TYPE x,
          m_varhist              TYPE x,
          m_skip_rfc             TYPE x VALUE '01',
          m_stop_rfc             TYPE x,
          m_skip_submit          TYPE x VALUE '01', " SUBMIT runs as F6, F5 itself still enters
          mv_hide_variables      TYPE abap_bool,
          mv_hide_stack          TYPE abap_bool,
          m_include_std_objects  TYPE x,
          m_zcode                TYPE x,
          mv_stop_steps          TYPE i, " Continue stops after so many steps, 0 - no limit
          mv_stack_depth         TYPE i, " calls recorded below the block a run starts in, -1 - all
          mv_table_rows          TYPE i, " tables with more rows are not read, 0 - no table, -1 - all
          m_direction            TYPE x,
          m_prg                  TYPE tpda_scr_prg_info,
          m_debug_button         LIKE sy-ucomm,
          m_show_step            TYPE xfeld,
          mt_bpoints             TYPE tt_bpoints,
          mt_owned_bp TYPE STANDARD TABLE OF ts_owned_bp WITH EMPTY KEY,
          mv_source_inc TYPE program,
          mv_source_main TYPE program,
          mv_source_line TYPE i,
          mo_debugger            TYPE REF TO zcl_smd_debugger_base,
          mo_splitter_code       TYPE REF TO cl_gui_splitter_container,
          mo_splitter_var        TYPE REF TO cl_gui_splitter_container,
          mo_splitter_steps      TYPE REF TO cl_gui_splitter_container,
          mo_toolbar_container   TYPE REF TO cl_gui_container,
          mo_importing_container TYPE REF TO cl_gui_container,
          mo_locals_container    TYPE REF TO cl_gui_container,
          mo_slider_container    TYPE REF TO cl_gui_container,
          mo_stats               TYPE REF TO zcl_smd_stats,
          mo_history_slider      TYPE REF TO cl_gui_html_viewer,
          mv_slider_visible      TYPE xfeld,
          mo_exporting_container TYPE REF TO cl_gui_container,
          mo_code_container      TYPE REF TO cl_gui_container,
          mo_imp_exp_container   TYPE REF TO cl_gui_container,
          mo_editor_container    TYPE REF TO cl_gui_container,
          mo_steps_container     TYPE REF TO cl_gui_container,
          mo_stack_container     TYPE REF TO cl_gui_container,
          mo_hist_container      TYPE REF TO cl_gui_container,
          mo_hist_search         TYPE REF TO zcl_smd_hist_search,
          mo_flow_view           TYPE REF TO zcl_smd_flow_view,
          mo_search_container    TYPE REF TO cl_gui_container,
          mo_hits_container      TYPE REF TO cl_gui_container,
          mo_settings            TYPE REF TO zcl_smd_settings,
          m_search_open          TYPE xfeld,
          m_flow_open            TYPE xfeld,
          mo_code_viewer         TYPE REF TO cl_gui_abapedit,
          mt_stack               TYPE zcl_smd_appl=>tt_stack,
          mo_toolbar             TYPE REF TO cl_gui_toolbar,
          mo_salv_stack          TYPE REF TO cl_salv_table,
          mo_salv_steps          TYPE REF TO cl_salv_table,
          mo_salv_hist           TYPE REF TO cl_salv_table,
          mt_breaks              TYPE tpda_bp_persistent_it,
          mt_watch               TYPE tt_watch,
          mt_coverage            TYPE tt_watch,
          mt_source              TYPE STANDARD  TABLE OF ts_progs,
          mt_params              TYPE STANDARD  TABLE OF ts_params,
          mt_locals_set          TYPE STANDARD TABLE OF ts_locals,
          mt_globals_set         TYPE STANDARD TABLE OF ts_globals.

    "raised after every debugger step or history navigation once the new state
    "is displayed - open table popups refresh their content on it
    EVENTS navigated.

    METHODS: constructor IMPORTING i_debugger TYPE REF TO zcl_smd_debugger_base i_additional_name TYPE string OPTIONAL,
      raise_navigated,
      update_history_slider,
      "! Draws the history slider now, whatever the Visualization setting
      "! says. Used where the user asked for it: a jump in the history and
      "! the end of the run.
      show_history_slider,
      hnd_history_slider FOR EVENT sapevent OF cl_gui_html_viewer
        IMPORTING action frame getdata postdata query_table,
      add_toolbar_buttons,
      "show the history-search strip and the hit list, building them once
      open_search,
      "show the flow trees in the left panel, building them once. The panel
      "shares its container with the hit list - only one of the two shows
      open_flow,
      close_flow,
      "drop the tree selection and disarm the search watchpoint
      clear_selected_vars,
      hnd_toolbar FOR EVENT function_selected OF cl_gui_toolbar IMPORTING fcode,
      on_stack_double_click FOR EVENT double_click OF cl_salv_events_table IMPORTING row column,
      set_program IMPORTING i_program TYPE program,
      show_coverage,

      on_editor_double_click  FOR EVENT dblclick OF cl_gui_abapedit IMPORTING sender,
      on_editor_border_click  FOR EVENT border_click OF cl_gui_abapedit IMPORTING line cntrl_pressed_set shift_pressed_set,

      set_program_line IMPORTING i_line LIKE sy-index OPTIONAL,
      "! Writes the whole recorded context - position, source, steps,
      "! variables and the change history - to a file on the frontend, so
      "! that it can be read outside the debugger or handed to an external
      "! LLM. Nothing is cut short.
      export_context,
      "! The same context on the clipboard instead of in a file.
      copy_context,
      show_stats,
      "! Takes a recording plan from the clipboard, see ZCL_SMD_RECORD_PLAN.
      paste_plan,
      "! Walks along a path, see ZCL_SMD_PATH_SEARCH: keeps the values of a
      "! right run in a file, or looks for the cause in a wrong one.
      search_path,
      "! Takes a recording profile from a JSON file, as VERTEX saves one.
      open_profile,
      "! The exported context as lines - shared by the file and the
      "! clipboard variant. Empty when no debugger session is bound.
      context_text RETURNING VALUE(rt_text) TYPE string_table,
      create_code_viewer,
      show_stack,
      on_box_close REDEFINITION.

  PRIVATE SECTION.

    "! The path to walk along: the one on the clipboard, with the values of its
    "! right run when the file has them, or else the one in the file.
    METHODS path_read EXPORTING eo_search TYPE REF TO zcl_smd_path_search
                                e_error   TYPE string.
    "! The next thing the button Path does, for its caption.
    METHODS path_stage RETURNING VALUE(r_text) TYPE text40.
    METHODS path_file RETURNING VALUE(r_file) TYPE string.
    "! After a walk along a path: shows where the program stands.
    METHODS path_position.
    "! What the walk saw, in a window of its own.
    METHODS path_report IMPORTING io_search TYPE REF TO zcl_smd_path_search.

    CONSTANTS c_path_info TYPE iconquick VALUE 'Find the cause of a wrong value along a path copied in VERTEX: first the right run, then the wrong one'.

    "row heights of the main splitter: the code row gives way to the
    "history-search strip while that one is open. The strip needs room for
    "its toolbar, the title, the column headers and the one input row.
    CONSTANTS: c_code_height   TYPE i VALUE 70,
               c_code_small    TYPE i VALUE 59,
               c_search_height TYPE i VALUE 14.

    "column widths of the code splitter: the source gives way to the hit
    "list while the search is open
    CONSTANTS: c_code_width  TYPE i VALUE 60,
               c_code_narrow TYPE i VALUE 46,
               c_hits_width  TYPE i VALUE 16.

    "the least the variables column is given back: enough to see it and
    "to drag it wider, whatever the other columns have taken meanwhile
    CONSTANTS c_vars_min TYPE i VALUE 10.

ENDCLASS.

CLASS zcl_smd_window IMPLEMENTATION.

  METHOD constructor.
    super->constructor( ).
    mo_debugger = i_debugger.
    m_history = m_zcode = m_varhist = '01'.
    mv_stop_steps = 1000.
    mv_stack_depth = 10.
    mv_table_rows = -1.

    mo_box = create( i_name = 'SDDE Simple Debugger Data Explorer v. 2.0' i_width = 1400 i_hight = 400 ).
    SET HANDLER on_box_close FOR mo_box.
    "row 1 toolbar, row 2 the history-search strip (collapsed until the
    "Search button is pressed), row 3 code + variables, row 4 stack
    CREATE OBJECT mo_splitter
      EXPORTING
        parent  = mo_box
        rows    = 4
        columns = 1
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_toolbar_container ).

    mo_splitter->get_container(
      EXPORTING
        row       = 2
        column    = 1
      RECEIVING
        container = mo_search_container ).

    mo_splitter->get_container(
      EXPORTING
        row       = 3
        column    = 1
      RECEIVING
        container = mo_code_container ).

    mo_splitter->get_container(
      EXPORTING
        row       = 4
        column    = 1
      RECEIVING
        container = mo_tables_container ).

    mo_splitter->set_row_height( id = 1 height = '3' ).
    mo_splitter->set_row_height( id = 2 height = '0' ).
    mo_splitter->set_row_height( id = 3 height = c_code_height ).

    mo_splitter->set_row_sash( id    = 1
                               type  = 0
                               value = 0 ).

    "column 1 the search hits, collapsed until their button is pressed;
    "column 2 the source, column 3 the variables
    CREATE OBJECT mo_splitter_code
      EXPORTING
        parent  = mo_code_container
        rows    = 1
        columns = 3
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_hits_container ).

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 2
      RECEIVING
        container = mo_editor_container ).

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 3
      RECEIVING
        container = mo_variables_container ).

    mo_splitter_code->set_column_width( EXPORTING id = 1 width = '0' ).
    mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_code_width ).

    CREATE OBJECT mo_splitter_var
      EXPORTING
        parent  = mo_variables_container
        rows    = 3
        columns = 1
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter_var->set_row_height( id = 1 height = '0' ).
    mo_splitter_var->set_row_height( id = 2 height = '66' ).

    mo_splitter_var->get_container(
      EXPORTING row = 1 column = 1
      RECEIVING container = mo_slider_container ).

    mo_splitter_var->get_container(
      EXPORTING
        row       = 2
        column    = 1
      RECEIVING
        container = mo_locals_container ).

    mo_splitter_var->get_container(
      EXPORTING
        row       = 3
        column    = 1
      RECEIVING
        container = mo_imp_exp_container ).

    CREATE OBJECT mo_splitter_imp_exp
      EXPORTING
        parent  = mo_imp_exp_container
        rows    = 1
        columns = 2
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter_imp_exp->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_importing_container ).

    mo_splitter_imp_exp->get_container(
      EXPORTING
        row       = 1
        column    = 2
      RECEIVING
        container = mo_exporting_container ).

    SET HANDLER on_box_close FOR mo_box.

    CREATE OBJECT mo_toolbar EXPORTING parent = mo_toolbar_container.
    add_toolbar_buttons( ).
    mo_toolbar->set_visible( 'X' ).
    create_code_viewer( ).

  ENDMETHOD.

  METHOD raise_navigated.
    "a stop or a jump: the slider shows where the recording now stands,
    "whatever Visualization says. That setting is about the steps in
    "between, which are the ones that come in thousands.
    show_history_slider( ).
    RAISE EVENT navigated.
  ENDMETHOD.

  METHOD update_history_slider.
    IF mo_debugger->mt_steps IS INITIAL.
      IF mv_slider_visible = abap_true.
        mo_splitter_var->set_row_height( id = 1 height = 0 ).
        CLEAR mv_slider_visible.
      ENDIF.
      RETURN.
    ENDIF.
    "the slider appears with the first recorded step whatever the setting
    "says; Visualization decides only whether it is drawn again on every
    "following step, and that redraw is what costs the run
    IF m_visualization IS INITIAL AND mo_history_slider IS NOT INITIAL.
      RETURN.
    ENDIF.
    show_history_slider( ).
  ENDMETHOD.

  METHOD show_history_slider.
    IF mo_debugger->mt_steps IS INITIAL.
      RETURN.
    ENDIF.
    IF mv_slider_visible IS INITIAL.
      mo_splitter_var->set_row_height( id = 1 height = 8 ).
      mv_slider_visible = abap_true.
    ENDIF.
    IF mo_history_slider IS INITIAL.
      CREATE OBJECT mo_history_slider EXPORTING parent = mo_slider_container.
      mo_history_slider->set_registered_events(
        VALUE #( ( eventid = mo_history_slider->m_id_sapevent ) ) ).
      SET HANDLER me->hnd_history_slider FOR mo_history_slider.
    ENDIF.
    READ TABLE mo_debugger->mt_steps INDEX lines( mo_debugger->mt_steps ) INTO DATA(ls_last_step).
    DATA(lv_total) = ls_last_step-step.
    DATA(lv_current) = mo_debugger->m_hist_step.
    IF lv_current < 1.
      lv_current = 1.
    ENDIF.
    DATA ls_position LIKE LINE OF mo_debugger->mt_steps.
    IF lv_current = lv_total.
      ls_position = ls_last_step.
    ELSE.
      READ TABLE mo_debugger->mt_steps WITH KEY step = lv_current INTO ls_position.
    ENDIF.
    DATA lv_location TYPE string.
    IF sy-subrc = 0.
      IF ls_position-eventtype = 'METHOD'.
        DATA lv_class TYPE string.
        DATA lv_suffix TYPE string.
        SPLIT ls_position-program AT '=' INTO lv_class lv_suffix.
        lv_location = |{ lv_class }->{ ls_position-eventname }:{ ls_position-line }|.
      ELSEIF ls_position-eventtype = 'FUNCTION' AND ls_position-eventname IS NOT INITIAL.
        lv_location = |{ ls_position-eventname }:{ ls_position-line }|.
      ELSE.
        lv_location = |{ ls_position-program }:{ ls_position-eventname }:{ ls_position-line }|.
      ENDIF.
    ENDIF.
    DATA(lv_html) = |<html><body style="margin:0;font:12px Arial;white-space:nowrap">|
      && |<button type="button" title="Previous step" |
      && |onclick="location.href='sapevent:STEP_{ lv_current - 1 }'"|
      && COND string( WHEN lv_current <= 1 THEN ` disabled` )
      && |>&#9664;</button> |
      && |<input type="range" min="1" max="{ lv_total }" value="{ lv_current }" |
      && |style="width:65%;vertical-align:middle" |
      && |oninput="document.getElementById('smd-position').textContent=this.value" |
      && |onchange="var f=document.createElement('form');|
      && |f.method='post';f.action='sapevent:STEP_'+this.value;document.body.appendChild(f);f.submit()">|
      && | <button type="button" title="Next step" |
      && |onclick="location.href='sapevent:STEP_{ lv_current + 1 }'"|
      && COND string( WHEN lv_current >= lv_total THEN ` disabled` )
      && |>&#9654;</button> |
      && |<span id="smd-position">{ lv_current }</span> / { lv_total } |
      && |<div style="overflow:hidden;text-overflow:ellipsis" |
      && |title="{ escape( val = ls_position-program format = cl_abap_format=>e_html_attr ) }">|
      && |{ escape( val = lv_location format = cl_abap_format=>e_html_text ) }</div>|
      && |</body></html>|.
    DATA lt_html TYPE STANDARD TABLE OF w3html WITH EMPTY KEY.
    DATA lv_offset TYPE i VALUE 0.
    WHILE lv_offset < strlen( lv_html ).
      DATA(lv_length) = strlen( lv_html ) - lv_offset.
      IF lv_length > 255.
        lv_length = 255.
      ENDIF.
      APPEND lv_html+lv_offset(lv_length) TO lt_html.
      ADD lv_length TO lv_offset.
    ENDWHILE.
    DATA lv_url TYPE cnht_url.
    mo_history_slider->load_data( IMPORTING assigned_url = lv_url CHANGING data_table = lt_html ).
    mo_history_slider->show_data( url = lv_url ).
  ENDMETHOD.

  METHOD hnd_history_slider.
    CHECK action CP 'STEP_*'.
    DATA(lv_step) = CONV i( action+5 ).
    READ TABLE mo_debugger->mt_steps INDEX lines( mo_debugger->mt_steps ) INTO DATA(ls_last_step).
    IF lv_step >= 1 AND lv_step <= ls_last_step-step.
      mo_debugger->goto_hist_step( lv_step ).
    ENDIF.
  ENDMETHOD.


  METHOD clear_selected_vars.

    CLEAR mo_debugger->mt_selected_var.
    mo_debugger->disarm_live_search( ). "the search stops being a watchpoint

    mo_debugger->mo_tree_local->reset_styles( ).

    mo_debugger->run_script_hist( mo_debugger->m_hist_step ).
    mo_debugger->mo_tree_local->display( ).

    mo_debugger->notify_selection( ).

  ENDMETHOD.


  METHOD open_flow.

    CHECK m_flow_open IS INITIAL.

    "the left column is the one the hit list uses; the flow trees take it
    "over while they are open
    mo_splitter_code->set_column_width( EXPORTING id = 1 width = c_hits_width ).
    IF mv_hide_variables IS INITIAL.
      mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_code_narrow ).
    ENDIF.

    IF mo_hist_search IS BOUND.
      mo_hist_search->show_hits( abap_false ).
    ENDIF.

    IF mo_flow_view IS NOT BOUND.
      mo_flow_view = NEW zcl_smd_flow_view( io_debugger  = mo_debugger
                                            io_container = mo_hits_container ).
    ENDIF.

    mo_flow_view->set_visible( abap_true ).
    mo_flow_view->refresh( ).

    m_flow_open = abap_true.

  ENDMETHOD.


  METHOD close_flow.

    CHECK m_flow_open IS NOT INITIAL.

    IF mo_flow_view IS BOUND.
      mo_flow_view->set_visible( abap_false ).
    ENDIF.
    CLEAR m_flow_open.

    IF m_search_open IS NOT INITIAL.
      "the hit list gets its panel back
      IF mo_hist_search IS BOUND.
        mo_hist_search->show_hits( abap_true ).
      ENDIF.
      RETURN.
    ENDIF.

    mo_splitter_code->set_column_width( EXPORTING id = 1 width = 0 ).
    IF mv_hide_variables IS INITIAL.
      mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_code_width ).
    ENDIF.

  ENDMETHOD.


  METHOD open_search.

    CHECK m_search_open IS INITIAL.

    "criteria strip on top, hit list left of the source
    mo_splitter->set_row_height( id = 2 height = c_search_height ).
    mo_splitter->set_row_height( id = 3 height = c_code_small ).
    mo_splitter_code->set_column_width( EXPORTING id = 1 width = c_hits_width ).
    mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_code_narrow ).

    IF mo_hist_search IS NOT BOUND.
      mo_hist_search = NEW zcl_smd_hist_search( io_debugger       = mo_debugger
                                                io_container      = mo_search_container
                                                io_hits_container = mo_hits_container ).
    ENDIF.

    m_search_open = abap_true.

  ENDMETHOD.

  METHOD add_toolbar_buttons.

    DATA: button TYPE ttb_button,
          events TYPE cntl_simple_events,
          event  LIKE LINE OF events.

    button  = VALUE #(
     ( function = 'SETTINGS' icon = CONV #( icon_tools ) quickinfo = 'Recording and engine settings' text = 'Settings' )
     ( function = 'STAT' text = 'Stat' quickinfo = 'Step timings and executed source, slowest first' )
     ( function = 'EXPCTX' icon = CONV #( icon_export ) quickinfo = 'Export the whole debug context - source, steps, variables, change history - to a file' text = 'Export' )
     ( function = 'CPYCTX' icon = CONV #( icon_system_copy ) quickinfo = 'Put the same debug context on the clipboard instead of writing a file' text = 'To buffer' )
     ( function = 'PLAN' icon = CONV #( icon_system_paste ) quickinfo = 'Read a recording plan from the clipboard: depth, calls to skip, calls to record deeper' text = 'Plan' )
     ( function = 'PATH' icon = CONV #( icon_wf_link ) quickinfo = c_path_info text = path_stage( ) )
     ( function = 'PROFILE' icon = CONV #( icon_open ) quickinfo = 'Record by a profile JSON file: classes, programs and routines to record or to skip, depth' text = 'Profile' )
     ( butn_type = 3  )
     ( function = 'RECHIST' text = COND #( WHEN mv_rec_paused = abap_true THEN 'REC OFF' ELSE 'REC ON' )
       quickinfo = 'Pause or resume recording' )
     ( function = 'SKIPONCE' text = 'Skip once' quickinfo = 'One SAP F6 without recording stack or variables' )
     ( function = 'F5' icon = CONV #( icon_debugger_step_into ) quickinfo = 'Step into' text = 'Step into' )
     ( function = 'F6' icon = CONV #( icon_debugger_step_over ) quickinfo = 'Step over' text = 'Step over' )
     ( function = 'F7' icon = CONV #( icon_debugger_step_out ) quickinfo = 'Step out' text = 'Step out' )
     ( function = 'F8' icon = CONV #( icon_debugger_continue ) quickinfo = 'to the next Breakpoint' text = 'Continue' )
     ( function = 'DIRECTION' icon = CONV #( icon_column_right ) quickinfo = 'Forward' text = 'Forward' )
     ( butn_type = 3  )
     ( function = 'VARS' text = 'Variables' quickinfo = 'Show or hide all variable areas' )
     ( function = 'VSTACK' text = 'Stack' quickinfo = 'Show or hide the call stack' )
     ( COND #( WHEN zcl_smd_appl=>is_mermaid_active = abap_true
       THEN VALUE #( function = 'LIVEDBG' icon = icon_workflow_process text = 'Debug History' ) ) )
     ( butn_type = 3  )
     ( function = 'FLOW' icon = CONV #( icon_tree ) quickinfo = 'Analyse flow path: call, logic and statement trees of the program, and where a value comes from' text = 'Flow' )
     ( function = 'HISTSRCH' icon = CONV #( icon_search ) quickinfo = 'Search variables history: when was a value / field / table cell written' text = 'Search' )
     ( function = 'HISTHELP' icon = CONV #( icon_information ) quickinfo = 'How to search the variables history' text = '' )
     ( butn_type = 3  )
     ( function = 'INFO' icon = CONV #( icon_bw_gis ) quickinfo = 'Documentation' text = '' )
                    ).
    mo_toolbar->add_button_group( button ).

*   Register events
    event-eventid = cl_gui_toolbar=>m_id_function_selected.
    event-appl_event = space.
    APPEND event TO events.

    mo_toolbar->set_registered_events( events = events ).
    SET HANDLER me->hnd_toolbar FOR mo_toolbar.

  ENDMETHOD.

  METHOD set_program.

    zcl_smd_source_parser=>parse_tokens( i_program = i_program io_debugger = mo_debugger ).
    READ TABLE mt_source WITH KEY include = i_program INTO DATA(source).
    IF sy-subrc = 0.
      mv_source_inc = i_program.
      mv_source_main = m_prg-program.
      IF mv_source_inc <> m_prg-include.
        CLEAR mv_source_main.
        READ TABLE mo_debugger->mt_steps WITH KEY include = i_program INTO DATA(ls_origin).
        IF sy-subrc = 0.
          mv_source_main = ls_origin-program.
        ENDIF.
      ENDIF.
      mo_code_viewer->set_text( table = source-source->lines ).
    ENDIF.

  ENDMETHOD.

  METHOD set_program_line.

    TYPES: lntab TYPE STANDARD TABLE OF i.
    DATA lines TYPE lntab.

    CLEAR mt_bpoints.
    IF i_line IS SUPPLIED.
      mv_source_line = i_line.
    ENDIF.

    mo_code_viewer->remove_all_marker( 2 ).
    mo_code_viewer->remove_all_marker( 4 ).

*    "session breakpoints
    CALL METHOD cl_abap_debugger=>read_breakpoints
      EXPORTING
        main_program         = mv_source_main
      IMPORTING
        breakpoints_complete = DATA(points)
      EXCEPTIONS
        c_call_error         = 1
        generate             = 2
        wrong_parameters     = 3
        OTHERS               = 4.

    "session breakpoints - marker 2 is set ONCE at the end, together with
    "watch/coverage lines; setting it twice would erase the first set
    LOOP AT points INTO DATA(point) WHERE include = mv_source_inc.
      APPEND INITIAL LINE TO lines ASSIGNING FIELD-SYMBOL(<line>).
      <line> = point-line.

      APPEND INITIAL LINE TO mt_bpoints ASSIGNING FIELD-SYMBOL(<point>).
      MOVE-CORRESPONDING point TO <point>.
      <point>-type = 'S'.
    ENDLOOP.

    "The live debugger also has local points absent from the workbench.
    "After the program has ended the last list stays: asking the debugger
    "then makes SAP close it, and no CATCH prevents that.
    IF mo_debugger IS NOT BOUND OR mo_debugger->mv_ended = abap_false.
      TRY.
          mt_breaks = cl_tpda_script_bp_services=>get_all_bps( ).
        CATCH cx_root.
          "Keep the last list obtained by the recorder.
      ENDTRY.
    ENDIF.
    LOOP AT mt_breaks INTO DATA(ls_live) WHERE inclnamesrc = mv_source_inc.
      IF ls_live-linesrc > 0.
        APPEND CONV i( ls_live-linesrc ) TO lines.
      ENDIF.
    ENDLOOP.
    CLEAR points.
    "External breakpoints
    CALL METHOD cl_abap_debugger=>read_breakpoints
      EXPORTING
        main_program         = mv_source_main
        flag_other_session   = abap_true
      IMPORTING
        breakpoints_complete = points
      EXCEPTIONS
        c_call_error         = 1
        generate             = 2
        wrong_parameters     = 3
        OTHERS               = 4.

    "blue arrow - current line only (own table, otherwise every breakpoint
    "line would get the arrow marker too)
    DATA arrow_lines TYPE lntab.
    APPEND INITIAL LINE TO arrow_lines ASSIGNING <line>.
    <line> = mv_source_line.
    mo_code_viewer->set_marker( EXPORTING marker_number = 7 marker_lines = arrow_lines ).

    DATA ext_lines TYPE lntab.
    LOOP AT points INTO point WHERE include = mv_source_inc.
      APPEND INITIAL LINE TO ext_lines ASSIGNING <line>.
      <line> = point-line.

      APPEND INITIAL LINE TO mt_bpoints ASSIGNING <point>.
      MOVE-CORRESPONDING point TO <point>.
      <point>-type = 'E'.
    ENDLOOP.
    mo_code_viewer->set_marker( EXPORTING marker_number = 4 marker_lines = ext_lines ).

    "watchpoints or coverage - share marker 2 with session breakpoints
    LOOP AT mt_watch INTO DATA(watch).
      APPEND INITIAL LINE TO lines ASSIGNING <line>.
      <line> = watch-line.
    ENDLOOP.

    "coverage
    LOOP AT mt_coverage INTO DATA(coverage).
      APPEND INITIAL LINE TO lines ASSIGNING <line>.
      <line> = coverage-line.
    ENDLOOP.

    SORT lines.
    DELETE ADJACENT DUPLICATES FROM lines.
    mo_code_viewer->set_marker( EXPORTING marker_number = 2 marker_lines = lines ).

    IF i_line IS NOT INITIAL.
      mo_code_viewer->select_lines( EXPORTING from_line = i_line to_line = i_line ).
    ENDIF.

    mo_code_viewer->draw( ).

  ENDMETHOD.

  METHOD context_text.

    CHECK mo_debugger IS BOUND.

    DATA lt_text TYPE string_table.

    APPEND `# Smart Debugger context` TO lt_text.
    APPEND |Exported { sy-datum DATE = ISO } { sy-uzeit TIME = ISO } | &&
           |by { sy-uname } from { sy-sysid }/{ sy-mandt }| TO lt_text.

    "the file is read by an LLM that has no debugger behind it: no tools, no
    "next turn, nothing to step. So only the rules of evidence are written
    APPEND `` TO lt_text.
    APPEND `## How to read this file` TO lt_text.
    APPEND `This is the recording of an ABAP debugger run: the` &&
           ` source with real line numbers, then the trace - every step with` &&
           ` the values recorded at it - then the state at the stop it ended on.` TO lt_text.
    APPEND `The task is at the end of the file.` TO lt_text.
    APPEND LINES OF mo_debugger->trace_rules( ) TO lt_text.
    APPEND mo_debugger->trace_stop_text( ) TO lt_text.
    APPEND `` TO lt_text.
    APPEND `An empty value is written as '' and is evidence like any other.` &&
           ` A structure or a reference is not listed on its own, only the` &&
           ` fields under it. Of SYST only the fields that decide a branch or` &&
           ` carry a message are kept; the rest of it is not recorded here.` TO lt_text.
    APPEND `` TO lt_text.
    APPEND `## If the recording does not show the cause` TO lt_text.
    APPEND LINES OF zcl_smd_record_plan=>guide( ) TO lt_text.
    IF mo_debugger->plan( )->is_active( ) = abap_true.
      APPEND `` TO lt_text.
      APPEND `## The plan this recording was made with` TO lt_text.
      APPEND LINES OF mo_debugger->plan( )->mt_text TO lt_text.
    ENDIF.
    APPEND `` TO lt_text.
    APPEND |Current step: { mo_debugger->m_step }, | &&
           |history step: { mo_debugger->m_hist_step }| TO lt_text.
    APPEND |Current stack: program={ mo_debugger->ms_stack-program } | &&
           |include={ mo_debugger->ms_stack-include } | &&
           |line={ mo_debugger->ms_stack-line } | &&
           |event={ mo_debugger->ms_stack-eventtype } | &&
           |{ mo_debugger->ms_stack-eventname }| TO lt_text.

    "the source as the viewer has it, with the line numbers the steps and
    "the history point at
    APPEND `` TO lt_text.
    APPEND `## Source code with real line numbers` TO lt_text.
    LOOP AT mt_source INTO DATA(ls_source).
      "the same unit name the trace lines use, so a step can be read
      "against the source block it belongs to
      DATA(lv_unit) = mo_debugger->ctx_include_label( ls_source-include ).
      IF lv_unit IS INITIAL.
        APPEND |--- include={ ls_source-include } ---| TO lt_text.
      ELSE.
        APPEND |--- { lv_unit } include={ ls_source-include } ---| TO lt_text.
      ENDIF.
      IF ls_source-source IS INITIAL.
        APPEND `source unavailable` TO lt_text.
        CONTINUE.
      ENDIF.
      LOOP AT ls_source-source->lines INTO DATA(lv_source_line).
        APPEND |{ sy-tabix }: { lv_source_line }| TO lt_text.
      ENDLOOP.
    ENDLOOP.

    "steps and recorded values as one trace: the step line carries the
    "location once, the values it recorded follow it indented
    APPEND `` TO lt_text.
    APPEND `## Trace` TO lt_text.
    APPEND `#step s<stack> a<call> unit:line, then the values recorded at` &&
           ` that step as "leaf name : type = value".` TO lt_text.
    APPEND `a<call> is the run of that routine: the same method called again,` &&
           ` or recursively, gets a new one, and values of one run must not be` &&
           ` read as another's. s<n> on a value means another stack level than` &&
           ` the step's own.` TO lt_text.
    APPEND `A reference is written as <CLASS instance> or <unbound>, a table` &&
           ` as its row count followed by the changed rows, capped.` TO lt_text.
    APPEND `[ms ...] is the time of the debugger, not of the program. mode=Skip: the statement was` &&
           ` not classified and no values were read.` TO lt_text.
    DATA(lt_trace) = mo_debugger->ctx_trace_lines( ).
    APPEND LINES OF lt_trace TO lt_text.

    APPEND `` TO lt_text.
    APPEND `## Current variables/state` TO lt_text.
    LOOP AT mo_debugger->mt_state INTO DATA(ls_state).
      IF zcl_smd_debugger_base=>ctx_in_context( ls_state ) = abap_false.
        CONTINUE.
      ENDIF.
      APPEND zcl_smd_debugger_base=>ctx_var_text( ls_state ) TO lt_text.
    ENDLOOP.

    IF mo_debugger->mt_selected_var IS NOT INITIAL.
      APPEND `` TO lt_text.
      APPEND `## Selected variables` TO lt_text.
      LOOP AT mo_debugger->mt_selected_var INTO DATA(ls_selected).
        APPEND ls_selected-name TO lt_text.
      ENDLOOP.
    ENDIF.

    APPEND `` TO lt_text.
    APPEND LINES OF mo_debugger->trace_task( ) TO lt_text.

    rt_text = lt_text.

  ENDMETHOD.


  METHOD export_context.

    DATA lv_name TYPE string.
    DATA lv_path TYPE string.
    DATA lv_full TYPE string.
    DATA lv_action TYPE i.

    DATA(lt_text) = context_text( ).
    CHECK lt_text IS NOT INITIAL.

    cl_gui_frontend_services=>file_save_dialog(
      EXPORTING
        window_title         = 'Export debug context'
        default_extension    = 'md'
        default_file_name    = |smd_context_{ sy-datum }_{ sy-uzeit }.md|
        file_filter          = 'Markdown (*.md)|*.md|Text (*.txt)|*.txt|All (*.*)|*.*'
      CHANGING
        filename             = lv_name
        path                 = lv_path
        fullpath             = lv_full
        user_action          = lv_action
      EXCEPTIONS
        OTHERS               = 1 ).
    IF sy-subrc <> 0
      OR lv_action <> cl_gui_frontend_services=>action_ok
      OR lv_full IS INITIAL.
      RETURN.
    ENDIF.

    cl_gui_frontend_services=>gui_download(
      EXPORTING
        filename = lv_full
        filetype = 'ASC'
        codepage = '4110'
        write_bom = abap_true
      CHANGING
        data_tab = lt_text
      EXCEPTIONS
        OTHERS   = 1 ).
    IF sy-subrc <> 0.
      MESSAGE |Could not write { lv_full }| TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    MESSAGE |Debug context written to { lv_full }| TYPE 'S'.

  ENDMETHOD.


  METHOD search_path.

    DATA lt_text   TYPE string_table.
    DATA lo_search TYPE REF TO zcl_smd_path_search.
    DATA lv_answer TYPE c LENGTH 1.
    DATA lv_default TYPE c LENGTH 1 VALUE '1'.
    DATA lv_text   TYPE string.

    IF mo_debugger->mv_ended = abap_true.
      MESSAGE 'The program has ended. Start it again to walk along a path' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    path_read( IMPORTING eo_search = lo_search e_error = lv_text ).
    IF lv_text IS NOT INITIAL.
      MESSAGE lv_text TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    DATA(lv_good) = lo_search->has_good( ).
    DATA(lv_kept) = lv_good.
    IF lv_good = abap_true.
      lv_text = |Find the cause of { lo_search->mv_value }? The search changes variables back and runs calls a second time. | &&
                |What a call writes to the database or sends is done twice.|.
      CALL FUNCTION 'POPUP_TO_CONFIRM'
        EXPORTING
          titlebar              = 'Path: find the cause'
          text_question         = lv_text
          text_button_1         = 'Start'
          text_button_2         = 'Record again'
          default_button        = '2'
          display_cancel_button = 'X'
        IMPORTING
          answer                = lv_answer
        EXCEPTIONS
          text_not_found        = 1
          OTHERS                = 2.
      IF sy-subrc <> 0 OR ( lv_answer <> '1' AND lv_answer <> '2' ).
        RETURN.
      ENDIF.
      IF lv_answer = '2'.
        lv_good = abap_false.
      ENDIF.
    ENDIF.
    IF lv_good = abap_false.
      lv_text = |Keep the values of this run as the right ones for { lo_search->mv_value }? | &&
                |The program runs on to the last statement of the path in this block.|.
      IF lv_kept = abap_true.
        lv_text = lv_text && ` They take the place of the right run kept before.`.
        lv_default = '2'.
      ENDIF.
      CALL FUNCTION 'POPUP_TO_CONFIRM'
        EXPORTING
          titlebar              = 'Path: right run'
          text_question         = lv_text
          text_button_1         = 'Keep'
          text_button_2         = 'Cancel'
          default_button        = lv_default
          display_cancel_button = space
        IMPORTING
          answer                = lv_answer
        EXCEPTIONS
          text_not_found        = 1
          OTHERS                = 2.
      IF sy-subrc <> 0 OR lv_answer <> '1'.
        RETURN.
      ENDIF.
    ENDIF.

    "the walk goes on with the recording where the program stands, not where the history is being read
    IF mo_debugger->m_hist_step <> mo_debugger->m_step.
      mo_debugger->goto_hist_step( mo_debugger->m_step ).
    ENDIF.
    DATA(lv_end) = COND string( WHEN lv_good = abap_true THEN lo_search->search( ) ELSE lo_search->record( ) ).
    DO.
      path_position( ).
      IF lv_end <> zcl_smd_path_search=>c_end-found OR mo_debugger->mv_ended = abap_true.
        EXIT.
      ENDIF.
      path_report( lo_search ).
      lv_text = |{ lo_search->differing_names( ) } differs from the right run. Is this the cause, or is the difference as it should be?|.
      CALL FUNCTION 'POPUP_TO_CONFIRM'
        EXPORTING
          titlebar              = 'Path: a difference is found'
          text_question         = lv_text
          text_button_1         = 'The cause'
          text_button_2         = 'Expected'
          default_button        = '1'
          display_cancel_button = space
        IMPORTING
          answer                = lv_answer
        EXCEPTIONS
          text_not_found        = 1
          OTHERS                = 2.
      IF sy-subrc <> 0 OR lv_answer <> '2'.
        RETURN.
      ENDIF.
      lv_end = lo_search->go_on( ).
    ENDDO.

    IF lv_end = zcl_smd_path_search=>c_end-recorded.
      lt_text = lo_search->text( ).
      DATA(lv_file) = path_file( ).
      cl_gui_frontend_services=>gui_download(
        EXPORTING
          filename = lv_file
          filetype = 'ASC'
          codepage = '4110'
        CHANGING
          data_tab = lt_text
        EXCEPTIONS
          OTHERS   = 1 ).
      IF sy-subrc <> 0.
        lv_text = |The right run is not kept: { lv_file } could not be written|.
        MESSAGE lv_text TYPE 'I' DISPLAY LIKE 'E'.
        RETURN.
      ENDIF.
      mo_toolbar->set_button_info( fcode = 'PATH' icon = CONV #( icon_wf_link ) text = path_stage( ) quickinfo = c_path_info ).
      lv_text = |The right run is kept: { lo_search->mv_stops } statements, in { lv_file }. Start the wrong one and press Path: find cause|.
      MESSAGE lv_text TYPE 'I'.
      RETURN.
    ENDIF.
    path_report( lo_search ).

  ENDMETHOD.


  METHOD path_position.

    "an ended program has no position and may not be asked: the recording is shown at its last step
    IF mo_debugger->mv_ended = abap_true.
      mo_debugger->program_ended( ).
      RETURN.
    ENDIF.
    IF mv_rec_paused = abap_true.
      "the walk is not recorded: only the live position is shown
      CLEAR mo_debugger->is_step.
      mo_debugger->mv_unrecorded = abap_true.
      mo_debugger->run_script( ).
    ENDIF.
    mo_debugger->show_step( ).

  ENDMETHOD.


  METHOD path_file.

    "one name for all runs: SAP GUI asks the user about each file it does not know
    cl_gui_frontend_services=>get_temp_directory( CHANGING temp_dir = r_file EXCEPTIONS OTHERS = 1 ).
    cl_gui_cfw=>flush( ).
    r_file = |{ r_file }\\smd_path.txt|.

  ENDMETHOD.


  METHOD path_read.

    DATA lt_clip TYPE STANDARD TABLE OF text1024.
    DATA lt_text TYPE string_table.
    DATA lo_file TYPE REF TO zcl_smd_path_search.
    DATA lv_file TYPE string.

    CLEAR: eo_search, e_error.
    lv_file = path_file( ).
    cl_gui_frontend_services=>gui_upload(
      EXPORTING
        filename = lv_file
        filetype = 'ASC'
        codepage = '4110'
      CHANGING
        data_tab = lt_text
      EXCEPTIONS
        OTHERS   = 1 ).
    IF sy-subrc = 0 AND zcl_smd_path_search=>has_path( lt_text ) = abap_true.
      lo_file = NEW #( io_debugger = mo_debugger i_limit = mv_stop_steps i_table_rows = mv_table_rows ).
      e_error = lo_file->load( lt_text ).
    ENDIF.

    CLEAR lt_text.
    cl_gui_frontend_services=>clipboard_import(
      IMPORTING
        data   = lt_clip
      EXCEPTIONS
        OTHERS = 1 ).
    cl_gui_cfw=>flush( ).
    LOOP AT lt_clip INTO DATA(ls_clip).
      APPEND CONV string( ls_clip ) TO lt_text.
    ENDLOOP.
    IF zcl_smd_path_search=>has_path( lt_text ) = abap_false.
      IF e_error IS NOT INITIAL.
        e_error = |The path in { lv_file } is not taken. { e_error }|.
      ELSEIF lo_file IS NOT BOUND.
        e_error = |No path (smd-path/1) on the clipboard and none in { lv_file }. Copy it in VERTEX Smart Debugger|.
      ENDIF.
      eo_search = lo_file.
      RETURN.
    ENDIF.

    eo_search = NEW #( io_debugger = mo_debugger i_limit = mv_stop_steps i_table_rows = mv_table_rows ).
    DATA(lv_error) = eo_search->load( lt_text ).
    IF lv_error IS NOT INITIAL.
      e_error = |The path on the clipboard is not taken. { lv_error }|.
      RETURN.
    ENDIF.
    "the same path as in the file: its right run is there
    IF eo_search->has_good( ) = abap_false AND lo_file IS BOUND AND e_error IS INITIAL
   AND lo_file->text( i_good = abap_false ) = eo_search->text( i_good = abap_false ).
      eo_search = lo_file.
    ENDIF.
    CLEAR e_error.

  ENDMETHOD.


  METHOD path_stage.

    DATA lo_search TYPE REF TO zcl_smd_path_search.

    path_read( IMPORTING eo_search = lo_search ).
    r_text = 'Path: right run'.
    IF lo_search IS BOUND AND lo_search->has_good( ) = abap_true.
      r_text = 'Path: find cause'.
    ENDIF.

  ENDMETHOD.


  METHOD path_report.

    DATA lv_text TYPE string.

    LOOP AT io_search->mt_reasoning INTO DATA(ls_thought).
      lv_text = lv_text && COND string( WHEN ls_thought-step > 0 THEN |#{ ls_thought-step } | ) && ls_thought-text && cl_abap_char_utilities=>cr_lf.
    ENDLOOP.
    lv_text = lv_text && cl_abap_char_utilities=>cr_lf && `What was compared:` && cl_abap_char_utilities=>cr_lf.
    LOOP AT io_search->mt_log INTO DATA(lv_line).
      lv_text = lv_text && lv_line && cl_abap_char_utilities=>cr_lf.
    ENDLOOP.
    lv_text = lv_text && |{ io_search->mv_steps } steps, { io_search->mv_stops } statements compared, { io_search->mv_jumps } jumps back|.
    DATA(lo_view) = NEW zcl_smd_text_viewer( REF #( lv_text ) ).
    "the viewer breaks a text every 255 characters, a report has lines of its own
    IF lo_view->mo_text IS BOUND.
      lo_view->mo_text->set_textstream( lv_text ).
      cl_gui_cfw=>flush( ).
    ENDIF.

  ENDMETHOD.


  METHOD paste_plan.

    DATA lt_clip   TYPE STANDARD TABLE OF text1024.
    DATA lt_text   TYPE string_table.
    DATA lv_answer TYPE c LENGTH 1.
    DATA lv_text   TYPE string.

    cl_gui_frontend_services=>clipboard_import(
      IMPORTING
        data   = lt_clip
      EXCEPTIONS
        OTHERS = 1 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not read the clipboard' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    cl_gui_cfw=>flush( ).
    LOOP AT lt_clip INTO DATA(ls_clip).
      APPEND CONV string( ls_clip ) TO lt_text.
    ENDLOOP.

    DATA(lo_plan) = mo_debugger->plan( ).
    IF zcl_smd_record_plan=>has_plan( lt_text ) = abap_false.
      IF lo_plan->is_active( ) = abap_false.
        MESSAGE 'The clipboard holds no recording plan (smd-plan/1)' TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      ENDIF.
      CALL FUNCTION 'POPUP_TO_CONFIRM'
        EXPORTING
          titlebar              = 'Recording plan'
          text_question         = 'The clipboard holds no plan. Drop the active one?'
          text_button_1         = 'Drop'
          text_button_2         = 'Keep'
          default_button        = '2'
          display_cancel_button = space
        IMPORTING
          answer                = lv_answer
        EXCEPTIONS
          text_not_found        = 1
          OTHERS                = 2.
      IF sy-subrc = 0 AND lv_answer = '1'.
        lo_plan->clear( ).
        MESSAGE 'Recording plan dropped; Stack depth and Stop after steps stay as they are' TYPE 'S'.
      ENDIF.
      RETURN.
    ENDIF.

    "checked on a plan of its own: a wrong one must not replace the active one
    DATA(lo_new) = NEW zcl_smd_record_plan( ).
    lv_text = lo_new->load( lt_text ).
    IF lv_text IS INITIAL.
      lv_text = lo_new->check_source( ).
    ENDIF.
    IF lv_text IS NOT INITIAL.
      lv_text = |Plan not taken. { lv_text }|.
      MESSAGE lv_text TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    mo_debugger->mo_plan = lo_new.
    IF lo_new->mv_has_depth = abap_true.
      mv_stack_depth = lo_new->mv_depth.
    ENDIF.
    IF lo_new->mv_has_steps = abap_true.
      mv_stop_steps = lo_new->mv_steps.
    ENDIF.
    "a new plan counts from where the next run starts
    CLEAR mo_debugger->mv_depth_keep.
    IF mo_settings IS BOUND.
      mo_settings->refresh_numbers( ).
    ENDIF.
    lv_text = |Plan taken: { lines( lo_new->mt_entries ) } addresses. Press Continue|.
    MESSAGE lv_text TYPE 'S'.

  ENDMETHOD.

  METHOD open_profile.

    DATA files  TYPE filetable.
    DATA count  TYPE i.
    DATA answer TYPE c LENGTH 1.

    CHECK mo_debugger IS BOUND.
    cl_gui_frontend_services=>file_open_dialog(
      EXPORTING window_title = 'Recording profile'
                file_filter  = 'Profile JSON (*.json)|*.json|'
      CHANGING  file_table = files rc = count EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not open the file chooser' TYPE 'I'.
      RETURN.
    ENDIF.
    IF count <= 0.
      CHECK mo_debugger->profile IS NOT INITIAL.
      CALL FUNCTION 'POPUP_TO_CONFIRM'
        EXPORTING
          titlebar              = 'Recording profile'
          text_question         = 'No file chosen. Drop the active profile?'
          text_button_1         = 'Drop'
          text_button_2         = 'Keep'
          default_button        = '2'
          display_cancel_button = space
        IMPORTING
          answer                = answer
        EXCEPTIONS
          OTHERS                = 1.
      IF sy-subrc = 0 AND answer = '1'.
        DATA(dropped) = mo_debugger->apply_profile( `` ).
        MESSAGE dropped TYPE 'S'.
      ENDIF.
      RETURN.
    ENDIF.

    "a profile this script cannot follow must not replace the active one
    DATA(previous) = mo_debugger->profile.
    DATA(detail) = mo_debugger->load_profile( CONV string( files[ 1 ]-filename ) ).
    IF mo_debugger->profile-skip_events IS NOT INITIAL.
      mo_debugger->profile = previous.
      MESSAGE 'Profile not taken: SKIP_EVENTS is for the agent scripts; this one records every event. Remove it from the file' TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    IF mo_debugger->profile-variables IS NOT INITIAL OR mo_debugger->profile-skip_rfc = abap_true.
      mo_debugger->profile = previous.
      MESSAGE 'Profile not taken: VARIABLES and SKIP_RFC are for the agent scripts; this one reads every value. Remove them from the file' TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    IF mo_debugger->profile-form_globals = abap_true.
      mo_debugger->profile = previous.
      MESSAGE 'Profile not taken: FORM_GLOBALS is for the agent scripts; here the Globals button does it. Remove it from the file' TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    "TABLE_ROWS of the profile is the Table rows setting of this script
    IF mo_debugger->profile-table_rows IS NOT INITIAL.
      mv_table_rows = mo_debugger->profile-table_rows.
      IF mo_settings IS BOUND.
        mo_settings->refresh_numbers( ).
      ENDIF.
    ENDIF.
    MESSAGE detail TYPE 'S'.

  ENDMETHOD.

  METHOD show_stats.
    CHECK mo_debugger IS BOUND.
    IF mo_stats IS NOT BOUND.
      CREATE OBJECT mo_stats.
    ENDIF.
    mo_stats->show( it_steps = mo_debugger->mt_steps io_parent = mo_box io_window = me ).
  ENDMETHOD.

  METHOD copy_context.

    "a flat character table, not a STRING_TABLE: with a string line type
    "the call never came back from the GUI. The width is the table's, so
    "a longer line is split over rows rather than cut off
    DATA lt_clip TYPE STANDARD TABLE OF text1024.
    DATA lv_rc   TYPE i.

    DATA(lt_text) = context_text( ).
    CHECK lt_text IS NOT INITIAL.

    LOOP AT lt_text INTO DATA(lv_line).
      WHILE strlen( lv_line ) > 1024.
        APPEND lv_line(1024) TO lt_clip.
        SHIFT lv_line LEFT BY 1024 PLACES.
      ENDWHILE.
      APPEND lv_line TO lt_clip.
    ENDLOOP.

    "DATA is declared EXPORTING by CL_GUI_FRONTEND_SERVICES, so the table
    "the caller fills is passed with IMPORTING - the method sends it on to
    "the GUI
    cl_gui_frontend_services=>clipboard_export(
      IMPORTING
        data   = lt_clip
      CHANGING
        rc     = lv_rc
      EXCEPTIONS
        OTHERS = 4 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not access the clipboard' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    MESSAGE |Debug context copied to clipboard ({ lines( lt_clip ) } lines)| TYPE 'S'.

  ENDMETHOD.

  METHOD create_code_viewer.

    DATA: events TYPE cntl_simple_events,
          event  TYPE cntl_simple_event.

    CHECK mo_code_viewer IS INITIAL.

    CREATE OBJECT mo_code_viewer
      EXPORTING
        parent           = mo_editor_container
        max_number_chars = 100.

    mo_code_viewer->init_completer( ).
    mo_code_viewer->upload_properties(
      EXCEPTIONS
        dp_error_create  = 1
        dp_error_general = 2
        dp_error_send    = 3
        OTHERS           = 4 ).

    "DATA(o_handler) = NEW lcl_event_handler( mo_debugger ).

    event-eventid    = cl_gui_textedit=>event_double_click.
    APPEND event TO events.

    mo_code_viewer->set_registered_events( events ).
    mo_code_viewer->register_event_border_click( ).
    mo_code_viewer->register_event_break_changed( ).

    SET HANDLER on_editor_double_click FOR mo_code_viewer.
    SET HANDLER on_editor_border_click FOR mo_code_viewer.

    mo_code_viewer->set_statusbar_mode( statusbar_mode = cl_gui_abapedit=>true ).
    mo_code_viewer->create_document( ).
    mo_code_viewer->set_readonly_mode( 1 ).

  ENDMETHOD.

  METHOD show_stack.
    IF mo_salv_stack IS INITIAL.

      cl_salv_table=>factory(
        EXPORTING
          r_container  = mo_tables_container
        IMPORTING
          r_salv_table = mo_salv_stack
        CHANGING
          t_table      = mt_stack ).

      DATA:  o_column  TYPE REF TO cl_salv_column.

      DATA(o_columns) = mo_salv_stack->get_columns( ).
      "o_columns->set_optimize( 'X' ).

      o_column ?= o_columns->get_column( 'STEP' ).
      o_column->set_output_length( '3' ).
      o_column->set_short_text( 'STEP' ).

      "o_column ?= o_columns->get_column( 'STACKPOINTER' ).
      "o_column->set_output_length( '5' ).

      o_column ?= o_columns->get_column( 'STACKLEVEL' ).
      o_column->set_output_length( '5' ).

      o_column ?= o_columns->get_column( 'PROGRAM' ).
      o_column->set_output_length( '30' ).

      o_column ?= o_columns->get_column( 'INCLUDE' ).
      o_column->set_output_length( '40' ).

      o_column ?= o_columns->get_column( 'EVENTTYPE' ).
      o_column->set_output_length( '20' ).

      o_column ?= o_columns->get_column( 'EVENTNAME' ).
      o_column->set_output_length( '50' ).

      DATA(o_event) =  mo_salv_stack->get_event( ).

      SET HANDLER on_stack_double_click FOR o_event.

      mo_salv_stack->display( ).
    ELSE.
      "skip the per-step refresh while a multi-step run is in progress (F8 etc.);
      "make_step clears the flag and refreshes once at the final stop
      IF mo_debugger->mv_suppress_stack IS INITIAL.
        mo_salv_stack->refresh( ).
      ENDIF.
    ENDIF.

  ENDMETHOD.

  METHOD show_coverage.

    CLEAR: mt_watch, mt_coverage,mt_stack.
    LOOP AT mo_debugger->mt_steps INTO DATA(step).

      READ TABLE mt_stack WITH KEY include = step-include TRANSPORTING NO FIELDS.
      IF sy-subrc <> 0.
        APPEND INITIAL LINE TO mt_stack ASSIGNING FIELD-SYMBOL(<stack>).
        MOVE-CORRESPONDING step TO <stack>.
      ENDIF.

      IF step-include <> mo_debugger->mo_window->m_prg-include.
        CONTINUE.
      ENDIF.

      APPEND INITIAL LINE TO mt_coverage ASSIGNING FIELD-SYMBOL(<coverage>).
      <coverage>-line = step-line.
    ENDLOOP.

    SORT mt_coverage.
    DELETE ADJACENT DUPLICATES FROM mt_coverage.

  ENDMETHOD.


  METHOD on_stack_double_click.

    READ TABLE mo_debugger->mo_window->mt_stack INDEX row INTO DATA(stack).
    "only for coverage stack selection should work.

    CHECK mo_debugger->mo_window->mt_coverage IS NOT INITIAL.

    "check if we have recorded steps for choosen stack level
    READ TABLE  mo_debugger->mt_steps WITH KEY program = stack-program include = stack-include TRANSPORTING NO FIELDS.
    CHECK sy-subrc = 0.

    MOVE-CORRESPONDING stack TO mo_debugger->mo_window->m_prg.
    MOVE-CORRESPONDING stack TO mo_debugger->ms_stack.

    show_coverage( ).
    mo_debugger->show_step( ).

  ENDMETHOD.

  METHOD on_editor_double_click.
    sender->get_selection_pos( IMPORTING from_line = DATA(fr_line) from_pos = DATA(fr_pos) to_line = DATA(to_line) to_pos = DATA(to_pos) ).

  ENDMETHOD.

  METHOD on_editor_border_click.
    IF mo_debugger IS BOUND AND mo_debugger->mv_ended = abap_true.
      MESSAGE 'The program has ended: breakpoints cannot be changed any more.' TYPE 'S'.
      RETURN.
    ENDIF.
    IF mv_source_main IS INITIAL OR mv_source_inc IS INITIAL OR line <= 0.
      MESSAGE 'Cannot determine source program for breakpoint' TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    DATA(lv_kind) = COND char1( WHEN cntrl_pressed_set IS INITIAL THEN 'S' ELSE 'E' ).
    TRY.
        mt_breaks = cl_tpda_script_bp_services=>get_all_bps( ).
        READ TABLE mt_owned_bp INTO DATA(ls_owned)
          WITH KEY prog = mv_source_main inc = mv_source_inc row_no = line.
        DATA(lv_index) = COND i( WHEN sy-subrc = 0 THEN sy-tabix ELSE 0 ).
        DATA(lv_live) = boolc( line_exists( mt_breaks[ inclnamesrc = mv_source_inc linesrc = line ] ) ).
        IF lv_index > 0 AND lv_live <> abap_true.
          DELETE mt_owned_bp INDEX lv_index.
          CLEAR lv_index.
        ENDIF.
        IF lv_kind = 'S' AND lv_index > 0.
          cl_tpda_script_bp_services=>delete_bp( ls_owned-bp_id ).
          DELETE mt_owned_bp INDEX lv_index.
        ELSEIF line_exists( mt_bpoints[ line = line type = lv_kind ] ).
          CALL FUNCTION 'RS_DELETE_BREAKPOINT'
            EXPORTING index = line mainprog = mv_source_main program = mv_source_inc bp_type = lv_kind
            EXCEPTIONS not_executed = 1 OTHERS = 2.
          IF sy-subrc <> 0.
            MESSAGE 'SAP could not delete the breakpoint' TYPE 'S' DISPLAY LIKE 'E'.
          ENDIF.
        ELSEIF lv_kind = 'E'.
          CALL FUNCTION 'RS_SET_BREAKPOINT'
            EXPORTING index = line program = mv_source_inc mainprogram = mv_source_main bp_type = lv_kind
            EXCEPTIONS not_executed = 1 OTHERS = 2.
          IF sy-subrc <> 0.
            MESSAGE 'SAP could not set the external breakpoint' TYPE 'S' DISPLAY LIKE 'E'.
          ENDIF.
        ELSEIF lv_live = abap_true.
          MESSAGE 'Existing debugger breakpoint. Remove it in the SAP debugger.' TYPE 'S'.
        ELSE.
          DATA ls_target TYPE tpda_scr_bp_srcline.
          ls_target-progname = mv_source_main.
          ls_target-inclname = mv_source_inc.
          ls_target-line = line.
          DATA(lv_id) = cl_tpda_script_bp_services=>set_bp_source(
            p_source = ls_target p_bpkind = cl_tpda_script_bp_services=>c_standard_bp ).
          IF lv_id > 0.
            APPEND VALUE #( prog = mv_source_main inc = mv_source_inc row_no = line bp_id = lv_id ) TO mt_owned_bp.
          ELSE.
            MESSAGE 'SAP could not set the breakpoint on this line' TYPE 'S' DISPLAY LIKE 'E'.
          ENDIF.
        ENDIF.
      CATCH cx_root INTO DATA(lx_bp).
        DATA(lv_error) = lx_bp->get_text( ).
        MESSAGE lv_error TYPE 'S' DISPLAY LIKE 'E'.
    ENDTRY.
    set_program_line( ).
  ENDMETHOD.


  METHOD hnd_toolbar.

    CONSTANTS: c_mask TYPE x VALUE '01'.
    m_debug_button = fcode.
    READ TABLE mt_stack INDEX 1 INTO DATA(stack).
    "snapshot step counter / stack at command start so the debugger can tell
    "how far an F6/F8 run went and whether the frame changed (live calls graph)
    IF fcode = 'F6' OR fcode = 'F8'.
      mo_debugger->m_action_start_step  = mo_debugger->m_step.
      mo_debugger->m_action_start_stack = stack-stacklevel.
    ENDIF.
    CASE fcode.

      WHEN 'VARS'.
        mv_hide_variables = COND abap_bool( WHEN mv_hide_variables IS INITIAL THEN abap_true ELSE abap_false ).

        "what stands left of the source: the hit list or the flow trees
        DATA(lv_left_width) = COND i( WHEN m_search_open IS NOT INITIAL
                                        OR m_flow_open IS NOT INITIAL
                                      THEN c_hits_width ).

        DATA lv_code_width TYPE i.
        IF mv_hide_variables = abap_true.
          lv_code_width = 100 - lv_left_width.
        ELSEIF m_search_open IS NOT INITIAL.
          lv_code_width = c_code_narrow.
        ELSE.
          lv_code_width = c_code_width.
        ENDIF.
        mo_splitter_code->set_column_width( id = 2 width = lv_code_width ).

        IF mv_hide_variables IS INITIAL.
          "while they were hidden their column was squeezed to nothing,
          "and giving the source its width back does not give them theirs
          "- the splitter leaves every other column as it stands. So the
          "column is set to what is left over, and never to less than a
          "strip wide enough to take hold of
          DATA(lv_vars_width) = 100 - lv_left_width - lv_code_width.
          IF lv_vars_width < c_vars_min.
            lv_vars_width = c_vars_min.
          ENDIF.
          mo_splitter_code->set_column_width( id = 3 width = lv_vars_width ).
        ENDIF.

        CLEAR m_debug_button.
        RETURN.

      WHEN 'VSTACK'.
        mv_hide_stack = COND abap_bool( WHEN mv_hide_stack IS INITIAL THEN abap_true ELSE abap_false ).
        IF mv_hide_stack = abap_true.
          mo_splitter->set_row_height( id = 3 height = 100 ).
        ELSE.
          mo_splitter->set_row_height( id = 3 height = c_code_height ).
        ENDIF.
        CLEAR m_debug_button.
        RETURN.

      WHEN 'LOADVARS'.
        IF mo_debugger->mv_ended = abap_true.
          "the variables of an ended program are those of the recording
          MESSAGE 'The program has ended. The variables shown are the recorded ones.' TYPE 'S'.
          CLEAR m_debug_button.
          RETURN.
        ENDIF.
        DATA(lt_stack) = mt_stack.
        m_varhist = '01'.
        "Force discovery of locals and globals even at the same stop.
        CLEAR mt_stack.
        CLEAR mo_debugger->mo_tree_local->m_prg_info.
        TRY.
            mo_debugger->run_script( ).
            mo_debugger->show_step( ).
          CATCH cx_root INTO DATA(lx_variables).
            DATA(lv_error) = lx_variables->get_text( ).
            MESSAGE lv_error TYPE 'I' DISPLAY LIKE 'E'.
        ENDTRY.
        mt_stack = lt_stack.
        CLEAR m_debug_button.
        RETURN.

      WHEN 'PLAN'.
        paste_plan( ).
      WHEN 'PATH'.
        search_path( ).
        CLEAR m_debug_button.
        RETURN.
      WHEN 'PROFILE'.
        open_profile( ).
        CLEAR m_debug_button.
        RETURN.

      WHEN 'EXPCTX'.
        export_context( ).
        RETURN.

      WHEN 'STAT'.
        show_stats( ).
        RETURN.

      WHEN 'CPYCTX'.
        copy_context( ).
        RETURN.

      WHEN 'RECHIST'.
        mv_rec_paused = boolc( mv_rec_paused IS INITIAL ).
        mo_toolbar->set_button_info( fcode = 'RECHIST'
          text = COND #( WHEN mv_rec_paused = abap_true THEN 'REC OFF' ELSE 'REC ON' )
          quickinfo = 'Pause or resume recording' ).
        RETURN.

      WHEN 'SKIPONCE'.
        IF m_direction IS INITIAL AND mo_debugger->m_hist_step = mo_debugger->m_step.
          mo_debugger->make_step( ).
        ELSE.
          MESSAGE 'Skip once is available only at the live position' TYPE 'S'.
        ENDIF.
        RETURN.

      WHEN 'SETTINGS'.
        IF mo_settings IS NOT BOUND.
          mo_settings = NEW zcl_smd_settings( me ).
        ENDIF.
        RETURN.

      WHEN 'DIRECTION'.
        m_direction = m_direction BIT-XOR c_mask.
        IF m_direction IS INITIAL.
          mo_toolbar->set_button_info( EXPORTING fcode =  'DIRECTION' icon = CONV #( icon_column_right ) text = 'Forward' quickinfo = 'Forward' ).
          mo_toolbar->set_button_info( EXPORTING fcode = 'F5' text = 'Step into' quickinfo = 'Step into' ).
          mo_toolbar->set_button_info( EXPORTING fcode = 'F8' text = 'Continue' quickinfo = 'to the next Breakpoint' ).
          mo_toolbar->set_button_visible( visible = abap_true fcode = 'F6' ).
          mo_toolbar->set_button_visible( visible = abap_true fcode = 'F7' ).
        ELSE.
          mo_toolbar->set_button_info( EXPORTING fcode =  'DIRECTION' icon = CONV #( icon_column_left ) text = 'Backward' quickinfo = 'Backward' ).
          mo_toolbar->set_button_info( EXPORTING fcode = 'F5' text = 'Step back' quickinfo = 'Step back' ).
          mo_toolbar->set_button_info( EXPORTING fcode = 'F8' text = 'to the previous stop condition' ).
          mo_toolbar->set_button_visible( visible = abap_false fcode = 'F6' ).
          mo_toolbar->set_button_visible( visible = abap_false fcode = 'F7' ).

        ENDIF.

      WHEN 'LIVEDBG'.
        "Open the recorded calls graph for playback.
        IF mo_debugger->mo_live_graph IS INITIAL.
          mo_debugger->mo_live_graph = NEW zcl_smd_mermaid( io_debugger = mo_debugger i_type = 'LIVE' ).
        ENDIF.

      WHEN 'SMART'.
        DATA(o_mermaid) = NEW zcl_smd_mermaid( io_debugger = mo_debugger i_type =  'SMART' ).
        mo_debugger->show_step( ).

      WHEN 'COVERAGE'.
        show_coverage( ).
        mo_debugger->show_step( ).

      WHEN 'CLEARVAR'. "no button left on this toolbar - kept for the fcode
        clear_selected_vars( ).
        RETURN.
      WHEN 'INFO'.
        DATA(url) = 'https://ysychov.wordpress.com/2020/07/27/abap-simple-debugger-data-explorer/'.
        CALL FUNCTION 'CALL_BROWSER' EXPORTING url = url.

        url = 'https://github.com/ysichov/Smart-Debugger'.
        CALL FUNCTION 'CALL_BROWSER' EXPORTING url = url.


      WHEN 'HISTHELP'.
        "built-in help page for the variables history search
        DATA(help_html) =
          `<html><head><meta charset="utf-8"><style>` &&
          `body{font-family:Arial,sans-serif;font-size:13px;margin:16px;color:#222}` &&
          `h1{font-size:18px}h2{font-size:15px;margin-top:18px;border-bottom:1px solid #ccc}` &&
          `table{border-collapse:collapse;margin:6px 0}td,th{border:1px solid #bbb;padding:4px 8px;text-align:left;vertical-align:top}` &&
          `th{background:#eef}code{background:#f3f3f3;padding:1px 4px}.note{background:#fff8dc;padding:6px 10px;border-left:3px solid #e0b000}` &&
          `</style></head><body>` &&
          `<h1>Variables history search</h1>` &&
          `<p>The <b>Search</b> button finds the debugger steps at which a variable, a structure field, ` &&
          `a table row or a single table cell received a value. It searches the recorded variables history, ` &&
          `so <b>Vars History</b> must be switched on while debugging.</p>` &&
          `<h2>Dialog fields</h2><table>` &&
          `<tr><th>Field</th><th>Meaning</th><th>Examples</th></tr>` &&
          `<tr><td>Variable</td><td>Variable name (case-insensitive). Wildcards: <code>*</code> any text, <code>+</code> one character.</td>` &&
          `<td><code>LT_ITEMS</code>, <code>LS_HEAD</code>, <code>GV_*</code>, <code>*</code></td></tr>` &&
          `<tr><td>Field / row</td><td>What to look at inside the variable. Empty = all fields and rows.</td>` &&
          `<td><code>NETWR</code> - structure field or this column in every table row<br>` &&
          `<code>[5]</code> - whole 5th row<br><code>[5]-NETWR</code> - one cell<br>` &&
          `<code>ITEMS*-QTY</code> - field of a nested table<br><code>*AMOUNT*</code> - pattern</td></tr>` &&
          `<tr><td>Condition</td><td><code>CHG</code> - every change (default)<br>` &&
          `<code>EQ NE LT LE GT GE</code> or <code>= &lt;&gt; &lt; &lt;= &gt; &gt;=</code><br>` &&
          `<code>CP NP</code> - matches / does not match a pattern</td><td><code>LT</code>, <code>&gt;=</code>, <code>CP</code></td></tr>` &&
          `<tr><td>Value</td><td>Value to compare with. Numeric fields are compared as numbers, other fields as text.</td>` &&
          `<td><code>0</code>, <code>100.50</code>, <code>A*</code></td></tr></table>` &&
          `<h2>Typical searches</h2><table>` &&
          `<tr><th>Question</th><th>Variable</th><th>Field / row</th><th>Condition</th><th>Value</th></tr>` &&
          `<tr><td>When did a negative NETWR appear in a table?</td><td>LT_ITEMS</td><td>NETWR</td><td>LT</td><td>0</td></tr>` &&
          `<tr><td>Every change of a simple variable</td><td>LV_TOTAL</td><td></td><td>CHG</td><td></td></tr>` &&
          `<tr><td>When did a structure field become X?</td><td>LS_HEAD</td><td>STATUS</td><td>EQ</td><td>X</td></tr>` &&
          `<tr><td>All changes of row 3</td><td>LT_ITEMS</td><td>[3]</td><td>CHG</td><td></td></tr>` &&
          `<tr><td>One table cell exceeds a limit</td><td>LT_ITEMS</td><td>[2]-QTY</td><td>GT</td><td>1000</td></tr>` &&
          `<tr><td>Any field with a text pattern</td><td>*</td><td></td><td>CP</td><td>*ERROR*</td></tr></table>` &&
          `<h2>Result</h2><p>A table with: step, source line, program, include, event, variable, ` &&
          `field path (for example <code>[3]-NETWR</code>), old value and new value. ` &&
          `Standard ALV sort, filter and find work on it. Use the step number with History / Backward navigation ` &&
          `to inspect the full state at that moment.</p>` &&
          `<p>With a condition, a step is reported when the value starts to match or changes to another matching value ` &&
          `(-5 then -7 gives two hits). With CHG every change is reported, including the first appearance. ` &&
          `The result is limited to 2000 hits. The criteria are remembered until the next search.</p>` &&
          `<h2>Limitations</h2><div class="note"><ul>` &&
          `<li>Table rows are identified by their index: deleting a row in the middle shifts the following rows, they are reported as changed.</li>` &&
          `<li>References and objects inside a value are not expanded - search them by their own history name.</li>` &&
          `<li>Only steps recorded while Vars History was on can be found.</li>` &&
          `</ul></div></body></html>`.
        cl_abap_browser=>show_html( html_string = help_html
                                    title       = 'Variables history search'
                                    size        = cl_abap_browser=>large ).

      WHEN 'FLOW'.
        IF m_flow_open IS INITIAL.
          open_flow( ).
        ELSE.
          close_flow( ).
        ENDIF.
        RETURN.

      WHEN 'HISTSRCH'.
        "a dynpro (POPUP_GET_VALUES) cannot be opened from this handler - the
        "toolbar events are system events and the script has no screen of its
        "own - so the criteria live in a strip right under the toolbar,
        "built once and then only shown/hidden
        IF m_search_open IS INITIAL.
          close_flow( ).
          open_search( ).
        ELSE.
          mo_splitter->set_row_height( id = 2 height = 0 ).
          mo_splitter->set_row_height( id = 3 height = c_code_height ).
          IF m_flow_open IS INITIAL.
            mo_splitter_code->set_column_width( EXPORTING id = 1 width = 0 ).
            mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_code_width ).
          ENDIF.
          CLEAR m_search_open.
        ENDIF.
        RETURN.

    ENDCASE.

    IF m_direction IS INITIAL AND mo_debugger->m_hist_step = mo_debugger->m_step.
      CASE fcode.
        WHEN 'F5' OR 'F6' OR 'F6END' OR 'F6BEG' OR 'F7' OR 'F8'.

          IF fcode = 'F7'.
            mo_debugger->m_target_stack = stack-stacklevel - 1.
          ENDIF.

          mo_debugger->make_step( ).
      ENDCASE.

    ELSE.
      CASE fcode.

        WHEN 'F5' OR 'F6' OR 'F7' OR 'F8' OR 'F6BEG' OR 'F6END'.
          DO.
            mo_debugger->run_script_hist( IMPORTING es_stop = DATA(stop) ).

            IF stop = abap_true.
              READ TABLE  mo_debugger->mt_steps INTO DATA(step) INDEX mo_debugger->m_hist_step.
              set_program( step-include ).
              set_program_line( step-line ).
              mo_debugger->mo_tree_imp->display( ).
              mo_debugger->mo_tree_local->display( ).
              mo_debugger->mo_tree_exp->display( ).
              raise_navigated( ). "history navigation - refresh open table popups
              RETURN.
            ENDIF.
          ENDDO.
      ENDCASE.
    ENDIF.

  ENDMETHOD.

  METHOD on_box_close.

    "After the program has ended the debugger session stays only for this
    "window: closing it ends the session, as SAP would have done at once.
    DATA(lv_main) = boolc( sender = mo_box ).
    super->on_box_close( sender ).
    IF lv_main = abap_true AND mo_debugger IS BOUND AND mo_debugger->mv_ended = abap_true.
      cl_tpda_ctrl_handler=>handle_comm_dbgsess_ended( ).
    ENDIF.

  ENDMETHOD.

ENDCLASS.
