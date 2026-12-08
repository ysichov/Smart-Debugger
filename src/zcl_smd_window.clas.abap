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
    TYPES tt_html TYPE STANDARD TABLE OF w3html
          WITH NON-UNIQUE DEFAULT KEY.

    DATA: m_version              TYPE x, " 0 - alpha, 01 - beta
          m_history              TYPE x,
          m_visualization        TYPE x,
          m_varhist              TYPE x,
          mv_hide_variables      TYPE abap_bool,
          mv_hide_stack          TYPE abap_bool,
          m_include_std_objects  TYPE x,
          m_zcode                TYPE x,
          m_direction            TYPE x,
          m_prg                  TYPE tpda_scr_prg_info,
          m_debug_button         LIKE sy-ucomm,
          m_show_step            TYPE xfeld,
          mt_bpoints             TYPE tt_bpoints,
          mo_debugger            TYPE REF TO zcl_smd_debugger_base,
          mo_splitter_code       TYPE REF TO cl_gui_splitter_container,
          mo_splitter_var        TYPE REF TO cl_gui_splitter_container,
          mo_splitter_steps      TYPE REF TO cl_gui_splitter_container,
          mo_toolbar_container   TYPE REF TO cl_gui_container,
          mo_importing_container TYPE REF TO cl_gui_container,
          mo_locals_container    TYPE REF TO cl_gui_container,
          mo_slider_container    TYPE REF TO cl_gui_container,
          mo_history_slider      TYPE REF TO cl_gui_html_viewer,
          mv_slider_visible      TYPE xfeld,
          mo_exporting_container TYPE REF TO cl_gui_container,
          mo_code_container      TYPE REF TO cl_gui_container,
          mo_ai_container        TYPE REF TO cl_gui_container,
          mo_ai_prompt_container TYPE REF TO cl_gui_container,
          mo_ai_result_container TYPE REF TO cl_gui_container,
          mo_imp_exp_container   TYPE REF TO cl_gui_container,
          mo_editor_container    TYPE REF TO cl_gui_container,
          mo_steps_container     TYPE REF TO cl_gui_container,
          mo_stack_container     TYPE REF TO cl_gui_container,
          mo_hist_container      TYPE REF TO cl_gui_container,
          mo_ai_splitter         TYPE REF TO cl_gui_splitter_container,
          mo_ai_prompt           TYPE REF TO cl_gui_textedit,
          mo_ai_result           TYPE REF TO cl_gui_html_viewer,
          mo_ai_agent            TYPE REF TO zcl_smd_ai_agent,
          mo_ai_log_viewer       TYPE REF TO zcl_smd_html_viewer,
          mo_hist_search         TYPE REF TO zcl_smd_hist_search,
          mo_flow_view           TYPE REF TO zcl_smd_flow_view,
          mo_search_container    TYPE REF TO cl_gui_container,
          mo_hits_container      TYPE REF TO cl_gui_container,
          mo_settings            TYPE REF TO zcl_smd_settings,
          m_search_open          TYPE xfeld,
          m_flow_open            TYPE xfeld,
          mt_ai_pending_actions  TYPE zif_smd_ai_agent_types=>tt_action,
          mo_code_viewer         TYPE REF TO cl_gui_abapedit,
          mt_stack               TYPE TABLE OF zcl_smd_appl=>t_stack,
          mo_toolbar             TYPE REF TO cl_gui_toolbar,
          mo_salv_stack          TYPE REF TO cl_salv_table,
          mo_salv_steps          TYPE REF TO cl_salv_table,
          mo_salv_hist           TYPE REF TO cl_salv_table,
          mt_breaks              TYPE tpda_bp_persistent_it,
          mt_watch               TYPE tt_watch,
          mt_coverage            TYPE tt_watch,
          mv_ai_provider         TYPE string,
          mv_ai_model            TYPE text255,
          mv_ai_apikey           TYPE string,
          m_ai_open              TYPE xfeld,
          m_hist_depth           TYPE i,
          m_start_stack          TYPE i,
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
      create_ai_panel,
      run_ai_agent,
      set_ai_text IMPORTING io_text TYPE REF TO cl_gui_textedit i_text TYPE string,
      set_ai_result IMPORTING i_text TYPE string,
      show_ai_log,
      "! Writes the whole recorded context - position, source, steps,
      "! variables and the change history - to a file on the frontend, so
      "! that it can be read outside the debugger or handed to a model
      "! other than the one behind the AI panel. Nothing is cut short.
      export_context,
      "! The same context on the clipboard instead of in a file.
      copy_context,
      "! The exported context as lines - shared by the file and the
      "! clipboard variant. Empty when no debugger session is bound.
      context_text RETURNING VALUE(rt_text) TYPE string_table,
      create_code_viewer,
      show_stack.

  PRIVATE SECTION.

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
    DATA: BEGIN OF ls_ai_config,
            provider TYPE string,
            model    TYPE text255,
            apikey   TYPE string,
            tools_path TYPE string,
            max_tokens TYPE i,
            thinking_budget TYPE i,
          END OF ls_ai_config.
    DATA lv_ai_config_id TYPE indx-srtfd.
    lv_ai_config_id = |ZSMDBG{ sy-uname }|.
    IMPORT ai_config = ls_ai_config FROM DATABASE indx(st) ID lv_ai_config_id.
    mv_ai_provider = ls_ai_config-provider.
    mv_ai_model    = ls_ai_config-model.
    mv_ai_apikey   = ls_ai_config-apikey.
    m_history = m_zcode = m_varhist = '01'.
    m_hist_depth = 9.

    mo_box = create( i_name = 'SDDE Simple Debugger Data Explorer beta v. 0.9' i_width = 1400 i_hight = 400 ).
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

    "column 1 AI panel, column 2 the search hits, both collapsed until
    "their button is pressed; column 3 the source, column 4 the variables
    CREATE OBJECT mo_splitter_code
      EXPORTING
        parent  = mo_code_container
        rows    = 1
        columns = 4
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_ai_container ).

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 2
      RECEIVING
        container = mo_hits_container ).

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 3
      RECEIVING
        container = mo_editor_container ).

    mo_splitter_code->get_container(
      EXPORTING
        row       = 1
        column    = 4
      RECEIVING
        container = mo_variables_container ).

    mo_splitter_code->set_column_width( EXPORTING id = 1 width = '0' ).
    mo_splitter_code->set_column_width( EXPORTING id = 2 width = '0' ).
    mo_splitter_code->set_column_width( EXPORTING id = 3 width = c_code_width ).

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
      && |<div style="overflow:hidden;text-overflow:ellipsis">{ lv_location }</div>|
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
    mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_hits_width ).
    IF mv_hide_variables IS INITIAL.
      mo_splitter_code->set_column_width( EXPORTING id = 3 width = c_code_narrow ).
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

    mo_splitter_code->set_column_width( EXPORTING id = 2 width = 0 ).
    IF mv_hide_variables IS INITIAL.
      mo_splitter_code->set_column_width( EXPORTING id = 3 width = c_code_width ).
    ENDIF.

  ENDMETHOD.


  METHOD open_search.

    CHECK m_search_open IS INITIAL.

    "criteria strip on top, hit list left of the source
    mo_splitter->set_row_height( id = 2 height = c_search_height ).
    mo_splitter->set_row_height( id = 3 height = c_code_small ).
    mo_splitter_code->set_column_width( EXPORTING id = 2 width = c_hits_width ).
    mo_splitter_code->set_column_width( EXPORTING id = 3 width = c_code_narrow ).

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

    "the switches - visualization, both histories, Z/standard, engine and
    "the script breakpoints - live in the settings popup, not here
    button  = VALUE #(
     ( function = 'SETTINGS' icon = CONV #( icon_tools ) quickinfo = 'Recording and engine settings' text = 'Settings' )
     ( function = 'AI' icon = CONV #( icon_wizard ) quickinfo = 'AI debugger agent' text = 'AI' )
     ( function = 'AI_LOG' icon = CONV #( icon_list ) quickinfo = 'AI call/action log' text = 'AI Log' )
     ( function = 'EXPCTX' icon = CONV #( icon_export ) quickinfo = 'Export the whole debug context - source, steps, variables, change history - to a file' text = 'Export' )
     ( function = 'CPYCTX' icon = CONV #( icon_system_copy ) quickinfo = 'Put the same debug context on the clipboard instead of writing a file' text = 'To buffer' )
     ( butn_type = 3  )
     ( function = 'F5' icon = CONV #( icon_debugger_step_into ) quickinfo = 'Step into' text = 'Step into' )
     ( function = 'F6' icon = CONV #( icon_debugger_step_over ) quickinfo = 'Step over' text = 'Step over' )
     ( function = 'F7' icon = CONV #( icon_debugger_step_out ) quickinfo = 'Step out' text = 'Step out' )
     ( function = 'F8' icon = CONV #( icon_debugger_continue ) quickinfo = 'to the next Breakpoint' text = 'Continue' )
     ( function = 'DIRECTION' icon = CONV #( icon_column_right ) quickinfo = 'Forward' text = 'Forward' )
     ( butn_type = 3  )
     ( function = 'DEPTH' icon = CONV #( icon_next_hierarchy_level ) quickinfo = 'History depth level' text = |Depth { m_hist_depth }| )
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
    IF mv_ai_provider IS INITIAL
       OR mv_ai_model IS INITIAL
       OR mv_ai_apikey IS INITIAL.
      DELETE button WHERE function = 'AI'.
    ENDIF.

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
      mo_code_viewer->set_text( table = source-source->lines ).
    ENDIF.

  ENDMETHOD.

  METHOD set_program_line.

    TYPES: lntab TYPE STANDARD TABLE OF i.
    DATA lines TYPE lntab.

    CLEAR mt_bpoints.

    mo_code_viewer->remove_all_marker( 2 ).
    mo_code_viewer->remove_all_marker( 4 ).

*    "session breakpoints
    CALL METHOD cl_abap_debugger=>read_breakpoints
      EXPORTING
        main_program         = mo_debugger->mo_window->m_prg-include
      IMPORTING
        breakpoints_complete = DATA(points)
      EXCEPTIONS
        c_call_error         = 1
        generate             = 2
        wrong_parameters     = 3
        OTHERS               = 4.

    "session breakpoints - marker 2 is set ONCE at the end, together with
    "watch/coverage lines; setting it twice would erase the first set
    LOOP AT points INTO DATA(point). "WHERE inclnamesrc = m_prg-include.
      APPEND INITIAL LINE TO lines ASSIGNING FIELD-SYMBOL(<line>).
      <line> = point-line.

      APPEND INITIAL LINE TO mt_bpoints ASSIGNING FIELD-SYMBOL(<point>).
      MOVE-CORRESPONDING point TO <point>.
      <point>-type = 'S'.
    ENDLOOP.

*    "exernal breakpoints
    CALL METHOD cl_abap_debugger=>read_breakpoints
      EXPORTING
        main_program         = mo_debugger->mo_window->m_prg-include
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
    <line> = i_line.
    mo_code_viewer->set_marker( EXPORTING marker_number = 7 marker_lines = arrow_lines ).

    DATA ext_lines TYPE lntab.
    LOOP AT points INTO point. "WHERE inclnamesrc = m_prg-include.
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

    mo_code_viewer->clear_line_markers( 'S' ).
    mo_code_viewer->draw( ).

  ENDMETHOD.

  METHOD create_ai_panel.

    CHECK mo_ai_splitter IS INITIAL.

    CREATE OBJECT mo_ai_splitter
      EXPORTING
        parent  = mo_ai_container
        rows    = 2
        columns = 1
      EXCEPTIONS
        OTHERS  = 1.

    mo_ai_splitter->set_row_height( id = 1 height = '35' ).

    mo_ai_splitter->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_ai_prompt_container ).

    mo_ai_splitter->get_container(
      EXPORTING
        row       = 2
        column    = 1
      RECEIVING
        container = mo_ai_result_container ).

    CREATE OBJECT mo_ai_prompt
      EXPORTING
        parent = mo_ai_prompt_container
      EXCEPTIONS
        OTHERS = 1.

    CREATE OBJECT mo_ai_result
      EXPORTING
        parent = mo_ai_result_container
      EXCEPTIONS
        OTHERS = 1.

    set_ai_text(
      io_text = mo_ai_prompt
      i_text  = |Find the most likely cause of the bug. Use the current step, stack, variables, and change history.| ).

    set_ai_result( |AI agent ready. Press AI again to analyze the current debugger state.| ).

    cl_gui_cfw=>flush( ).

  ENDMETHOD.

  METHOD run_ai_agent.
    CONSTANTS c_llm_stop_interval TYPE i VALUE 5.

    DATA: lv_prompt        TYPE string,
          lv_result        TYPE string,
          lv_step_command  TYPE string,
          lv_batch_summary    TYPE string,
          lv_llm_calls        TYPE i,
          lv_stop_after_chain TYPE abap_bool.

    IF mo_ai_prompt IS BOUND.
      mo_ai_prompt->get_textstream( IMPORTING text = lv_prompt ).
    ENDIF.

    IF lv_prompt IS INITIAL.
      lv_prompt = 'Find the most likely bug from the current debugger state.'.
    ENDIF.

    IF mo_ai_agent IS INITIAL.
      mo_ai_agent = zcl_smd_ai_agent=>create( io_debugger = mo_debugger ).
    ENDIF.

    WHILE abap_true = abap_true.

      IF mt_ai_pending_actions IS INITIAL.
        set_ai_result( |AI is analyzing current debug state...| ).
        cl_gui_cfw=>flush( ).

        ADD 1 TO lv_llm_calls.
        mo_ai_agent->run(
          EXPORTING
            i_task     = lv_prompt
          IMPORTING
            et_actions = mt_ai_pending_actions
            ev_text    = lv_result ).

        set_ai_result( lv_result ).
        cl_gui_cfw=>flush( ).

        IF mt_ai_pending_actions IS INITIAL.
          RETURN.
        ENDIF.

        lv_stop_after_chain = xsdbool( lv_llm_calls MOD c_llm_stop_interval = 0 ).
      ENDIF.

      IF lines( mt_ai_pending_actions ) = 1
      AND mt_ai_pending_actions[ 1 ]-tool = 'set_source_window'.
        mo_ai_agent->reset_last_tool_result( ).
        mo_ai_agent->execute_action( mt_ai_pending_actions[ 1 ] ).
        CLEAR mt_ai_pending_actions.
        CONTINUE.
      ENDIF.

      mo_ai_agent->reset_last_tool_result( ).
      CLEAR lv_step_command.

      LOOP AT mt_ai_pending_actions INTO DATA(ls_break_action) WHERE tool = 'set_breakpoint'.
        mo_ai_agent->execute_action( ls_break_action ).
      ENDLOOP.

      READ TABLE mt_ai_pending_actions INTO DATA(ls_step_action) WITH KEY tool = 'step_debugger'.
      IF sy-subrc = 0.
        mo_ai_agent->execute_action( ls_step_action ).
        lv_step_command = ls_step_action-command.
        IF lv_step_command IS NOT INITIAL.
          CLEAR m_direction.
          mo_debugger->m_hist_step = mo_debugger->m_step.
          hnd_toolbar( fcode = CONV ui_func( lv_step_command ) ).
        ENDIF.
      ENDIF.

      LOOP AT mt_ai_pending_actions INTO DATA(ls_other_action)
        WHERE tool <> 'set_breakpoint' AND tool <> 'step_debugger'.
        mo_ai_agent->execute_action( ls_other_action ).
      ENDLOOP.

      lv_batch_summary = mo_ai_agent->get_last_tool_result( ).
      IF lv_step_command IS NOT INITIAL.
        lv_batch_summary = lv_batch_summary &&
          cl_abap_char_utilities=>newline &&
          |Current position after { lv_step_command }: { m_prg-include }:{ m_prg-line }|.
      ENDIF.

      CLEAR mt_ai_pending_actions.

      IF mo_ai_agent->has_confirmed_findings( ) = abap_true.
        set_ai_result( lv_result &&
          cl_abap_char_utilities=>newline &&
          cl_abap_char_utilities=>newline &&
          |Findings confirmed. AI run stopped.| ).
        cl_gui_cfw=>flush( ).
        RETURN.
      ENDIF.

      IF mo_ai_agent->is_at_guard_breakpoint( ) = abap_true.
        set_ai_result( lv_batch_summary &&
          cl_abap_char_utilities=>newline &&
          cl_abap_char_utilities=>newline &&
          |Guard breakpoint reached. AI run stopped.| ).
        cl_gui_cfw=>flush( ).
        RETURN.
      ENDIF.

      IF lv_stop_after_chain = abap_true.
        set_ai_result( lv_batch_summary &&
          cl_abap_char_utilities=>newline &&
          cl_abap_char_utilities=>newline &&
          |Stopped after { lv_llm_calls } LLM calls. Chain executed.| ).
        cl_gui_cfw=>flush( ).
        RETURN.
      ENDIF.

      set_ai_result( lv_batch_summary &&
        cl_abap_char_utilities=>newline &&
        cl_abap_char_utilities=>newline &&
        |Chain executed. Asking AI for the next step...| ).
      cl_gui_cfw=>flush( ).

    ENDWHILE.

*   Temporary stop after each LLM/action cycle. Uncomment this block later
*   to restore automatic LLM continuation.
*   CONSTANTS c_max_auto_iterations TYPE i VALUE 25.
*   DATA lv_iteration TYPE i.
*
*   WHILE mt_ai_pending_actions IS NOT INITIAL AND lv_iteration < c_max_auto_iterations.
*     ADD 1 TO lv_iteration.
*
*     mo_ai_agent->reset_last_tool_result( ).
*     CLEAR lv_step_command.
*
*     LOOP AT mt_ai_pending_actions INTO DATA(ls_break_action_auto) WHERE tool = 'set_breakpoint'.
*       mo_ai_agent->execute_action( ls_break_action_auto ).
*     ENDLOOP.
*
*     READ TABLE mt_ai_pending_actions INTO DATA(ls_step_action_auto) WITH KEY tool = 'step_debugger'.
*     IF sy-subrc = 0.
*       mo_ai_agent->execute_action( ls_step_action_auto ).
*       lv_step_command = ls_step_action_auto-command.
*       IF lv_step_command IS NOT INITIAL.
*         CLEAR m_direction.
*         mo_debugger->m_hist_step = mo_debugger->m_step.
*         hnd_toolbar( fcode = CONV ui_func( lv_step_command ) ).
*       ENDIF.
*     ENDIF.
*
*     LOOP AT mt_ai_pending_actions INTO DATA(ls_other_action_auto)
*       WHERE tool <> 'set_breakpoint' AND tool <> 'step_debugger'.
*       mo_ai_agent->execute_action( ls_other_action_auto ).
*     ENDLOOP.
*
*     lv_batch_summary = mo_ai_agent->get_last_tool_result( ).
*     IF lv_step_command IS NOT INITIAL.
*       lv_batch_summary = lv_batch_summary &&
*         cl_abap_char_utilities=>newline &&
*         |Current position after { lv_step_command }: { m_prg-include }:{ m_prg-line }|.
*     ENDIF.
*
*     CLEAR mt_ai_pending_actions.
*
*     set_ai_result( lv_batch_summary &&
*       cl_abap_char_utilities=>newline &&
*       cl_abap_char_utilities=>newline &&
*       |Chain executed ({ lv_iteration }/{ c_max_auto_iterations }). Asking AI for the next step...| ).
*     cl_gui_cfw=>flush( ).
*
*     mo_ai_agent->run(
*       EXPORTING
*         i_task     = lv_prompt
*       IMPORTING
*         et_actions = mt_ai_pending_actions
*         ev_text    = lv_result ).
*
*     set_ai_result( lv_batch_summary &&
*       cl_abap_char_utilities=>newline &&
*       cl_abap_char_utilities=>newline &&
*       lv_result ).
*     cl_gui_cfw=>flush( ).
*   ENDWHILE.
  ENDMETHOD.

  METHOD show_ai_log.

    DATA lv_log TYPE string.
    IF mo_ai_agent IS INITIAL.
      lv_log = `# AI Log` && cl_abap_char_utilities=>newline && cl_abap_char_utilities=>newline && `AI log is empty.`.
    ELSE.
      lv_log = mo_ai_agent->get_action_log_text( ).
      IF lv_log IS INITIAL.
        lv_log = `# AI Log` && cl_abap_char_utilities=>newline && cl_abap_char_utilities=>newline && `AI log is empty.`.
      ENDIF.
    ENDIF.

    mo_ai_log_viewer = NEW zcl_smd_html_viewer(
      i_markdown = lv_log
      i_title    = 'AI Log' ).

  ENDMETHOD.

  METHOD context_text.

    CHECK mo_debugger IS BOUND.

    DATA lt_text TYPE string_table.

    APPEND `# Smart Debugger context` TO lt_text.
    APPEND |Exported { sy-datum DATE = ISO } { sy-uzeit TIME = ISO } | &&
           |by { sy-uname } from { sy-sysid }/{ sy-mandt }| TO lt_text.

    "the file is read by an AI that has no debugger behind it: no tools, no
    "next turn, nothing to step. Of the agent's system prompt only the
    "evidence rules apply here, so only those are written
    APPEND `` TO lt_text.
    APPEND `## How to read this file` TO lt_text.
    APPEND `This is the complete recording of one ABAP debugger run: the` &&
           ` source with real line numbers, then the trace - every step with` &&
           ` the values recorded at it - then the state at the stop it ended on.` TO lt_text.
    APPEND `Analyse the trace first. It is runtime evidence; the source is not.` &&
           ` Compare the code with the ordered value transitions under the steps` &&
           ` and look for the first wrong value or broken invariant.` TO lt_text.
    APPEND `A value you work out yourself by re-reading the ABAP is` &&
           ` source-reading, not evidence. Name the step, the variable and the` &&
           ` value from the trace that prove what you claim, or say plainly that` &&
           ` the recording does not prove it.` TO lt_text.
    APPEND `The trace records deltas: a value is listed when the variable` &&
           ` enters scope and after that only at the steps where it changed.` &&
           ` A step that does not list a variable did not change it - carry` &&
           ` the last listed value forward within the same scope.` TO lt_text.
    APPEND `An empty value is written as '' and is evidence like any other.` &&
           ` A structure or a reference is not listed on its own, only the` &&
           ` fields under it. Of SYST only the fields that decide a branch or` &&
           ` carry a message are kept; the rest of it is not recorded here.` TO lt_text.
    APPEND `Answer with the diagnosis, that evidence, and the fix you suggest.` TO lt_text.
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

  METHOD set_ai_result.

    DATA(lv_html) = zcl_smd_markdown_html=>to_html( i_text ).
    DATA lt_html TYPE tt_html.
    DATA ls_html TYPE w3html.
    DATA lv_offset TYPE i.
    DATA lv_url TYPE c LENGTH 255.

    CHECK mo_ai_result IS BOUND.

    WHILE lv_offset < strlen( lv_html ).
      CLEAR ls_html.
      ls_html-line = substring(
        val = lv_html
        off = lv_offset
        len = nmin( val1 = 255 val2 = strlen( lv_html ) - lv_offset ) ).
      APPEND ls_html TO lt_html.
      lv_offset = lv_offset + 255.
    ENDWHILE.

    mo_ai_result->load_data(
      EXPORTING
        type         = 'text'
        subtype      = 'html'
      IMPORTING
        assigned_url = lv_url
      CHANGING
        data_table   = lt_html
      EXCEPTIONS
        OTHERS       = 1 ).

    mo_ai_result->show_url(
      EXPORTING
        url = lv_url
      EXCEPTIONS
        OTHERS = 1 ).

  ENDMETHOD.

  METHOD set_ai_text.

    DATA lt_text TYPE STANDARD TABLE OF char255.
    DATA lv_text TYPE string.

    CHECK io_text IS BOUND.

    lv_text = i_text.
    WHILE strlen( lv_text ) > 255.
      APPEND lv_text+0(255) TO lt_text.
      SHIFT lv_text LEFT BY 255 PLACES.
    ENDWHILE.
    APPEND lv_text TO lt_text.

    io_text->set_text_as_r3table( lt_text ).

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

    DATA: type    TYPE char1.

    IF cntrl_pressed_set IS INITIAL.
      type = 'S'.
    ELSE.
      type = 'E'.
    ENDIF.

    LOOP AT mt_bpoints ASSIGNING FIELD-SYMBOL(<point>) WHERE line = line.
      type = <point>-type.

      CALL FUNCTION 'RS_DELETE_BREAKPOINT'
        EXPORTING
          index        = line
          mainprog     = m_prg-program
          program      = m_prg-include
          bp_type      = type
        EXCEPTIONS
          not_executed = 1
          OTHERS       = 2.

      IF sy-subrc = 0.
        <point>-del = abap_true.
      ENDIF.
    ENDLOOP.

    IF sy-subrc <> 0. "create
      CALL FUNCTION 'RS_SET_BREAKPOINT'
        EXPORTING
          index        = line
          program      = m_prg-include
          mainprogram  = m_prg-program
          bp_type      = type
        EXCEPTIONS
          not_executed = 1
          OTHERS       = 2.

    ENDIF.
    DELETE mt_bpoints WHERE del IS NOT INITIAL.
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
        mv_hide_variables = xsdbool( mv_hide_variables IS INITIAL ).

        "what stands left of the source: the AI pane in the first column,
        "the hit list or the flow trees in the second
        DATA(lv_ai_width) = COND i( WHEN m_ai_open IS NOT INITIAL THEN 28 ).
        DATA(lv_left_width) = COND i( WHEN m_search_open IS NOT INITIAL
                                        OR m_flow_open IS NOT INITIAL
                                      THEN c_hits_width ).

        DATA lv_code_width TYPE i.
        IF mv_hide_variables = abap_true.
          lv_code_width = 100 - lv_ai_width - lv_left_width.
        ELSEIF m_search_open IS NOT INITIAL.
          lv_code_width = c_code_narrow.
        ELSEIF m_ai_open IS NOT INITIAL.
          lv_code_width = 45.
        ELSE.
          lv_code_width = c_code_width.
        ENDIF.
        mo_splitter_code->set_column_width( id = 3 width = lv_code_width ).

        IF mv_hide_variables IS INITIAL.
          "while they were hidden their column was squeezed to nothing,
          "and giving the source its width back does not give them theirs
          "- the splitter leaves every other column as it stands. So the
          "column is set to what is left over, and never to less than a
          "strip wide enough to take hold of
          DATA(lv_vars_width) = 100 - lv_ai_width - lv_left_width - lv_code_width.
          IF lv_vars_width < c_vars_min.
            lv_vars_width = c_vars_min.
          ENDIF.
          mo_splitter_code->set_column_width( id = 4 width = lv_vars_width ).
        ENDIF.

        CLEAR m_debug_button.
        RETURN.

      WHEN 'VSTACK'.
        mv_hide_stack = xsdbool( mv_hide_stack IS INITIAL ).
        IF mv_hide_stack = abap_true.
          mo_splitter->set_row_height( id = 3 height = 100 ).
        ELSE.
          mo_splitter->set_row_height( id = 3 height = c_code_height ).
        ENDIF.
        CLEAR m_debug_button.
        RETURN.

      WHEN 'LOADVARS'.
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

*      WHEN 'AI'.
*
*        READ TABLE mo_debugger->mo_window->mt_source INDEX 1 INTO DATA(source).
*        NEW lcl_ai( io_source = source-source io_parent =  mo_debugger->mo_window->mo_box ).

      WHEN 'AI'.
        IF m_ai_open IS INITIAL.
          create_ai_panel( ).
          m_ai_open = abap_true.
          mo_splitter_code->set_column_width( EXPORTING id = 1 width = '28' ).
          mo_splitter_code->set_column_width( EXPORTING id = 3 width = '45' ).
          mo_toolbar->set_button_info( EXPORTING fcode = 'AI' text = 'AI Run' quickinfo = 'Run AI debugger agent' ).
        ELSE.
          run_ai_agent( ).
        ENDIF.
        RETURN.

      WHEN 'AI_LOG'.
        show_ai_log( ).
        RETURN.

      WHEN 'EXPCTX'.
        export_context( ).
        RETURN.

      WHEN 'CPYCTX'.
        copy_context( ).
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

      WHEN 'DEPTH'.
        IF m_hist_depth < 9.
          ADD 1 TO m_hist_depth.
        ELSE.
          CLEAR m_hist_depth.
        ENDIF.
        mo_toolbar->set_button_info( EXPORTING fcode = 'DEPTH' text = |Depth { m_hist_depth }| ).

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
            mo_splitter_code->set_column_width( EXPORTING id = 2 width = 0 ).
            mo_splitter_code->set_column_width( EXPORTING id = 3 width = c_code_width ).
          ENDIF.
          CLEAR m_search_open.
        ENDIF.
        RETURN.

    ENDCASE.

    IF m_direction IS INITIAL AND mo_debugger->m_hist_step = mo_debugger->m_step.
      IF fcode = 'F8'.
        m_start_stack = stack-stacklevel.

      ENDIF.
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

ENDCLASS.
