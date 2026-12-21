"! Recording and engine settings of the debugger window, as a popup with
"! one checkbox per switch and the numbers that limit a
"! recording. They used to be six toggle buttons on the main
"! toolbar, which was half of it.
"!
"! A control popup, not a dynpro: the toolbar raises its events as SYSTEM
"! events (appl_event = space) and the script owns no dynpro of its own,
"! so a screen cannot be opened from there at all.
"!
"! Ticking a box writes the switch through immediately - the ALV reports
"! the change in DATA_CHANGED_FINISHED because MC_EVT_MODIFIED is
"! registered - so there is no OK button to forget.
CLASS zcl_smd_settings DEFINITION
  PUBLIC
  INHERITING FROM zcl_smd_popup
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        io_window TYPE REF TO zcl_smd_window .
    "! Shows the numbers of the window again after a plan has set them.
    METHODS refresh_numbers .
    METHODS on_data_changed_finished
      FOR EVENT data_changed_finished OF cl_gui_alv_grid
      IMPORTING
        e_modified .
    METHODS on_box_close
        REDEFINITION .

  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES: BEGIN OF t_set,
             id   TYPE c LENGTH 10,
             name TYPE c LENGTH 40,
             flag TYPE c LENGTH 1,
             val  TYPE c LENGTH 6,
             info TYPE c LENGTH 100,
             styl TYPE lvc_t_styl,
           END OF t_set.

    DATA mo_window TYPE REF TO zcl_smd_window .
    DATA mo_alv TYPE REF TO cl_gui_alv_grid .
    DATA mt_set TYPE STANDARD TABLE OF t_set WITH EMPTY KEY .

    METHODS apply .
ENDCLASS.



CLASS zcl_smd_settings IMPLEMENTATION.


  METHOD constructor.

    super->constructor( ).
    mo_window = io_window.

    mo_box = create( i_name  = 'Smart Debugger settings'
                     i_width = 760
                     i_hight = 325 ).
    IF mo_box IS NOT BOUND.
      RETURN.
    ENDIF.

    "close together with the main debugger window
    APPEND INITIAL LINE TO zcl_smd_appl=>mt_popups ASSIGNING FIELD-SYMBOL(<popup>).
    <popup>-parent = io_window->mo_box.
    <popup>-child  = mo_box.

    CREATE OBJECT mo_splitter
      EXPORTING
        parent  = mo_box
        rows    = 1
        columns = 1
      EXCEPTIONS
        OTHERS  = 1.

    mo_splitter->get_container(
      EXPORTING
        row       = 1
        column    = 1
      RECEIVING
        container = mo_variables_container ).

    SET HANDLER on_box_close FOR mo_box.

    mt_set = VALUE #(
      ( id   = 'VIS'
        name = 'Visualization'
        flag = boolc( io_window->m_visualization IS NOT INITIAL )
        info = 'Follow the execution line by line during long runs' )
      ( id   = 'HIST'
        name = 'Stack history'
        flag = boolc( io_window->m_history IS NOT INITIAL )
        info = 'Record the executed steps - needed to step backwards' )
      ( id   = 'VARHIST'
        name = 'Variables history'
        flag = boolc( io_window->m_varhist IS NOT INITIAL )
        info = 'Record every variable change - needed for the history search' )
      ( id   = 'STOPRFC'
        name = 'Stop before RFC calls'
        flag = boolc( io_window->m_stop_rfc IS NOT INITIAL )
        info = 'Pause before CALL FUNCTION ... DESTINATION during recording. F5 enters, Skip once steps over' )
      ( id   = 'SKIPRFC'
        name = 'Step over RFC calls (F6)'
        flag = boolc( io_window->m_skip_rfc IS NOT INITIAL )
        info = 'Execute CALL FUNCTION ... DESTINATION with F6 even when stepping with F5' )
      ( id   = 'SKIPSUB'
        name = 'Step over SUBMIT (F6)'
        flag = boolc( io_window->m_skip_submit IS NOT INITIAL )
        info = 'Run a submitted report in one go, without recording it. Step into (F5) still enters it' )
      ( id   = 'INCLSTD'
        name = 'Include standard object instances'
        flag = boolc( io_window->m_include_std_objects IS NOT INITIAL )
        info = 'Record attributes of standard SAP object instances' )
      ( id   = 'CODE'
        name = 'Only Z code'
        flag = boolc( io_window->m_zcode IS NOT INITIAL )
        info = 'Off: standard SAP code is recorded as well - far more data' )
      ( id   = 'ENGINE'
        name = 'Beta engine'
        flag = boolc( io_window->m_version IS NOT INITIAL )
        info = 'Slower, more precise: re-reads the variables on every step' )
      ( id   = 'DEBUG'
        name = 'Script breakpoints'
        flag = boolc( io_window->mo_debugger->m_debug IS NOT INITIAL )
        info = 'Stop inside the debugger script itself - for developing it' )
      ( id   = 'STEPS'
        name = 'Stop after steps'
        val  = |{ io_window->mv_stop_steps }|
        info = 'Continue (F8) stops after this many recorded steps, 0 = no limit' )
      ( id   = 'DEPTH'
        name = 'Stack depth'
        val  = COND #( WHEN io_window->mv_stack_depth >= 0 THEN |{ io_window->mv_stack_depth }| )
        info = '0 = record this block only, 1 = and what it calls, ... Deeper calls run as F6. Empty = all' )
      ( id   = 'TABROWS'
        name = 'Table rows'
        val  = COND #( WHEN io_window->mv_table_rows >= 0 THEN |{ io_window->mv_table_rows }| )
        info = 'Table variables with more rows are not read or recorded; their last recorded state stays. 0 = none, empty = all' ) ).

    "a switch has no number and the number has no switch
    LOOP AT mt_set ASSIGNING FIELD-SYMBOL(<set>).
      INSERT VALUE #( fieldname = COND #( WHEN <set>-id = 'STEPS' OR <set>-id = 'DEPTH' OR <set>-id = 'TABROWS' THEN 'FLAG' ELSE 'VAL' )
                      style     = cl_gui_alv_grid=>mc_style_disabled ) INTO TABLE <set>-styl.
    ENDLOOP.

    mo_alv = NEW #( i_parent = mo_variables_container ).

    DATA(lt_fcat) = VALUE lvc_t_fcat(
      ( fieldname = 'ID'   tech = abap_true )
      ( fieldname = 'NAME' coltext = 'Setting' outputlen = 22 )
      ( fieldname = 'FLAG' coltext = 'On' checkbox = abap_true edit = abap_true outputlen = 3 )
      ( fieldname = 'VAL'  coltext = 'Value' edit = abap_true outputlen = 6 )
      ( fieldname = 'INFO' coltext = 'Meaning' outputlen = 60 ) ).

    DATA(ls_layout) = VALUE lvc_s_layo( no_toolbar = abap_true
                                        stylefname = 'STYL'
                                        cwidth_opt = abap_true ).

    mo_alv->register_edit_event( cl_gui_alv_grid=>mc_evt_modified ).
    mo_alv->register_edit_event( cl_gui_alv_grid=>mc_evt_enter ).
    SET HANDLER on_data_changed_finished FOR mo_alv.

    CALL METHOD mo_alv->set_table_for_first_display
      EXPORTING
        is_layout       = ls_layout
      CHANGING
        it_outtab       = mt_set
        it_fieldcatalog = lt_fcat.

    cl_gui_cfw=>flush( ).

  ENDMETHOD.


  METHOD refresh_numbers.

    CHECK mo_alv IS BOUND.
    LOOP AT mt_set ASSIGNING FIELD-SYMBOL(<set>).
      CASE <set>-id.
        WHEN 'STEPS'.
          <set>-val = |{ mo_window->mv_stop_steps }|.
        WHEN 'DEPTH'.
          CLEAR <set>-val.
          IF mo_window->mv_stack_depth >= 0.
            <set>-val = |{ mo_window->mv_stack_depth }|.
          ENDIF.
        WHEN 'TABROWS'.
          CLEAR <set>-val.
          IF mo_window->mv_table_rows >= 0.
            <set>-val = |{ mo_window->mv_table_rows }|.
          ENDIF.
      ENDCASE.
    ENDLOOP.
    mo_alv->refresh_table_display( ).

  ENDMETHOD.


  METHOD on_data_changed_finished.

    "the grid has already written the ticked cells into mt_set
    IF e_modified = abap_true.
      apply( ).
    ENDIF.

  ENDMETHOD.


  METHOD apply.

    DATA lv_on TYPE x LENGTH 1.

    LOOP AT mt_set ASSIGNING FIELD-SYMBOL(<set>).

      IF <set>-flag = abap_true.
        lv_on = '01'.
      ELSE.
        lv_on = '00'.
      ENDIF.

      CASE <set>-id.
        WHEN 'VIS'.
          mo_window->m_visualization = lv_on.
        WHEN 'HIST'.
          mo_window->m_history = lv_on.
        WHEN 'VARHIST'.
          mo_window->m_varhist = lv_on.
        WHEN 'STOPRFC'.
          mo_window->m_stop_rfc = lv_on.
        WHEN 'SKIPRFC'.
          mo_window->m_skip_rfc = lv_on.
        WHEN 'SKIPSUB'.
          mo_window->m_skip_submit = lv_on.
        WHEN 'INCLSTD'.
          mo_window->m_include_std_objects = lv_on.
        WHEN 'CODE'.
          mo_window->m_zcode = lv_on.
        WHEN 'ENGINE'.
          mo_window->m_version = lv_on.
        WHEN 'DEBUG'.
          mo_window->mo_debugger->m_debug = lv_on.
        WHEN 'STEPS'.
          DATA(lv_steps) = condense( CONV string( <set>-val ) ).
          IF lv_steps IS NOT INITIAL AND lv_steps CO '0123456789'.
            mo_window->mv_stop_steps = lv_steps.
          ELSE.
            MESSAGE 'Stop after steps: enter a whole number, 0 = no limit' TYPE 'S' DISPLAY LIKE 'E'.
            <set>-val = |{ mo_window->mv_stop_steps }|.
            mo_alv->refresh_table_display( ).
          ENDIF.
        WHEN 'DEPTH'.
          DATA(lv_depth) = condense( CONV string( <set>-val ) ).
          IF lv_depth IS INITIAL.
            mo_window->mv_stack_depth = -1.
          ELSEIF lv_depth CO '0123456789'.
            mo_window->mv_stack_depth = lv_depth.
          ELSE.
            MESSAGE 'Stack depth: enter a whole number, or leave it empty for all calls' TYPE 'S' DISPLAY LIKE 'E'.
            CLEAR <set>-val.
            IF mo_window->mv_stack_depth >= 0.
              <set>-val = |{ mo_window->mv_stack_depth }|.
            ENDIF.
            mo_alv->refresh_table_display( ).
          ENDIF.
        WHEN 'TABROWS'.
          DATA(lv_rows) = condense( CONV string( <set>-val ) ).
          IF lv_rows IS INITIAL.
            mo_window->mv_table_rows = -1.
          ELSEIF lv_rows CO '0123456789'.
            mo_window->mv_table_rows = lv_rows.
          ELSE.
            MESSAGE 'Table rows: enter a whole number, 0 for no tables, or leave it empty for all' TYPE 'S' DISPLAY LIKE 'E'.
            CLEAR <set>-val.
            IF mo_window->mv_table_rows >= 0.
              <set>-val = |{ mo_window->mv_table_rows }|.
            ENDIF.
            mo_alv->refresh_table_display( ).
          ENDIF.
      ENDCASE.

    ENDLOOP.

    mo_window->update_history_slider( ).

  ENDMETHOD.


  METHOD on_box_close.

    "drop the window's reference, otherwise the button cannot reopen it
    IF mo_window IS BOUND.
      CLEAR mo_window->mo_settings.
    ENDIF.
    super->on_box_close( sender ).

  ENDMETHOD.
ENDCLASS.
