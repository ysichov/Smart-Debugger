"! Variables-history search: a criteria strip under the toolbar (row 2 of
"! the main splitter) and the hit list as a narrow grid left of the source
"! (column 2 of the code splitter). Both are collapsed until the Search
"! button of the debugger toolbar is pressed.
"!
"! Controls, not dynpros, on purpose: the toolbar of the debugger window
"! raises its events as SYSTEM events (appl_event = space) and the script
"! owns no dynpro of its own, so POPUP_GET_VALUES and friends cannot be
"! opened from there - the call does nothing at all. For the same reason
"! nothing is reported with MESSAGE, a status message would never be
"! displayed: the grid title of the strip carries the result instead.
"!
"! Picking a hit - by double-click in the list or with the arrows - goes
"! through ZCL_SMD_DEBUGGER_BASE=>GOTO_HIST_STEP, so the source view and
"! all three variable trees show the state of that step, not only the
"! value that was found.
CLASS zcl_smd_hist_search DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        io_debugger       TYPE REF TO zcl_smd_debugger_base
        io_container      TYPE REF TO cl_gui_container
        io_hits_container TYPE REF TO cl_gui_container .
    METHODS handle_toolbar
      FOR EVENT toolbar OF cl_gui_alv_grid
      IMPORTING
        e_object .
    METHODS handle_user_command
      FOR EVENT user_command OF cl_gui_alv_grid
      IMPORTING
        e_ucomm .
    METHODS handle_hit_click
      FOR EVENT double_click OF cl_gui_alv_grid
      IMPORTING
        e_row .
    "the Condition cell is a button: it opens the same operator dialog the
    "select-options use
    METHODS handle_button_click
      FOR EVENT button_click OF cl_gui_alv_grid
      IMPORTING
        es_col_id
        es_row_no .
    "double-click in a variable tree feeds the criteria from there
    METHODS set_variable
      IMPORTING
        i_name TYPE string .
    "the armed search stopped the live run - take over its hits
    METHODS refresh_live_hits .

  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES: BEGIN OF t_crit,
             sign     TYPE c LENGTH 1,  "I include / E exclude
             variable TYPE c LENGTH 60,
             field    TYPE c LENGTH 60,
             op       TYPE c LENGTH 10,
             value    TYPE c LENGTH 60,
             high     TYPE c LENGTH 60, "upper bound of BT / NB
           END OF t_crit.

    "search criteria are kept for the whole debug session; several rows =
    "several variables watched at once
    CLASS-DATA st_crit TYPE STANDARD TABLE OF t_crit WITH EMPTY KEY .

    DATA mo_debugger TYPE REF TO zcl_smd_debugger_base .
    DATA mo_alv TYPE REF TO cl_gui_alv_grid .
    DATA mo_hits_alv TYPE REF TO cl_gui_alv_grid .
    DATA mt_crit TYPE STANDARD TABLE OF t_crit WITH EMPTY KEY .
    DATA ms_layout TYPE lvc_s_layo .
    DATA mt_hits TYPE zcl_smd_debugger_base=>tt_hist_hits .
    DATA m_hits_title TYPE string .

    "what the narrow hit list shows - the raw hit has the variable and the
    "leaf path in separate fields, which says nothing on its own
    TYPES: BEGIN OF t_hit_disp,
             step  TYPE i,
             what  TYPE c LENGTH 60,
             value TYPE c LENGTH 60,
             object TYPE c LENGTH 60,
             line TYPE i,
           END OF t_hit_disp.
    DATA mt_hits_disp TYPE STANDARD TABLE OF t_hit_disp WITH EMPTY KEY .
    "position in mt_hits the window currently stands on
    DATA m_hit TYPE i .

    METHODS do_search .
    METHODS clear_criteria .
    METHODS show_steps .
    METHODS show_history .
    METHODS show_hit
      IMPORTING
        i_index TYPE i .
    "LT_ITEMS + [1]-POSNR -> LT_ITEMS[1]-POSNR, LS_HEAD + STATUS -> LS_HEAD-STATUS
    METHODS hit_text
      IMPORTING
        is_hit         TYPE zcl_smd_debugger_base=>t_hist_hit
      RETURNING
        VALUE(r_text)  TYPE string .
    METHODS set_status
      IMPORTING
        i_text TYPE lvc_title .
ENDCLASS.



CLASS zcl_smd_hist_search IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = io_debugger.

    "---------------------------------------------------------------- criteria
    mo_alv = NEW #( i_parent = io_container ).

    mt_crit = st_crit.
    IF mt_crit IS INITIAL.
      APPEND VALUE #( op = 'CHG' ) TO mt_crit.
    ENDIF.

    DATA(lt_fcat) = VALUE lvc_t_fcat(
      ( fieldname = 'SIGN'     coltext = 'I/E' outputlen = 3 )
      ( fieldname = 'VARIABLE' coltext = 'Variable (* + allowed)' edit = abap_true
        lowercase = abap_true outputlen = 26 )
      ( fieldname = 'FIELD'    coltext = 'Field / row: NETWR, [5], [5]-NETWR' edit = abap_true
        lowercase = abap_true outputlen = 26 )
      ( fieldname = 'OP'       coltext = 'Condition' outputlen = 10
        style = cl_gui_alv_grid=>mc_style_button )
      ( fieldname = 'VALUE'    coltext = 'Value' edit = abap_true
        lowercase = abap_true outputlen = 22 )
      ( fieldname = 'HIGH'     coltext = 'To value (BT/NB)' edit = abap_true
        lowercase = abap_true outputlen = 22 ) ).

    SET HANDLER handle_toolbar
                handle_user_command
                handle_button_click FOR mo_alv.

    CALL METHOD mo_alv->set_table_for_first_display
      EXPORTING
        is_layout       = ms_layout
      CHANGING
        it_outtab       = mt_crit
        it_fieldcatalog = lt_fcat.

    mo_alv->set_toolbar_interactive( ).

    "-------------------------------------------------------------- hit list
    mo_hits_alv = NEW #( i_parent = io_hits_container ).

    DATA(lt_hits_fcat) = VALUE lvc_t_fcat(
      ( fieldname = 'STEP'  coltext = 'Step'  outputlen = 6 )
      ( fieldname = 'WHAT'  coltext = 'Field' outputlen = 26 )
      ( fieldname = 'VALUE' coltext = 'Value' outputlen = 20 )
      ( fieldname = 'OBJECT' coltext = 'Object' outputlen = 35 )
      ( fieldname = 'LINE' coltext = 'Line' outputlen = 6 ) ).

    "narrow column - the standard ALV toolbar would only be in the way,
    "the full hit table with all columns is one button away
    DATA(ls_hits_layout) = VALUE lvc_s_layo( no_toolbar = abap_true
                                             cwidth_opt = abap_true
                                             smalltitle = abap_true
                                             grid_title = 'Hits' ).

    SET HANDLER handle_hit_click FOR mo_hits_alv.

    CALL METHOD mo_hits_alv->set_table_for_first_display
      EXPORTING
        is_layout       = ls_hits_layout
      CHANGING
        it_outtab       = mt_hits_disp
        it_fieldcatalog = lt_hits_fcat.

    cl_gui_cfw=>flush( ).

  ENDMETHOD.


  METHOD handle_toolbar.

    e_object->mt_toolbar[] = VALUE #(
     ( function  = 'DO_SEARCH' butn_type = 0 icon = icon_search text = 'Search'
       quickinfo = 'Search the variables history' )
     ( butn_type = 3 )
     ( function  = 'PREV_HIT' butn_type = 0 icon = icon_arrow_left
       quickinfo = 'Previous hit' )
     ( function  = 'NEXT_HIT' butn_type = 0 icon = icon_arrow_right
       quickinfo = 'Next hit' )
     ( butn_type = 3 )
     ( function  = 'HIT_LIST' butn_type = 0 icon = icon_list
       quickinfo = 'All hits as a table' )
     ( butn_type = 3 )
     ( function  = 'STEPS' butn_type = 0 icon = icon_next_step text = 'Steps'
       quickinfo = 'Recorded steps as a table' )
     ( function  = 'HISTORY' butn_type = 0 icon = icon_history text = 'History'
       quickinfo = 'Recorded variable changes as a table' )
     ( butn_type = 3 )
     ( function  = 'CLEARVAR' butn_type = 0 icon = icon_select_detail text = 'Clear vars'
       quickinfo = 'Drop all criteria, the tree selection and the watchpoint' )
     ( butn_type = 3 )
     ( COND #( WHEN zcl_smd_appl=>is_mermaid_active = abap_true
       THEN VALUE #( function = 'LIVEDBG' icon = icon_workflow_process text = 'Live Debug' ) ) )
     ( function = 'SMART' icon = icon_wizard text = 'Calculations Flow' )
     ( function = 'COVERAGE' icon = icon_wizard text = 'Coverage' ) ).

  ENDMETHOD.


  METHOD handle_user_command.

    CASE e_ucomm.
      WHEN 'DO_SEARCH'.
        do_search( ).
      WHEN 'PREV_HIT'.
        show_hit( m_hit - 1 ).
      WHEN 'NEXT_HIT'.
        show_hit( m_hit + 1 ).
      WHEN 'HIT_LIST'.
        IF mt_hits IS NOT INITIAL.
          zcl_smd_appl=>open_int_table( i_name    = m_hits_title
                                        it_tab    = mt_hits
                                        io_window = mo_debugger->mo_window ).
        ENDIF.
      WHEN 'STEPS'.
        show_steps( ).
      WHEN 'HISTORY'.
        show_history( ).
      WHEN 'CLEARVAR'.
        clear_criteria( ).
      WHEN 'LIVEDBG' OR 'SMART' OR 'COVERAGE'.
        mo_debugger->mo_window->hnd_toolbar( fcode = e_ucomm ).
    ENDCASE.

  ENDMETHOD.


  METHOD handle_button_click.

    DATA: lv_opts   TYPE rsoptions,
          lv_sign   TYPE raldb_sign,
          lv_option TYPE raldb_opti.

    CHECK es_col_id-fieldname = 'OP'.

    READ TABLE mt_crit INDEX es_row_no-row_id ASSIGNING FIELD-SYMBOL(<crit>).
    IF sy-subrc <> 0.
      RETURN. "click outside of a data row
    ENDIF.

    lv_opts = VALUE #( eq = 'X' ne = 'X' lt = 'X' le = 'X' gt = 'X' ge = 'X'
                       cp = 'X' np = 'X' bt = 'X' nb = 'X' ).

    CALL FUNCTION 'SELECT_OPTION_OPTIONS'
      EXPORTING
        selctext     = 'Condition'
        option_list  = lv_opts
      IMPORTING
        sign         = lv_sign
        option       = lv_option
      EXCEPTIONS
        delete_line  = 1
        not_executed = 2
        illegal_sign = 3
        OTHERS       = 4.

    CASE sy-subrc.
      WHEN 0.
        <crit>-sign = lv_sign. "I include / E exclude, as in select-options
        <crit>-op   = lv_option.

      WHEN 1.
        CLEAR <crit>-sign.
        <crit>-op = 'CHG'. "deleted - back to "every change"

      WHEN OTHERS.
        RETURN.
    ENDCASE.

    st_crit = mt_crit.
    zcl_smd_common=>refresh( mo_alv ).

  ENDMETHOD.


  METHOD handle_hit_click.

    "e_row-index is lvc_index, i_index is i - an IMPORTING parameter is
    "passed by reference, so it has to be converted, not just assigned
    show_hit( CONV i( e_row-index ) ).

  ENDMETHOD.


  METHOD do_search.

    DATA lt_crit TYPE zcl_smd_debugger_base=>tt_hist_crit.

    "pull what was typed into the cells back into mt_crit
    mo_alv->check_changed_data( ).
    st_crit = mt_crit.

    "every filled row is one criterion - all of them are searched and all of
    "them are armed as watchpoints
    LOOP AT mt_crit INTO DATA(ls_crit).
      IF ls_crit-variable IS INITIAL AND ls_crit-field IS INITIAL AND ls_crit-value IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( sign     = ls_crit-sign
                      variable = condense( CONV string( ls_crit-variable ) )
                      field    = condense( CONV string( ls_crit-field ) )
                      op       = condense( CONV string( ls_crit-op ) )
                      value    = condense( CONV string( ls_crit-value ) )
                      high     = condense( CONV string( ls_crit-high ) ) ) TO lt_crit.
    ENDLOOP.

    CLEAR: mt_hits, mt_hits_disp, m_hit, m_hits_title.

    IF lt_crit IS INITIAL.
      zcl_smd_common=>refresh( mo_hits_alv ).
      set_status( 'Fill in at least a variable, a field or a value' ).
      RETURN.
    ENDIF.

    "the same criteria become the watchpoint of the live run
    mo_debugger->arm_live_search( lt_crit ).

    IF mo_debugger->mt_vars_hist IS INITIAL.
      zcl_smd_common=>refresh( mo_hits_alv ).
      set_status( 'History is empty - the criteria are armed for the next run' ).
      RETURN.
    ENDIF.

    "all lines at once - only then can the E lines veto the I lines
    mt_hits = mo_debugger->search_hist( lt_crit ).

    LOOP AT mt_hits INTO DATA(ls_hit).
      DATA(lv_object) = CONV string( ls_hit-program ).
      IF lv_object CS '='.
        SPLIT lv_object AT '=' INTO lv_object DATA(lv_suffix).
      ENDIF.
      IF ls_hit-event IS NOT INITIAL.
        lv_object = |{ lv_object }->{ ls_hit-event }|.
      ENDIF.
      APPEND VALUE #( step  = ls_hit-step
                      what  = hit_text( ls_hit )
                      value = ls_hit-value
                      object = lv_object
                      line = ls_hit-line ) TO mt_hits_disp.
    ENDLOOP.

    zcl_smd_common=>refresh( mo_hits_alv ).

    IF mt_hits IS INITIAL.
      set_status( 'Nothing found in the variables history' ).
      RETURN.
    ENDIF.

    m_hits_title = |History search - { lines( lt_crit ) } criteria, { lines( mt_hits ) } hits|.

    show_hit( 1 ).

  ENDMETHOD.


  METHOD refresh_live_hits.

    DATA(lv_added) = 0.

    LOOP AT mo_debugger->mt_live_hits INTO DATA(ls_hit).
      APPEND ls_hit TO mt_hits.
      DATA(lv_object) = CONV string( ls_hit-program ).
      IF lv_object CS '='.
        SPLIT lv_object AT '=' INTO lv_object DATA(lv_suffix).
      ENDIF.
      IF ls_hit-event IS NOT INITIAL.
        lv_object = |{ lv_object }->{ ls_hit-event }|.
      ENDIF.
      APPEND VALUE #( step  = ls_hit-step
                      what  = hit_text( ls_hit )
                      value = ls_hit-value
                      object = lv_object
                      line = ls_hit-line ) TO mt_hits_disp.
      lv_added = lv_added + 1.
    ENDLOOP.
    CLEAR mo_debugger->mt_live_hits. "taken over

    IF lv_added = 0.
      RETURN.
    ENDIF.

    "stand on the newest hit, it is the one the run stopped at
    m_hit = lines( mt_hits ).
    zcl_smd_common=>refresh( mo_hits_alv ).
    IF mo_hits_alv IS BOUND.
      mo_hits_alv->set_current_cell_via_id( is_row_id = VALUE #( index = m_hit ) ).
    ENDIF.

    READ TABLE mt_hits INTO DATA(ls_last) INDEX m_hit.
    set_status( CONV lvc_title( |Stopped at step { ls_last-step }: | &&
                                |{ hit_text( ls_last ) } = { ls_last-value }| ) ).

  ENDMETHOD.


  METHOD clear_criteria.

    CLEAR: mt_crit, st_crit, mt_hits, mt_hits_disp, m_hit, m_hits_title.
    APPEND VALUE #( op = 'CHG' ) TO mt_crit.
    st_crit = mt_crit.

    "tree selection, watchpoint and redisplay are the window's job
    mo_debugger->mo_window->clear_selected_vars( ).

    zcl_smd_common=>refresh( mo_alv ).
    zcl_smd_common=>refresh( mo_hits_alv ).
    set_status( 'Criteria cleared' ).

  ENDMETHOD.


  METHOD show_steps.

    zcl_smd_appl=>open_int_table( i_name    = 'Steps'
                                  it_tab    = mo_debugger->mt_steps
                                  io_window = mo_debugger->mo_window ).

  ENDMETHOD.


  METHOD show_history.

    "moved here from the main toolbar: one row per recorded variable change,
    "tables and structures are only marked as such
    DATA lt_hist TYPE TABLE OF zcl_smd_appl=>var_table_temp.
    FIELD-SYMBOLS <any> TYPE any.

    LOOP AT mo_debugger->mt_vars_hist INTO DATA(ls_vars).
      APPEND INITIAL LINE TO lt_hist ASSIGNING FIELD-SYMBOL(<hist>).
      MOVE-CORRESPONDING ls_vars TO <hist>.

      READ TABLE mo_debugger->mt_steps INTO DATA(ls_step) WITH KEY step = ls_vars-step.
      IF sy-subrc = 0.
        <hist>-line = ls_step-line.
      ENDIF.

      IF ls_vars-ref IS BOUND.
        DATA(o_descr) = cl_abap_typedescr=>describe_by_data_ref( ls_vars-ref ).

        IF o_descr->type_kind = cl_abap_typedescr=>typekind_table.
          <hist>-value = 'Table'.
        ELSEIF o_descr->type_kind = cl_abap_typedescr=>typekind_struct1. "structure
          <hist>-value = 'Structure'.
        ELSEIF o_descr->type_kind = cl_abap_typedescr=>typekind_struct2. "deep structure
          <hist>-value = 'Deep Structure'.
        ELSE.
          ASSIGN ls_vars-ref->* TO <any>.
          IF sy-subrc = 0.
            <hist>-value = <any>.
          ENDIF.
        ENDIF.
      ENDIF.
    ENDLOOP.

    zcl_smd_appl=>open_int_table( i_name    = |mt_vars_hist - History({ lines( lt_hist ) })|
                                  it_tab    = lt_hist
                                  io_window = mo_debugger->mo_window ).

  ENDMETHOD.


  METHOD show_hit.

    IF i_index < 1 OR i_index > lines( mt_hits ).
      RETURN.
    ENDIF.

    m_hit = i_index.
    READ TABLE mt_hits INTO DATA(ls_hit) INDEX m_hit.

    "the hit's step is the step whose statement WROTE the value, and the
    "history shows a step before its own statement ran - so stop one step
    "later, where the new value is actually visible in the trees
    IF mo_debugger->goto_hist_step( ls_hit-step + 1 ) IS INITIAL.
      mo_debugger->goto_hist_step( ls_hit-step ). "the hit is the last step
    ENDIF.

    IF mo_hits_alv IS BOUND.
      mo_hits_alv->set_current_cell_via_id( is_row_id = VALUE #( index = m_hit ) ).
    ENDIF.

    set_status( CONV lvc_title( |Hit { m_hit } of { lines( mt_hits ) } - step { ls_hit-step }, | &&
                                |{ hit_text( ls_hit ) } = { ls_hit-value }| ) ).

  ENDMETHOD.


  METHOD hit_text.

    r_text = is_hit-variable.
    IF is_hit-field IS INITIAL.
      RETURN.
    ENDIF.

    "a leaf path of a table already starts with its row - LT_ITEMS + [1]-POSNR
    "reads as LT_ITEMS[1]-POSNR; a structure field needs the separator
    IF is_hit-field(1) = '['.
      r_text = |{ r_text }{ is_hit-field }|.
    ELSE.
      r_text = |{ r_text }-{ is_hit-field }|.
    ENDIF.

  ENDMETHOD.


  METHOD set_variable.

    DATA(lv_name) = to_upper( i_name ).

    "keep whatever was typed so far
    mo_alv->check_changed_data( ).

    "double-click toggles, the same way it toggles the selection in the tree
    READ TABLE mt_crit TRANSPORTING NO FIELDS WITH KEY variable = lv_name.
    IF sy-subrc = 0.
      DELETE mt_crit WHERE variable = lv_name.
    ELSE.
      "reuse an empty row before adding one
      READ TABLE mt_crit ASSIGNING FIELD-SYMBOL(<crit>)
        WITH KEY variable = space.
      IF sy-subrc <> 0.
        APPEND INITIAL LINE TO mt_crit ASSIGNING <crit>.
      ENDIF.
      <crit>-variable = lv_name.
      IF <crit>-op IS INITIAL.
        <crit>-op = 'CHG'.
      ENDIF.
    ENDIF.

    "always leave one empty row to type into
    READ TABLE mt_crit TRANSPORTING NO FIELDS WITH KEY variable = space.
    IF sy-subrc <> 0.
      APPEND VALUE #( op = 'CHG' ) TO mt_crit.
    ENDIF.

    st_crit = mt_crit.
    zcl_smd_common=>refresh( mo_alv ).
    set_status( CONV lvc_title( |{ lines( mt_crit ) - 1 } variable(s) - press Search| ) ).

  ENDMETHOD.


  METHOD set_status.

    ms_layout-grid_title = i_text.
    zcl_smd_common=>refresh( i_obj    = mo_alv
                             i_layout = ms_layout ).

  ENDMETHOD.
ENDCLASS.
