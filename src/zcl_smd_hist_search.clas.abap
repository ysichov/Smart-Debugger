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
    "double-click in a variable tree feeds the criteria from there
    METHODS set_variable
      IMPORTING
        i_name TYPE string .

  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES: BEGIN OF t_crit,
             variable TYPE c LENGTH 60,
             field    TYPE c LENGTH 60,
             op       TYPE c LENGTH 10,
             value    TYPE c LENGTH 60,
           END OF t_crit.

    "search criteria are kept for the whole debug session
    CLASS-DATA ss_crit TYPE t_crit .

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
           END OF t_hit_disp.
    DATA mt_hits_disp TYPE STANDARD TABLE OF t_hit_disp WITH EMPTY KEY .
    "position in mt_hits the window currently stands on
    DATA m_hit TYPE i .

    METHODS do_search .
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

    IF ss_crit-op IS INITIAL.
      ss_crit-op = 'CHG'.
    ENDIF.
    APPEND ss_crit TO mt_crit.

    DATA(lt_fcat) = VALUE lvc_t_fcat(
      ( fieldname = 'VARIABLE' coltext = 'Variable (* + allowed)' edit = abap_true
        lowercase = abap_true outputlen = 30 )
      ( fieldname = 'FIELD'    coltext = 'Field / row: NETWR, [5], [5]-NETWR' edit = abap_true
        lowercase = abap_true outputlen = 30 )
      ( fieldname = 'OP'       coltext = 'CHG EQ NE LT LE GT GE CP NP' edit = abap_true
        outputlen = 10 )
      ( fieldname = 'VALUE'    coltext = 'Value' edit = abap_true
        lowercase = abap_true outputlen = 30 ) ).

    "small title: the strip is only a few lines high, the default large
    "font would eat the row the criteria are typed into
    ms_layout-smalltitle = abap_true.
    ms_layout-grid_title = 'Fill in the criteria and press Search'.

    SET HANDLER handle_toolbar
                handle_user_command FOR mo_alv.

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
      ( fieldname = 'VALUE' coltext = 'Value' outputlen = 20 ) ).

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
       quickinfo = 'Recorded variable changes as a table' ) ).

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
    ENDCASE.

  ENDMETHOD.


  METHOD handle_hit_click.

    "e_row-index is lvc_index, i_index is i - an IMPORTING parameter is
    "passed by reference, so it has to be converted, not just assigned
    show_hit( CONV i( e_row-index ) ).

  ENDMETHOD.


  METHOD do_search.

    "pull what was typed into the cells back into mt_crit
    mo_alv->check_changed_data( ).

    READ TABLE mt_crit INDEX 1 INTO DATA(ls_crit).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    ss_crit = ls_crit.

    CLEAR: mt_hits, mt_hits_disp, m_hit, m_hits_title.

    IF mo_debugger->mt_vars_hist IS INITIAL.
      zcl_smd_common=>refresh( mo_hits_alv ).
      set_status( 'Variables history is empty - switch Vars History on and debug first' ).
      RETURN.
    ENDIF.

    DATA(lv_var)   = condense( CONV string( ls_crit-variable ) ).
    DATA(lv_field) = condense( CONV string( ls_crit-field ) ).
    DATA(lv_op)    = condense( CONV string( ls_crit-op ) ).
    DATA(lv_value) = condense( CONV string( ls_crit-value ) ).

    mt_hits = mo_debugger->search_hist( i_variable = lv_var
                                        i_field    = lv_field
                                        i_operator = lv_op
                                        i_value    = lv_value ).

    "the same criteria become the watchpoint of the live run
    mo_debugger->arm_live_search( i_variable = lv_var
                                  i_field    = lv_field
                                  i_operator = lv_op
                                  i_value    = lv_value ).

    LOOP AT mt_hits INTO DATA(ls_hit).
      APPEND VALUE #( step  = ls_hit-step
                      what  = hit_text( ls_hit )
                      value = ls_hit-value ) TO mt_hits_disp.
    ENDLOOP.

    zcl_smd_common=>refresh( mo_hits_alv ).

    IF mt_hits IS INITIAL.
      set_status( 'Nothing found in the variables history' ).
      RETURN.
    ENDIF.

    m_hits_title = |History search { lv_var } { lv_field } { lv_op } { lv_value } ({ lines( mt_hits ) })|.

    show_hit( 1 ).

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

    READ TABLE mt_crit INDEX 1 ASSIGNING FIELD-SYMBOL(<crit>).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    <crit>-variable = i_name.
    CLEAR <crit>-field.
    ss_crit = <crit>.

    zcl_smd_common=>refresh( mo_alv ).
    set_status( CONV lvc_title( |{ i_name } - press Search| ) ).

  ENDMETHOD.


  METHOD set_status.

    ms_layout-grid_title = i_text.
    zcl_smd_common=>refresh( i_obj    = mo_alv
                             i_layout = ms_layout ).

  ENDMETHOD.
ENDCLASS.
