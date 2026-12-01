"! Variables-history search strip, embedded in the debugger window right
"! under the toolbar (row 2 of the main splitter, hidden until the Search
"! button is pressed).
"!
"! It is a control, not a dynpro, on purpose: the toolbar of the debugger
"! window raises its events as SYSTEM events (appl_event = space) and the
"! script owns no dynpro of its own, so POPUP_GET_VALUES and friends cannot
"! be opened from there - the call does nothing at all. For the same reason
"! nothing is reported with MESSAGE, a status message would never be
"! displayed: the grid title carries the result instead.
"!
"! Search runs the query, opens the hit list as a table and jumps to the
"! first hit; the arrows walk the hits. Every jump goes through
"! ZCL_SMD_DEBUGGER_BASE=>GOTO_HIST_STEP, so the code view and all three
"! variable trees show the state of that step, not only the value found.
CLASS zcl_smd_hist_search DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        io_debugger  TYPE REF TO zcl_smd_debugger_base
        io_container TYPE REF TO cl_gui_container .
    METHODS handle_toolbar
      FOR EVENT toolbar OF cl_gui_alv_grid
      IMPORTING
        e_object .
    METHODS handle_user_command
      FOR EVENT user_command OF cl_gui_alv_grid
      IMPORTING
        e_ucomm .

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
    DATA mt_crit TYPE STANDARD TABLE OF t_crit WITH EMPTY KEY .
    DATA ms_layout TYPE lvc_s_layo .
    DATA mt_hits TYPE zcl_smd_debugger_base=>tt_hist_hits .
    "position in mt_hits the window currently stands on
    DATA m_hit TYPE i .

    METHODS do_search .
    METHODS show_hit
      IMPORTING
        i_index TYPE i .
    METHODS set_status
      IMPORTING
        i_text TYPE lvc_title .
ENDCLASS.



CLASS zcl_smd_hist_search IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = io_debugger.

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
       quickinfo = 'Next hit' ) ).

  ENDMETHOD.


  METHOD handle_user_command.

    CASE e_ucomm.
      WHEN 'DO_SEARCH'.
        do_search( ).
      WHEN 'PREV_HIT'.
        show_hit( m_hit - 1 ).
      WHEN 'NEXT_HIT'.
        show_hit( m_hit + 1 ).
    ENDCASE.

  ENDMETHOD.


  METHOD do_search.

    "pull what was typed into the cells back into mt_crit
    mo_alv->check_changed_data( ).

    READ TABLE mt_crit INDEX 1 INTO DATA(ls_crit).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    ss_crit = ls_crit.

    CLEAR: mt_hits, m_hit.

    IF mo_debugger->mt_vars_hist IS INITIAL.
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
    IF mt_hits IS INITIAL.
      set_status( 'Nothing found in the variables history' ).
      RETURN.
    ENDIF.

    "the hit list as a table - double-click on its STEP column jumps too
    zcl_smd_appl=>open_int_table(
      i_name    = |History search { lv_var } { lv_field } { lv_op } { lv_value } ({ lines( mt_hits ) })|
      it_tab    = mt_hits
      io_window = mo_debugger->mo_window ).

    show_hit( 1 ).

  ENDMETHOD.


  METHOD show_hit.

    IF i_index < 1 OR i_index > lines( mt_hits ).
      RETURN.
    ENDIF.

    m_hit = i_index.
    READ TABLE mt_hits INTO DATA(ls_hit) INDEX m_hit.

    "source line and the full variable state of that step
    mo_debugger->goto_hist_step( ls_hit-step ).

    set_status( CONV #( |Hit { m_hit } of { lines( mt_hits ) } - step { ls_hit-step }, | &&
                        |{ ls_hit-variable }{ COND #( WHEN ls_hit-field IS NOT INITIAL
                                                      THEN |-{ ls_hit-field }| ) } = { ls_hit-value }| ) ).

  ENDMETHOD.


  METHOD set_status.

    ms_layout-grid_title = i_text.
    zcl_smd_common=>refresh( i_obj    = mo_alv
                             i_layout = ms_layout ).

  ENDMETHOD.
ENDCLASS.
