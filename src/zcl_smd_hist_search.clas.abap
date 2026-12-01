"! Criteria window for the variables-history search.
"!
"! The toolbar of the debugger window raises its events as SYSTEM events
"! (appl_event = space) and the script owns no dynpro of its own, so a
"! screen - POPUP_GET_VALUES and friends - cannot be opened from there: the
"! call does nothing at all. The criteria are therefore collected in an
"! editable ALV inside a dialogbox container, the way the select-options
"! (ZCL_SMD_SEL_OPT) and the AI key prompt (ZCL_SMD_PASSWORD_POPUP) do it.
"! For the same reason nothing is reported with MESSAGE - a status message
"! would never be displayed - the grid title carries the result instead.
CLASS zcl_smd_hist_search DEFINITION
  PUBLIC
  INHERITING FROM zcl_smd_popup
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        !io_debugger TYPE REF TO zcl_smd_debugger_base .
    METHODS handle_toolbar
      FOR EVENT toolbar OF cl_gui_alv_grid
      IMPORTING
        !e_object .
    METHODS handle_user_command
      FOR EVENT user_command OF cl_gui_alv_grid
      IMPORTING
        !e_ucomm .

  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES: BEGIN OF t_crit,
             variable TYPE c LENGTH 60,
             field    TYPE c LENGTH 60,
             op       TYPE c LENGTH 10,
             value    TYPE c LENGTH 60,
           END OF t_crit.

    "search criteria are kept between calls of the dialog
    CLASS-DATA ss_crit TYPE t_crit .

    DATA mo_debugger TYPE REF TO zcl_smd_debugger_base .
    DATA mo_alv TYPE REF TO cl_gui_alv_grid .
    DATA mt_crit TYPE STANDARD TABLE OF t_crit WITH EMPTY KEY .
    DATA ms_layout TYPE lvc_s_layo .

    METHODS do_search .
    METHODS set_status
      IMPORTING
        !i_text TYPE lvc_title .
ENDCLASS.



CLASS zcl_smd_hist_search IMPLEMENTATION.


  METHOD constructor.

    super->constructor( ).
    mo_debugger = io_debugger.

    mo_box = create( i_name  = 'Search variables history'
                     i_width = 900
                     i_hight = 160 ).
    IF mo_box IS NOT BOUND.
      RETURN.
    ENDIF.

    "close together with the main debugger window
    APPEND INITIAL LINE TO zcl_smd_appl=>mt_popups ASSIGNING FIELD-SYMBOL(<popup>).
    <popup>-parent = io_debugger->mo_window->mo_box.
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

    mo_alv = NEW #( i_parent = mo_variables_container ).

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
     ( butn_type = 3 ) ).

  ENDMETHOD.


  METHOD handle_user_command.

    IF e_ucomm = 'DO_SEARCH'.
      do_search( ).
    ENDIF.

  ENDMETHOD.


  METHOD do_search.

    "pull what was typed into the cells back into mt_crit
    mo_alv->check_changed_data( ).

    READ TABLE mt_crit INDEX 1 INTO DATA(ls_crit).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    ss_crit = ls_crit.

    IF mo_debugger->mt_vars_hist IS INITIAL.
      set_status( 'Variables history is empty - switch Vars History on and debug first' ).
      RETURN.
    ENDIF.

    DATA(lv_var)   = condense( CONV string( ls_crit-variable ) ).
    DATA(lv_field) = condense( CONV string( ls_crit-field ) ).
    DATA(lv_op)    = condense( CONV string( ls_crit-op ) ).
    DATA(lv_value) = condense( CONV string( ls_crit-value ) ).

    DATA(lt_hits) = mo_debugger->search_hist( i_variable = lv_var
                                              i_field    = lv_field
                                              i_operator = lv_op
                                              i_value    = lv_value ).
    IF lt_hits IS INITIAL.
      set_status( 'Nothing found in the variables history' ).
      RETURN.
    ENDIF.

    set_status( CONV #( |{ lines( lt_hits ) } hit(s) - see the result window| ) ).

    zcl_smd_appl=>open_int_table(
      i_name    = |History search { lv_var } { lv_field } { lv_op } { lv_value } ({ lines( lt_hits ) })|
      it_tab    = lt_hits
      io_window = mo_debugger->mo_window ).

  ENDMETHOD.


  METHOD set_status.

    ms_layout-grid_title = i_text.
    zcl_smd_common=>refresh( i_obj    = mo_alv
                             i_layout = ms_layout ).

  ENDMETHOD.
ENDCLASS.
