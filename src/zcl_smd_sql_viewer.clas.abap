"! The rows of a read of the inspected program.
"!
"! A table window like any other, with two differences: the selector
"! beside it is open from the start and carries the conditions of the
"! WHERE as the recording filled them in, and a new selection does not
"! filter the rows already shown - it reads the database again. That is
"! what makes it a replay of the read and not a view of a snapshot.
CLASS zcl_smd_sql_viewer DEFINITION
  PUBLIC
  INHERITING FROM zcl_smd_table_viewer
  CREATE PUBLIC.

  PUBLIC SECTION.

    "! IS_QUERY is the read taken apart by ZCL_SMD_SQL, IR_TAB the result
    "! table it was read into - both are built by the caller, which is
    "! where a read that cannot be replayed is reported.
    METHODS constructor
      IMPORTING is_query          TYPE zcl_smd_sql=>ts_query
                ir_tab            TYPE REF TO data
                i_additional_name TYPE string OPTIONAL
                io_window         TYPE REF TO zcl_smd_window OPTIONAL.

    "! Reads the database again with what the selector now holds.
    METHODS refresh_table REDEFINITION.

  PRIVATE SECTION.

    DATA: ms_query TYPE zcl_smd_sql=>ts_query,
          "! the table the read goes into - MR_TABLE is the copy the ALV
          "! shows, and it is filled from this one
          mr_rows  TYPE REF TO data.

    "! Puts the conditions of the read into the selector.
    METHODS fill_sel.

    "! The selector as conditions of a WHERE.
    METHODS sel_conds
      RETURNING VALUE(rt_cond) TYPE zcl_smd_sql=>tt_cond.

ENDCLASS.



CLASS zcl_smd_sql_viewer IMPLEMENTATION.


  METHOD constructor.

    DATA lv_tname TYPE tabname.

    READ TABLE is_query-tables INTO DATA(lv_first) INDEX 1.
    IF sy-subrc = 0.
      lv_tname = lv_first.
    ENDIF.

    super->constructor( i_tname           = lv_tname
                        i_additional_name = i_additional_name
                        ir_tab            = ir_tab
                        io_window         = io_window ).

    ms_query = is_query.
    mr_rows  = ir_tab.

    "the selector is the point of this window, so it is open at once -
    "without it the conditions of the read cannot be seen or changed
    IF mo_sel IS NOT BOUND AND mo_sel_parent IS BOUND.
      mo_sel = NEW #( io_viewer = me io_container = mo_sel_parent ).
      SET HANDLER refresh_table FOR mo_sel.
      m_visible = abap_true.
      IF mo_splitter IS BOUND.
        mo_sel_width = 500.
        mo_splitter->set_column_width( id = 1 width = mo_sel_width ).
      ENDIF.
    ENDIF.

    fill_sel( ).

  ENDMETHOD.


  METHOD fill_sel.

    CHECK mo_sel IS BOUND.

    LOOP AT ms_query-conds INTO DATA(ls_cond).
      CHECK ls_cond-comp IS NOT INITIAL.
      READ TABLE mo_sel->mt_sel_tab ASSIGNING FIELD-SYMBOL(<ls_sel>)
        WITH KEY field_label = ls_cond-comp.
      CHECK sy-subrc = 0.
      "a host variable the recording never held leaves its line empty:
      "the read ran without it here, and the user says what it was
      CHECK ls_cond-known = abap_true.
      <ls_sel>-sign = 'I'.
      <ls_sel>-opti = COND #( WHEN ls_cond-opt = 'LK' THEN 'CP' ELSE ls_cond-opt ).
      <ls_sel>-low  = ls_cond-low.
      <ls_sel>-high = ls_cond-high.
      mo_sel->update_sel_row( CHANGING c_sel_row = <ls_sel> ).
    ENDLOOP.

    zcl_smd_common=>refresh( mo_sel->mo_sel_alv ).

  ENDMETHOD.


  METHOD sel_conds.

    CHECK mo_sel IS BOUND.

    LOOP AT mo_sel->mt_sel_tab ASSIGNING FIELD-SYMBOL(<ls_sel>).
      CHECK <ls_sel>-range IS NOT INITIAL.
      READ TABLE ms_query-fields INTO DATA(ls_field)
        WITH KEY comp = to_upper( CONV string( <ls_sel>-field_label ) ).
      CHECK sy-subrc = 0.
      LOOP AT <ls_sel>-range INTO DATA(ls_range).
        APPEND VALUE #( comp = ls_field-comp
                        sql  = ls_field-sql
                        sign = ls_range-sign
                        opt  = ls_range-opti
                        low  = ls_range-low
                        high = ls_range-high ) TO rt_cond.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD refresh_table.

    FIELD-SYMBOLS: <lt_rows>  TYPE STANDARD TABLE,
                   <lt_shown> TYPE STANDARD TABLE.

    CHECK mr_rows IS BOUND AND mr_table IS BOUND.

    DATA(lv_where) = zcl_smd_sql=>where_of( it_cond = sel_conds( )
                                            i_extra = ms_query-extra ).

    zcl_smd_sql=>read( EXPORTING is_query = ms_query
                                 i_where  = lv_where
                       IMPORTING ev_count = DATA(lv_count)
                                 ev_error = DATA(lv_error)
                       CHANGING  cr_tab   = mr_rows ).

    IF lv_error IS NOT INITIAL.
      "the read failed - the rows on screen are the ones of the read
      "before it, and saying nothing would make them look like the answer
      MESSAGE lv_error TYPE 'I' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    ASSIGN mr_rows->* TO <lt_rows>.
    ASSIGN mr_table->* TO <lt_shown>.
    CHECK <lt_rows> IS ASSIGNED AND <lt_shown> IS ASSIGNED.
    CLEAR <lt_shown>.
    MOVE-CORRESPONDING <lt_rows> TO <lt_shown>.

    zcl_smd_common=>refresh( mo_alv ).
    zcl_smd_common=>refresh( mo_sel->mo_sel_alv ).

    IF lv_count >= zcl_smd_sql=>c_max_rows.
      MESSAGE |the first { zcl_smd_sql=>c_max_rows } rows| TYPE 'I'.
    ENDIF.

  ENDMETHOD.

ENDCLASS.
