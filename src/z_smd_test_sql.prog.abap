*&---------------------------------------------------------------------*
*& Report Z_SMD_TEST_SQL
*&---------------------------------------------------------------------*
*& The SELECT side of the read replay, on its own: no debugger session,
*& no recording. The statement is given as text, the values its host
*& variables stand for are given by hand, and the program prints what
*& ZCL_SMD_SQL made of it - the FROM clause, the columns, every
*& condition, the WHERE it writes, and the rows the database answers.
*&
*& It says nothing about where the values come from in a real run; that
*& is the recording's part and it is not here. What it does show is
*& whether the statement is taken apart as it should be.
*&---------------------------------------------------------------------*
REPORT z_smd_test_sql.

PARAMETERS: p_stmt TYPE string LOWER CASE
              DEFAULT 'SELECT SINGLE shipment_id, transport_type, country_from FROM zlog_shipment WHERE scenario_id = @iv_scenario INTO CORRESPONDING FIELDS OF @rs_context',
            p_host TYPE string LOWER CASE DEFAULT 'IV_SCENARIO',
            p_val  TYPE string LOWER CASE DEFAULT 'CLEAN',
            p_known AS CHECKBOX DEFAULT 'X'.

START-OF-SELECTION.

  "the real analysis gets its tokens from CL_CI_SCAN; here the statement
  "is simply cut at the blanks, which gives the same words
  DATA lt_tok TYPE string_table.
  SPLIT condense( p_stmt ) AT space INTO TABLE lt_tok.
  DELETE lt_tok WHERE table_line IS INITIAL.

  DATA(lt_val) = VALUE zcl_smd_sql=>tt_val(
    ( name  = to_upper( p_host )
      value = p_val
      known = p_known
      chain = `given by hand` ) ).

  DATA(ls_query) = zcl_smd_sql=>parse( it_tok = lt_tok it_val = lt_val ).

  WRITE: / 'tokens  :', lines( lt_tok ).
  WRITE: / 'ok      :', ls_query-ok.
  WRITE: / 'error   :', ls_query-err.
  WRITE: / 'from    :', ls_query-from.
  WRITE: / 'alias   :', ls_query-alias.
  WRITE: / 'tables  :'.
  LOOP AT ls_query-tables INTO DATA(lv_tab).
    WRITE: /4 lv_tab, zcl_smd_sql=>kind_of( CONV tabname( lv_tab ) ).
  ENDLOOP.
  WRITE: / 'columns :', lines( ls_query-fields ).
  WRITE: / 'selected:'.
  LOOP AT ls_query-sel INTO DATA(lv_col).
    WRITE: /4 lv_col.
  ENDLOOP.
  WRITE: / 'extra   :', ls_query-extra.
  WRITE: / 'where   :'.
  LOOP AT ls_query-conds INTO DATA(ls_cond).
    WRITE: /4 ls_cond-sql, ls_cond-opt, ls_cond-low,
              'host', ls_cond-host, 'known', ls_cond-known,
              'chain', ls_cond-chain.
  ENDLOOP.

  IF ls_query-ok = abap_false.
    RETURN.
  ENDIF.

  DATA(lr_tab) = zcl_smd_sql=>row_table( CHANGING cs_query = ls_query ).
  IF ls_query-ok = abap_false.
    WRITE: / 'row type:', ls_query-err.
    RETURN.
  ENDIF.

  DATA(lv_where) = zcl_smd_sql=>where_of( it_cond = ls_query-conds
                                          i_extra = ls_query-extra ).
  WRITE: / 'SQL     :', lv_where.

  zcl_smd_sql=>read( EXPORTING is_query = ls_query
                               i_where  = lv_where
                               i_rows   = 10
                     IMPORTING ev_count = DATA(lv_count)
                               ev_error = DATA(lv_error)
                     CHANGING  cr_tab   = lr_tab ).
  WRITE: / 'rows    :', lv_count.
  IF lv_error IS NOT INITIAL.
    WRITE: / 'read    :', lv_error.
    RETURN.
  ENDIF.

  FIELD-SYMBOLS: <lt_tab> TYPE STANDARD TABLE,
                 <lv_any> TYPE any.
  ASSIGN lr_tab->* TO <lt_tab>.
  CHECK <lt_tab> IS ASSIGNED.

  DATA lt_show TYPE string_table.
  IF ls_query-sel IS NOT INITIAL.
    lt_show = ls_query-sel.
  ELSE.
    LOOP AT ls_query-fields INTO DATA(ls_field).
      IF sy-tabix > 6.
        EXIT.
      ENDIF.
      APPEND ls_field-comp TO lt_show.
    ENDLOOP.
  ENDIF.

  LOOP AT <lt_tab> ASSIGNING FIELD-SYMBOL(<ls_row>).
    DATA(lv_row) = ``.
    LOOP AT lt_show INTO lv_col.
      ASSIGN COMPONENT lv_col OF STRUCTURE <ls_row> TO <lv_any>.
      IF sy-subrc = 0.
        lv_row = |{ lv_row }{ <lv_any> }| && ` | `.
      ENDIF.
    ENDLOOP.
    WRITE / lv_row.
  ENDLOOP.
