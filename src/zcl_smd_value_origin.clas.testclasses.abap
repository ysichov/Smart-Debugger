CLASS ltc_origin DEFINITION DEFERRED.
CLASS zcl_smd_value_origin DEFINITION LOCAL FRIENDS ltc_origin.

CLASS lcl_origin_model DEFINITION INHERITING FROM zcl_smd_flow_model.
  PUBLIC SECTION.
    TYPES: BEGIN OF ts_fixture,
             unit TYPE ts_unit,
             calls TYPE tt_call,
             params TYPE tt_parameter,
           END OF ts_fixture.
    DATA fixtures TYPE STANDARD TABLE OF ts_fixture WITH EMPTY KEY.
    METHODS source REDEFINITION.
    METHODS unit_at REDEFINITION.
    METHODS calls_of REDEFINITION.
    METHODS parameters_of REDEFINITION.
ENDCLASS.

CLASS lcl_origin_model IMPLEMENTATION.
  METHOD source.
    CLEAR rs_src.
  ENDMETHOD.
  METHOD unit_at.
    READ TABLE fixtures INTO DATA(ls_fixture) WITH KEY unit-include = i_include.
    rs_unit = ls_fixture-unit.
  ENDMETHOD.
  METHOD calls_of.
    READ TABLE fixtures INTO DATA(ls_fixture) WITH KEY unit-include = is_unit-include.
    rt_call = ls_fixture-calls.
  ENDMETHOD.
  METHOD parameters_of.
    READ TABLE fixtures INTO DATA(ls_fixture) WITH KEY unit-include = is_unit-include.
    rt_parameter = ls_fixture-params.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_origin_stmt DEFINITION INHERITING FROM zcl_smd_stmt.
  PUBLIC SECTION.
    TYPES: BEGIN OF ts_fixture,
             include TYPE program,
             stmt TYPE ts_stmt,
           END OF ts_fixture.
    DATA fixtures TYPE STANDARD TABLE OF ts_fixture WITH EMPTY KEY.
    METHODS at REDEFINITION.
ENDCLASS.

CLASS lcl_origin_stmt IMPLEMENTATION.
  METHOD at.
    READ TABLE fixtures INTO DATA(ls_fixture)
      WITH KEY include = i_include stmt-line = i_line.
    rs_stmt = ls_fixture-stmt.
  ENDMETHOD.
ENDCLASS.

CLASS ltc_origin DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PRIVATE SECTION.
    DATA mo_model TYPE REF TO lcl_origin_model.
    DATA mo_stmt TYPE REF TO lcl_origin_stmt.
    DATA mo_origin TYPE REF TO zcl_smd_value_origin.
    METHODS setup.
    METHODS add_statement
      IMPORTING i_include TYPE program i_line TYPE i i_text TYPE string
                it_binds TYPE zcl_smd_stmt=>tt_bind OPTIONAL.
    METHODS returning_component FOR TESTING.
    METHODS changing_input FOR TESTING.
    METHODS call_depth FOR TESTING.
    METHODS arithmetic_call FOR TESTING.
    METHODS global_signature FOR TESTING.
    METHODS implementation_branches FOR TESTING.
ENDCLASS.

CLASS ltc_origin IMPLEMENTATION.
  METHOD add_statement.
    "Token fixtures isolate the origin walk from the source scanner.
    DATA lt_words TYPE string_table.
    SPLIT i_text AT space INTO TABLE lt_words.
    DATA(ls_stmt) = VALUE zcl_smd_value_origin=>ts_stmt(
      idx = i_line line = i_line last = i_line kw = lt_words[ 1 ] text = i_text ).
    DATA(ls_parsed) = VALUE zcl_smd_stmt=>ts_stmt(
      line = i_line last = i_line binds = it_binds ).
    LOOP AT lt_words INTO DATA(lv_word).
      APPEND VALUE #( str = lv_word line = i_line
        type = COND #( WHEN lv_word CO '0123456789' THEN 'N' ELSE 'I' ) ) TO ls_stmt-toks.
      IF sy-tabix > 2 AND lv_word <> '.'.
        IF lv_word CO 'ABCDEFGHIJKLMNOPQRSTUVWXYZ_-'
          AND lv_word <> '-' AND lv_word <> 'NEW'.
          APPEND VALUE #( chain = lv_word ) TO ls_parsed-pieces.
        ELSE.
          APPEND VALUE #( text = lv_word ) TO ls_parsed-pieces.
        ENDIF.
      ENDIF.
    ENDLOOP.
    READ TABLE mo_origin->mt_stmt ASSIGNING FIELD-SYMBOL(<ls_cache>)
      WITH KEY include = i_include.
    IF sy-subrc <> 0.
      APPEND INITIAL LINE TO mo_origin->mt_stmt ASSIGNING <ls_cache>.
      <ls_cache>-include = i_include.
    ENDIF.
    APPEND ls_stmt TO <ls_cache>-stmts.
    APPEND VALUE #( include = i_include stmt = ls_parsed ) TO mo_stmt->fixtures.
  ENDMETHOD.

  METHOD setup.
    DATA lo_debugger TYPE REF TO zcl_smd_debugger_base.
    mo_model = NEW #( io_debugger = lo_debugger ).
    mo_stmt = NEW #( io_model = mo_model ).
    mo_origin = NEW #( io_model = mo_model io_debugger = lo_debugger ).
    mo_origin->mo_stmt = mo_stmt.
    DATA(ls_root) = VALUE zcl_smd_flow_model=>ts_unit(
      include = 'ROOT' utype = 'PROGRAM' uname = 'ROOT' line = 1 last = 2 ).
    DATA(ls_run) = VALUE zcl_smd_flow_model=>ts_unit(
      include = 'RUN' owner = 'ZCL_FACADE' utype = 'METHOD' uname = 'RUN' line = 1 last = 3 ).
    DATA(ls_apply) = VALUE zcl_smd_flow_model=>ts_unit(
      include = 'APPLY' owner = 'ZCL_MODIFIER' utype = 'METHOD' uname = 'APPLY' line = 1 last = 2 ).
    mo_model->fixtures = VALUE #(
      ( unit = ls_root calls = VALUE #( ( line = 2 owner = 'ZCL_FACADE'
          uname = 'RUN' utype = 'METHOD' target = ls_run ) ) )
      ( unit = ls_run params = VALUE #( ( name = 'RS_RESULT' kind = 'R' )
          ( name = 'IV_SEED' kind = 'I' ) )
        calls = VALUE #( ( line = 2 owner = 'ZCL_MODIFIER' uname = 'APPLY'
          utype = 'METHOD' target = ls_apply ) ) )
      ( unit = ls_apply params = VALUE #( ( name = 'CS_CONTEXT' kind = 'C' ) ) ) ).
    add_statement( i_include = 'ROOT' i_line = 1 i_text = `LV_SEED = 10 .` ).
    add_statement( i_include = 'ROOT' i_line = 2
      i_text = `DATA(LS_RESULT) = NEW ZCL_FACADE( )->RUN( IV_SEED = LV_SEED ) .`
      it_binds = VALUE #( ( formal = 'IV_SEED' actual = 'LV_SEED' mode = 'EXPORTING' ) ) ).
    add_statement( i_include = 'RUN' i_line = 1 i_text = `LS_CONTEXT-AMOUNT = IV_SEED .` ).
    add_statement( i_include = 'RUN' i_line = 2
      i_text = `LO_MODIFIER->APPLY( CHANGING CS_CONTEXT = LS_CONTEXT ) .`
      it_binds = VALUE #( ( formal = 'CS_CONTEXT' actual = 'LS_CONTEXT' mode = 'CHANGING' ) ) ).
    add_statement( i_include = 'RUN' i_line = 3 i_text = `RS_RESULT = LS_CONTEXT .` ).
    add_statement( i_include = 'APPLY' i_line = 1
      i_text = `CS_CONTEXT-AMOUNT = CS_CONTEXT-AMOUNT * 2 .` ).
    add_statement( i_include = 'APPLY' i_line = 2
      i_text = `CS_CONTEXT-CURRENCY = 'USD' .` ).
  ENDMETHOD.

  METHOD returning_component.
    mo_origin->analyse( i_var = 'LS_RESULT-AMOUNT' i_include = 'ROOT' i_line = 2 i_depth = 2 ).
    DATA(lt_points) = mo_origin->points( ).
    cl_abap_unit_assert=>assert_true( xsdbool(
      line_exists( lt_points[ var = 'RS_RESULT-AMOUNT' kind = 'V' ] ) ) ).
    cl_abap_unit_assert=>assert_true( xsdbool(
      line_exists( lt_points[ var = 'LS_CONTEXT-AMOUNT' kind = 'V' ] ) ) ).
    DATA(lv_formula) = mo_origin->formula( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_formula CS '10' AND lv_formula CS '* 2' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_formula CS '->RUN' OR lv_formula CS 'USD' ) ).
    cl_abap_unit_assert=>assert_initial( mo_origin->mt_frame ).
  ENDMETHOD.

  METHOD changing_input.
    mo_origin->analyse( i_var = 'LS_RESULT-AMOUNT' i_include = 'ROOT' i_line = 2 i_depth = 2 ).
    DATA(lt_points) = mo_origin->points( ).
    cl_abap_unit_assert=>assert_true( xsdbool(
      line_exists( lt_points[ var = 'CS_CONTEXT-AMOUNT' kind = 'P' ] ) ) ).
    DATA(lv_line) = mo_origin->folded_line( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_line CS '10' AND lv_line CS '2' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_line CS 'run(' ) ).
  ENDMETHOD.

  METHOD call_depth.
    mo_origin->analyse( i_var = 'LS_RESULT-AMOUNT' i_include = 'ROOT' i_line = 2 i_depth = 1 ).
    DATA(lt_points) = mo_origin->points( ).
    cl_abap_unit_assert=>assert_true( xsdbool(
      line_exists( lt_points[ note = 'call depth reached' ] ) ) ).
    "At depth zero local assignments still resolve.
    mo_origin->analyse( i_var = 'LV_SEED' i_include = 'ROOT' i_line = 1 i_depth = 0 ).
    cl_abap_unit_assert=>assert_equals( act = mo_origin->formula( ) exp = `LV_SEED = 10` ).
  ENDMETHOD.

  METHOD arithmetic_call.
    cl_abap_unit_assert=>assert_initial( mo_origin->result_method( VALUE #(
      ( str = 'LO->GET(' ) ( str = ')' ) ( str = '+' ) ( str = '1' ) ) ) ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_origin->result_method( VALUE #(
        ( str = 'NEW' ) ( str = 'ZCL_FACADE(' ) ( str = ')->RUN(' ) ( str = ')' ) ) )
      exp = 'RUN' ).
  ENDMETHOD.

  METHOD global_signature.
    DATA lo_debugger TYPE REF TO zcl_smd_debugger_base.
    DATA(lo_model) = NEW zcl_smd_flow_model( io_debugger = lo_debugger ).
    DATA(lt_params) = lo_model->parameters_of( VALUE #(
      utype = 'METHOD' owner = 'ZCL_SMD_VALUE_ORIGIN' uname = 'FORMULA' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( line_exists( lt_params[ name = 'RV_TEXT' kind = 'R' ] ) ) ).
  ENDMETHOD.

  METHOD implementation_branches.
    mo_origin->mv_var = 'RESULT'.
    mo_origin->mt_point = VALUE #(
      ( id = 1 kind = 'V' var = 'RESULT' )
      ( id = 2 parent = 1 kind = 'K' var = 'RESULT' )
      ( id = 3 parent = 2 kind = 'K' var = 'RESULT' )
      ( id = 4 parent = 3 kind = 'C' cond = 'IF implementation = ZCL_A' )
      ( id = 5 parent = 3 kind = 'V' var = 'RV_RESULT' )
      ( id = 6 parent = 5 kind = 'A' var = 'RV_RESULT' expr = '10' )
      ( id = 7 parent = 2 kind = 'K' var = 'RESULT' )
      ( id = 8 parent = 7 kind = 'C' cond = 'IF implementation = ZCL_B' )
      ( id = 9 parent = 7 kind = 'V' var = 'RV_RESULT' )
      ( id = 10 parent = 9 kind = 'A' var = 'RV_RESULT' expr = '20' ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_origin->formula( )
      exp = `RESULT = { 10 when implementation = ZCL_A | 20 when implementation = ZCL_B }` ).
    cl_abap_unit_assert=>assert_initial( mo_origin->folded_line( ) ).
    cl_abap_unit_assert=>assert_initial( mo_origin->folded_rule( ) ).
  ENDMETHOD.
ENDCLASS.
