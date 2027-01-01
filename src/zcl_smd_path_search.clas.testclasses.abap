"! The debugger's side of the walk, played by a program of three routines:
"!   MAIN 1  x = 1.            SUB 1  IF gv_way = 2.
"!   MAIN 2  y = sub( ).       SUB 2    r = 20.
"!   MAIN 3  z = y.            SUB 3  r = r + gv_fault.
"!   MAIN 4  (end)             SUB 4  (end)
CLASS ltcl_program DEFINITION FINAL FOR TESTING INHERITING FROM zcl_smd_path_search.
  PUBLIC SECTION.
    DATA mv_fault TYPE i.
    DATA mv_way TYPE i VALUE 1.
    DATA mv_no_jump TYPE abap_bool.
    DATA mv_calls TYPE i.          " a counter SUB leaves behind, as an object would
    METHODS begin.
    METHODS value IMPORTING i_name TYPE string RETURNING VALUE(rv_value) TYPE string.
    METHODS logged IMPORTING i_text TYPE string RETURNING VALUE(rv_logged) TYPE abap_bool.
    METHODS explained IMPORTING i_text TYPE string RETURNING VALUE(rv_explained) TYPE abap_bool.
  PROTECTED SECTION.
    METHODS position REDEFINITION.
    METHODS depth REDEFINITION.
    METHODS step REDEFINITION.
    METHODS ended REDEFINITION.
    METHODS jump REDEFINITION.
    METHODS read_value REDEFINITION.
    METHODS keep REDEFINITION.
    METHODS put_back REDEFINITION.
    METHODS source_line REDEFINITION.
  PRIVATE SECTION.
    DATA mt_stack TYPE STANDARD TABLE OF ts_position WITH EMPTY KEY.
    DATA mt_state TYPE tt_pairs.
    DATA mv_returned TYPE abap_bool.
    METHODS set IMPORTING i_name TYPE string i_value TYPE i.
    METHODS run_line.
ENDCLASS.

CLASS ltcl_program IMPLEMENTATION.

  METHOD begin.
    mt_stack = VALUE #( ( unit = `ZP!MAIN` line = 1 ) ).
    CLEAR: mt_state, mv_calls, mv_returned.
  ENDMETHOD.

  METHOD set.
    DELETE mt_state WHERE name = i_name.
    APPEND VALUE #( name = i_name value = |{ i_value }| ) TO mt_state.
  ENDMETHOD.

  METHOD value.
    READ TABLE mt_state INTO DATA(ls_state) WITH KEY name = i_name.
    rv_value = COND #( WHEN sy-subrc = 0 THEN ls_state-value ELSE `0` ).
  ENDMETHOD.

  METHOD logged.
    LOOP AT mt_log TRANSPORTING NO FIELDS WHERE table_line CS i_text.
      rv_logged = abap_true.
      RETURN.
    ENDLOOP.
  ENDMETHOD.

  METHOD explained.
    LOOP AT mt_reasoning TRANSPORTING NO FIELDS WHERE text CS i_text.
      rv_explained = abap_true.
      RETURN.
    ENDLOOP.
  ENDMETHOD.

  METHOD run_line.
    "the statement the top of the stack stands at, without a call
    READ TABLE mt_stack INDEX lines( mt_stack ) ASSIGNING FIELD-SYMBOL(<top>).
    CASE |{ <top>-unit }{ <top>-line }|.
      WHEN `ZP!MAIN1`.
        set( i_name = `X` i_value = 1 ).
      WHEN `ZP!MAIN2`.
        set( i_name = `Y` i_value = CONV #( value( `R` ) ) ).
        CLEAR mv_returned.
      WHEN `ZP!MAIN3`.
        set( i_name = `Z` i_value = CONV #( value( `Y` ) ) ).
      WHEN `ZP!SUB1`.
        set( i_name = `R` i_value = 10 ).
        mv_calls = mv_calls + 1.
        IF mv_way <> 2.
          <top>-line = 3.
          RETURN.
        ENDIF.
      WHEN `ZP!SUB2`.
        set( i_name = `R` i_value = 20 ).
      WHEN `ZP!SUB3`.
        set( i_name = `R` i_value = value( `R` ) + mv_fault ).
      WHEN `ZP!SUB4`.
        DELETE mt_stack INDEX lines( mt_stack ).
        mv_returned = abap_true.
        RETURN.
      WHEN OTHERS.
        CLEAR mt_stack.
        RETURN.
    ENDCASE.
    <top>-line = <top>-line + 1.
  ENDMETHOD.

  METHOD step.
    DATA(lv_level) = lines( mt_stack ).
    DATA(ls_top) = mt_stack[ lv_level ].
    DATA lv_call TYPE abap_bool.
    lv_call = boolc( ls_top-unit = `ZP!MAIN` AND ls_top-line = 2 AND mv_returned = abap_false ).
    CASE i_command.
      WHEN cl_tpda_script_debugger_ctrl=>debug_step_out.
        WHILE lines( mt_stack ) >= lv_level.
          run_line( ).
        ENDWHILE.
        RETURN.
      WHEN OTHERS.
        IF lv_call = abap_false.
          run_line( ).
          RETURN.
        ENDIF.
        APPEND VALUE #( unit = `ZP!SUB` line = 1 ) TO mt_stack.
        IF i_command = cl_tpda_script_debugger_ctrl=>debug_step_into.
          RETURN.
        ENDIF.
        WHILE lines( mt_stack ) > lv_level.
          run_line( ).
        ENDWHILE.
        run_line( ).
    ENDCASE.
  ENDMETHOD.

  METHOD position.
    READ TABLE mt_stack INDEX lines( mt_stack ) INTO rs_position.
  ENDMETHOD.

  METHOD depth.
    rv_depth = lines( mt_stack ).
  ENDMETHOD.

  METHOD ended.
    rv_ended = boolc( mt_stack IS INITIAL ).
  ENDMETHOD.

  METHOD jump.
    IF mv_no_jump = abap_true.
      rv_error = `no authorization`.
      RETURN.
    ENDIF.
    READ TABLE mt_stack INDEX lines( mt_stack ) ASSIGNING FIELD-SYMBOL(<top>).
    <top>-line = is_position-line.
  ENDMETHOD.

  METHOD read_value.
    rv_value = value( i_name ).
  ENDMETHOD.

  METHOD keep.
    LOOP AT mt_state INTO DATA(ls_state).
      APPEND VALUE #( name = ls_state-name kind = 'S' value = ls_state-value ) TO rt_kept.
    ENDLOOP.
    APPEND VALUE #( name = `CALLS` kind = 'S' value = |{ mv_calls }| ) TO rt_kept.
  ENDMETHOD.

  METHOD put_back.
    CLEAR mt_state.
    LOOP AT it_kept INTO DATA(ls_kept).
      IF ls_kept-name = `CALLS`.
        mv_calls = ls_kept-value.
      ELSE.
        APPEND VALUE #( name = ls_kept-name value = ls_kept-value ) TO mt_state.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD source_line.
    rv_line = COND #( WHEN is_position-unit = `ZP!MAIN` AND is_position-line = 1 THEN `x = 1.` ELSE `changed` ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_path DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO ltcl_program.
    METHODS setup.
    METHODS path RETURNING VALUE(rt_text) TYPE string_table.
    METHODS right_run.
    METHODS refuses FOR TESTING.
    METHODS over_the_clipboard FOR TESTING.
    METHODS same_run FOR TESTING.
    METHODS goes_into_the_call FOR TESTING.
    METHODS expected_and_on FOR TESTING.
    METHODS runs_part FOR TESTING.
    METHODS no_jump FOR TESTING.
    METHODS ends_behind_the_path FOR TESTING.
    METHODS other_code FOR TESTING.
    METHODS other_block FOR TESTING.
    METHODS path_alone FOR TESTING.
    METHODS explains_the_cause FOR TESTING.
    METHODS explains_no_result FOR TESTING.
ENDCLASS.

CLASS ltcl_path IMPLEMENTATION.

  METHOD path.
    rt_text = VALUE #( ( `Copied from VERTEX:` ) ( `smd-path/1` ) ( `value Z` )
      ( `unit ZP!MAIN` ) ( `vars Y Z` ) ( `line 2` ) ( `line 3` )
      ( `unit ZP!SUB` ) ( `vars R` ) ( `line 1` ) ( `line 2` ) ( `line 3` ) ).
  ENDMETHOD.

  METHOD setup.
    mo_cut = NEW #( ).
  ENDMETHOD.

  METHOD right_run.
    cl_abap_unit_assert=>assert_initial( mo_cut->load( path( ) ) ).
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->record( ) exp = zcl_smd_path_search=>c_end-recorded ).
  ENDMETHOD.

  METHOD refuses.
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_path_search=>has_path( VALUE #( ( `smd-plan/1` ) ) ) exp = abap_false ).
    cl_abap_unit_assert=>assert_not_initial( mo_cut->load( VALUE #( ( `hello` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_cut->load( VALUE #( ( `smd-path/1` ) ( `value X` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_cut->load( VALUE #( ( `smd-path/1` ) ( `line 5` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_cut->load( VALUE #( ( `smd-path/1` ) ( `unit Z!M` ) ( `line five` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_cut->load( VALUE #( ( `smd-path/1` ) ( `jump Z!M 1` ) ) ) ).
  ENDMETHOD.

  METHOD over_the_clipboard.
    right_run( ).
    DATA(lt_text) = mo_cut->text( ).
    DATA(lo_other) = NEW ltcl_program( ).
    cl_abap_unit_assert=>assert_initial( lo_other->load( lt_text ) ).
    cl_abap_unit_assert=>assert_equals( act = lo_other->has_good( ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = lo_other->text( ) exp = lt_text ).
  ENDMETHOD.

  METHOD same_run.
    right_run( ).
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->search( ) exp = zcl_smd_path_search=>c_end-nothing ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->mv_jumps exp = 0 ).
  ENDMETHOD.

  METHOD goes_into_the_call.
    right_run( ).
    mo_cut->mv_fault = 5.
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->search( ) exp = zcl_smd_path_search=>c_end-found ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->logged( `FOUND: ZP!SUB!3` ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->mv_jumps exp = 1 ).
    "the call ran twice, but what it left behind was put back in between
    cl_abap_unit_assert=>assert_equals( act = mo_cut->mv_calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->value( `Y` ) exp = `0` ).
  ENDMETHOD.

  METHOD expected_and_on.
    right_run( ).
    mo_cut->mv_fault = 500.
    mo_cut->begin( ).
    mo_cut->search( ).
    "R, Y and Z show the same pair of values: one answer is enough for all of them
    cl_abap_unit_assert=>assert_equals( act = mo_cut->go_on( ) exp = zcl_smd_path_search=>c_end-nothing ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->value( `Z` ) exp = `510` ).
  ENDMETHOD.

  METHOD runs_part.
    right_run( ).
    mo_cut->mv_way = 2.
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->search( ) exp = zcl_smd_path_search=>c_end-parted ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->logged( `FOUND: ZP!SUB!1 decided otherwise` ) exp = abap_true ).
  ENDMETHOD.

  METHOD no_jump.
    right_run( ).
    mo_cut->mv_fault = 5.
    mo_cut->mv_no_jump = abap_true.
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->search( ) exp = zcl_smd_path_search=>c_end-found ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->logged( `Cannot jump back: no authorization` ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->logged( `FOUND: ZP!MAIN!2` ) exp = abap_true ).
  ENDMETHOD.

  METHOD ends_behind_the_path.
    "the block goes on behind the path: the walk leaves it standing there
    mo_cut->load( VALUE #( ( `smd-path/1` ) ( `unit ZP!MAIN` ) ( `vars Y` ) ( `last 2` ) ( `line 2` ) ) ).
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->record( ) exp = zcl_smd_path_search=>c_end-recorded ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->value( `Y` ) exp = `10` ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->value( `Z` ) exp = `0` ).
  ENDMETHOD.

  METHOD other_code.
    mo_cut->load( VALUE #( ( `smd-path/1` ) ( `unit ZP!MAIN` ) ( `vars Z` ) ( `line 1 | x = 1.` ) ( `line 3 | z = y \| 1.` ) ) ).
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->record( ) exp = zcl_smd_path_search=>c_end-error ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->logged( `ZP!MAIN!3 reads now: changed` ) exp = abap_true ).
  ENDMETHOD.

  METHOD other_block.
    mo_cut->load( VALUE #( ( `smd-path/1` ) ( `unit ZP!OTHER` ) ( `vars Z` ) ( `line 1` ) ) ).
    mo_cut->begin( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->record( ) exp = zcl_smd_path_search=>c_end-error ).
  ENDMETHOD.

  METHOD path_alone.
    "how the window finds the right run of the path on the clipboard: both are the same without the values
    right_run( ).
    DATA(lo_copied) = NEW ltcl_program( ).
    lo_copied->load( path( ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->text( i_good = abap_false ) exp = lo_copied->text( i_good = abap_false ) ).
    cl_abap_unit_assert=>assert_equals( act = lo_copied->text( ) exp = lo_copied->text( i_good = abap_false ) ).
  ENDMETHOD.

  METHOD explains_the_cause.
    right_run( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `I kept the values of 4 statements` ) exp = abap_true ).
    mo_cut->mv_fault = 5.
    mo_cut->begin( ).
    mo_cut->search( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `ZP!MAIN!2: Y is 15, the right run had 10.` ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `go into the call` ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `ZP!SUB!1 gave the same values as in the right run.` ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->mt_reasoning[ lines( mo_cut->mt_reasoning ) ]-text
      exp = `ZP!SUB!3: R is 15, the right run had 10. No call of the path is in this statement, and what I compared before it ` &&
            `was the same or as you expect. So this statement makes the difference.` ).
    mo_cut->go_on( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `R: you said this difference is as it should be.` ) exp = abap_true ).
    "15 and 10 are too short to be known again under another name: the caller's Y is asked about once more
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `from what is as you expect, or from something that is not on the path.` ) exp = abap_true ).
    mo_cut->go_on( ).
    mo_cut->go_on( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `The only differences on it are those that are as they should be.` ) exp = abap_true ).
  ENDMETHOD.

  METHOD explains_no_result.
    right_run( ).
    mo_cut->begin( ).
    mo_cut->search( ).
    cl_abap_unit_assert=>assert_equals( act = mo_cut->explained( `The path does not explain why Z is wrong.` ) exp = abap_true ).
  ENDMETHOD.

ENDCLASS.
