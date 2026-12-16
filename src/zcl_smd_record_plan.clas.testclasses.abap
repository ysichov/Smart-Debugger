CLASS ltcl_plan DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mo_plan TYPE REF TO zcl_smd_record_plan.
    METHODS setup.
    METHODS step IMPORTING i_line TYPE i i_level TYPE i i_depth TYPE i DEFAULT 0
                 RETURNING VALUE(rv_step) TYPE string.
    METHODS reads_an_answer FOR TESTING.
    METHODS depth_alone FOR TESTING.
    METHODS addresses FOR TESTING.
    METHODS deep_has_its_own_limit FOR TESTING.
    METHODS skip_inside_deep FOR TESTING.
    METHODS refuses_and_keeps FOR TESTING.
ENDCLASS.

CLASS ltcl_plan IMPLEMENTATION.

  METHOD setup.
    mo_plan = NEW #( ).
  ENDMETHOD.

  METHOD step.
    rv_step = mo_plan->decide( i_include = 'ZINC' i_line = i_line i_level = i_level i_base = 10 i_depth = i_depth ).
  ENDMETHOD.

  METHOD reads_an_answer.
    DATA(lv_error) = mo_plan->load( VALUE #(
      ( `The price is wrong after line 450.` ) ( `` ) ( `smd-plan/1` ) ( `depth 0` ) ( `  steps   3000 ` )
      ( `skip zinc 120 |   lo_log->write(  |a{ b }| ).` ) ( `deep ZINC 450 2 | x = y( ).` ) ( |```| ) ( `Start in CALC.` ) ) ).
    cl_abap_unit_assert=>assert_initial( lv_error ).
    cl_abap_unit_assert=>assert_equals( act = lines( mo_plan->mt_entries ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mt_entries[ 1 ]-include exp = `ZINC` ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mt_entries[ 1 ]-code exp = `lo_log->write( |a{ b }| ).` ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mt_entries[ 2 ]-depth exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mv_steps exp = 3000 ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mv_has_depth exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->is_active( ) exp = abap_true ).
  ENDMETHOD.

  METHOD depth_alone.
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 1 i_level = 10 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 1 i_level = 11 ) exp = `F7` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 1 i_level = 10 i_depth = 1 ) exp = `F5` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 1 i_level = 11 i_depth = 1 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 1 i_level = 90 i_depth = -1 ) exp = `F5` ).
  ENDMETHOD.

  METHOD addresses.
    mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `skip ZINC 120` ) ( `deep ZINC 450` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 120 i_level = 10 i_depth = -1 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 121 i_level = 10 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 450 i_level = 10 ) exp = `F5` ).
  ENDMETHOD.

  METHOD deep_has_its_own_limit.
    mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `deep ZINC 450 2` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 450 i_level = 10 ) exp = `F5` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 5 i_level = 11 ) exp = `F5` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 5 i_level = 12 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 5 i_level = 13 ) exp = `F7` ).
    "back in the block: the plan's depth holds again
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 451 i_level = 10 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 5 i_level = 11 ) exp = `F7` ).
  ENDMETHOD.

  METHOD skip_inside_deep.
    mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `deep ZINC 450 5` ) ( `skip ZINC 7` ) ) ).
    step( i_line = 450 i_level = 10 ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 7 i_level = 11 ) exp = `F6` ).
    cl_abap_unit_assert=>assert_equals( act = step( i_line = 8 i_level = 11 ) exp = `F5` ).
  ENDMETHOD.

  METHOD refuses_and_keeps.
    mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `skip ZINC 120` ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `some text` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `jump ZINC 1` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `skip ZINC` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `deep ZINC 5 0` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `depth x` ) ) ) ).
    cl_abap_unit_assert=>assert_not_initial( mo_plan->load( VALUE #( ( `smd-plan/1` ) ( `skip ZINC 5` ) ( `deep ZINC 5` ) ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_plan->mt_entries[ 1 ]-line exp = 120 ).
    "the example in the guide is a plan once its words are replaced
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_record_plan=>has_plan( zcl_smd_record_plan=>guide( ) ) exp = abap_true ).
  ENDMETHOD.

ENDCLASS.
