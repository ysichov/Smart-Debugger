*&---------------------------------------------------------------------*
*& Report Z_SMD_TEST_FORMULA_FOLD
*&---------------------------------------------------------------------*
*& Test for the folding of a derivation into one line
*& (ZCL_SMD_FORMULA_FOLD->INLINE_TEXT), with the tree handed in through
*& ZIF_SMD_FORMULA_SRC. No recording, no debugger, no source scan: the
*& nodes are written out here, so a wrong line is the folding's own and
*& nothing else's.
*&
*& The case is the one of ZVERTEX_DEBUG_LAB: CS_CONTEXT-AMOUNT is written
*& five times over, each statement reading the value before it.
*&   1  amount = weight * price * distance / 1000     8370.648
*&   2  amount = amount + fuel                        9118.166
*&   3  amount = amount + customs                    10212.346
*&   4  amount = amount - discount                    9497.482
*&   5  amount = amount + tax                        11302.004
*& Folded, the five must nest into one line, innermost first. A line that
*& shows only step 1 while carrying the value of step 5 is the failure
*& this test is here for.
*&---------------------------------------------------------------------*
REPORT z_smd_test_formula_fold.

CLASS lcl_src DEFINITION.

  PUBLIC SECTION.

    INTERFACES zif_smd_formula_src.

    TYPES: BEGIN OF ty_read,
             id    TYPE i,
             chain TYPE string,
             to    TYPE i,
           END OF ty_read,
           tt_read TYPE STANDARD TABLE OF ty_read WITH EMPTY KEY.

    METHODS add
      IMPORTING i_var         TYPE string
                i_value       TYPE string
                i_outside     TYPE abap_bool DEFAULT abap_false
                it_pieces     TYPE zcl_smd_stmt=>tt_piece OPTIONAL
      RETURNING VALUE(rv_id)  TYPE i.

    METHODS reads
      IMPORTING i_id    TYPE i
                i_chain TYPE string
                i_to    TYPE i.

    METHODS set_root
      IMPORTING i_id TYPE i.

    DATA mt_left TYPE string_table.   " what COLLECT was told about

  PRIVATE SECTION.

    DATA: mt_node TYPE STANDARD TABLE OF zif_smd_formula_src=>ts_node
                       WITH EMPTY KEY,
          mt_read TYPE tt_read,
          mv_root TYPE i.

ENDCLASS.

CLASS lcl_src IMPLEMENTATION.

  METHOD add.
    rv_id = lines( mt_node ) + 1.
    APPEND VALUE #( id      = rv_id
                    var     = i_var
                    value   = i_value
                    text    = i_var
                    outside = i_outside
                    pieces  = it_pieces ) TO mt_node.
  ENDMETHOD.

  METHOD reads.
    APPEND VALUE #( id = i_id chain = i_chain to = i_to ) TO mt_read.
  ENDMETHOD.

  METHOD set_root.
    mv_root = i_id.
  ENDMETHOD.

  METHOD zif_smd_formula_src~root.
    rv_id = mv_root.
  ENDMETHOD.

  METHOD zif_smd_formula_src~node.
    READ TABLE mt_node INTO rs_node WITH KEY id = i_id.
  ENDMETHOD.

  "every node here is the statement that made it
  METHOD zif_smd_formula_src~made.
    rv_id = i_id.
  ENDMETHOD.

  METHOD zif_smd_formula_src~read_in.
    READ TABLE mt_read INTO DATA(ls_read)
      WITH KEY id = i_id chain = i_chain.
    IF sy-subrc = 0.
      rv_id = ls_read-to.
    ENDIF.
  ENDMETHOD.

  "each write of a name is its own value: the version is the node itself
  METHOD zif_smd_formula_src~key_of.
    rv_key = |N{ i_id }|.
  ENDMETHOD.

  METHOD zif_smd_formula_src~is_compound.
    READ TABLE mt_node INTO DATA(ls_node) WITH KEY id = i_id.
    rv_yes = COND abap_bool( WHEN sy-subrc = 0 AND lines( ls_node-pieces ) > 1 THEN abap_true ELSE abap_false ).
  ENDMETHOD.

  METHOD zif_smd_formula_src~named.
    rv_html = COND string( WHEN i_value IS INITIAL THEN i_name
                           ELSE |{ i_name } ({ i_value })| ).
  ENDMETHOD.

  METHOD zif_smd_formula_src~mark.
    CLEAR rv_html.
  ENDMETHOD.

  METHOD zif_smd_formula_src~equals.
    rv_html = `=`.
  ENDMETHOD.

  METHOD zif_smd_formula_src~source_text.
    rv_html = i_text.
  ENDMETHOD.

  METHOD zif_smd_formula_src~collect.
    APPEND i_name TO mt_left.
  ENDMETHOD.

ENDCLASS.

DATA: gv_pass TYPE i,
      gv_fail TYPE i.

FORM check USING iv_what TYPE string
                 iv_got  TYPE string
                 iv_want TYPE string.
  IF iv_got = iv_want.
    ADD 1 TO gv_pass.
    WRITE: / 'ok  ', iv_what.
  ELSE.
    ADD 1 TO gv_fail.
    WRITE: / 'FAIL', iv_what.
    WRITE: /       '  want: ', iv_want.
    WRITE: /       '  got : ', iv_got.
  ENDIF.
ENDFORM.

START-OF-SELECTION.

  DATA(go_src) = NEW lcl_src( ).

  "the values the first statement multiplies, and the four amounts added
  "to it later: read from outside, written out by name and value
  DATA(gv_weight)   = go_src->add( i_var = `cs_context-weight_kg`
                                   i_value = `1200` i_outside = abap_true ).
  DATA(gv_price)    = go_src->add( i_var = `ls_tariff-price_per_unit`
                                   i_value = `5.42` i_outside = abap_true ).
  DATA(gv_dist)     = go_src->add( i_var = `cs_context-distance_km`
                                   i_value = `1287` i_outside = abap_true ).
  DATA(gv_fuel)     = go_src->add( i_var = `cs_context-fuel_amount`
                                   i_value = `747.518` i_outside = abap_true ).
  DATA(gv_customs)  = go_src->add( i_var = `cs_context-customs_amount`
                                   i_value = `1094.180` i_outside = abap_true ).
  DATA(gv_discount) = go_src->add( i_var = `cs_context-discount_amount`
                                   i_value = `714.864` i_outside = abap_true ).
  DATA(gv_tax)      = go_src->add( i_var = `cs_context-tax_amount`
                                   i_value = `1804.522` i_outside = abap_true ).

  "1: amount = weight * price * distance / 1000
  DATA(gv_a1) = go_src->add(
    i_var = `cs_context-amount` i_value = `8370.648`
    it_pieces = VALUE #( ( chain = `cs_context-weight_kg` )
                         ( text  = `*` )
                         ( chain = `ls_tariff-price_per_unit` )
                         ( text  = `*` )
                         ( chain = `cs_context-distance_km` )
                         ( text  = `/` )
                         ( text  = `1000` ) ) ).
  go_src->reads( i_id = gv_a1 i_chain = `cs_context-weight_kg` i_to = gv_weight ).
  go_src->reads( i_id = gv_a1 i_chain = `ls_tariff-price_per_unit` i_to = gv_price ).
  go_src->reads( i_id = gv_a1 i_chain = `cs_context-distance_km` i_to = gv_dist ).

  "2: amount = amount + fuel
  DATA(gv_a2) = go_src->add(
    i_var = `cs_context-amount` i_value = `9118.166`
    it_pieces = VALUE #( ( chain = `cs_context-amount` )
                         ( text  = `+` )
                         ( chain = `cs_context-fuel_amount` ) ) ).
  go_src->reads( i_id = gv_a2 i_chain = `cs_context-amount` i_to = gv_a1 ).
  go_src->reads( i_id = gv_a2 i_chain = `cs_context-fuel_amount` i_to = gv_fuel ).

  "3: amount = amount + customs
  DATA(gv_a3) = go_src->add(
    i_var = `cs_context-amount` i_value = `10212.346`
    it_pieces = VALUE #( ( chain = `cs_context-amount` )
                         ( text  = `+` )
                         ( chain = `cs_context-customs_amount` ) ) ).
  go_src->reads( i_id = gv_a3 i_chain = `cs_context-amount` i_to = gv_a2 ).
  go_src->reads( i_id = gv_a3 i_chain = `cs_context-customs_amount` i_to = gv_customs ).

  "4: amount = amount - discount
  DATA(gv_a4) = go_src->add(
    i_var = `cs_context-amount` i_value = `9497.482`
    it_pieces = VALUE #( ( chain = `cs_context-amount` )
                         ( text  = `-` )
                         ( chain = `cs_context-discount_amount` ) ) ).
  go_src->reads( i_id = gv_a4 i_chain = `cs_context-amount` i_to = gv_a3 ).
  go_src->reads( i_id = gv_a4 i_chain = `cs_context-discount_amount` i_to = gv_discount ).

  "5: amount = amount + tax
  DATA(gv_a5) = go_src->add(
    i_var = `cs_context-amount` i_value = `11302.004`
    it_pieces = VALUE #( ( chain = `cs_context-amount` )
                         ( text  = `+` )
                         ( chain = `cs_context-tax_amount` ) ) ).
  go_src->reads( i_id = gv_a5 i_chain = `cs_context-amount` i_to = gv_a4 ).
  go_src->reads( i_id = gv_a5 i_chain = `cs_context-tax_amount` i_to = gv_tax ).

  go_src->set_root( gv_a5 ).

  DATA(go_fold) = NEW zcl_smd_formula_fold( go_src ).

  DATA(gv_one) = go_fold->inline_text( gv_a5 ).

  WRITE: / 'one line:', gv_one.
  SKIP.

  DATA(gv_want1) = `( ( ( ( cs_context-weight_kg (1200) * ls_tariff-price_per_unit (5.42)`
    && ` * cs_context-distance_km (1287) / 1000 ) + cs_context-fuel_amount (747.518) )`
    && ` + cs_context-customs_amount (1094.180) ) - cs_context-discount_amount (714.864) )`
    && ` + cs_context-tax_amount (1804.522)`.
  PERFORM check USING `the five writes nest into one line` gv_one gv_want1.

  "the innermost statement on its own folds to itself
  DATA(gv_one1) = go_fold->inline_text( gv_a1 ).
  DATA(gv_want2) = `cs_context-weight_kg (1200) * ls_tariff-price_per_unit (5.42)`
    && ` * cs_context-distance_km (1287) / 1000`.
  PERFORM check USING `the first write folds to its own statement` gv_one1 gv_want2.

  SKIP.
  WRITE: / 'passed:', gv_pass, 'failed:', gv_fail.
