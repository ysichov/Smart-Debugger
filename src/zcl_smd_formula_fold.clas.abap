"! The arithmetic of a formula: a built-up value written as one rule, and
"! a whole derivation written as one line. VERTEX does this in ONEFORMULA
"! and LAYOUTALTERNATIVES; here it is one class so that the recorded pane
"! and the static pane fold by the same rules. What it folds it reads
"! through ZIF_SMD_FORMULA_SRC, so it knows nothing of recordings, stops or
"! source scans.
CLASS zcl_smd_formula_fold DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING io_src TYPE REF TO zif_smd_formula_src.

    "! "the same as one rule": the first value and the rates, the sums in
    "! between folded in. Empty when the value was not built up step by
    "! step; EV_WHY then says what stopped it, in VERTEX's words.
    METHODS product_form
      RETURNING VALUE(rv_html) TYPE string.

    "! The whole derivation as one line, behind Optimized.
    METHODS inline_text
      IMPORTING i_id           TYPE i
                it_seen        TYPE string_table OPTIONAL
      RETURNING VALUE(rv_html) TYPE string.

  PRIVATE SECTION.

    " The value built up in one variable step after step, written as one
    " product: each step read as K * A + C in the value before it.
    TYPES: BEGIN OF ts_factor,
             html TYPE string,
             div  TYPE abap_bool,
           END OF ts_factor,
           tt_factor TYPE STANDARD TABLE OF ts_factor WITH EMPTY KEY,
           BEGIN OF ts_term,
             neg     TYPE abap_bool,
             factors TYPE tt_factor,
           END OF ts_term,
           tt_term TYPE STANDARD TABLE OF ts_term WITH EMPTY KEY,
           BEGIN OF ts_lin,
             k TYPE tt_term,
             c TYPE tt_term,
           END OF ts_lin.

    " One token of the right-hand side while it is read.
    TYPES: BEGIN OF ts_ptok,
             chain TYPE string,
             text  TYPE string,
           END OF ts_ptok,
           tt_ptok TYPE STANDARD TABLE OF ts_ptok WITH EMPTY KEY.

    DATA mo_src TYPE REF TO zif_smd_formula_src.

    " ABAP has no closures: what READ needs while the right-hand side is
    " read is kept here, and saved and restored around a nested read.
    DATA: mt_ptok    TYPE tt_ptok,
          mv_pi      TYPE i,
          mv_lin_err TYPE string,
          mv_lin_key TYPE string,
          mv_lin_at  TYPE i,
          mt_lin_pth TYPE string_table.

    METHODS term_html
      IMPORTING is_term        TYPE ts_term
      RETURNING VALUE(rv_html) TYPE string.

    METHODS sum_html
      IMPORTING it_sum         TYPE tt_term
      RETURNING VALUE(rv_html) TYPE string.

    METHODS negated
      IMPORTING it_sum        TYPE tt_term
      RETURNING VALUE(rt_sum) TYPE tt_term.

    METHODS times
      IMPORTING it_x          TYPE tt_term
                it_y          TYPE tt_term
      RETURNING VALUE(rt_sum) TYPE tt_term.

    METHODS over
      IMPORTING it_x          TYPE tt_term
                it_y          TYPE tt_term
      RETURNING VALUE(rt_sum) TYPE tt_term.

    "! The right-hand side of a statement read as K * A + C in the value A
    "! it carries. MV_LIN_ERR says why it is no product.
    METHODS linear_in
      IMPORTING i_id          TYPE i
      RETURNING VALUE(rs_lin) TYPE ts_lin.

    METHODS lin_sum     RETURNING VALUE(rs_lin) TYPE ts_lin.
    METHODS lin_product RETURNING VALUE(rs_lin) TYPE ts_lin.
    METHODS lin_factor  RETURNING VALUE(rs_lin) TYPE ts_lin.
    METHODS lin_peek    RETURNING VALUE(rv_str) TYPE string.

    METHODS lin_read
      IMPORTING i_chain       TYPE string
      RETURNING VALUE(rs_lin) TYPE ts_lin.

    "! The value's own step depends on the value KEY stands for.
    METHODS depends
      IMPORTING i_id          TYPE i
                i_key         TYPE string
                it_seen       TYPE string_table
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    METHODS plain_text
      IMPORTING i_html         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS esc
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

ENDCLASS.


CLASS zcl_smd_formula_fold IMPLEMENTATION.


  METHOD constructor.
    mo_src = io_src.
  ENDMETHOD.


  METHOD term_html.

    IF is_term-factors IS INITIAL.
      rv_html = `1`.
      RETURN.
    ENDIF.

    LOOP AT is_term-factors INTO DATA(ls_factor).
      IF sy-tabix = 1.
        IF ls_factor-div = abap_true.
          rv_html = |1 / { ls_factor-html }|.
        ELSE.
          rv_html = ls_factor-html.
        ENDIF.
      ELSEIF ls_factor-div = abap_true.
        rv_html = |{ rv_html } / { ls_factor-html }|.
      ELSE.
        rv_html = |{ rv_html } &#215; { ls_factor-html }|.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD sum_html.

    IF it_sum IS INITIAL.
      rv_html = `0`.
      RETURN.
    ENDIF.

    LOOP AT it_sum INTO DATA(ls_term).
      DATA(lv_one) = term_html( ls_term ).
      IF sy-tabix = 1.
        rv_html = COND string( WHEN ls_term-neg = abap_true
                               THEN |&#8722; { lv_one }| ELSE lv_one ).
      ELSEIF ls_term-neg = abap_true.
        rv_html = |{ rv_html } &#8722; { lv_one }|.
      ELSE.
        rv_html = |{ rv_html } + { lv_one }|.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD negated.
    LOOP AT it_sum INTO DATA(ls_term).
      ls_term-neg = COND abap_bool( WHEN ls_term-neg = abap_false THEN abap_true ELSE abap_false ).
      APPEND ls_term TO rt_sum.
    ENDLOOP.
  ENDMETHOD.


  METHOD times.
    LOOP AT it_x INTO DATA(ls_a).
      LOOP AT it_y INTO DATA(ls_b).
        DATA ls_new TYPE ts_term.
        CLEAR ls_new.
        ls_new-factors = ls_a-factors.
        APPEND LINES OF ls_b-factors TO ls_new-factors.
        ls_new-neg = COND abap_bool( WHEN ls_a-neg <> ls_b-neg THEN abap_true ELSE abap_false ).
        APPEND ls_new TO rt_sum.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.


  METHOD over.

    IF lines( it_y ) = 1.
      READ TABLE it_y INTO DATA(ls_y) INDEX 1.
      LOOP AT it_x INTO DATA(ls_a).
        DATA ls_new TYPE ts_term.
        CLEAR ls_new.
        ls_new-factors = ls_a-factors.
        LOOP AT ls_y-factors INTO DATA(ls_f).
          ls_f-div = COND abap_bool( WHEN ls_f-div = abap_false THEN abap_true ELSE abap_false ).
          APPEND ls_f TO ls_new-factors.
        ENDLOOP.
        ls_new-neg = COND abap_bool( WHEN ls_a-neg <> ls_y-neg THEN abap_true ELSE abap_false ).
        APPEND ls_new TO rt_sum.
      ENDLOOP.
      RETURN.
    ENDIF.

    "a sum in the divisor stays bracketed
    LOOP AT it_x INTO ls_a.
      CLEAR ls_new.
      ls_new-factors = ls_a-factors.
      APPEND VALUE ts_factor( html = |( { sum_html( it_y ) } )|
                              div  = abap_true ) TO ls_new-factors.
      ls_new-neg = ls_a-neg.
      APPEND ls_new TO rt_sum.
    ENDLOOP.

  ENDMETHOD.


  METHOD lin_peek.
    READ TABLE mt_ptok INTO DATA(ls_tok) INDEX mv_pi.
    IF sy-subrc = 0.
      rv_str = ls_tok-text.
    ENDIF.
  ENDMETHOD.


  METHOD lin_factor.

    READ TABLE mt_ptok INTO DATA(ls_tok) INDEX mv_pi.
    IF sy-subrc <> 0.
      mv_lin_err = `it ends early`.
      RETURN.
    ENDIF.
    ADD 1 TO mv_pi.

    IF ls_tok-chain IS NOT INITIAL.
      rs_lin = lin_read( ls_tok-chain ).
      RETURN.
    ENDIF.

    IF ls_tok-text = '-'.
      DATA(ls_in) = lin_factor( ).
      rs_lin-k = negated( ls_in-k ).
      rs_lin-c = negated( ls_in-c ).
      RETURN.
    ENDIF.

    IF ls_tok-text = '('.
      rs_lin = lin_sum( ).
      IF lin_peek( ) <> ')'.
        mv_lin_err = `a bracket is not closed`.
        RETURN.
      ENDIF.
      ADD 1 TO mv_pi.
      RETURN.
    ENDIF.

    "CONV type( e ) is e: a conversion states the type the value is read in
    "and leaves the arithmetic alone, so the folded rule reads through it.
    "The type stands between CONV and the bracket, and the tokeniser may
    "hand the bracket over on its own or stuck to the type.
    IF to_upper( ls_tok-text ) = 'CONV'.
      DATA(lv_open) = abap_false.
      WHILE mv_pi <= lines( mt_ptok ).
        READ TABLE mt_ptok INTO DATA(ls_next) INDEX mv_pi.
        ADD 1 TO mv_pi.
        IF ls_next-text = '(' OR substring( val = ls_next-text
                                            off = strlen( ls_next-text ) - 1 ) = '('.
          lv_open = abap_true.
          EXIT.
        ENDIF.
      ENDWHILE.
      IF lv_open = abap_false.
        mv_lin_err = `a conversion opens no bracket`.
        RETURN.
      ENDIF.
      rs_lin = lin_sum( ).
      IF lin_peek( ) <> ')'.
        mv_lin_err = `a conversion is not closed`.
        RETURN.
      ENDIF.
      ADD 1 TO mv_pi.
      RETURN.
    ENDIF.

    "a number, with or without the quotes a literal carries
    DATA(lv_num) = ls_tok-text.
    REPLACE ALL OCCURRENCES OF `'` IN lv_num WITH ``.
    IF lv_num IS NOT INITIAL AND lv_num CO '0123456789.-' AND lv_num CA '0123456789'.
      APPEND VALUE ts_term( factors = VALUE tt_factor( ( html = esc( lv_num ) ) ) )
        TO rs_lin-c.
      RETURN.
    ENDIF.

    mv_lin_err = |it reads { ls_tok-text }|.

  ENDMETHOD.


  METHOD lin_product.

    rs_lin = lin_factor( ).

    WHILE mv_lin_err IS INITIAL AND ( lin_peek( ) = '*' OR lin_peek( ) = '/' ).
      DATA(lv_op) = lin_peek( ).
      ADD 1 TO mv_pi.
      DATA(ls_right) = lin_factor( ).
      CHECK mv_lin_err IS INITIAL.

      IF lv_op = '*'.
        IF rs_lin-k IS NOT INITIAL AND ls_right-k IS NOT INITIAL.
          mv_lin_err = `it multiplies the value by itself`.
          RETURN.
        ENDIF.
        DATA ls_new TYPE ts_lin.
        CLEAR ls_new.
        IF ls_right-k IS NOT INITIAL.
          ls_new-k = times( it_x = ls_right-k it_y = rs_lin-c ).
        ELSE.
          ls_new-k = times( it_x = rs_lin-k it_y = ls_right-c ).
        ENDIF.
        ls_new-c = times( it_x = rs_lin-c it_y = ls_right-c ).
        rs_lin = ls_new.
      ELSE.
        IF ls_right-k IS NOT INITIAL.
          mv_lin_err = `it divides by the value`.
          RETURN.
        ENDIF.
        IF ls_right-c IS INITIAL.
          mv_lin_err = `it divides by nothing`.
          RETURN.
        ENDIF.
        CLEAR ls_new.
        ls_new-k = over( it_x = rs_lin-k it_y = ls_right-c ).
        ls_new-c = over( it_x = rs_lin-c it_y = ls_right-c ).
        rs_lin = ls_new.
      ENDIF.
    ENDWHILE.

  ENDMETHOD.


  METHOD lin_sum.

    rs_lin = lin_product( ).

    WHILE mv_lin_err IS INITIAL AND ( lin_peek( ) = '+' OR lin_peek( ) = '-' ).
      DATA(lv_op) = lin_peek( ).
      ADD 1 TO mv_pi.
      DATA(ls_right) = lin_product( ).
      CHECK mv_lin_err IS INITIAL.
      IF lv_op = '+'.
        APPEND LINES OF ls_right-k TO rs_lin-k.
        APPEND LINES OF ls_right-c TO rs_lin-c.
      ELSE.
        APPEND LINES OF negated( ls_right-k ) TO rs_lin-k.
        APPEND LINES OF negated( ls_right-c ) TO rs_lin-c.
      ENDIF.
    ENDWHILE.

  ENDMETHOD.


  METHOD lin_read.

    DATA(lv_child) = mo_src->read_in( i_id = mv_lin_at i_chain = i_chain ).

    "the value the product is built in: the A of K * A + C
    IF lv_child > 0 AND mo_src->key_of( lv_child ) = mv_lin_key.
      APPEND VALUE ts_term( ) TO rs_lin-k.
      RETURN.
    ENDIF.

    "a computed name that depends on A is read through its own step
    IF lv_child > 0.
      DATA(lv_key) = mo_src->key_of( lv_child ).
      READ TABLE mt_lin_pth TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
      IF sy-subrc <> 0
        AND depends( i_id = lv_child i_key = mv_lin_key it_seen = VALUE #( ) ) = abap_true.
        "a nested read has its own tokens and its own place in them
        DATA(lt_keep) = mt_ptok.
        DATA(lv_keepi) = mv_pi.
        DATA(lv_keepat) = mv_lin_at.
        DATA(lt_keeppth) = mt_lin_pth.
        APPEND lv_key TO mt_lin_pth.
        rs_lin = linear_in( mo_src->made( lv_child ) ).
        mt_ptok    = lt_keep.
        mv_pi      = lv_keepi.
        mv_lin_at  = lv_keepat.
        mt_lin_pth = lt_keeppth.
        RETURN.
      ENDIF.
    ENDIF.

    "anything else is a rate: it stands in the product under its own name
    IF lv_child > 0 AND mo_src->is_compound( lv_child ) = abap_true.
      DATA(ls_child) = mo_src->node( lv_child ).
      mo_src->collect( i_name = i_chain i_id = lv_child ).
    ENDIF.
    ls_child = mo_src->node( lv_child ).
    APPEND VALUE ts_term( factors = VALUE tt_factor(
      ( html = mo_src->named( i_name  = i_chain
                      i_value = ls_child-value
                      i_id    = COND i( WHEN lv_child > 0
                                        THEN mo_src->made( lv_child ) ELSE 0 )
                      i_mark  = mo_src->mark( i_name   = i_chain
                                      i_id     = lv_child
                                      i_reader = mv_lin_at )
                      i_known = COND abap_bool( WHEN lv_child > 0 THEN abap_true ELSE abap_false ) ) ) ) ) TO rs_lin-c.

  ENDMETHOD.


  METHOD linear_in.

    DATA(ls_int) = mo_src->node( i_id ).
    mv_lin_at = i_id.

    "the right-hand side as tokens: a chain stays whole, text is split
    CLEAR mt_ptok.
    LOOP AT ls_int-pieces INTO DATA(ls_piece).
      IF ls_piece-chain IS NOT INITIAL.
        APPEND VALUE ts_ptok( chain = ls_piece-chain ) TO mt_ptok.
      ELSE.
        SPLIT ls_piece-text AT ` ` INTO TABLE DATA(lt_word).
        LOOP AT lt_word INTO DATA(lv_word) WHERE table_line IS NOT INITIAL.
          APPEND VALUE ts_ptok( text = lv_word ) TO mt_ptok.
        ENDLOOP.
      ENDIF.
    ENDLOOP.

    mv_pi = 1.
    rs_lin = lin_sum( ).

    IF mv_lin_err IS INITIAL AND mv_pi <= lines( mt_ptok ).
      READ TABLE mt_ptok INTO DATA(ls_left) INDEX mv_pi.
      mv_lin_err = |it reads { COND string( WHEN ls_left-text IS NOT INITIAL
                                            THEN ls_left-text
                                            ELSE to_lower( ls_left-chain ) ) }|.
    ENDIF.

  ENDMETHOD.


  METHOD depends.

    DATA(lv_at) = mo_src->made( i_id ).
    DATA(lv_own) = mo_src->key_of( i_id ).

    IF lv_own = i_key.
      rv_yes = abap_true.
      RETURN.
    ENDIF.

    DATA(ls_at) = mo_src->node( lv_at ).
    CHECK ls_at-outside = abap_false.
    CHECK ls_at-pieces IS NOT INITIAL.

    READ TABLE it_seen TRANSPORTING NO FIELDS WITH KEY table_line = lv_own.
    CHECK sy-subrc <> 0.

    DATA(lt_seen) = it_seen.
    APPEND lv_own TO lt_seen.

    LOOP AT ls_at-pieces INTO DATA(ls_piece) WHERE chain IS NOT INITIAL.
      DATA(lv_child) = mo_src->read_in( i_id = lv_at i_chain = ls_piece-chain ).
      CHECK lv_child > 0.
      IF depends( i_id = lv_child i_key = i_key it_seen = lt_seen ) = abap_true.
        rv_yes = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD product_form.

    "the steps the value was built up in, oldest first
    TYPES: BEGIN OF ts_step_up,
             at     TYPE i,
             before TYPE i,
             name   TYPE string,
           END OF ts_step_up.
    DATA lt_up TYPE STANDARD TABLE OF ts_step_up WITH EMPTY KEY.
    DATA lt_seen TYPE string_table.

    DATA(lv_at) = mo_src->made( mo_src->root( ) ).

    DO 30 TIMES.
      DATA(ls_at) = mo_src->node( lv_at ).
      IF ls_at-pieces IS INITIAL.
        EXIT.
      ENDIF.
      DATA(lv_key) = mo_src->key_of( lv_at ).
      READ TABLE lt_seen TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
      IF sy-subrc = 0.
        EXIT.
      ENDIF.
      APPEND lv_key TO lt_seen.

      "the name the statement both reads and writes
      DATA(lv_same) = ``.
      LOOP AT ls_at-pieces INTO DATA(ls_piece)
        WHERE chain IS NOT INITIAL.
        IF to_upper( ls_piece-chain ) = to_upper( ls_at-var ).
          lv_same = ls_piece-chain.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_same IS INITIAL.
        EXIT.
      ENDIF.

      DATA(lv_before) = mo_src->read_in( i_id = lv_at i_chain = lv_same ).
      IF lv_before = 0.
        EXIT.
      ENDIF.

      INSERT VALUE ts_step_up( at = lv_at before = lv_before name = lv_same )
        INTO lt_up INDEX 1.

      DATA(ls_before) = mo_src->node( mo_src->made( lv_before ) ).
      IF ls_before-outside = abap_true.
        EXIT.
      ENDIF.
      lv_at = mo_src->made( lv_before ).
    ENDDO.

    "one step is no build-up
    CHECK lines( lt_up ) >= 2.

    READ TABLE lt_up INTO DATA(ls_first) INDEX 1.
    DATA(ls_fb) = mo_src->node( ls_first-before ).
    IF mo_src->is_compound( ls_first-before ) = abap_true.
      mo_src->collect( i_name = ls_first-name i_id = ls_first-before ).
    ENDIF.

    DATA(lv_text) = mo_src->named( i_name  = ls_first-name
                           i_value = ls_fb-value
                           i_id    = mo_src->made( ls_first-before )
                           i_mark  = mo_src->mark( i_name   = ls_first-name
                                           i_id     = ls_first-before
                                           i_reader = ls_first-at ) ).

    LOOP AT lt_up INTO DATA(ls_up).

      CLEAR mv_lin_err.
      mv_lin_key = mo_src->key_of( ls_up-before ).
      CLEAR mt_lin_pth.
      APPEND mo_src->key_of( ls_up-at ) TO mt_lin_pth.
      DATA(ls_form) = linear_in( ls_up-at ).

      DATA(ls_upat) = mo_src->node( ls_up-at ).
      IF mv_lin_err IS NOT INITIAL.
        rv_html = |<p class="edge">No product: { esc( ls_upat-text ) } is not |
               && |a sum or product of { esc( to_lower( ls_up-name ) ) } - |
               && |{ esc( mv_lin_err ) }.</p>|.
        RETURN.
      ENDIF.
      IF ls_form-k IS INITIAL.
        rv_html = |<p class="edge">No product: { esc( ls_upat-text ) } does not |
               && |keep { esc( to_lower( ls_up-name ) ) }.</p>|.
        RETURN.
      ENDIF.

      "the rate the step multiplies the value before it by
      DATA(lv_by) = ``.
      READ TABLE ls_form-k INTO DATA(ls_k) INDEX 1.
      IF lines( ls_form-k ) = 1 AND ls_k-neg = abap_false
        AND ls_k-factors IS INITIAL.
        lv_by = ``.
      ELSEIF lines( ls_form-k ) = 1 AND ls_k-neg = abap_false.
        lv_by = | &#215; { term_html( ls_k ) }|.
      ELSE.
        lv_by = | &#215; ( { sum_html( ls_form-k ) } )|.
      ENDIF.

      IF ls_form-c IS NOT INITIAL.
        DATA(lv_tail) = ``.
        LOOP AT ls_form-c INTO DATA(ls_c).
          lv_tail = |{ lv_tail }{ COND string( WHEN ls_c-neg = abap_true
                                               THEN ` &#8722; ` ELSE ` + ` ) }|
                 && |{ term_html( ls_c ) }|.
        ENDLOOP.
        lv_text = |( { lv_text }{ lv_by }{ lv_tail } )|.
      ELSE.
        lv_text = |{ lv_text }{ lv_by }|.
      ENDIF.

    ENDLOOP.

    DATA(ls_root) = mo_src->node( mo_src->root( ) ).
    rv_html = |<p class="edge">the same as one rule: the first value and the |
           && |rates, the sums in between folded in</p><p><code>|
           && |{ mo_src->named( i_name  = ls_root-var
                        i_value = ls_root-value
                        i_id    = mo_src->root( )
                        i_mark  = mo_src->mark( i_name = ls_root-var
                                        i_id   = mo_src->root( ) ) ) } |
           && |{ mo_src->equals( mo_src->root( ) ) } { lv_text }</code></p>|.

  ENDMETHOD.


  METHOD inline_text.

    DATA(lv_at) = mo_src->made( i_id ).
    DATA(ls_at) = mo_src->node( lv_at ).
    DATA(ls_own) = mo_src->node( i_id ).

    DATA(lv_key) = mo_src->key_of( i_id ).
    READ TABLE it_seen TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
    DATA(lv_again) = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).

    "a value written out once is named by its value the next time it is read
    IF ls_own-outside = abap_true OR lv_again = abap_true
      OR ls_at-pieces IS INITIAL.
      IF ls_at-outside = abap_false AND mo_src->is_compound( i_id ) = abap_true.
        mo_src->collect( i_name = ls_own-var i_id = i_id ).
      ENDIF.
      rv_html = mo_src->named( i_name  = ls_own-var
                       i_value = ls_own-value
                       i_id    = lv_at
                       i_mark  = mo_src->mark( i_name = ls_own-var i_id = i_id ) ).
      RETURN.
    ENDIF.

    DATA(lt_path) = it_seen.
    APPEND lv_key TO lt_path.

    LOOP AT ls_at-pieces INTO DATA(ls_piece).

      DATA(lv_piece) = ``.

      IF ls_piece-chain IS INITIAL.
        lv_piece = mo_src->source_text( ls_piece-text ).
      ELSE.
        DATA(lv_child) = mo_src->read_in( i_id = lv_at i_chain = ls_piece-chain ).
        DATA(ls_child) = mo_src->node( mo_src->made( lv_child ) ).

        IF lv_child = 0 OR ls_child-outside = abap_true
          OR ls_child-pieces IS INITIAL.
          IF lv_child > 0 AND ls_child-outside = abap_false
            AND mo_src->is_compound( lv_child ) = abap_true.
            mo_src->collect( i_name = ls_piece-chain i_id = lv_child ).
          ENDIF.
          DATA(ls_cn) = mo_src->node( lv_child ).
          lv_piece = mo_src->named( i_name  = ls_piece-chain
                            i_value = ls_cn-value
                            i_id    = COND i( WHEN lv_child > 0
                                              THEN mo_src->made( lv_child ) ELSE 0 )
                            i_mark  = mo_src->mark( i_name = ls_piece-chain i_id = lv_child )
                            i_known = COND abap_bool( WHEN lv_child > 0 THEN abap_true ELSE abap_false ) ).
        ELSE.
          DATA(lv_inner) = inline_text( i_id = lv_child it_seen = lt_path ).
          IF plain_text( lv_inner ) CS ` `.
            lv_piece = |( { lv_inner } )|.
          ELSE.
            lv_piece = lv_inner.
          ENDIF.
        ENDIF.
      ENDIF.

      IF rv_html IS INITIAL.
        rv_html = lv_piece.
      ELSE.
        rv_html = |{ rv_html } { lv_piece }|.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD esc.
    rv_text = escape( val = i_text format = cl_abap_format=>e_html_text ).
  ENDMETHOD.


  METHOD plain_text.
    rv_text = i_html.
    REPLACE ALL OCCURRENCES OF REGEX '<span class="rf-value"[^>]*>[^<]*</span>'
      IN rv_text WITH ``.
    REPLACE ALL OCCURRENCES OF REGEX '<[^>]*>' IN rv_text WITH ``.
    rv_text = condense( rv_text ).
  ENDMETHOD.


ENDCLASS.
