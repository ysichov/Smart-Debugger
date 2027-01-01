"! Looks for the cause of a wrong value along a path.
"!
"! The path names the statements that can influence the value and the
"! variables of each routine that matter; VERTEX works it out (Value origin).
"! It is walked twice: in a run with the right result, which keeps the
"! values, and in the wrong one. There every call is stepped over first. When
"! a value comes out different, the variables are put back, the debugger
"! jumps back and goes into that call. A statement that has no call to go
"! into is the cause.
"!
"! Every stop of the walk goes into the recording of the debugger, and a line
"! of the log begins with the number of the step it was written at.
"!
"! The text, which travels over the clipboard and in a file:
"!   smd-path/1
"!   value LS_RESULT-AMOUNT
"!   unit ZCL_ORDER!PRICE
"!   vars LS_ITEM-NET LT_RATES
"!   line 12 | lt_rates = read( ls_item ).
"!   last 14
"!   expect LV_ORDER
"!   good 1 1 X ZCL_ORDER!PRICE!12
"!   = LT_RATES [A,10][B,20]
"! A unit is CLASS!METHOD for a method of a global class, with the lines
"! counted from METHOD, and INCLUDE!EVENT for everything else. LAST is the line
"! behind which the unit does not come back to the path: the walk ends there
"! in the block it was started in. Going on could end the program, or wait for
"! the user of a list. The lines good and = are written by the right run.
CLASS zcl_smd_path_search DEFINITION
  PUBLIC
  CREATE PUBLIC .

  PUBLIC SECTION.

    CONSTANTS c_header TYPE string VALUE `smd-path/1`.

    "! How a run ended.
    CONSTANTS: BEGIN OF c_end,
                 found    TYPE string VALUE `found`,     " stands behind the cause
                 parted   TYPE string VALUE `parted`,    " the runs took different ways
                 nothing  TYPE string VALUE `nothing`,   " the block is over, no difference
                 recorded TYPE string VALUE `recorded`,  " the right run is complete
                 limit    TYPE string VALUE `limit`,
                 error    TYPE string VALUE `error`,
               END OF c_end.

    TYPES: BEGIN OF ts_pair,
             name  TYPE string,
             value TYPE string,
           END OF ts_pair,
           tt_pairs TYPE STANDARD TABLE OF ts_pair WITH EMPTY KEY.

    "! One sentence of the explanation and the step of the recording it speaks about.
    TYPES: BEGIN OF ts_thought,
             step TYPE i,
             text TYPE string,
           END OF ts_thought,
           tt_thoughts TYPE STANDARD TABLE OF ts_thought WITH EMPTY KEY.

    "! Why the walk went where it went and what follows from it. Put together
    "! from what was compared, by rules: it says nothing the walk did not see.
    DATA mt_reasoning TYPE tt_thoughts READ-ONLY.
    "! What was done and seen, for the reader.
    DATA mt_log TYPE string_table READ-ONLY.
    DATA mv_steps TYPE i READ-ONLY.
    DATA mv_jumps TYPE i READ-ONLY.
    DATA mv_stops TYPE i READ-ONLY.
    DATA mv_value TYPE string READ-ONLY.

    METHODS constructor
      IMPORTING io_debugger   TYPE REF TO zcl_smd_debugger_base OPTIONAL
                i_limit       TYPE i DEFAULT 0
                i_table_rows  TYPE i DEFAULT -1.
    CLASS-METHODS has_path
      IMPORTING it_lines       TYPE string_table
      RETURNING VALUE(rv_path) TYPE abap_bool .
    METHODS load
      IMPORTING it_lines        TYPE string_table
      RETURNING VALUE(rv_error) TYPE string .
    "! True when the text holds the values of a right run.
    METHODS has_good
      RETURNING VALUE(rv_good) TYPE abap_bool .
    "! The path with the values of the right run, to be kept for the wrong one.
    "! I_GOOD = abap_false: the path alone, as it came from VERTEX.
    METHODS text
      IMPORTING i_good         TYPE abap_bool DEFAULT abap_true
      RETURNING VALUE(rt_text) TYPE string_table .
    "! Walks the right run from here to the last statement of the path in this block.
    METHODS record
      RETURNING VALUE(rv_end) TYPE string .
    "! Walks the wrong run from here to the first cause.
    METHODS search
      RETURNING VALUE(rv_end) TYPE string .
    "! The difference found last is as it should be: looks for the next one.
    "! I_STEP: the step the walk stands at now, where a new recording has begun since.
    METHODS go_on
      IMPORTING i_step        TYPE i OPTIONAL
      RETURNING VALUE(rv_end) TYPE string .
    "! The variables whose values differ where the walk stands.
    METHODS differing_names
      RETURNING VALUE(rv_names) TYPE string .

  PROTECTED SECTION.

    TYPES: BEGIN OF ts_position,
             unit    TYPE string,
             line    TYPE i,
             program TYPE program,
             include TYPE program,
           END OF ts_position.
    TYPES tt_rows TYPE STANDARD TABLE OF string_table WITH EMPTY KEY.
    TYPES: BEGIN OF ts_kept,
             name  TYPE string,
             kind  TYPE c LENGTH 1,   " S single, T table, R reference, - not kept
             value TYPE string,
             rows  TYPE tt_rows,
           END OF ts_kept,
           tt_kept TYPE STANDARD TABLE OF ts_kept WITH EMPTY KEY.

    "What the walk asks of the debugger. The unit test answers in its place.
    METHODS position
      RETURNING VALUE(rs_position) TYPE ts_position .
    METHODS depth
      RETURNING VALUE(rv_depth) TYPE i .
    METHODS step
      IMPORTING i_command TYPE i .
    METHODS ended
      RETURNING VALUE(rv_ended) TYPE abap_bool .
    METHODS jump
      IMPORTING is_position     TYPE ts_position
      RETURNING VALUE(rv_error) TYPE string .
    METHODS read_value
      IMPORTING i_name          TYPE string
      RETURNING VALUE(rv_value) TYPE string .
    METHODS keep
      IMPORTING i_unit         TYPE string
      RETURNING VALUE(rt_kept) TYPE tt_kept .
    METHODS put_back
      IMPORTING it_kept TYPE tt_kept
                i_unit  TYPE string .
    METHODS source_line
      IMPORTING is_position   TYPE ts_position
      RETURNING VALUE(rv_line) TYPE string .
    METHODS log
      IMPORTING i_text TYPE string .
    "! I_STEP: the step that shows it, where the walk has gone on since.
    METHODS reason
      IMPORTING i_text TYPE string
                i_step TYPE i OPTIONAL .

  PRIVATE SECTION.

    TYPES: BEGIN OF ts_place,
             key     TYPE string,     " unit!line
             code    TYPE string,
             checked TYPE abap_bool,
           END OF ts_place.
    TYPES: BEGIN OF ts_good,
             frame  TYPE string,
             seq    TYPE i,
             key    TYPE string,
             enters TYPE abap_bool,
             vals   TYPE tt_pairs,
           END OF ts_good.
    TYPES: BEGIN OF ts_frame,
             id      TYPE string,     " 1, 1/4, 1/4/2: the statements the calls stand in
             level   TYPE i,
             seq     TYPE i,
             last    TYPE string,
             pending TYPE abap_bool,  " stands in a call of its statement SEQ
             at      TYPE ts_position,
             key     TYPE string,
           END OF ts_frame.
    TYPES: BEGIN OF ts_expected,
             name TYPE string,
             bad  TYPE string,
             good TYPE string,
           END OF ts_expected.

    DATA mo_debugger TYPE REF TO zcl_smd_debugger_base.
    DATA mv_limit TYPE i.
    DATA mv_table_rows TYPE i.
    DATA mv_recorded TYPE i.          " the step of the recording the walk stands at
    DATA mt_places TYPE STANDARD TABLE OF ts_place WITH EMPTY KEY.
    DATA mt_vars TYPE tt_pairs.       " unit, variable
    DATA mt_last TYPE tt_pairs.       " unit, line
    DATA mt_good TYPE STANDARD TABLE OF ts_good WITH EMPTY KEY.
    DATA mt_frames TYPE STANDARD TABLE OF ts_frame WITH EMPTY KEY.
    DATA mt_expected TYPE STANDARD TABLE OF ts_expected WITH EMPTY KEY.
    DATA mt_differs TYPE STANDARD TABLE OF ts_expected WITH EMPTY KEY.
    DATA mv_record TYPE abap_bool.
    DATA mv_stuck TYPE abap_bool.
    "statements that gave the same values, told as one sentence
    DATA mv_same TYPE i.
    DATA ms_same TYPE ts_thought.

    METHODS start
      RETURNING VALUE(rv_error) TYPE string .
    METHODS walk
      RETURNING VALUE(rv_end) TYPE string .
    "! The walk has come to the end of the path without stopping at a difference.
    METHODS block_over
      RETURNING VALUE(rv_end) TYPE string .
    "! Goes into the call of a statement that is on the path.
    METHODS enter
      IMPORTING i_level           TYPE i
                is_position       TYPE ts_position
      RETURNING VALUE(rv_entered) TYPE abap_bool .
    METHODS values
      IMPORTING i_unit         TYPE string
      RETURNING VALUE(rt_vals) TYPE tt_pairs .
    METHODS compare
      IMPORTING is_good TYPE ts_good
                i_unit  TYPE string .
    METHODS is_expected
      IMPORTING is_differs         TYPE ts_expected
      RETURNING VALUE(rv_expected) TYPE abap_bool .
    METHODS collect
      IMPORTING i_name    TYPE string
                i_objects TYPE abap_bool DEFAULT abap_true
      CHANGING  ct_kept   TYPE tt_kept .
    METHODS tell_same .
    "! The statement as it is written, behind its place.
    METHODS statement
      IMPORTING i_key          TYPE string
      RETURNING VALUE(rv_text) TYPE string .
    "! What differs now: names, and the values of both runs.
    METHODS differences
      RETURNING VALUE(rv_text) TYPE string .
    CLASS-METHODS short
      IMPORTING i_value         TYPE string
      RETURNING VALUE(rv_value) TYPE string .
ENDCLASS.



CLASS zcl_smd_path_search IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = io_debugger.
    mv_limit = i_limit.
    mv_table_rows = i_table_rows.

  ENDMETHOD.


  METHOD has_path.

    LOOP AT it_lines INTO DATA(lv_line).
      IF to_lower( condense( lv_line ) ) = c_header.
        rv_path = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD load.

    DATA lv_started TYPE abap_bool.
    DATA lv_unit    TYPE string.
    DATA lv_word    TYPE string.
    DATA lv_rest    TYPE string.
    DATA lv_line    TYPE string.
    DATA lv_code    TYPE string.
    DATA lt_words   TYPE string_table.
    DATA ls_good    TYPE ts_good.
    FIELD-SYMBOLS <good> TYPE ts_good.

    CLEAR: mt_places, mt_vars, mt_last, mt_good, mt_expected, mv_value.
    LOOP AT it_lines INTO DATA(lv_raw).
      IF lv_started = abap_false.
        IF to_lower( condense( lv_raw ) ) = c_header.
          lv_started = abap_true.
        ENDIF.
        CONTINUE.
      ENDIF.
      lv_line = lv_raw.
      SHIFT lv_line LEFT DELETING LEADING space.
      IF lv_line IS INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR lv_rest.
      SPLIT lv_line AT ` ` INTO lv_word lv_rest.
      CASE to_lower( lv_word ).
        WHEN 'value'.
          mv_value = condense( lv_rest ).

        WHEN 'unit'.
          lv_unit = to_upper( condense( lv_rest ) ).

        WHEN 'vars'.
          SPLIT condense( lv_rest ) AT ` ` INTO TABLE lt_words.
          LOOP AT lt_words INTO lv_word.
            APPEND VALUE #( name = lv_unit value = to_upper( lv_word ) ) TO mt_vars.
          ENDLOOP.

        WHEN 'line'.
          CLEAR lv_code.
          SPLIT lv_rest AT `|` INTO lv_word lv_code.
          lv_word = condense( lv_word ).
          IF lv_unit IS INITIAL OR lv_word IS INITIAL OR lv_word CN '0123456789'.
            rv_error = |Not a line of a unit: { lv_line }|.
            RETURN.
          ENDIF.
          "the code itself may hold a bar: the last field of SPLIT takes the rest
          APPEND VALUE #( key = |{ lv_unit }!{ lv_word }| code = condense( lv_code ) ) TO mt_places.

        WHEN 'last'.
          lv_rest = condense( lv_rest ).
          IF lv_unit IS INITIAL OR lv_rest IS INITIAL OR lv_rest CN '0123456789'.
            rv_error = |Not a line of a unit: { lv_line }|.
            RETURN.
          ENDIF.
          APPEND VALUE #( name = lv_unit value = lv_rest ) TO mt_last.

        WHEN 'expect'.
          APPEND VALUE #( name = to_upper( condense( lv_rest ) ) ) TO mt_expected.

        WHEN 'good'.
          SPLIT condense( lv_rest ) AT ` ` INTO TABLE lt_words.
          IF lines( lt_words ) <> 4.
            rv_error = |Not a line of a right run: { lv_line }|.
            RETURN.
          ENDIF.
          CLEAR ls_good.
          ls_good-frame = lt_words[ 1 ].
          ls_good-seq = lt_words[ 2 ].
          ls_good-enters = boolc( lt_words[ 3 ] = 'X' ).
          ls_good-key = lt_words[ 4 ].
          APPEND ls_good TO mt_good ASSIGNING <good>.

        WHEN '='.
          IF <good> IS NOT ASSIGNED.
            rv_error = |A value without its statement: { lv_line }|.
            RETURN.
          ENDIF.
          CLEAR lv_code.
          SPLIT lv_rest AT ` ` INTO lv_word lv_code.
          APPEND VALUE #( name = lv_word value = lv_code ) TO <good>-vals.

        WHEN OTHERS.
          rv_error = |Not a line of a path: { lv_line }|.
          RETURN.
      ENDCASE.
    ENDLOOP.

    IF lv_started = abap_false.
      rv_error = |No path: the text has no line { c_header }|.
    ELSEIF mt_places IS INITIAL OR mt_vars IS INITIAL.
      rv_error = `The path is empty`.
    ENDIF.

  ENDMETHOD.


  METHOD has_good.

    rv_good = boolc( mt_good IS NOT INITIAL ).

  ENDMETHOD.


  METHOD text.

    DATA lv_unit TYPE string.
    DATA lv_line TYPE string.
    DATA lv_last TYPE string.

    APPEND c_header TO rt_text.
    APPEND |value { mv_value }| TO rt_text.
    LOOP AT mt_places INTO DATA(ls_place).
      FIND FIRST OCCURRENCE OF REGEX `^(.*)!(\d+)$` IN ls_place-key SUBMATCHES lv_unit lv_line.
      IF lv_unit <> lv_last.
        lv_last = lv_unit.
        APPEND |unit { lv_unit }| TO rt_text.
        LOOP AT mt_vars INTO DATA(ls_var) WHERE name = lv_unit.
          APPEND |vars { ls_var-value }| TO rt_text.
        ENDLOOP.
        READ TABLE mt_last INTO DATA(ls_last) WITH KEY name = lv_unit.
        IF sy-subrc = 0.
          APPEND |last { ls_last-value }| TO rt_text.
        ENDIF.
      ENDIF.
      APPEND |line { lv_line } \| { ls_place-code }| TO rt_text.
    ENDLOOP.
    LOOP AT mt_expected INTO DATA(ls_expected).
      APPEND |expect { ls_expected-name }| TO rt_text.
    ENDLOOP.
    IF i_good = abap_false.
      RETURN.
    ENDIF.
    LOOP AT mt_good INTO DATA(ls_good).
      APPEND |good { ls_good-frame } { ls_good-seq } { COND string( WHEN ls_good-enters = abap_true THEN `X` ELSE `-` ) } { ls_good-key }| TO rt_text.
      LOOP AT ls_good-vals INTO DATA(ls_val).
        APPEND |= { ls_val-name } { ls_val-value }| TO rt_text.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD start.

    CLEAR: mt_frames, mt_differs, mt_log, mv_steps, mv_jumps, mv_stops, mv_stuck, mv_recorded, mt_reasoning, mv_same.
    DATA(ls_position) = position( ).
    READ TABLE mt_vars WITH KEY name = ls_position-unit TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      rv_error = |The path does not go through { ls_position-unit }. Start in the block the value is calculated in|.
      RETURN.
    ENDIF.
    APPEND VALUE #( id = `1` level = depth( ) ) TO mt_frames.

  ENDMETHOD.


  METHOD record.

    DATA(lv_error) = start( ).
    IF lv_error IS NOT INITIAL.
      log( lv_error ).
      reason( lv_error ).
      rv_end = c_end-error.
      RETURN.
    ENDIF.
    CLEAR mt_good.
    mv_record = abap_true.
    rv_end = walk( ).
    IF rv_end = c_end-recorded.
      reason( |This is the right run: I kept the values of { mv_stops } statements that can influence { mv_value }.| ).
    ENDIF.

  ENDMETHOD.


  METHOD search.

    DATA(lv_error) = start( ).
    IF lv_error IS NOT INITIAL.
      log( lv_error ).
      reason( lv_error ).
      rv_end = c_end-error.
      RETURN.
    ENDIF.
    reason( |I look for the statement that makes { mv_value } differ. I run each statement that can influence it and compare the values with the right run.| ).
    mv_record = abap_false.
    rv_end = walk( ).

  ENDMETHOD.


  METHOD go_on.

    DATA lv_component TYPE string.

    IF i_step IS SUPPLIED.
      mv_recorded = i_step.
    ENDIF.
    reason( |{ differing_names( ) }: you said this difference is as it should be. I go on and do not stop at it again.| ).
    LOOP AT mt_differs INTO DATA(ls_differs).
      "a component keeps its name on the way through the calls, its structure does not
      FIND FIRST OCCURRENCE OF REGEX `-([^-]+)$` IN ls_differs-name SUBMATCHES lv_component.
      IF sy-subrc = 0.
        ls_differs-name = |*-{ lv_component }|.
      ENDIF.
      APPEND ls_differs TO mt_expected.
      log( |EXPECTED: { ls_differs-name }| ).
    ENDLOOP.
    CLEAR mt_differs.
    rv_end = walk( ).

  ENDMETHOD.


  METHOD walk.

    DATA ls_good     TYPE ts_good.
    DATA ls_position TYPE ts_position.
    DATA lt_kept     TYPE tt_kept.
    DATA lv_key      TYPE string.
    DATA lv_depth    TYPE i.
    DATA lv_error    TYPE string.
    DATA lv_child    TYPE string.
    DATA ls_last     TYPE ts_pair.
    FIELD-SYMBOLS <frame> TYPE ts_frame.
    FIELD-SYMBOLS <place> TYPE ts_place.

    DO.
      IF ended( ) = abap_true OR mt_frames IS INITIAL.
        rv_end = block_over( ).
        RETURN.
      ENDIF.
      READ TABLE mt_frames INDEX lines( mt_frames ) ASSIGNING <frame>.
      IF mv_limit > 0 AND mv_steps >= mv_limit.
        log( |Stopped after { mv_steps } steps| ).
        tell_same( ).
        reason( |I stopped after { mv_steps } steps, the limit, before the path was over. There is no result.| ).
        rv_end = c_end-limit.
        RETURN.
      ENDIF.

      lv_depth = depth( ).
      IF lv_depth < <frame>-level.
        "this block is over; its caller goes on, if it belongs to the walk
        DELETE mt_frames INDEX lines( mt_frames ).
        CONTINUE.
      ENDIF.
      IF lv_depth > <frame>-level.
        "a break-point inside a call that was to run in one go
        step( cl_tpda_script_debugger_ctrl=>debug_step_out ).
        CONTINUE.
      ENDIF.

      ls_position = position( ).
      IF <frame>-pending = abap_true.
        "back from the call: the debugger may stand on its statement once more
        CLEAR <frame>-pending.
        IF ls_position-line = <frame>-at-line.
          step( cl_tpda_script_debugger_ctrl=>debug_step_over ).
        ENDIF.
        IF mv_record = abap_true.
          CLEAR ls_good.
          ls_good-frame = <frame>-id.
          ls_good-seq = <frame>-seq.
          ls_good-key = <frame>-key.
          ls_good-enters = abap_true.
          IF ended( ) = abap_false AND depth( ) = <frame>-level.
            ls_good-vals = values( <frame>-at-unit ).
          ENDIF.
          APPEND ls_good TO mt_good.
        ELSEIF ended( ) = abap_false AND depth( ) = <frame>-level.
          READ TABLE mt_good INTO ls_good WITH KEY frame = <frame>-id seq = <frame>-seq.
          compare( is_good = ls_good i_unit = <frame>-at-unit ).
          IF mt_differs IS NOT INITIAL.
            log( |FOUND: { <frame>-key }. Nothing on the path inside its call explains it| ).
            reason( |The call in { statement( <frame>-key ) } is over. What I compared inside it was the same or as you expect, and still { differences( ) } | &&
                    COND string( WHEN mt_expected IS INITIAL
                                 THEN `So this call makes the difference, with something that is not on the path.`
                                 ELSE `So the difference comes out of this call: from what is as you expect, or from something that is not on the path.` ) ).
            rv_end = c_end-found.
            RETURN.
          ENDIF.
        ENDIF.
        CONTINUE.
      ENDIF.

      lv_key = |{ ls_position-unit }!{ ls_position-line }|.
      READ TABLE mt_places WITH KEY key = lv_key ASSIGNING <place>.
      IF sy-subrc <> 0.
        IF lines( mt_frames ) = 1.
          READ TABLE mt_last INTO ls_last WITH KEY name = ls_position-unit.
          IF sy-subrc = 0 AND ls_position-line > ls_last-value.
            rv_end = block_over( ).
            RETURN.
          ENDIF.
        ENDIF.
        step( cl_tpda_script_debugger_ctrl=>debug_step_over ).
        CONTINUE.
      ENDIF.
      IF <place>-checked = abap_false.
        <place>-checked = abap_true.
        IF <place>-code IS NOT INITIAL AND source_line( ls_position ) <> <place>-code.
          log( |{ lv_key } reads now: { source_line( ls_position ) }. The path was made for: { <place>-code }| ).
          tell_same( ).
          reason( |{ lv_key } is not the statement the path was made for: the code has changed. Copy the path again.| ).
          rv_end = c_end-error.
          RETURN.
        ENDIF.
      ENDIF.
      <frame>-seq = <frame>-seq + 1.
      <frame>-at = ls_position.
      <frame>-key = lv_key.
      mv_stops = mv_stops + 1.
      lv_child = |{ <frame>-id }/{ <frame>-seq }|.

      IF mv_record = abap_true.
        lv_depth = <frame>-level.
        IF enter( i_level = lv_depth is_position = ls_position ) = abap_true.
          <frame>-pending = abap_true.
          APPEND VALUE #( id = lv_child level = depth( ) ) TO mt_frames.
          CONTINUE.
        ENDIF.
        CLEAR ls_good.
        ls_good-frame = <frame>-id.
        ls_good-seq = <frame>-seq.
        ls_good-key = lv_key.
        IF ended( ) = abap_false AND depth( ) = <frame>-level.
          ls_good-vals = values( ls_position-unit ).
        ENDIF.
        APPEND ls_good TO mt_good.
        CONTINUE.
      ENDIF.

      CLEAR ls_good.
      READ TABLE mt_good INTO ls_good WITH KEY frame = <frame>-id seq = <frame>-seq.
      IF ls_good-key <> lv_key.
        log( |{ lv_key }: the right run went to { COND string( WHEN ls_good-key IS INITIAL THEN `the end of the block` ELSE ls_good-key ) }| ).
        log( |FOUND: { COND string( WHEN <frame>-last IS INITIAL THEN lv_key ELSE <frame>-last ) } decided otherwise than in the right run| ).
        tell_same( ).
        reason( |The program went to { statement( lv_key ) }; the right run went to { COND string( WHEN ls_good-key IS INITIAL THEN `the end of the block` ELSE statement( ls_good-key ) ) }. | &&
                |The last statement both runs share is { COND string( WHEN <frame>-last IS INITIAL THEN `the start of this block` ELSE statement( <frame>-last ) ) }: | &&
                |the ways part there, and the values on the path do not say why.| ).
        rv_end = c_end-parted.
        RETURN.
      ENDIF.
      IF ls_good-enters = abap_true.
        lt_kept = keep( ls_position-unit ).
      ENDIF.
      step( cl_tpda_script_debugger_ctrl=>debug_step_over ).
      <frame>-last = lv_key.
      CLEAR mt_differs.
      IF ended( ) = abap_false AND depth( ) = <frame>-level.
        compare( is_good = ls_good i_unit = ls_position-unit ).
      ENDIF.
      IF mt_differs IS INITIAL.
        log( |{ lv_key } same| ).
        mv_same = mv_same + 1.
        ms_same = VALUE #( step = mv_recorded text = lv_key ).
        CONTINUE.
      ENDIF.
      tell_same( ).
      IF ls_good-enters = abap_false.
        log( |FOUND: { lv_key }| ).
        reason( |{ statement( lv_key ) }: { differences( ) } | &&
                |No call of the path is in this statement, and what I compared before it was the same or as you expect. So this statement makes the difference.| ).
        rv_end = c_end-found.
        RETURN.
      ENDIF.

      DATA(lv_seen) = mv_recorded.
      put_back( it_kept = lt_kept i_unit = ls_position-unit ).
      lv_error = jump( ls_position ).
      IF lv_error IS NOT INITIAL.
        log( |Cannot jump back: { lv_error }| ).
        log( |FOUND: { lv_key }, its call was not looked into| ).
        reason( i_step = lv_seen
                i_text = |{ statement( lv_key ) }: { differences( ) } | &&
                |I could not go back to look into its call: { lv_error }. The difference comes from this statement or from what it calls.| ).
        rv_end = c_end-found.
        RETURN.
      ENDIF.
      mv_jumps = mv_jumps + 1.
      log( |  back at { lv_key }, going into its call| ).
      reason( i_step = lv_seen
              i_text = |{ statement( lv_key ) }: { differences( ) } | &&
              |The statement calls code of the path. I put the variables back, returned to it and go into the call to see where the difference begins.| ).
      lv_depth = <frame>-level.
      IF enter( i_level = lv_depth is_position = ls_position ) = abap_false.
        log( |FOUND: { lv_key }, its call could not be entered| ).
        reason( |I could not go into the call of { statement( lv_key ) }. The difference comes from this statement or from what it calls.| ).
        rv_end = c_end-found.
        RETURN.
      ENDIF.
      <frame>-pending = abap_true.
      CLEAR mt_differs.
      APPEND VALUE #( id = lv_child level = depth( ) ) TO mt_frames.
    ENDDO.

  ENDMETHOD.


  METHOD block_over.

    IF mv_record = abap_true.
      rv_end = c_end-recorded.
      RETURN.
    ENDIF.
    rv_end = c_end-nothing.
    tell_same( ).
    IF mt_expected IS INITIAL.
      reason( |The path is over in this block and no value on it differs from the right run. The path does not explain why { mv_value } is wrong.| ).
    ELSE.
      reason( |The path is over in this block. The only differences on it are those that are as they should be. The path does not explain why { mv_value } is wrong.| ).
    ENDIF.

  ENDMETHOD.


  METHOD enter.

    "a statement can have several calls: one that is not on the path is left again
    DO.
      step( cl_tpda_script_debugger_ctrl=>debug_step_into ).
      IF ended( ) = abap_true OR depth( ) <= i_level.
        RETURN.
      ENDIF.
      READ TABLE mt_vars WITH KEY name = position( )-unit TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        rv_entered = abap_true.
        RETURN.
      ENDIF.
      WHILE ended( ) = abap_false AND depth( ) > i_level.
        step( cl_tpda_script_debugger_ctrl=>debug_step_out ).
      ENDWHILE.
      IF ended( ) = abap_true OR depth( ) < i_level OR position( )-line <> is_position-line.
        RETURN.
      ENDIF.
    ENDDO.

  ENDMETHOD.


  METHOD values.

    LOOP AT mt_vars INTO DATA(ls_var) WHERE name = i_unit.
      APPEND VALUE #( name = ls_var-value value = read_value( ls_var-value ) ) TO rt_vals.
    ENDLOOP.

  ENDMETHOD.


  METHOD compare.

    DATA ls_differs TYPE ts_expected.

    CLEAR mt_differs.
    DATA(lt_vals) = values( i_unit ).
    LOOP AT lt_vals INTO DATA(ls_val).
      READ TABLE is_good-vals INTO DATA(ls_right) WITH KEY name = ls_val-name.
      IF sy-subrc <> 0 OR ls_right-value = ls_val-value.
        CONTINUE.
      ENDIF.
      ls_differs-name = ls_val-name.
      ls_differs-bad = ls_val-value.
      ls_differs-good = ls_right-value.
      IF is_expected( ls_differs ) = abap_false.
        APPEND ls_differs TO mt_differs.
      ENDIF.
    ENDLOOP.
    IF mt_differs IS NOT INITIAL.
      log( |{ is_good-key } DIFFERS| ).
      LOOP AT mt_differs INTO ls_differs.
        log( |  { ls_differs-name } = { ls_differs-bad }| ).
        log( |  right: { ls_differs-good }| ).
      ENDLOOP.
    ENDIF.

  ENDMETHOD.


  METHOD is_expected.

    LOOP AT mt_expected INTO DATA(ls_expected).
      "the same pair of values under another name is the same difference; a flag says too little for that
      IF is_differs-name CP ls_expected-name
      OR ( strlen( ls_expected-bad ) > 2 AND ls_expected-bad = is_differs-bad AND ls_expected-good = is_differs-good ).
        rv_expected = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD log.

    IF mv_recorded > 0.
      APPEND |#{ mv_recorded } { i_text }| TO mt_log.
    ELSE.
      APPEND i_text TO mt_log.
    ENDIF.

  ENDMETHOD.


  METHOD reason.

    APPEND VALUE #( step = COND i( WHEN i_step > 0 THEN i_step ELSE mv_recorded ) text = i_text ) TO mt_reasoning.

  ENDMETHOD.


  METHOD tell_same.

    IF mv_same = 1.
      ms_same-text = |{ statement( ms_same-text ) } gave the same values as in the right run.|.
      APPEND ms_same TO mt_reasoning.
    ELSEIF mv_same > 1.
      ms_same-text = |{ mv_same } statements up to { statement( ms_same-text ) } gave the same values as in the right run.|.
      APPEND ms_same TO mt_reasoning.
    ENDIF.
    CLEAR: mv_same, ms_same.

  ENDMETHOD.


  METHOD statement.

    rv_text = i_key.
    READ TABLE mt_places INTO DATA(ls_place) WITH KEY key = i_key.
    IF sy-subrc = 0 AND ls_place-code IS NOT INITIAL.
      rv_text = |{ i_key } "{ ls_place-code }"|.
    ENDIF.

  ENDMETHOD.


  METHOD differences.

    DATA lv_rest TYPE i.

    LOOP AT mt_differs INTO DATA(ls_differs) TO 3.
      rv_text = |{ rv_text }{ ls_differs-name } is { COND string( WHEN ls_differs-bad IS INITIAL THEN `empty here` ELSE ls_differs-bad ) }, | &&
                |the right run had { COND string( WHEN ls_differs-good IS INITIAL THEN `an empty value` ELSE ls_differs-good ) }. |.
    ENDLOOP.
    lv_rest = lines( mt_differs ) - 3.
    IF lv_rest > 0.
      rv_text = |{ rv_text }{ lv_rest } more differ. |.
    ENDIF.
    rv_text = condense( val = rv_text del = ` ` ).

  ENDMETHOD.


  METHOD differing_names.

    LOOP AT mt_differs INTO DATA(ls_differs).
      rv_names = |{ rv_names }{ COND string( WHEN rv_names IS INITIAL THEN `` ELSE `, ` ) }{ ls_differs-name }|.
    ENDLOOP.

  ENDMETHOD.


  METHOD short.

    "one line of the clipboard; of a longer value only its beginning is shown, the digest tells it from another
    CONSTANTS lc_length TYPE i VALUE 200.
    DATA lv_hash TYPE string.

    rv_value = replace( val = i_value regex = `[\r\n\t]` with = ` ` occ = 0 ).
    IF strlen( rv_value ) <= lc_length.
      rv_value = condense( val = rv_value del = ` ` ).
      RETURN.
    ENDIF.
    TRY.
        cl_abap_message_digest=>calculate_hash_for_char( EXPORTING if_data = i_value IMPORTING ef_hashstring = lv_hash ).
      CATCH cx_abap_message_digest INTO DATA(lx_digest).
        lv_hash = lx_digest->get_text( ).
    ENDTRY.
    rv_value = |{ rv_value(lc_length) }... { strlen( i_value ) } characters { lv_hash }|.

  ENDMETHOD.


  METHOD position.

    DATA ls_info TYPE tpda_scr_prg_info.

    TRY.
        cl_tpda_script_abapdescr=>get_abap_src_info( IMPORTING p_prg_info = ls_info ).
      CATCH cx_static_check cx_dynamic_check.
        RETURN.
    ENDTRY.
    rs_position-program = ls_info-program.
    rs_position-include = ls_info-include.
    rs_position-line = ls_info-line.
    rs_position-unit = ls_info-include.
    IF strlen( rs_position-unit ) > 30 AND rs_position-unit+30(2) = 'CM'.
      "a method of a global class: the include has a number, not its name
      rs_position-unit = |{ replace( val = rs_position-unit(30) sub = `=` with = `` occ = 0 ) }!{ ls_info-eventname }|.
    ELSE.
      rs_position-unit = |{ replace( val = rs_position-unit sub = `=` with = `` occ = 0 ) }!{ ls_info-eventname }|.
    ENDIF.

  ENDMETHOD.


  METHOD depth.

    TRY.
        rv_depth = lines( cl_tpda_script_abapdescr=>get_abap_stack( ) ).
      CATCH cx_static_check cx_dynamic_check.
        CLEAR rv_depth.
    ENDTRY.

  ENDMETHOD.


  METHOD step.

    mv_steps = mv_steps + 1.
    mo_debugger->debug_command( i_command ).
    IF mo_debugger->is_step IS INITIAL.
      "the program is over, or the debugger refuses the step: asking again would not help
      mv_stuck = abap_true.
      RETURN.
    ENDIF.
    mv_recorded = mo_debugger->path_step( ).

  ENDMETHOD.


  METHOD ended.

    rv_ended = boolc( mo_debugger->mv_ended = abap_true OR mv_stuck = abap_true ).

  ENDMETHOD.


  METHOD jump.

    DATA ls_source TYPE tpda_src_info.

    ls_source-program = is_position-program.
    ls_source-include = is_position-include.
    ls_source-line = is_position-line.
    TRY.
        NEW cl_tpda_script_debugger_ctrl( )->jump_to_statement( ls_source ).
      CATCH cx_tpda_scr_rtctrl_status ##NO_HANDLER.
        "says why the program stands, as after a step
      CATCH cx_static_check cx_dynamic_check INTO DATA(lx_jump).
        rv_error = lx_jump->get_text( ).
        RETURN.
    ENDTRY.
    IF position( )-line <> is_position-line.
      rv_error = |the program stands at line { position( )-line }|.
    ENDIF.
    mv_recorded = mo_debugger->path_step( ).

  ENDMETHOD.


  METHOD source_line.

    DATA lt_source TYPE string_table.
    DATA lv_line TYPE string.

    READ REPORT is_position-include INTO lt_source.
    READ TABLE lt_source INDEX is_position-line INTO lv_line.
    rv_line = condense( lv_line ).

  ENDMETHOD.


  METHOD read_value.

    DATA lt_kept  TYPE tt_kept.
    DATA lv_value TYPE string.
    DATA lv_none  TYPE string.

    collect( EXPORTING i_name = i_name i_objects = abap_false CHANGING ct_kept = lt_kept ).
    LOOP AT lt_kept INTO DATA(ls_kept).
      CASE ls_kept-kind.
        WHEN 'T'.
          LOOP AT ls_kept-rows INTO DATA(lt_cells).
            lv_value = |{ lv_value }[{ concat_lines_of( table = lt_cells sep = `,` ) }]|.
          ENDLOOP.
        WHEN 'R'.
          "one instance is not another, its class is what counts
          SPLIT ls_kept-value AT `*` INTO lv_none lv_value.
        WHEN OTHERS.
          lv_value = lv_value && ls_kept-value.
      ENDCASE.
    ENDLOOP.
    rv_value = short( lv_value ).

  ENDMETHOD.


  METHOD collect.

    FIELD-SYMBOLS <rows> TYPE ANY TABLE.
    FIELD-SYMBOLS <row>  TYPE any.
    FIELD-SYMBOLS <cell> TYPE any.
    DATA ls_kept    TYPE ts_kept.
    DATA lt_cells   TYPE string_table.
    DATA lo_struct  TYPE REF TO cl_tpda_script_structdescr.
    DATA lo_table   TYPE REF TO cl_tpda_script_tabledescr.
    DATA lo_ref     TYPE REF TO cl_tpda_script_orefdescr.
    DATA lo_object  TYPE REF TO cl_tpda_script_objectdescr.
    DATA lo_string  TYPE REF TO cl_tpda_script_stringdescr.
    DATA lr_clone   TYPE REF TO data.
    DATA lv_class   TYPE string.

    ls_kept-name = i_name.
    TRY.
        DATA(lv_type) = cl_tpda_script_data_descr=>get_quick_info( i_name )-metatype.
        CASE lv_type.
          WHEN cl_tpda_script_data_descr=>mt_struct.
            lo_struct ?= cl_tpda_script_data_descr=>factory( i_name ).
            lo_struct->components( IMPORTING p_components_it = DATA(lt_components) ).
            LOOP AT lt_components INTO DATA(ls_component).
              collect( EXPORTING i_name = |{ i_name }-{ ls_component-compname }| i_objects = i_objects CHANGING ct_kept = ct_kept ).
            ENDLOOP.
            RETURN.

          WHEN cl_tpda_script_data_descr=>mt_tab.
            lo_table ?= cl_tpda_script_data_descr=>factory( i_name ).
            ls_kept-kind = 'T'.
            DATA(lv_lines) = lo_table->linecnt( ).
            IF mv_table_rows >= 0 AND lv_lines > mv_table_rows.
              ls_kept-kind = '-'.
              ls_kept-value = |{ lv_lines } rows|.
            ELSEIF lv_lines > 0.
              lr_clone = lo_table->string_clone( ).
              ASSIGN lr_clone->* TO <rows>.
              LOOP AT <rows> ASSIGNING <row>.
                CLEAR lt_cells.
                DO.
                  ASSIGN COMPONENT sy-index OF STRUCTURE <row> TO <cell>.
                  IF sy-subrc <> 0.
                    EXIT.
                  ENDIF.
                  APPEND |{ <cell> }| TO lt_cells.
                ENDDO.
                IF lt_cells IS INITIAL.
                  APPEND |{ <row> }| TO lt_cells.
                ENDIF.
                APPEND lt_cells TO ls_kept-rows.
              ENDLOOP.
            ENDIF.

          WHEN cl_tpda_script_data_descr=>mt_objref.
            lo_ref ?= cl_tpda_script_data_descr=>factory( i_name ).
            ls_kept-kind = 'R'.
            ls_kept-value = lo_ref->instancename( ).
            APPEND ls_kept TO ct_kept.
            "the attributes of own classes; standard ones, such as a control, are left alone
            FIND FIRST OCCURRENCE OF REGEX `([^=\\]+)\}?$` IN ls_kept-value SUBMATCHES lv_class.
            IF i_objects = abap_true AND ls_kept-value NS 'INITIAL'
            AND ( lv_class CP 'Z*' OR lv_class CP 'Y*' OR lv_class CP 'LCL*' OR lv_class CP '/*' ).
              lo_object ?= cl_tpda_script_data_descr=>factory( ls_kept-value ).
              DATA(lt_attributes) = lo_object->attributes( ).
              LOOP AT lt_attributes INTO DATA(ls_attribute) WHERE name <> 'ME'.
                collect( EXPORTING i_name = |{ i_name }->{ ls_attribute-name }| i_objects = abap_false CHANGING ct_kept = ct_kept ).
              ENDLOOP.
            ENDIF.
            RETURN.

          WHEN cl_tpda_script_data_descr=>mt_string.
            lo_string ?= cl_tpda_script_data_descr=>factory( i_name ).
            ls_kept-kind = 'S'.
            ls_kept-value = lo_string->value( ).

          WHEN cl_tpda_script_data_descr=>mt_simple.
            ls_kept-kind = 'S'.
            ls_kept-value = cl_tpda_script_data_descr=>get_simple_value( i_name ).

          WHEN OTHERS.
            ls_kept-kind = '-'.
            ls_kept-value = `a data reference`.
        ENDCASE.
      CATCH cx_static_check cx_dynamic_check INTO DATA(lx_read).
        ls_kept-kind = '-'.
        ls_kept-value = lx_read->get_text( ).
    ENDTRY.
    APPEND ls_kept TO ct_kept.

  ENDMETHOD.


  METHOD keep.

    DATA lt_names TYPE string_table.
    DATA lv_name  TYPE string.
    DATA lv_rest  TYPE string.

    DATA(lt_locals) = cl_tpda_script_data_descr=>locals( ).
    LOOP AT lt_locals INTO DATA(ls_local) WHERE name <> 'SY' AND name <> 'SYST'.
      APPEND to_upper( ls_local-name ) TO lt_names.
    ENDLOOP.
    "an event block has no locals: what the path names is global there
    LOOP AT mt_vars INTO DATA(ls_var) WHERE name = i_unit.
      SPLIT ls_var-value AT `-` INTO lv_name lv_rest.
      IF lv_name <> 'SY'.
        APPEND lv_name TO lt_names.
      ENDIF.
    ENDLOOP.
    SORT lt_names.
    DELETE ADJACENT DUPLICATES FROM lt_names.
    LOOP AT lt_names INTO lv_name.
      collect( EXPORTING i_name = lv_name CHANGING ct_kept = rt_kept ).
    ENDLOOP.

  ENDMETHOD.


  METHOD put_back.

    DATA lt_new   TYPE tpda_scr_change_itab_it.
    DATA lv_not   TYPE string.

    DATA(lt_now) = keep( i_unit ).
    LOOP AT it_kept INTO DATA(ls_old).
      READ TABLE lt_now INTO DATA(ls_now) WITH KEY name = ls_old-name.
      IF sy-subrc <> 0 OR ( ls_now-value = ls_old-value AND ls_now-rows = ls_old-rows ).
        CONTINUE.
      ENDIF.
      TRY.
          CASE ls_old-kind.
            WHEN 'S'.
              cl_tpda_script_data_descr=>change_value( p_new_value = ls_old-value p_varname = ls_old-name ).
              log( |  put back { ls_old-name }: { short( ls_now-value ) } -> { short( ls_old-value ) }| ).
            WHEN 'T'.
              cl_tpda_script_tabledescr=>free( ls_old-name ).
              LOOP AT ls_old-rows INTO DATA(lt_cells).
                CLEAR lt_new.
                LOOP AT lt_cells INTO DATA(lv_cell).
                  APPEND VALUE #( compnr = sy-tabix value = lv_cell ) TO lt_new.
                ENDLOOP.
                cl_tpda_script_tabledescr=>append_line( p_new_values_it = lt_new p_table_name = ls_old-name ).
              ENDLOOP.
              log( |  put back { ls_old-name }: { lines( ls_now-rows ) } -> { lines( ls_old-rows ) } rows| ).
            WHEN OTHERS.
              log( |  NOT put back { ls_old-name }: { ls_now-value }, was { ls_old-value }| ).
              lv_not = |{ lv_not } { ls_old-name }|.
          ENDCASE.
        CATCH cx_static_check cx_dynamic_check INTO DATA(lx_change).
          log( |  NOT put back { ls_old-name }: { lx_change->get_text( ) }| ).
          lv_not = |{ lv_not } { ls_old-name }|.
      ENDTRY.
    ENDLOOP.
    IF lv_not IS NOT INITIAL.
      reason( |I could not put back{ lv_not }. The second run of this call may start from other values than the first.| ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
