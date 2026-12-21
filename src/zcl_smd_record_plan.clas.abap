"! What a recording steps into, and what it runs in one go.
"!
"! Pure decisions, no debugger: the caller gives the line it stands on and
"! its stack level, the plan answers with the step to make. An address is
"! the place of a call - include and line as the stack names them - so the
"! same method can be skipped at one place and recorded at another.
"!
"! The text of a plan, as an assistant writes it:
"!   smd-plan/1
"!   depth 0
"!   steps 3000
"!   skip ZCL_ORDER=====================CM003 120 | lo_log->write( ls_item ).
"!   deep ZCL_ORDER=====================CM003 450 1 | ls_price = lo_calc->get( ls_item ).
CLASS zcl_smd_record_plan DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    CONSTANTS c_header TYPE string VALUE 'smd-plan/1' ##NO_TEXT.
    CONSTANTS c_all TYPE i VALUE -1 .

    TYPES: BEGIN OF ts_entry,
             action  TYPE string,  " SKIP or DEEP
             include TYPE string,
             line    TYPE i,
             depth   TYPE i,       " DEEP: levels recorded below the call
             code    TYPE string,  " the line as it was recorded, may be empty
           END OF ts_entry,
           tt_entries TYPE STANDARD TABLE OF ts_entry WITH EMPTY KEY.

    DATA mt_entries TYPE tt_entries READ-ONLY .
    "! The depth and the step limit the plan asks for; the flags say whether
    "! it names them at all.
    DATA mv_depth TYPE i READ-ONLY .
    DATA mv_has_depth TYPE abap_bool READ-ONLY .
    DATA mv_steps TYPE i READ-ONLY .
    DATA mv_has_steps TYPE abap_bool READ-ONLY .
    DATA mt_text TYPE string_table READ-ONLY .

    "! True when the text holds a plan at all.
    CLASS-METHODS has_plan
      IMPORTING it_lines       TYPE string_table
      RETURNING VALUE(rv_plan) TYPE abap_bool .
    "! The rules an assistant needs to read a limited recording and to ask
    "! for the next one.
    CLASS-METHODS guide
      RETURNING VALUE(rt_text) TYPE string_table .
    "! Takes over a plan. An error leaves the plan that is active alone.
    METHODS load
      IMPORTING it_lines        TYPE string_table
      RETURNING VALUE(rv_error) TYPE string .
    "! The addresses against the active source: a line that reads otherwise
    "! now is not the call the plan was made for.
    METHODS check_source
      RETURNING VALUE(rv_error) TYPE string .
    METHODS clear .
    METHODS is_active
      RETURNING VALUE(rv_active) TYPE abap_bool .
    "! A new run: no call is open any more.
    METHODS reset .
    "! The step to make from a line: F5, F6 or F7.
    METHODS decide
      IMPORTING i_include      TYPE clike
                i_line         TYPE i
                i_level        TYPE i
                i_base         TYPE i
                i_depth        TYPE i
      RETURNING VALUE(rv_step) TYPE string .

  PROTECTED SECTION.
  PRIVATE SECTION.

    " A DEEP call that was stepped into: its own limit holds below LEVEL.
    TYPES: BEGIN OF ts_open,
             level TYPE i,
             limit TYPE i,
           END OF ts_open.

    DATA mt_open TYPE STANDARD TABLE OF ts_open WITH EMPTY KEY .

    CLASS-METHODS number
      IMPORTING i_text      TYPE string
      EXPORTING e_value     TYPE i
                e_ok        TYPE abap_bool .
ENDCLASS.



CLASS zcl_smd_record_plan IMPLEMENTATION.


  METHOD has_plan.

    LOOP AT it_lines INTO DATA(lv_line).
      IF to_lower( condense( lv_line ) ) = c_header.
        rv_plan = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD number.

    CLEAR: e_value, e_ok.
    IF i_text IS NOT INITIAL AND i_text CO '0123456789' AND strlen( i_text ) <= 6.
      e_value = i_text.
      e_ok = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD load.

    DATA lt_entries   TYPE tt_entries.
    DATA lt_text      TYPE string_table.
    DATA lt_words     TYPE string_table.
    DATA ls_entry     TYPE ts_entry.
    DATA lv_started   TYPE abap_bool.
    DATA lv_depth     TYPE i.
    DATA lv_has_depth TYPE abap_bool.
    DATA lv_steps     TYPE i.
    DATA lv_has_steps TYPE abap_bool.
    DATA lv_ok        TYPE abap_bool.
    DATA lv_head      TYPE string.
    DATA lv_code      TYPE string.
    DATA lv_word      TYPE string.
    DATA lv_offset    TYPE i.

    LOOP AT it_lines INTO DATA(lv_raw).
      DATA(lv_line) = condense( lv_raw ).
      IF lv_started = abap_false.
        "an answer may say something before the plan
        IF to_lower( lv_line ) = c_header.
          lv_started = abap_true.
          APPEND lv_line TO lt_text.
        ENDIF.
        CONTINUE.
      ENDIF.
      IF lv_line IS INITIAL.
        CONTINUE.
      ENDIF.
      "the end of the code block the plan came in
      IF strlen( lv_line ) >= 3 AND lv_line(3) = '```'.
        EXIT.
      ENDIF.

      CLEAR: ls_entry, lv_code, lt_words.
      lv_head = lv_line.
      FIND FIRST OCCURRENCE OF '|' IN lv_line MATCH OFFSET lv_offset.
      IF sy-subrc = 0.
        lv_head = lv_line(lv_offset).
        lv_offset = lv_offset + 1.
        lv_code = condense( lv_line+lv_offset ).
      ENDIF.
      SPLIT condense( lv_head ) AT ` ` INTO TABLE lt_words.
      READ TABLE lt_words INDEX 1 INTO lv_word.
      lv_word = to_upper( lv_word ).

      CASE lv_word.
        WHEN 'DEPTH' OR 'STEPS'.
          DATA lv_number TYPE i.
          DATA lv_value TYPE string.
          CLEAR lv_value.
          READ TABLE lt_words INDEX 2 INTO lv_value.
          IF lv_word = 'DEPTH' AND to_upper( lv_value ) = 'ALL'.
            lv_number = c_all.
            lv_ok = abap_true.
          ELSE.
            number( EXPORTING i_text = lv_value IMPORTING e_value = lv_number e_ok = lv_ok ).
          ENDIF.
          IF lv_ok = abap_false OR lines( lt_words ) <> 2.
            rv_error = |Not a number: { lv_line }|.
            RETURN.
          ENDIF.
          IF lv_word = 'DEPTH'.
            lv_depth = lv_number.
            lv_has_depth = abap_true.
          ELSE.
            lv_steps = lv_number.
            lv_has_steps = abap_true.
          ENDIF.

        WHEN 'SKIP' OR 'DEEP'.
          ls_entry-action = lv_word.
          ls_entry-code = lv_code.
          ls_entry-depth = 1.
          READ TABLE lt_words INDEX 2 INTO ls_entry-include.
          ls_entry-include = to_upper( ls_entry-include ).
          CLEAR lv_value.
          READ TABLE lt_words INDEX 3 INTO lv_value.
          number( EXPORTING i_text = lv_value IMPORTING e_value = ls_entry-line e_ok = lv_ok ).
          IF lv_ok = abap_true AND lv_word = 'DEEP' AND lines( lt_words ) = 4.
            READ TABLE lt_words INDEX 4 INTO lv_value.
            number( EXPORTING i_text = lv_value IMPORTING e_value = ls_entry-depth e_ok = lv_ok ).
          ELSEIF lines( lt_words ) <> 3.
            lv_ok = abap_false.
          ENDIF.
          IF lv_ok = abap_false OR ls_entry-line < 1 OR ls_entry-depth < 1.
            rv_error = |Expected { to_lower( lv_word ) } INCLUDE LINE: { lv_line }|.
            RETURN.
          ENDIF.
          READ TABLE lt_entries WITH KEY include = ls_entry-include line = ls_entry-line
            TRANSPORTING NO FIELDS.
          IF sy-subrc = 0.
            rv_error = |The address is there twice: { ls_entry-include } { ls_entry-line }|.
            RETURN.
          ENDIF.
          APPEND ls_entry TO lt_entries.

        WHEN OTHERS.
          rv_error = |Not a line of a plan: { lv_line }|.
          RETURN.
      ENDCASE.
      APPEND lv_line TO lt_text.
    ENDLOOP.

    IF lv_started = abap_false.
      rv_error = |No plan: the text has no line { c_header }|.
      RETURN.
    ENDIF.
    IF lt_entries IS INITIAL AND lv_has_depth = abap_false AND lv_has_steps = abap_false.
      rv_error = `The plan is empty`.
      RETURN.
    ENDIF.

    mt_entries = lt_entries.
    mt_text = lt_text.
    mv_depth = lv_depth.
    mv_has_depth = lv_has_depth.
    mv_steps = lv_steps.
    mv_has_steps = lv_has_steps.
    reset( ).

  ENDMETHOD.


  METHOD check_source.

    DATA lt_source  TYPE string_table.
    DATA lv_include TYPE program.
    DATA lv_line    TYPE string.

    LOOP AT mt_entries INTO DATA(ls_entry).
      lv_include = ls_entry-include.
      CLEAR: lt_source, lv_line.
      READ REPORT lv_include INTO lt_source.
      IF sy-subrc <> 0.
        rv_error = |The include does not exist: { ls_entry-include }|.
        RETURN.
      ENDIF.
      READ TABLE lt_source INDEX ls_entry-line INTO lv_line.
      IF sy-subrc <> 0.
        rv_error = |{ ls_entry-include } has no line { ls_entry-line }|.
        RETURN.
      ENDIF.
      IF ls_entry-code IS NOT INITIAL AND condense( lv_line ) <> ls_entry-code.
        rv_error = |{ ls_entry-include } { ls_entry-line } reads now: { condense( lv_line ) }|.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD clear.

    CLEAR: mt_entries, mt_text, mv_depth, mv_has_depth, mv_steps, mv_has_steps.
    reset( ).

  ENDMETHOD.


  METHOD is_active.

    rv_active = boolc( mt_text IS NOT INITIAL ).

  ENDMETHOD.


  METHOD reset.

    CLEAR mt_open.

  ENDMETHOD.


  METHOD decide.

    DATA lv_limit TYPE i VALUE 2147483647.
    DATA ls_open TYPE ts_open.

    "back at the level of a DEEP call, or above it: that call is over
    DELETE mt_open WHERE level >= i_level.

    IF i_depth >= 0.
      lv_limit = i_base + i_depth.
    ENDIF.
    IF mt_open IS NOT INITIAL.
      READ TABLE mt_open INDEX lines( mt_open ) INTO ls_open.
      lv_limit = ls_open-limit.
    ENDIF.

    IF i_level > lv_limit.
      "a break-point inside a call that was run in one go
      rv_step = 'F7'.
      RETURN.
    ENDIF.

    READ TABLE mt_entries WITH KEY include = i_include line = i_line INTO DATA(ls_entry).
    IF sy-subrc = 0.
      IF ls_entry-action = 'SKIP'.
        rv_step = 'F6'.
      ELSE.
        APPEND VALUE #( level = i_level limit = i_level + ls_entry-depth ) TO mt_open.
        rv_step = 'F5'.
      ENDIF.
      RETURN.
    ENDIF.

    IF i_level < lv_limit.
      rv_step = 'F5'.
    ELSE.
      rv_step = 'F6'.
    ENDIF.

  ENDMETHOD.


  METHOD guide.

    rt_text = VALUE #(
      ( `A recording can be limited: calls below a depth, or at places a plan names, ran in one go.` )
      ( `Such a call is a recorded line with no deeper steps after it; what it changed is at the next step.` )
      ( `What it did to the database or to objects that are not recorded is not visible.` )
      ( `In the answer name a place by its routine and line: CLASS=>METHOD for a METHOD step, else the kind` )
      ( `and name of the step. The routine is EVENTNAME in JSON, the step's heading in text. An include such as` )
      ( `CM003 means nothing to the user: it is an address for a plan only.` )
      ( `If the recording proves the cause, answer with it. If not, find the call whose result is` )
      ( `wrong although what went in was right, and ask for one more recording of only that call.` )
      ( `Answer then with one code block; the user copies it and chooses Plan in Smart Debugger:` )
      ( `smd-plan/1` )
      ( `depth 0` )
      ( `steps 3000` )
      ( `skip INCLUDE LINE | text of the line` )
      ( `deep INCLUDE LINE 1 | text of the line` )
      ( `depth: levels recorded below the block the run starts in, or all. steps: where to stop, 0 = no limit.` )
      ( `skip: the calls of this line run in one go. deep: they are recorded, so many levels down.` )
      ( `INCLUDE and LINE are those of a recorded step, the text is that source line unchanged.` )
      ( `An address stands once. Nothing under a skipped call is recorded. Leave out what is not needed.` )
      ( `No suspicious call in sight: ask for depth 1 without addresses. Say also which block to start in.` ) ).

  ENDMETHOD.
ENDCLASS.
