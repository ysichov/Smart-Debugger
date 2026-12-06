"! One ABAP statement, read off the source: what it writes, what it reads,
"! its right-hand side in pieces, and what a call binds to its parameters.
"!
"! This is the contract VERTEX's STATEMENTAT and PIECES provide there with
"! abaplint: a statement is asked for by include and line, and answers
"!
"!   * TARGETS - the names it writes. An inline declaration writes the name
"!     it declares; a call writes the actuals of its IMPORTING, CHANGING and
"!     RECEIVING parameters.
"!   * READS - the field chains it reads. What is read is told from what is
"!     written by place, not by name: in X = X + Y the X on the right is
"!     read.
"!   * PIECES - the right-hand side as text and field chains, so a formula
"!     can put each name's own derivation in its place.
"!   * BINDS - formal to actual: CHANGING cs_context = ls_context binds
"!     CS_CONTEXT to LS_CONTEXT.
"!
"! CL_CI_SCAN keeps a field chain in one token, so a chain needs no
"! assembling: a token either is a name or is not.
CLASS zcl_smd_stmt DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    " One token of the source, as CL_CI_SCAN read it.
    TYPES: BEGIN OF ts_tok,
             str  TYPE string,
             line TYPE i,
             type TYPE c LENGTH 1,
           END OF ts_tok,
           tt_tok TYPE STANDARD TABLE OF ts_tok WITH EMPTY KEY.

    " One piece of a right-hand side: either a field chain, or plain text.
    TYPES: BEGIN OF ts_piece,
             chain TYPE string,
             text  TYPE string,
           END OF ts_piece,
           tt_piece TYPE STANDARD TABLE OF ts_piece WITH EMPTY KEY.

    " What a call passes one of its parameters.
    TYPES: BEGIN OF ts_bind,
             formal TYPE string,
             actual TYPE string,
             mode   TYPE string,   " EXPORTING IMPORTING CHANGING RECEIVING TABLES
           END OF ts_bind,
           tt_bind TYPE STANDARD TABLE OF ts_bind WITH EMPTY KEY.

    TYPES: BEGIN OF ts_stmt,
             idx      TYPE i,
             line     TYPE i,
             last     TYPE i,
             kw       TYPE string,
             text     TYPE string,
             toks     TYPE tt_tok,
             targets  TYPE string_table,
             reads    TYPE string_table,
             pieces   TYPE tt_piece,
             binds    TYPE tt_bind,
             compound TYPE abap_bool,  " it reads the value it writes
             call     TYPE abap_bool,
             " how the scanner ended it: '.' or ',' for a chain part that
             " is continued by the next statement
             term     TYPE c LENGTH 1,
           END OF ts_stmt,
           tt_stmt TYPE STANDARD TABLE OF ts_stmt WITH EMPTY KEY.

    METHODS constructor
      IMPORTING io_model TYPE REF TO zcl_smd_flow_model.

    "! Every statement of one include, in source order. Cached.
    METHODS all
      IMPORTING i_include      TYPE program
      RETURNING VALUE(rt_stmt) TYPE tt_stmt.

    "! The statement a line belongs to: the one that starts on it, else the
    "! one that covers it. VERTEX's STATEMENTAT.
    METHODS at
      IMPORTING i_include      TYPE program
                i_line         TYPE i
      RETURNING VALUE(rs_stmt) TYPE ts_stmt.

    "! True when the statement writes this name, its structure, or one of
    "! its components.
    METHODS writes
      IMPORTING is_stmt       TYPE ts_stmt
                i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! NAME is BASE or one of its components.
    METHODS covers
      IMPORTING i_base        TYPE string
                i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The part of NAME below BASE, '-AMOUNT' of LS_RESULT-AMOUNT over
    "! LS_RESULT; empty when they are the same name.
    METHODS tail
      IMPORTING i_name         TYPE string
      RETURNING VALUE(rv_tail) TYPE string.

    "! The first segment of a chain: LS_RESULT of LS_RESULT-AMOUNT.
    METHODS head
      IMPORTING i_name         TYPE string
      RETURNING VALUE(rv_head) TYPE string.

    "! True when the token is a variable, not a literal, an operator or a
    "! word of the language.
    METHODS is_name
      IMPORTING is_tok        TYPE ts_tok
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The tokens written out as source text.
    METHODS text_of
      IMPORTING it_tok         TYPE tt_tok
                i_from         TYPE i DEFAULT 1
                i_to           TYPE i DEFAULT 0
      RETURNING VALUE(rv_text) TYPE string.

    "! The field chains of a stretch of tokens, each once.
    METHODS refs_in
      IMPORTING it_tok         TYPE tt_tok
      RETURNING VALUE(rt_name) TYPE string_table.

  PRIVATE SECTION.

    TYPES: BEGIN OF ts_cache,
             include TYPE program,
             stmts   TYPE tt_stmt,
           END OF ts_cache.

    DATA: mo_model TYPE REF TO zcl_smd_flow_model,
          mt_cache TYPE STANDARD TABLE OF ts_cache WITH EMPTY KEY.

    "! Fills TARGETS, READS, PIECES, BINDS and COMPOUND of one statement.
    METHODS analyse
      CHANGING cs_stmt TYPE ts_stmt.

    "! The name an inline declaration declares; the name itself otherwise.
    "! A functional call in a written place declares nothing.
    METHODS declared
      IMPORTING i_str          TYPE string
      RETURNING VALUE(rv_name) TYPE string.

    METHODS tok
      IMPORTING it_tok        TYPE tt_tok
                i_index       TYPE i
      RETURNING VALUE(rv_str) TYPE string.

    METHODS find_tok
      IMPORTING it_tok          TYPE tt_tok
                i_kw            TYPE string
                i_from          TYPE i DEFAULT 1
      RETURNING VALUE(rv_index) TYPE i.

    "! The first index at or after FROM that holds a name, skipping the
    "! words a target may be introduced by (TABLE, @, DATA( ), FIELDS OF).
    METHODS target_at
      IMPORTING it_tok          TYPE tt_tok
                i_from          TYPE i
      RETURNING VALUE(rv_index) TYPE i.

ENDCLASS.


CLASS zcl_smd_stmt IMPLEMENTATION.

  METHOD constructor.
    mo_model = io_model.
  ENDMETHOD.


  METHOD all.

    READ TABLE mt_cache INTO DATA(ls_cache) WITH KEY include = i_include.
    IF sy-subrc = 0.
      rt_stmt = ls_cache-stmts.
      RETURN.
    ENDIF.

    DATA(ls_src) = mo_model->source( i_include ).
    IF ls_src-scan IS BOUND.

      DATA(lv_idx) = 0.
      LOOP AT ls_src-scan->statements INTO DATA(ls_scan).
        CHECK ls_scan-type <> 'P' AND ls_scan-type <> 'S'.
        CHECK ls_scan-from > 0 AND ls_scan-to >= ls_scan-from.

        DATA ls_stmt TYPE ts_stmt.
        CLEAR ls_stmt.
        DATA lv_i TYPE i.
        lv_i = ls_scan-from.
        WHILE lv_i <= ls_scan-to.
          READ TABLE ls_src-scan->tokens INTO DATA(ls_tk) INDEX lv_i.
          IF sy-subrc = 0 AND ls_tk-type <> 'C'.
            APPEND VALUE ts_tok(
              str  = COND string( WHEN ls_tk-type = 'I'
                                  THEN to_upper( ls_tk-str )
                                  ELSE ls_tk-str )
              line = ls_tk-row
              type = ls_tk-type ) TO ls_stmt-toks.
          ENDIF.
          ADD 1 TO lv_i.
        ENDWHILE.
        CHECK ls_stmt-toks IS NOT INITIAL.

        ADD 1 TO lv_idx.
        ls_stmt-idx  = lv_idx.
        ls_stmt-line = ls_stmt-toks[ 1 ]-line.
        ls_stmt-last = ls_stmt-toks[ lines( ls_stmt-toks ) ]-line.
        ls_stmt-kw   = ls_stmt-toks[ 1 ]-str.
        ls_stmt-term = ls_scan-terminator.
        ls_stmt-text = |{ text_of( ls_stmt-toks ) }.|.
        analyse( CHANGING cs_stmt = ls_stmt ).
        APPEND ls_stmt TO rt_stmt.
      ENDLOOP.
    ENDIF.

    APPEND VALUE ts_cache( include = i_include stmts = rt_stmt ) TO mt_cache.

  ENDMETHOD.


  METHOD at.

    DATA(lt_stmt) = all( i_include ).

    "the statement that starts on the line is the one the step is at
    LOOP AT lt_stmt INTO DATA(ls_stmt) WHERE line = i_line.
      rs_stmt = ls_stmt.
      RETURN.
    ENDLOOP.

    "else the statement that spans it
    LOOP AT lt_stmt INTO ls_stmt WHERE line <= i_line AND last >= i_line.
      rs_stmt = ls_stmt.
      RETURN.
    ENDLOOP.

  ENDMETHOD.


  METHOD writes.

    DATA(lv_name) = to_upper( i_name ).
    DATA(lv_base) = head( lv_name ).

    LOOP AT is_stmt-targets INTO DATA(lv_target).
      IF lv_target = lv_name
        OR lv_target = lv_base
        OR covers( i_base = lv_target i_name = lv_name ).
        rv_yes = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD covers.
    rv_yes = xsdbool( i_name = i_base OR i_name CP |{ i_base }-*| ).
  ENDMETHOD.


  METHOD tail.
    IF i_name CS '-'.
      SPLIT to_upper( i_name ) AT '-' INTO DATA(lv_head) rv_tail.
      CLEAR lv_head.
    ENDIF.
  ENDMETHOD.


  METHOD head.
    rv_head = to_upper( i_name ).
    IF rv_head CS '-'.
      SPLIT rv_head AT '-' INTO rv_head DATA(lv_rest).
      CLEAR lv_rest.
    ENDIF.
  ENDMETHOD.


  METHOD is_name.

    CHECK is_tok-type = 'I'.
    DATA(lv_str) = is_tok-str.
    CHECK lv_str IS NOT INITIAL.
    CHECK lv_str NS '('.
    CHECK lv_str NS ')'.
    CHECK NOT lv_str CO '0123456789.,+-*/ '.
    CHECK lv_str(1) CA 'ABCDEFGHIJKLMNOPQRSTUVWXYZ_</@'.

    "the words of the language itself, met in the same expressions
    DATA(lv_kw) =
      ' IF ELSEIF ELSE ENDIF CASE WHEN OTHERS ENDCASE LOOP ENDLOOP DO WHILE ENDDO ENDWHILE' &&
      ' AT ENDAT CHECK EXIT CONTINUE RETURN MOVE TO INTO FROM WHERE AND OR NOT IS INITIAL' &&
      ' BOUND ASSIGNED REQUESTED SUPPLIED EQ NE LT GT LE GE CP NP CS NS CA NA CO CN BETWEEN' &&
      ' IN DATA FIELD-SYMBOL FIELD-SYMBOLS TYPE TYPES REF LIKE VALUE DEFAULT OPTIONAL' &&
      ' COND SWITCH NEW CORRESPONDING CONV EXACT REDUCE FILTER LINES FOR THEN LET BASE' &&
      ' OF LINE TABLE SELECT SINGLE DISTINCT UP ROWS ORDER BY GROUP HAVING JOIN INNER' &&
      ' LEFT RIGHT OUTER ON AS APPEND INSERT MODIFY DELETE UPDATE CLEAR FREE READ WITH' &&
      ' KEY BINARY SEARCH TRANSPORTING NO FIELDS CALL METHOD FUNCTION PERFORM USING' &&
      ' CHANGING EXPORTING IMPORTING RECEIVING EXCEPTIONS RAISING ENDMETHOD METHOD FORM' &&
      ' ENDFORM CONCATENATE SPLIT CONDENSE TRANSLATE WRITE MESSAGE RAISE TRY CATCH' &&
      ' ENDTRY CLEANUP PARAMETERS SELECT-OPTIONS CONSTANTS STATICS BEGIN END ASSIGN' &&
      ' CREATE OBJECT SEPARATED ESCAPING ASCENDING DESCENDING ABAP_TRUE ABAP_FALSE' &&
      ' ABAP_ON ABAP_OFF SPACE NULL '.
    CHECK lv_kw NS | { lv_str } |.

    rv_yes = abap_true.

  ENDMETHOD.


  METHOD text_of.

    DATA(lv_to) = i_to.
    IF lv_to <= 0 OR lv_to > lines( it_tok ).
      lv_to = lines( it_tok ).
    ENDIF.

    DATA(lv_i) = i_from.
    WHILE lv_i <= lv_to.
      READ TABLE it_tok INTO DATA(ls_tok) INDEX lv_i.
      IF sy-subrc = 0.
        IF rv_text IS INITIAL.
          rv_text = ls_tok-str.
        ELSE.
          rv_text = |{ rv_text } { ls_tok-str }|.
        ENDIF.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

  ENDMETHOD.


  METHOD refs_in.

    LOOP AT it_tok INTO DATA(ls_tok).
      CHECK is_name( ls_tok ) = abap_true.
      DATA(lv_name) = ls_tok-str.
      IF lv_name(1) = '@'.
        lv_name = substring( val = lv_name off = 1 ).
      ENDIF.
      READ TABLE rt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_name.
      IF sy-subrc <> 0.
        APPEND lv_name TO rt_name.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD declared.

    rv_name = i_str.
    CHECK rv_name CS '('.

    SPLIT rv_name AT '(' INTO DATA(lv_head) DATA(lv_inner).
    REPLACE ALL OCCURRENCES OF ')' IN lv_inner WITH ``.
    IF lv_head = 'DATA' OR lv_head = 'FINAL' OR lv_head = 'FIELD-SYMBOL'.
      rv_name = lv_inner.
    ELSE.
      "a functional call stands in no written place
      CLEAR rv_name.
    ENDIF.

  ENDMETHOD.


  METHOD tok.
    READ TABLE it_tok INTO DATA(ls_tok) INDEX i_index.
    IF sy-subrc = 0.
      rv_str = ls_tok-str.
    ENDIF.
  ENDMETHOD.


  METHOD find_tok.

    DATA(lv_i) = i_from.
    WHILE lv_i <= lines( it_tok ).
      IF tok( it_tok = it_tok i_index = lv_i ) = i_kw.
        rv_index = lv_i.
        RETURN.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

  ENDMETHOD.


  METHOD analyse.

    DATA(lt_tok) = cs_stmt-toks.
    DATA(lv_n) = lines( lt_tok ).
    DATA(lv_end) = lv_n.
    IF tok( it_tok = lt_tok i_index = lv_n ) = '.'.
      lv_end = lv_n - 1.
    ENDIF.
    CHECK lv_end >= 1.

    "the token places that are not reads: what the statement writes, and the
    "formal names of a call - in m( iv_x = lv_y ) the statement reads LV_Y,
    "while IV_X is a name of the routine being called
    DATA lt_write TYPE int4_table.

    "--- what a call binds to its parameters. The mode is kept for the
    "--- callers that ask for it; a binding counts whatever the mode is,
    "--- as it does in VERTEX.
    DATA(lv_mode) = ``.
    DATA(lv_open) = abap_false.
    DATA(lv_i) = 1.
    WHILE lv_i <= lv_end.
      DATA(lv_str) = tok( it_tok = lt_tok i_index = lv_i ).

      IF lv_str = 'EXPORTING' OR lv_str = 'IMPORTING' OR lv_str = 'CHANGING'
        OR lv_str = 'RECEIVING' OR lv_str = 'TABLES'.
        lv_mode = lv_str.
        cs_stmt-call = abap_true.
      ELSEIF lv_str = 'EXCEPTIONS' OR lv_str = 'RAISING' OR lv_str = 'USING'.
        CLEAR lv_mode.
      ENDIF.

      "a token that carries an opening bracket opens a call's arguments
      IF lv_str CS '(' OR lv_str CS '->' OR lv_str CS '=>'.
        lv_open = abap_true.
        cs_stmt-call = abap_true.
      ENDIF.

      "FORMAL = ACTUAL, inside a section or inside a call's brackets
      IF ( lv_mode IS NOT INITIAL OR lv_open = abap_true )
        AND lv_i > 1
        AND tok( it_tok = lt_tok i_index = lv_i + 1 ) = '='
        AND lv_i + 2 <= lv_end.
        DATA(lv_act) = tok( it_tok = lt_tok i_index = lv_i + 2 ).
        IF lv_act(1) = '@'.
          lv_act = substring( val = lv_act off = 1 ).
        ENDIF.
        APPEND lv_i TO lt_write.
        APPEND VALUE ts_bind( formal = lv_str
                              actual = lv_act
                              mode   = COND string( WHEN lv_mode IS NOT INITIAL
                                                    THEN lv_mode
                                                    ELSE `EXPORTING` ) ) TO cs_stmt-binds.
        "what a call hands back is written there
        IF lv_mode = 'IMPORTING' OR lv_mode = 'CHANGING'
          OR lv_mode = 'RECEIVING' OR lv_mode = 'TABLES'.
          DATA(lv_out) = declared( lv_act ).
          IF lv_out IS NOT INITIAL.
            APPEND lv_out TO cs_stmt-targets.
            APPEND lv_i + 2 TO lt_write.
          ENDIF.
        ENDIF.
      ENDIF.

      ADD 1 TO lv_i.
    ENDWHILE.

    "--- what the statement writes
    DATA(lv_kw) = cs_stmt-kw.
    DATA(lv_at) = 0.

    CASE lv_kw.

      WHEN 'CLEAR' OR 'FREE' OR 'REFRESH' OR 'MULTIPLY' OR 'DIVIDE'.
        lv_at = target_at( it_tok = lt_tok i_from = 2 ).

      WHEN 'MOVE'.
        DATA(lv_to) = find_tok( it_tok = lt_tok i_kw = 'TO' ).
        IF lv_to > 0.
          lv_at = target_at( it_tok = lt_tok i_from = lv_to + 1 ).
          "MOVE a TO b - the right-hand side is what stands before TO
          DATA(lv_j) = 2.
          WHILE lv_j <= lv_to - 1.
            READ TABLE lt_tok INTO DATA(ls_pt) INDEX lv_j.
            IF sy-subrc = 0.
              IF is_name( ls_pt ) = abap_true.
                APPEND VALUE ts_piece( chain = ls_pt-str ) TO cs_stmt-pieces.
              ELSE.
                APPEND VALUE ts_piece( text = ls_pt-str ) TO cs_stmt-pieces.
              ENDIF.
            ENDIF.
            ADD 1 TO lv_j.
          ENDWHILE.
        ENDIF.

      WHEN 'ADD'.
        lv_to = find_tok( it_tok = lt_tok i_kw = 'TO' ).
        IF lv_to > 0.
          lv_at = target_at( it_tok = lt_tok i_from = lv_to + 1 ).
        ENDIF.

      WHEN 'SUBTRACT'.
        DATA(lv_from) = find_tok( it_tok = lt_tok i_kw = 'FROM' ).
        IF lv_from > 0.
          lv_at = target_at( it_tok = lt_tok i_from = lv_from + 1 ).
        ENDIF.

      WHEN 'ASSIGN'.
        lv_to = find_tok( it_tok = lt_tok i_kw = 'TO' ).
        IF lv_to > 0.
          lv_at = target_at( it_tok = lt_tok i_from = lv_to + 1 ).
        ENDIF.

      WHEN 'SPLIT'.
        "SPLIT a AT b INTO c d e - every name after INTO is written
        DATA(lv_into) = find_tok( it_tok = lt_tok i_kw = 'INTO' ).
        IF lv_into > 0.
          lv_j = target_at( it_tok = lt_tok i_from = lv_into + 1 ).
          WHILE lv_j > 0 AND lv_j <= lv_end.
            READ TABLE lt_tok INTO DATA(ls_sp) INDEX lv_j.
            IF sy-subrc = 0 AND is_name( ls_sp ) = abap_true.
              DATA(lv_sn) = declared( ls_sp-str ).
              IF lv_sn IS NOT INITIAL.
                APPEND lv_sn TO cs_stmt-targets.
                APPEND lv_j TO lt_write.
              ENDIF.
            ENDIF.
            ADD 1 TO lv_j.
          ENDWHILE.
        ENDIF.

      WHEN OTHERS.

        "INTO / ASSIGNING / REFERENCE INTO - a SELECT, a LOOP, a READ
        lv_into = find_tok( it_tok = lt_tok i_kw = 'INTO' ).
        DATA(lv_asg) = find_tok( it_tok = lt_tok i_kw = 'ASSIGNING' ).
        IF lv_asg > 0 AND ( lv_into = 0 OR lv_asg < lv_into ).
          lv_into = lv_asg.
        ENDIF.
        IF lv_into > 0.
          lv_at = target_at( it_tok = lt_tok i_from = lv_into + 1 ).
        ELSE.
          "a plain assignment: the operator stands second
          DATA(lv_op) = tok( it_tok = lt_tok i_index = 2 ).
          IF lv_op = '=' OR lv_op = '+=' OR lv_op = '-=' OR lv_op = '*='
            OR lv_op = '/=' OR lv_op = '&&='.
            lv_at = 1.
            IF lv_op <> '='.
              cs_stmt-compound = abap_true.
            ENDIF.
            "the right-hand side, in pieces
            lv_j = 3.
            WHILE lv_j <= lv_end.
              READ TABLE lt_tok INTO DATA(ls_rp) INDEX lv_j.
              IF sy-subrc = 0.
                IF is_name( ls_rp ) = abap_true.
                  APPEND VALUE ts_piece( chain = ls_rp-str ) TO cs_stmt-pieces.
                ELSE.
                  APPEND VALUE ts_piece( text = ls_rp-str ) TO cs_stmt-pieces.
                ENDIF.
              ENDIF.
              ADD 1 TO lv_j.
            ENDWHILE.
          ENDIF.
        ENDIF.

    ENDCASE.

    IF lv_at > 0.
      DATA(lv_tgt) = declared( tok( it_tok = lt_tok i_index = lv_at ) ).
      IF lv_tgt IS NOT INITIAL.
        IF lv_tgt(1) = '@'.
          lv_tgt = substring( val = lv_tgt off = 1 ).
        ENDIF.
        APPEND lv_tgt TO cs_stmt-targets.
        APPEND lv_at TO lt_write.
      ENDIF.
    ENDIF.

    "--- what it reads: every name that does not stand in a written place.
    "--- In a SELECT only the host variables are names of the program; the
    "--- rest are columns and tables of the database.
    DATA(lv_sql) = xsdbool( lv_kw = 'SELECT' OR lv_kw = 'WITH'
                            OR lv_kw = 'UPDATE' OR lv_kw = 'DELETE'
                            OR lv_kw = 'INSERT' OR lv_kw = 'MODIFY' ).
    IF lv_sql = abap_true.
      READ TABLE lt_tok TRANSPORTING NO FIELDS
        WITH KEY str = 'FROM'.
      IF sy-subrc <> 0 AND lv_kw <> 'SELECT'.
        "INSERT itab / DELETE itab is no database statement
        CLEAR lv_sql.
      ENDIF.
    ENDIF.

    lv_i = 1.
    WHILE lv_i <= lv_end.
      READ TABLE lt_tok INTO DATA(ls_tok) INDEX lv_i.
      IF sy-subrc = 0 AND is_name( ls_tok ) = abap_true
        AND ( lv_sql = abap_false OR ls_tok-str CS '@' ).
        READ TABLE lt_write TRANSPORTING NO FIELDS WITH KEY table_line = lv_i.
        IF sy-subrc <> 0.
          DATA(lv_rd) = ls_tok-str.
          IF lv_rd(1) = '@'.
            lv_rd = substring( val = lv_rd off = 1 ).
          ENDIF.
          READ TABLE cs_stmt-reads TRANSPORTING NO FIELDS WITH KEY table_line = lv_rd.
          IF sy-subrc <> 0.
            APPEND lv_rd TO cs_stmt-reads.
          ENDIF.
        ENDIF.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

    "X = X + 1 keeps the value it had
    LOOP AT cs_stmt-targets INTO DATA(lv_own).
      READ TABLE cs_stmt-reads TRANSPORTING NO FIELDS WITH KEY table_line = lv_own.
      IF sy-subrc = 0.
        cs_stmt-compound = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.



  METHOD target_at.

    DATA(lv_i) = i_from.
    WHILE lv_i <= lines( it_tok ).
      DATA(lv_str) = tok( it_tok = it_tok i_index = lv_i ).
      IF lv_str = 'TABLE' OR lv_str = '@' OR lv_str = 'CORRESPONDING'
        OR lv_str = 'FIELDS' OR lv_str = 'OF' OR lv_str = 'NEW'.
        ADD 1 TO lv_i.
        CONTINUE.
      ENDIF.
      IF lv_str = 'DATA' AND tok( it_tok = it_tok i_index = lv_i + 1 ) = '('.
        ADD 2 TO lv_i.
        CONTINUE.
      ENDIF.
      rv_index = lv_i.
      RETURN.
    ENDWHILE.

  ENDMETHOD.

ENDCLASS.
