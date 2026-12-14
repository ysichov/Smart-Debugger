"! Mermaid scheme of the control structure of one include: IF/ELSEIF/ELSE,
"! CASE/WHEN, LOOP/DO/WHILE, TRY/CATCH and the enclosing METHOD/FORM.
"! Plain statements are collapsed into "N operations" nodes — the point is
"! the shape of the branch, not every line of it.
"!
"! Blocks are taken from CL_CI_SCAN->STRUCTURES, which already knows the
"! first and last statement of every block and their nesting. Pairing the
"! keywords by hand (the way the old MAGIC_SEARCH did) needs a case for
"! single-line IF ... ENDIF, for SELECT without ENDSELECT, for AT without
"! ENDAT — the scanner has all of that right already.
CLASS zcl_smd_code_scheme DEFINITION
  PUBLIC
  FINAL
  CREATE PRIVATE.

  PUBLIC SECTION.

    TYPES:
      BEGIN OF ts_line,
        line  TYPE i,
        text  TYPE string,
        word  TYPE string,
        depth TYPE i,
        kind  TYPE char1,   " 'O'=opener 'B'=branch 'C'=closer 'P'=plain
                            " 'S'=whole block on one line
        end   TYPE i,       " last line of this header's own branch segment
        all   TYPE i,       " openers: last line before the matching closer
      END OF ts_line,
      tt_line TYPE STANDARD TABLE OF ts_line WITH EMPTY KEY.

    " Declarations are not execution: they never appear in the scheme, do not
    " count towards the "N operations" between two branches, and are left out
    " of the flow trees as well.
    CONSTANTS c_decls TYPE string VALUE ' DATA CLASS-DATA CONSTANTS STATICS FIELD-SYMBOLS TYPES TYPE-POOLS TABLES RANGES INCLUDE METHODS CLASS-METHODS EVENTS INTERFACES ALIASES DEFINE PARAMETERS SELECT-OPTIONS NODES INFOTYPES '.

    "! Line-by-line outline of one include: nesting depth and the role of
    "! every line (opener / branch / closer / plain). The flow trees read the
    "! control structure from here instead of scanning the source again.
    CLASS-METHODS outline
      IMPORTING it_source       TYPE STANDARD TABLE
                it_kw           TYPE zcl_smd_window=>tt_kword
                io_scan         TYPE REF TO cl_ci_scan
      RETURNING VALUE(rt_lines) TYPE tt_line.

    CLASS-METHODS max_depth
      IMPORTING it_source TYPE STANDARD TABLE
                it_kw TYPE zcl_smd_window=>tt_kword
                io_scan TYPE REF TO cl_ci_scan
                i_line TYPE i
      RETURNING VALUE(rv_depth) TYPE i.

    CLASS-METHODS code_view
      IMPORTING it_source TYPE STANDARD TABLE
                it_kw TYPE zcl_smd_window=>tt_kword
                io_scan TYPE REF TO cl_ci_scan
                i_line TYPE i
                i_depth TYPE i
      RETURNING VALUE(rv_code) TYPE string.

    "! @parameter it_source | source lines of the include
    "! @parameter it_kw     | parsed statement keywords (index / line / name)
    "! @parameter io_scan   | scan of the same include; without it there is
    "!                        no block information and only a title is drawn
    "! @parameter i_title   | caption of the root node
    CLASS-METHODS build
      IMPORTING it_source    TYPE STANDARD TABLE
                it_kw        TYPE zcl_smd_window=>tt_kword OPTIONAL
                io_scan      TYPE REF TO cl_ci_scan OPTIONAL
                i_title      TYPE string OPTIONAL
                i_line       TYPE i OPTIONAL
                i_depth      TYPE i OPTIONAL
                i_logic      TYPE abap_bool OPTIONAL
      RETURNING VALUE(rv_mm) TYPE string.

  PRIVATE SECTION.

    TYPES:
      BEGIN OF ts_stmt,
        index TYPE i,
        line  TYPE i,
        word  TYPE string,
      END OF ts_stmt,
      tt_stmt TYPE STANDARD TABLE OF ts_stmt WITH EMPTY KEY.

    TYPES:
      BEGIN OF ts_block,
        open  TYPE i,
        close TYPE i,
        word  TYPE string,
      END OF ts_block,
      tt_block TYPE STANDARD TABLE OF ts_block WITH EMPTY KEY.

    CONSTANTS c_apos TYPE c LENGTH 1 VALUE ''''.
    CONSTANTS c_branches TYPE string VALUE ' ELSEIF ELSE WHEN CATCH CLEANUP '.


    CLASS-METHODS analyze
      IMPORTING it_source       TYPE STANDARD TABLE
                it_kw           TYPE zcl_smd_window=>tt_kword
                io_scan         TYPE REF TO cl_ci_scan
      RETURNING VALUE(rt_lines) TYPE tt_line.

    "! Closing keyword expected for an opening one, '' if not a block opener.
    CLASS-METHODS closer_of
      IMPORTING i_word          TYPE string
      RETURNING VALUE(r_closer) TYPE string.

    "! Mermaid arrow, with the branch condition on it when there is one.
    CLASS-METHODS arrow
      IMPORTING i_label       TYPE string
      RETURNING VALUE(r_text) TYPE string.

    "! Emits an "N operations" node for the executable statements between two
    "! lines and wires it after i_prev. Returns the node the chain now ends
    "! on — the new node, or i_prev when there was nothing in between.
    CLASS-METHODS ops_node
      IMPORTING i_from        TYPE i
                i_to          TYPE i
                i_id          TYPE string
                i_prev        TYPE string
                i_label       TYPE string OPTIONAL
                it_ops        TYPE int4_table
                it_lines      TYPE tt_line
      CHANGING  cv_mm         TYPE string
                cv_edges      TYPE string
      RETURNING VALUE(r_node) TYPE string.

    "! Statement text, trimmed and stripped of what would break a label.
    CLASS-METHODS scheme_label
      IMPORTING i_text        TYPE string
      RETURNING VALUE(r_text) TYPE string.

ENDCLASS.



CLASS zcl_smd_code_scheme IMPLEMENTATION.

  METHOD outline.
    rt_lines = analyze( it_source = it_source it_kw = it_kw io_scan = io_scan ).
  ENDMETHOD.


  METHOD max_depth.
    DATA(lt_lines) = analyze( it_source = it_source it_kw = it_kw io_scan = io_scan ).
    DATA lv_start TYPE i VALUE 1.
    DATA(lv_end) = lines( lt_lines ).
    DATA lv_base TYPE i.
    LOOP AT lt_lines INTO DATA(ls_proc) WHERE kind = 'O'
      AND ( word = 'METHOD' OR word = 'FORM' OR word = 'MODULE' ).
      IF ls_proc-line <= i_line AND ls_proc-all + 1 >= i_line.
        lv_start = ls_proc-line.
        lv_end = ls_proc-all + 1.
        lv_base = ls_proc-depth.
        EXIT.
      ENDIF.
    ENDLOOP.
    rv_depth = 1.
    LOOP AT lt_lines INTO DATA(ls_line) WHERE line >= lv_start AND line <= lv_end AND kind = 'O'.
      IF ls_line-depth - lv_base + 1 > rv_depth.
        rv_depth = ls_line-depth - lv_base + 1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD code_view.
    DATA(lt_lines) = analyze( it_source = it_source it_kw = it_kw io_scan = io_scan ).
    DATA lv_start TYPE i VALUE 1.
    DATA(lv_end) = lines( lt_lines ).
    DATA lv_base TYPE i.
    LOOP AT lt_lines INTO DATA(ls_proc) WHERE kind = 'O'
      AND ( word = 'METHOD' OR word = 'FORM' OR word = 'MODULE' ).
      IF ls_proc-line <= i_line AND ls_proc-all + 1 >= i_line.
        lv_start = ls_proc-line.
        lv_end = ls_proc-all + 1.
        lv_base = ls_proc-depth.
        EXIT.
      ENDIF.
    ENDLOOP.
    DATA lv_skip TYPE i.
    LOOP AT lt_lines INTO DATA(ls_line) WHERE line >= lv_start AND line <= lv_end.
      CHECK ls_line-line > lv_skip.
      rv_code = rv_code && |{ ls_line-line }  { ls_line-text }| && cl_abap_char_utilities=>newline.
      IF i_depth > 0 AND ls_line-kind = 'O' AND ls_line-all > ls_line-line
        AND ls_line-depth - lv_base >= i_depth.
        DATA(lv_count) = 0.
        LOOP AT lt_lines INTO DATA(ls_inner) WHERE line > ls_line-line AND line <= ls_line-all.
          IF ls_inner-word IS NOT INITIAL AND c_decls NS | { ls_inner-word } |.
            lv_count = lv_count + 1.
          ENDIF.
        ENDLOOP.
        rv_code = rv_code && |      ... ({ lv_count } operations hidden)| && cl_abap_char_utilities=>newline.
        lv_skip = ls_line-all.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD build.

    DATA lv_edges TYPE string.
    " Condition of the branch just entered, waiting to be put on its arrow
    DATA lv_lbl TYPE string.
    " classDef / class lines, emitted after everything they refer to
    DATA lv_styles TYPE string.

    TYPES: BEGIN OF ts_sub,
             endline TYPE i,
           END OF ts_sub.
    DATA lt_sub TYPE STANDARD TABLE OF ts_sub WITH EMPTY KEY.

    " Open IF/CASE blocks, innermost first: the header every branch fans out
    " from, and the tail of each branch already walked, so that they can be
    " joined back together on the closing statement.
    TYPES: BEGIN OF ts_cond,
             closeline TYPE i,
             depth     TYPE i,
             word      TYPE string,
             header    TYPE string,
             seen      TYPE abap_bool,   " first branch already passed
             has_else  TYPE abap_bool,
             tails     TYPE string_table,
           END OF ts_cond.
    DATA lt_cond TYPE STANDARD TABLE OF ts_cond WITH EMPTY KEY.

    DATA(lt_lines) = analyze( it_source = it_source it_kw = it_kw io_scan = io_scan ).

    IF i_line > 0.
      DATA lv_first TYPE i.
      DATA lv_last TYPE i.
      DATA lv_has_procedure TYPE abap_bool.
      LOOP AT lt_lines INTO DATA(ls_method)
        WHERE kind = 'O' AND ( word = 'METHOD' OR word = 'FORM' OR word = 'MODULE' ).
        lv_has_procedure = abap_true.
        IF ls_method-line <= i_line AND ls_method-all + 1 >= i_line.
          lv_first = ls_method-line.
          lv_last = ls_method-all + 1.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_first = 0 AND lv_has_procedure = abap_true.
        RETURN.
      ENDIF.
      IF lv_first > 0.
        LOOP AT lt_lines ASSIGNING FIELD-SYMBOL(<outside>) WHERE line < lv_first OR line > lv_last.
          CLEAR: <outside>-word, <outside>-kind.
        ENDLOOP.
      ENDIF.
    ENDIF.

    IF i_depth > 0.
      DATA lv_base_depth TYPE i.
      IF lv_first > 0.
        READ TABLE lt_lines INTO DATA(ls_base) INDEX lv_first.
        lv_base_depth = ls_base-depth.
      ENDIF.
      LOOP AT lt_lines ASSIGNING FIELD-SYMBOL(<fold>) WHERE kind = 'O'.
        IF <fold>-depth - lv_base_depth >= i_depth AND <fold>-all > <fold>-line.
          DATA(lv_fold_start) = <fold>-line.
          DATA(lv_fold_end) = <fold>-all.
          LOOP AT lt_lines ASSIGNING FIELD-SYMBOL(<inner>) WHERE line > lv_fold_start AND line <= lv_fold_end.
            CLEAR: <inner>-kind, <inner>-word.
          ENDLOOP.
          <fold>-kind = 'S'.
          <fold>-text = |{ <fold>-text } (folded)|.
        ENDIF.
      ENDLOOP.
    ENDIF.
    IF i_logic = abap_true.
      DATA lv_run_start TYPE i.
      DATA lv_run_count TYPE i.
      LOOP AT lt_lines ASSIGNING FIELD-SYMBOL(<plain>).
        IF <plain>-kind = 'P' AND <plain>-word IS NOT INITIAL
           AND c_decls NS | { <plain>-word } |
           AND <plain>-word <> 'CALL' AND <plain>-word <> 'RETURN' AND <plain>-word <> 'EXIT'
           AND <plain>-word <> 'CONTINUE' AND <plain>-word <> 'RAISE' AND <plain>-word <> 'LEAVE'
           AND <plain>-text NS '->' AND <plain>-text NS '=>'.
          IF lv_run_start = 0.
            lv_run_start = sy-tabix.
          ENDIF.
          ADD 1 TO lv_run_count.
          CLEAR <plain>-word.
          READ TABLE lt_lines ASSIGNING FIELD-SYMBOL(<run_start>) INDEX lv_run_start.
          <run_start>-word = 'SMDOPS'.
          <run_start>-text = |{ lv_run_count } operations|.
        ELSEIF <plain>-word IS NOT INITIAL OR <plain>-kind <> 'P'.
          CLEAR: lv_run_start, lv_run_count.
        ENDIF.
      ENDLOOP.
    ENDIF.

    " Running count of plain statements, so the number of operations between
    " two lines is one subtraction rather than a scan.
    DATA lt_ops TYPE int4_table.
    DATA(lv_run) = 0.
    LOOP AT lt_lines INTO DATA(ls_cnt).
      IF ls_cnt-kind = 'P' AND ls_cnt-word IS NOT INITIAL
        AND c_decls NS | { ls_cnt-word } |.
        lv_run = lv_run + 1.
      ENDIF.
      APPEND lv_run TO lt_ops.
    ENDLOOP.

    rv_mm = |flowchart LR\n|.

    " A METHOD/FORM line is the root and carries the qualified name
    DATA(lv_root) = 0.
    LOOP AT lt_lines INTO DATA(ls_root)
      WHERE kind = 'O' AND ( word = 'METHOD' OR word = 'FORM' OR word = 'MODULE' ).
      lv_root = ls_root-line.
      EXIT.
    ENDLOOP.

    DATA(lv_prev_node)  = ||.
    DATA(lv_prev_depth) = 0.
    DATA(lv_prev_line)  = 0.
    IF lv_root = 0.
      rv_mm = rv_mm && |  start(["{ scheme_label( i_title ) }"])\n|.
      lv_prev_node = |start|.
      lv_prev_line = 0.
    ENDIF.

    LOOP AT lt_lines INTO DATA(ls_line).

      " Join the branches of every IF/CASE that closes on this line, so the
      " block visibly ends instead of running on as one chain.
      WHILE lines( lt_cond ) > 0.
        READ TABLE lt_cond INTO DATA(ls_cond) INDEX 1.
        IF ls_cond-closeline <> ls_line-line. EXIT. ENDIF.
        " Statements after the last structure of the branch still belong to
        " it — without this they fall out of the picture entirely.
        APPEND ops_node( EXPORTING i_from  = lv_prev_line
                                   i_to    = ls_line-line
                                   i_id    = |x{ ls_line-line }|
                                   i_prev  = lv_prev_node
                                   i_label = lv_lbl
                                   it_ops  = lt_ops
                                   it_lines = lt_lines
                         CHANGING  cv_mm    = rv_mm
                                   cv_edges = lv_edges ) TO ls_cond-tails.
        CLEAR lv_lbl.
        " The closing statement is worth a node of its own — unlike ENDLOOP,
        " where the frame around the body already shows where it ends.
        DATA(lv_join) = |j{ ls_line-line }|.
        rv_mm = rv_mm && |  { lv_join }("{ scheme_label( ls_line-text ) }")\n|.
        LOOP AT ls_cond-tails INTO DATA(lv_tail).
          CHECK lv_tail IS NOT INITIAL.
          lv_edges = lv_edges && |  { lv_tail } --> { lv_join }\n|.
        ENDLOOP.
        IF ls_cond-word = 'IF' AND ls_cond-has_else IS INITIAL.
          lv_edges = lv_edges && |  { ls_cond-header } -->| && ' |"false"| ' && |{ lv_join }\n|.
        ENDIF.
        lv_prev_node  = lv_join.
        lv_prev_line  = ls_line-line.
        lv_prev_depth = ls_cond-depth.
        DELETE lt_cond INDEX 1.
      ENDWHILE.

      " Close every frame whose block ended before this line
      WHILE lines( lt_sub ) > 0.
        READ TABLE lt_sub INTO DATA(ls_sub) INDEX 1.
        IF ls_sub-endline >= ls_line-line. EXIT. ENDIF.
        lv_prev_node = ops_node( EXPORTING i_from = lv_prev_line
                                           i_to = ls_sub-endline + 1
                                           i_id = |loop{ ls_sub-endline }|
                                           i_prev = lv_prev_node
                                           i_label = lv_lbl
                                           it_ops = lt_ops it_lines = lt_lines
                                CHANGING cv_mm = rv_mm cv_edges = lv_edges ).
        CLEAR lv_lbl.
        lv_prev_line = ls_sub-endline + 1.
        rv_mm = rv_mm && |  end\n|.
        DELETE lt_sub INDEX 1.
      ENDWHILE.

      CHECK ls_line-kind = 'O' OR ls_line-kind = 'B' OR ls_line-kind = 'S'.

      DATA(lv_node)  = |n{ ls_line-line }|.
      DATA(lv_label) = COND string(
        WHEN ls_line-line = lv_root AND i_title IS NOT INITIAL
        THEN scheme_label( i_title )
        ELSE scheme_label( ls_line-text ) ).

      " A loop becomes the frame around its body — but only if that body
      " holds structure of its own. A loop over plain statements would give
      " an empty frame with no edge reaching it, left floating on the canvas;
      " those stay ordinary nodes.
      " TRY gets a frame of its own too: its CATCH blocks are separate paths
      " out of the protected code, and a frame is what makes that readable.
      DATA(lv_is_loop) = COND abap_bool( WHEN
        ls_line-kind = 'O' AND ls_line-all > ls_line-line
        AND ( ls_line-word = 'LOOP' OR ls_line-word = 'DO' OR ls_line-word = 'WHILE'
           OR ls_line-word = 'TRY' ) THEN abap_true ELSE abap_false ).

      IF lv_is_loop = abap_true.
        DATA(lv_loop_previous) = ops_node( EXPORTING i_from = lv_prev_line
                                                    i_to = ls_line-line
                                                    i_id = |preloop{ ls_line-line }|
                                                    i_prev = lv_prev_node
                                                    i_label = lv_lbl
                                                    it_ops = lt_ops it_lines = lt_lines
                                         CHANGING cv_mm = rv_mm cv_edges = lv_edges ).
        CLEAR lv_lbl.
        rv_mm = rv_mm && |  subgraph g{ ls_line-line }["{ lv_label }"]\n|.
        rv_mm = rv_mm && |  direction LR\n|.
        DATA(lv_loop_entry) = |loopentry{ ls_line-line }|.
        rv_mm = rv_mm && |  { lv_loop_entry }("{ lv_label }")\n|.
        IF lv_loop_previous IS NOT INITIAL.
          lv_edges = lv_edges && |  { lv_loop_previous } --> { lv_loop_entry }\n|.
        ENDIF.
        lv_prev_node = lv_loop_entry.
        lv_prev_line = ls_line-line.
        " A protected block is coloured apart from a loop
        IF ls_line-word = 'TRY'.
          lv_styles = lv_styles && |class g{ ls_line-line } tryblk\n|.
        ENDIF.
        INSERT VALUE #( endline = ls_line-all ) INTO lt_sub INDEX 1.
        CONTINUE.
      ENDIF.

      " A branch is not a box of its own: its condition rides on the arrow
      " leaving the IF/CASE, which is both shorter and how the flow reads.
      FIELD-SYMBOLS <ls_br> TYPE ts_cond.
      UNASSIGN <ls_br>.
      IF ls_line-kind = 'B'.
        READ TABLE lt_cond ASSIGNING <ls_br> INDEX 1.
        " Only when the branch really belongs to that IF/CASE. A CATCH sits
        " one level down inside its TRY and used to grab the enclosing IF —
        " that is how TRY/CATCH ended up tangled with the conditions.
        IF sy-subrc = 0 AND <ls_br>-depth <> ls_line-depth.
          UNASSIGN <ls_br>.
        ENDIF.
        IF <ls_br> IS ASSIGNED.
          IF ls_line-word = 'ELSE'.
            <ls_br>-has_else = abap_true.
          ENDIF.
          " The branch just walked ends here: its trailing statements first,
          " then its tail is kept for the join at the closing statement.
          DATA(lv_tail_node) = ops_node( EXPORTING i_from  = lv_prev_line
                                                   i_to    = ls_line-line
                                                   i_id    = |y{ ls_line-line }|
                                                   i_prev  = lv_prev_node
                                                   i_label = lv_lbl
                                                   it_ops  = lt_ops
                                                   it_lines = lt_lines
                                         CHANGING  cv_mm    = rv_mm
                                                   cv_edges = lv_edges ).
          IF <ls_br>-word = 'CASE' AND <ls_br>-seen = abap_false.
            " Statements between CASE and its first WHEN run unconditionally,
            " before the dispatch — so they are not a branch, and every WHEN
            " has to fan out from the end of them rather than from the CASE.
            IF lv_tail_node <> <ls_br>-header.
              <ls_br>-header = lv_tail_node.
            ENDIF.
          ELSEIF lv_tail_node <> <ls_br>-header.
            " Still standing on the header means the branch was empty, and an
            " empty path only adds an arrow that says nothing.
            APPEND lv_tail_node TO <ls_br>-tails.
          ENDIF.
          <ls_br>-seen = abap_true.
          lv_lbl        = lv_label.
          IF ls_line-word = 'ELSE'.
            lv_lbl = 'false'.
          ENDIF.
          lv_prev_node  = <ls_br>-header.
          lv_prev_line  = ls_line-line.
          lv_prev_depth = ls_line-depth.
          CONTINUE.
        ENDIF.
      ENDIF.

      DATA(lv_shape) = SWITCH string( ls_line-word
        WHEN 'IF' OR 'CASE'                 THEN |{ lv_node }\{"{ lv_label }"\}|
        WHEN 'LOOP' OR 'DO' OR 'WHILE'      THEN |{ lv_node }[/"{ lv_label }"/]|
        WHEN 'METHOD' OR 'FORM' OR 'MODULE' THEN |{ lv_node }[["{ lv_label }"]]|
        ELSE                                     |{ lv_node }("{ lv_label }")| ).
      rv_mm = rv_mm && |  { lv_shape }\n|.

      DATA(lv_from)      = lv_prev_node.
      DATA(lv_from_line) = lv_prev_line.

      IF lv_from IS NOT INITIAL.
        " One and the same builder everywhere, so a stretch of statements
        " looks the same wherever it sits.
        DATA(lv_after_ops) = ops_node( EXPORTING i_from   = lv_from_line
                                                 i_to     = ls_line-line
                                                 i_id     = |o{ ls_line-line }|
                                                 i_prev   = lv_from
                                                 i_label  = lv_lbl
                                                 it_ops   = lt_ops
                                                 it_lines = lt_lines
                                       CHANGING  cv_mm    = rv_mm
                                                 cv_edges = lv_edges ).
        IF lv_after_ops <> lv_from.
          CLEAR lv_lbl.
          lv_edges = lv_edges && |  { lv_after_ops } --> { lv_node }\n|.
        ELSE.
          lv_edges = lv_edges && |  { lv_from }{ arrow( lv_lbl ) }{ lv_node }\n|.
          CLEAR lv_lbl.
        ENDIF.
      ENDIF.

      " An IF/CASE opens a fan-out that has to be closed again
      IF ls_line-kind = 'O' AND ls_line-all > ls_line-line
        AND ( ls_line-word = 'IF' OR ls_line-word = 'CASE' ).
        INSERT VALUE #( closeline = ls_line-all + 1
                        depth     = ls_line-depth
                        word      = ls_line-word
                        header    = lv_node ) INTO lt_cond INDEX 1.
      ENDIF.

      IF ls_line-word = 'IF' AND ls_line-kind = 'O'.
        lv_lbl = 'true'.
      ENDIF.

      lv_prev_node  = lv_node.
      lv_prev_depth = ls_line-depth.
      lv_prev_line  = ls_line-line.
    ENDLOOP.

    IF lv_prev_node IS NOT INITIAL.
      DATA(lv_final_node) = ops_node( EXPORTING i_from = lv_prev_line
                                                i_to = lines( lt_lines ) + 1
                                                i_id = 'lastops'
                                                i_prev = lv_prev_node
                                                i_label = lv_lbl
                                                it_ops = lt_ops
                                                it_lines = lt_lines
                                     CHANGING cv_mm = rv_mm cv_edges = lv_edges ).
    ENDIF.
    WHILE lines( lt_sub ) > 0.
      rv_mm = rv_mm && |  end\n|.
      DELETE lt_sub INDEX 1.
    ENDWHILE.

    " Edges last: an edge written inside a subgraph pulls its nodes into
    " that subgraph and the nesting falls apart.
    IF lv_styles IS NOT INITIAL.
      rv_mm = rv_mm && |classDef tryblk fill:#eaf6ea,stroke:#2e7d32,color:#000\n| && lv_styles.
    ENDIF.
    rv_mm = rv_mm && lv_edges.

  ENDMETHOD.


  METHOD analyze.

    FIELD-SYMBOLS <lv_src> TYPE any.
    DATA lt_stmt  TYPE tt_stmt.
    DATA lt_block TYPE tt_block.
    DATA lv_depth TYPE i.

    LOOP AT it_source ASSIGNING <lv_src>.
      APPEND INITIAL LINE TO rt_lines ASSIGNING FIELD-SYMBOL(<ls_line>).
      <ls_line>-line = sy-tabix.
      <ls_line>-text = <lv_src>.
      " 'P' rather than a blank: a string template drops trailing blanks
      <ls_line>-kind = 'P'.
    ENDLOOP.

    " One entry per statement, in program order — several statements can
    " share a line ("IF x. y. ENDIF." written on one line).
    IF io_scan IS BOUND.
      LOOP AT io_scan->statements INTO DATA(ls_statement).
        DATA(lv_statement_index) = sy-tabix.
        READ TABLE io_scan->tokens INTO DATA(ls_token) INDEX ls_statement-from.
        IF sy-subrc = 0 AND ls_token-row > 0 AND ls_token-row <= lines( rt_lines ).
          APPEND VALUE #( index = lv_statement_index line = ls_token-row
                          word = to_upper( ls_token-str ) ) TO lt_stmt.
        ENDIF.
      ENDLOOP.
    ELSE.
      LOOP AT it_kw INTO DATA(ls_kw).
        CHECK ls_kw-line > 0 AND ls_kw-line <= lines( rt_lines ).
        APPEND VALUE #( index = ls_kw-index
                        line = ls_kw-line word = to_upper( ls_kw-name ) ) TO lt_stmt.
      ENDLOOP.
    ENDIF.
    SORT lt_stmt BY index.

    " The line's own word is the first statement starting on it
    LOOP AT lt_stmt INTO DATA(ls_first).
      READ TABLE rt_lines ASSIGNING <ls_line> INDEX ls_first-line.
      CHECK sy-subrc = 0.
      DATA(lv_text) = <ls_line>-text.
      SHIFT lv_text LEFT DELETING LEADING space.
      IF lv_text IS INITIAL OR lv_text+0(1) = '*' OR lv_text+0(1) = '"'.
        CONTINUE.
      ENDIF.
      IF <ls_line>-word IS INITIAL. <ls_line>-word = ls_first-word. ENDIF.
    ENDLOOP.

    CHECK io_scan IS BOUND.

    " Blocks straight from the scanner
    LOOP AT io_scan->structures INTO DATA(ls_struc).
      READ TABLE lt_stmt INTO DATA(ls_sf) WITH KEY index = ls_struc-stmnt_from.
      CHECK sy-subrc = 0.
      READ TABLE lt_stmt INTO DATA(ls_st) WITH KEY index = ls_struc-stmnt_to.
      CHECK sy-subrc = 0.
      " KEY_START is a flag (domain BOOLEAN), not the keyword — the opening
      " word comes from the statement itself, which also filters out the
      " structures that are not blocks at all.
      DATA(lv_key) = ls_sf-word.
      CHECK closer_of( lv_key ) IS NOT INITIAL.
      " A block on one line holds nothing to fold but is still a branch
      IF ls_sf-line = ls_st-line.
        READ TABLE rt_lines ASSIGNING <ls_line> INDEX ls_sf-line.
        IF sy-subrc = 0 AND <ls_line>-kind = 'P'. <ls_line>-kind = 'S'. ENDIF.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( open = ls_sf-line close = ls_st-line word = lv_key ) TO lt_block.
    ENDLOOP.

    " Depth as a running sum over the blocks, plus the opener/closer marks
    DATA lt_delta TYPE STANDARD TABLE OF i WITH EMPTY KEY.
    DO lines( rt_lines ) TIMES.
      APPEND 0 TO lt_delta.
    ENDDO.
    LOOP AT lt_block INTO DATA(ls_block).
      READ TABLE rt_lines ASSIGNING <ls_line> INDEX ls_block-open.
      IF sy-subrc = 0. <ls_line>-kind = 'O'. ENDIF.
      READ TABLE rt_lines ASSIGNING <ls_line> INDEX ls_block-close.
      IF sy-subrc = 0. <ls_line>-kind = 'C'. ENDIF.
      READ TABLE lt_delta ASSIGNING FIELD-SYMBOL(<lv_d>) INDEX ls_block-open + 1.
      IF sy-subrc = 0. <lv_d> = <lv_d> + 1. ENDIF.
      READ TABLE lt_delta ASSIGNING <lv_d> INDEX ls_block-close.
      IF sy-subrc = 0. <lv_d> = <lv_d> - 1. ENDIF.
    ENDLOOP.

    LOOP AT rt_lines ASSIGNING <ls_line>.
      READ TABLE lt_delta INTO DATA(lv_step) INDEX sy-tabix.
      IF sy-subrc = 0. lv_depth = lv_depth + lv_step. ENDIF.
      IF lv_depth < 0. lv_depth = 0. ENDIF.
      <ls_line>-depth = lv_depth.
    ENDLOOP.

    " Branches, attached to the block that encloses them
    LOOP AT rt_lines ASSIGNING <ls_line>.
      DATA(lv_line_no) = sy-tabix.
      CHECK <ls_line>-kind = 'P'.
      CHECK <ls_line>-word IS NOT INITIAL.
      CHECK c_branches CS | { <ls_line>-word } |.
      DATA lv_owner TYPE string.
      DATA lv_owner_start TYPE i.
      CLEAR: lv_owner, lv_owner_start.
      LOOP AT lt_block INTO ls_block WHERE open < lv_line_no AND close > lv_line_no.
        IF ls_block-open > lv_owner_start.
          lv_owner_start = ls_block-open.
          lv_owner = ls_block-word.
        ENDIF.
      ENDLOOP.
      " ELSEIF/ELSE belong to IF, WHEN to CASE, CATCH/CLEANUP to TRY
      DATA(lv_ok) = COND abap_bool( WHEN
        (    ( <ls_line>-word = 'ELSEIF' OR <ls_line>-word = 'ELSE' ) AND lv_owner = 'IF' )
        OR ( <ls_line>-word = 'WHEN' AND lv_owner = 'CASE' )
        OR ( ( <ls_line>-word = 'CATCH' OR <ls_line>-word = 'CLEANUP' ) AND lv_owner = 'TRY' ) THEN abap_true ELSE abap_false ).
      CHECK lv_ok = abap_true.
      <ls_line>-kind  = 'B'.
      <ls_line>-depth = <ls_line>-depth - 1.
      IF <ls_line>-depth < 0. <ls_line>-depth = 0. ENDIF.
    ENDLOOP.

    " For every header, the segment ends before the next line at the same
    " depth that is a branch or a closer.
    LOOP AT rt_lines ASSIGNING <ls_line> WHERE kind = 'O' OR kind = 'B'.
      DATA(lv_start) = sy-tabix.
      DATA(lv_end)   = <ls_line>-line.
      DATA(lv_from)  = lv_start + 1.
      LOOP AT rt_lines ASSIGNING FIELD-SYMBOL(<ls_next>) FROM lv_from.
        IF <ls_next>-depth <= <ls_line>-depth
          AND ( <ls_next>-kind = 'B' OR <ls_next>-kind = 'C' ).
          EXIT.
        ENDIF.
        lv_end = <ls_next>-line.
      ENDLOOP.
      <ls_line>-end = lv_end.
    ENDLOOP.

    " Openers also get the whole-block extent
    LOOP AT rt_lines ASSIGNING <ls_line> WHERE kind = 'O'.
      DATA(lv_ostart) = sy-tabix.
      DATA(lv_ofrom)  = lv_ostart + 1.
      LOOP AT rt_lines ASSIGNING <ls_next> FROM lv_ofrom.
        IF <ls_next>-kind = 'C' AND <ls_next>-depth = <ls_line>-depth.
          <ls_line>-all = <ls_next>-line - 1.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF <ls_line>-all < <ls_line>-line. <ls_line>-all = <ls_line>-line. ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD closer_of.
    CASE i_word.
      WHEN 'IF'.      r_closer = 'ENDIF'.
      WHEN 'CASE'.    r_closer = 'ENDCASE'.
      WHEN 'LOOP'.    r_closer = 'ENDLOOP'.
      WHEN 'DO'.      r_closer = 'ENDDO'.
      WHEN 'WHILE'.   r_closer = 'ENDWHILE'.
      WHEN 'TRY'.     r_closer = 'ENDTRY'.
      WHEN 'METHOD'.  r_closer = 'ENDMETHOD'.
      WHEN 'FORM'.    r_closer = 'ENDFORM'.
      WHEN 'MODULE'.  r_closer = 'ENDMODULE'.
      WHEN 'SELECT'.  r_closer = 'ENDSELECT'.
      WHEN 'AT'.      r_closer = 'ENDAT'.
      WHEN 'PROVIDE'. r_closer = 'ENDPROVIDE'.
    ENDCASE.
  ENDMETHOD.


  METHOD arrow.
    IF i_label IS INITIAL.
      r_text = ` --> `.
    ELSE.
      " Quoted: an unquoted edge label ends at the first bracket, and
      " conditions like m_tabname+0(3) = 'HRP' are full of them.
      r_text = | -->\|"{ i_label }"\| |.
    ENDIF.
  ENDMETHOD.


  METHOD ops_node.

    r_node = i_prev.
    CHECK i_prev IS NOT INITIAL.
    CHECK i_from >= 0 AND i_to > i_from + 1.

    READ TABLE it_ops INTO DATA(lv_to_cnt) INDEX i_to - 1.
    CHECK sy-subrc = 0.
    DATA lv_fr_cnt TYPE i.
    IF i_from > 0.
      READ TABLE it_ops INTO lv_fr_cnt INDEX i_from.
      CHECK sy-subrc = 0.
    ENDIF.

    DATA(lv_ops) = lv_to_cnt - lv_fr_cnt.
    CHECK lv_ops > 0.

    DATA(lv_label) = i_label.
    LOOP AT it_lines INTO DATA(ls_op)
      WHERE line > i_from AND line < i_to
        AND kind = 'P' AND word IS NOT INITIAL.
      CHECK c_decls NS | { ls_op-word } |.
      DATA(lv_op_node) = |{ i_id }_{ ls_op-line }|.
      cv_mm = cv_mm && |  { lv_op_node }("{ scheme_label( ls_op-text ) }")\n|.
      cv_edges = cv_edges && |  { r_node }{ arrow( lv_label ) }{ lv_op_node }\n|.
      r_node = lv_op_node.
      CLEAR lv_label.
    ENDLOOP.

  ENDMETHOD.


  METHOD scheme_label.
    r_text = condense( i_text ).
    " The diagram source passes through HTML twice, so angle brackets are
    " read as tags: FIELD-SYMBOL(<WATCH>) loses everything from the '<' on.
    " Entities do not survive either — they decode back on the second pass —
    " so the brackets are replaced outright.
    REPLACE ALL OCCURRENCES OF '<>' IN r_text WITH ' NE '.
    REPLACE ALL OCCURRENCES OF '<=' IN r_text WITH ' LE '.
    REPLACE ALL OCCURRENCES OF '>=' IN r_text WITH ' GE '.
    REPLACE ALL OCCURRENCES OF '->' IN r_text WITH '.'.
    REPLACE ALL OCCURRENCES OF '=>' IN r_text WITH '.'.
    REPLACE ALL OCCURRENCES OF '<' IN r_text WITH '('.
    REPLACE ALL OCCURRENCES OF '>' IN r_text WITH ')'.
    " Characters that would end a mermaid node or its label
    REPLACE ALL OCCURRENCES OF '"' IN r_text WITH c_apos.
    REPLACE ALL OCCURRENCES OF '[' IN r_text WITH '('.
    REPLACE ALL OCCURRENCES OF ']' IN r_text WITH ')'.
    REPLACE ALL OCCURRENCES OF '{' IN r_text WITH '('.
    REPLACE ALL OCCURRENCES OF '}' IN r_text WITH ')'.
    REPLACE ALL OCCURRENCES OF '|' IN r_text WITH '/'.
    REPLACE ALL OCCURRENCES OF ';' IN r_text WITH ' '.
    IF strlen( r_text ) > 80.
      r_text = |{ r_text(77) }...|.
    ENDIF.
  ENDMETHOD.

ENDCLASS.
