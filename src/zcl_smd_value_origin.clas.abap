"! Where a value comes from, read off the source.
"!
"! Starting from one variable, the analysis walks backwards: the statement
"! that last assigned it, the values that statement reads, the statement
"! that produced each of those, and so on. A call is followed into the
"! callee through its exporting, changing and returning parameters; a
"! SELECT ends in the tables it reads; an assignment under IF, CASE, COND
"! or LOOP carries the branch that has to hold for it to run.
"!
"! Three things come out of it:
"!   * the set of statements that contribute to the value - the BSE slice,
"!     which ZCL_SMD_FLOW_VIEW uses to grey out everything else;
"!   * a derivation tree, where every node is one step and its children are
"!     the values it was built from;
"!   * the formula: that tree written out as one expression, with the
"!     branches spelled out and the database reads listed beside it.
"!
"! It is a static analysis of the written code, not a replay of a run: it
"! says what could have produced the value, in the order the source implies.
"! Ported from the VERTEX value-origin analysis.
CLASS zcl_smd_value_origin DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    " What one node of the derivation stands for. The formula and the tree
    " read it; the view colours by it.
    CONSTANTS: c_kind_value  TYPE string VALUE 'V',  " the variable asked about
               c_kind_calc   TYPE string VALUE 'A',  " an assignment
               c_kind_select TYPE string VALUE 'Q',  " a SELECT into it
               c_kind_call   TYPE string VALUE 'K',  " a call that returns it
               c_kind_cond   TYPE string VALUE 'C',  " a branch that has to hold
               c_kind_loop   TYPE string VALUE 'L',  " the loop it is read in
               c_kind_param  TYPE string VALUE 'P',  " actual -> formal
               c_kind_data   TYPE string VALUE 'D',  " the database rows
               c_kind_input  TYPE string VALUE 'I',  " a declaration or input
               c_kind_open   TYPE string VALUE 'X'.  " where the walk stopped

    " One node of the derivation.
    TYPES: BEGIN OF ts_point,
             id      TYPE i,
             parent  TYPE i,
             level   TYPE i,
             kind    TYPE string,
             var     TYPE string,
             include TYPE program,
             line    TYPE i,
             utype   TYPE string,
             uname   TYPE string,
             owner   TYPE string,
             text    TYPE string,
             expr    TYPE string,   " right-hand side, for the formula
             cond    TYPE string,   " the branch, on a condition node
             part    TYPE string,   " the component written, on a partial write
             value   TYPE string,   " what it held at that step, over the recording
             plain   TYPE abap_bool, " its expression is arithmetic, so it can be written out
             step    TYPE i,        " recorded step, 0 when the walk is static
             note    TYPE string,   " why the walk stopped, when it did
             "the statement's right-hand side in pieces, as ZCL_SMD_STMT
             "reads it: a name it reads stays whole in CHAIN, everything
             "else is text. EXPR is the same thing as one string, and a
             "string can only be put together again by searching for names
             "in it, which is what the formula used to do.
             pieces  TYPE zcl_smd_stmt=>tt_piece,
           END OF ts_point,
           tt_point TYPE STANDARD TABLE OF ts_point WITH EMPTY KEY.

    " One database read the value rests on - the "where the values come
    " from" list beside the formula.
    TYPES: BEGIN OF ts_source,
             var   TYPE string,
             text  TYPE string,
             "the statement as it stands in the source. Several variables
             "come out of one read, and that is what groups them into one
             "line - TEXT is cut down per variable and differs between them
             stmt  TYPE string,
             owner TYPE string,
             "the point of the read, so the name can be jumped from
             id    TYPE i,
           END OF ts_source,
           tt_source TYPE STANDARD TABLE OF ts_source WITH EMPTY KEY.

    TYPES: BEGIN OF ts_place,
             include TYPE program,
             line    TYPE i,
           END OF ts_place,
           tt_place TYPE STANDARD TABLE OF ts_place WITH EMPTY KEY.

    CONSTANTS: c_src_static  TYPE string VALUE 'STATIC',
               c_src_history TYPE string VALUE 'HISTORY'.

    "the folding reads this tree through the interface
    INTERFACES zif_smd_formula_src.

    METHODS constructor
      IMPORTING io_model    TYPE REF TO zcl_smd_flow_model
                io_debugger TYPE REF TO zcl_smd_debugger_base.

    "! "the same as one rule" over the static derivation, empty when the
    "! value was not built up step by step.
    METHODS folded_rule
      RETURNING VALUE(rv_html) TYPE string.

    "! The whole static derivation as one line.
    METHODS folded_line
      RETURNING VALUE(rv_html) TYPE string.

    "! Runs the analysis for one variable. I_INCLUDE / I_LINE say where the
    "! value is observed; left out, the last assignment anywhere in the main
    "! program is taken.
    METHODS analyse
      IMPORTING i_var     TYPE string
                i_include TYPE program OPTIONAL
                i_line    TYPE i OPTIONAL
                i_depth   TYPE i DEFAULT 8
                i_source  TYPE string DEFAULT c_src_static.

    "! The derivation tree of the last ANALYSE, in pre-order.
    METHODS points
      RETURNING VALUE(rt_point) TYPE tt_point.

    "! Every statement the value depends on - the BSE slice.
    METHODS slice
      RETURNING VALUE(rt_place) TYPE tt_place.

    "! True when the slice holds this statement.
    METHODS in_slice
      IMPORTING i_include     TYPE program
                i_line        TYPE i
      RETURNING VALUE(rv_hit) TYPE abap_bool.

    "! The derivation written out as one expression, nothing simplified.
    METHODS formula
      RETURNING VALUE(rv_text) TYPE string.

    "! The same expression for the page: every name that has a statement
    "! behind it is a link to it, the rest is escaped.
    METHODS formula_html
      RETURNING VALUE(rv_html) TYPE string.

    "! The database reads the formula rests on, in the order they were met.
    METHODS sources
      RETURNING VALUE(rt_source) TYPE tt_source.

    "! The read at node I_ID taken apart for a replay: the tables, the
    "! join, and every condition of its WHERE with the value the
    "! recording held for its host variable at step I_STEP. A read the
    "! walk never met, or one that cannot be put back together, comes
    "! back with OK = false and ERR saying why.
    METHODS select_query
      IMPORTING i_id            TYPE i
                i_step          TYPE i
      RETURNING VALUE(rs_query) TYPE zcl_smd_sql=>ts_query.

    "! True when the recording holds a value for the variable at that
    "! step - an empty value is a value, and a missing one is not.
    METHODS value_known
      IMPORTING i_var         TYPE string
                i_step        TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

  PRIVATE SECTION.

    " One token of the source, as CL_CI_SCAN read it.
    TYPES: BEGIN OF ts_tok,
             str  TYPE string,
             line TYPE i,
             type TYPE c LENGTH 1,
           END OF ts_tok,
           tt_tok TYPE STANDARD TABLE OF ts_tok WITH EMPTY KEY.

    " One ABAP statement: the tokens the walk reads, and the text the tree
    " shows. LINE is where it starts, LAST where its period is.
    TYPES: BEGIN OF ts_stmt,
             idx  TYPE i,
             line TYPE i,
             last TYPE i,
             kw   TYPE string,
             text TYPE string,
             toks TYPE tt_tok,
           END OF ts_stmt,
           tt_stmt TYPE STANDARD TABLE OF ts_stmt WITH EMPTY KEY.

    "The tokens of one SELECT the walk met, kept so the read can be
    "taken apart again when the user asks for its rows.
    TYPES: BEGIN OF ts_read,
             id     TYPE i,
             toks   TYPE tt_tok,
             column TYPE string,
           END OF ts_read.

    TYPES: BEGIN OF ts_stmt_cache,
             include TYPE program,
             stmts   TYPE tt_stmt,
           END OF ts_stmt_cache.

    " A branch a statement sits in: the IF / CASE / LOOP that opens it and,
    " for CASE and ELSE, the arm it is under.
    TYPES: BEGIN OF ts_cond,
             text   TYPE string,
             branch TYPE string,
             toks   TYPE tt_tok,
             line   TYPE i,
             loop   TYPE abap_bool,
           END OF ts_cond,
           tt_cond TYPE STANDARD TABLE OF ts_cond WITH EMPTY KEY.

    TYPES: BEGIN OF ts_fold_name,
             name TYPE string,
             id   TYPE i,
           END OF ts_fold_name.

    DATA mt_fold_name TYPE STANDARD TABLE OF ts_fold_name WITH EMPTY KEY.

    " The signature of one point and of everything under it, kept by point
    " id so that one pass over the tree is enough to build them all.
    TYPES: BEGIN OF ts_sign,
             id   TYPE i,
             sign TYPE string,
           END OF ts_sign,
           tt_sign TYPE HASHED TABLE OF ts_sign WITH UNIQUE KEY id.

    " The statement one child of a node stands for, note left out: two
    " children with the same one are the same step of the derivation,
    " reached twice under the one node.
    TYPES: BEGIN OF ts_twin,
             key TYPE string,
             id  TYPE i,
           END OF ts_twin.

    TYPES: BEGIN OF ts_frame,
             callee TYPE zcl_smd_flow_model=>ts_unit,
             caller TYPE zcl_smd_flow_model=>ts_unit,
             line TYPE i,
             budget TYPE i,
             binds TYPE zcl_smd_stmt=>tt_bind,
           END OF ts_frame.
    DATA mt_frame TYPE STANDARD TABLE OF ts_frame WITH EMPTY KEY.

    DATA: mo_model    TYPE REF TO zcl_smd_flow_model,
          mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mo_stmt     TYPE REF TO zcl_smd_stmt,
          mo_fold     TYPE REF TO zcl_smd_formula_fold,
          mt_point    TYPE tt_point,
          mt_place    TYPE tt_place,
          mt_source   TYPE tt_source,
          mt_stmt     TYPE STANDARD TABLE OF ts_stmt_cache WITH EMPTY KEY,
          mv_id       TYPE i,
          mv_var      TYPE string.

    "! Traces one variable inside one routine, upwards from I_UPTO.
    METHODS trace
      IMPORTING i_var    TYPE string
                is_unit  TYPE zcl_smd_flow_model=>ts_unit
                i_upto   TYPE i
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    "! The same walk, but over the recording: the step at which the variable
    "! last changed, then the variables the statement there reads, and their
    "! own last change before it.
    METHODS trace_history
      IMPORTING i_var    TYPE string
                i_upto   TYPE i
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    "! The branch nodes of one candidate, and the values its conditions read.
    METHODS add_conds
      IMPORTING it_cond  TYPE tt_cond
                is_unit  TYPE zcl_smd_flow_model=>ts_unit
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    "! The tables a SELECT reads and the host variables it is given.
    METHODS add_select
      IMPORTING is_stmt  TYPE ts_stmt
                is_unit  TYPE zcl_smd_flow_model=>ts_unit
                i_var    TYPE string
                i_target TYPE string
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    "! Follows a call: into the callee for the parameter that carries the
    "! value, and into the actual parameters the call is given.
    METHODS add_call
      IMPORTING is_stmt  TYPE ts_stmt
                is_unit  TYPE zcl_smd_flow_model=>ts_unit
                i_var    TYPE string
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    METHODS add_point
      IMPORTING i_parent     TYPE i
                i_level      TYPE i
                i_kind       TYPE string
                i_var        TYPE string
                is_unit      TYPE zcl_smd_flow_model=>ts_unit
                i_line       TYPE i
                i_text       TYPE string
                i_expr       TYPE string OPTIONAL
                i_cond       TYPE string OPTIONAL
                i_part       TYPE string OPTIONAL
                i_value      TYPE string OPTIONAL
                i_plain      TYPE abap_bool OPTIONAL
                i_note       TYPE string OPTIONAL
                i_step       TYPE i OPTIONAL
      RETURNING VALUE(rv_id) TYPE i.

    " Base name of a variable reference: LS_X-FIELD and a field symbol with
    " a component both come back as the whole name and as the part before
    " the first '-', because the parser records assignments to either form.
    METHODS names_of
      IMPORTING i_var          TYPE string
      RETURNING VALUE(rt_name) TYPE string_table.

    "! True when I_NAME is I_BASE itself or one of its components.
    METHODS covers
      IMPORTING i_base        TYPE string
                i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The statements of an include, scanned once and kept.
    METHODS stmts
      IMPORTING i_include      TYPE program
      RETURNING VALUE(rt_stmt) TYPE tt_stmt.

    "! The token at I_INDEX, upper case; empty past the end.
    METHODS tok
      IMPORTING it_tok       TYPE tt_tok
                i_index      TYPE i
      RETURNING VALUE(rv_str) TYPE string.

    "! Index of the first I_KW at or after I_FROM, 0 when there is none.
    METHODS find_tok
      IMPORTING it_tok          TYPE tt_tok
                i_kw            TYPE string
                i_from          TYPE i DEFAULT 1
      RETURNING VALUE(rv_index) TYPE i.

    "! True when a token reads as a variable rather than a keyword, a
    "! literal or an operator.
    METHODS is_name
      IMPORTING is_tok        TYPE ts_tok
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! Every variable a run of tokens reads, without repetition.
    METHODS refs_in
      IMPORTING it_tok         TYPE tt_tok
                i_from         TYPE i DEFAULT 1
                i_to           TYPE i DEFAULT 0
      RETURNING VALUE(rt_name) TYPE string_table.

    "! The tokens of a statement written out as source text.
    METHODS text_of
      IMPORTING it_tok        TYPE tt_tok
                i_from        TYPE i DEFAULT 1
                i_to          TYPE i DEFAULT 0
      RETURNING VALUE(rv_text) TYPE string.

    "! Reads an assignment: the name written to, the expression written,
    "! and whether the old value is part of it (X = X + 1, X += 1).
    METHODS assign_of
      IMPORTING is_stmt       TYPE ts_stmt
      EXPORTING ev_name       TYPE string
                et_expr       TYPE tt_tok
                ev_compound   TYPE abap_bool
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "Only a whole functional RHS can be replaced by its returned value.
    METHODS result_method
      IMPORTING it_expr TYPE tt_tok
      RETURNING VALUE(rv_method) TYPE string.

    "! The pair a call written short - get_shipment( lv_x ) - leaves
    "! unsaid. It names no formal parameter, and ABAP allows that for one
    "! argument only, so the argument belongs to the one importing
    "! parameter of the callee. Without the pair the walk reaches that
    "! parameter inside the callee with nothing to follow it back to.
    METHODS short_bind
      IMPORTING is_stmt        TYPE ts_stmt
                is_call        TYPE zcl_smd_flow_model=>ts_call
      RETURNING VALUE(rt_bind) TYPE zcl_smd_stmt=>tt_bind.

    "! The branches the statement at I_INDEX sits in, outermost first.
    METHODS conds_at
      IMPORTING it_stmt        TYPE tt_stmt
                i_index        TYPE i
                is_unit        TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(rt_cond) TYPE tt_cond.

    "! The formula of one node, with its children substituted into it.
    METHODS formula_of
      IMPORTING i_id           TYPE i
                it_seen        TYPE string_table
      RETURNING VALUE(rv_text) TYPE string.

    "! True when an expression is plain arithmetic over values - names,
    "! numbers, literals and operators. A COND, a constructor expression
    "! or a call is not: over a recording those stand for one value the
    "! run produced, and writing their source out again says nothing.
    METHODS is_plain
      IMPORTING it_tok        TYPE tt_tok
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! A variable as the formula writes it: with the value the recording
    "! has for it, when there is one.
    METHODS named
      IMPORTING is_point       TYPE ts_point
      RETURNING VALUE(rv_text) TYPE string.

    "! The alternatives of a group written as one text, split at the bars
    "! that stand between them. Empty when the text is not one whole group,
    "! and then there is nothing to flatten.
    METHODS alts_of
      IMPORTING i_text        TYPE string
      RETURNING VALUE(rt_alt) TYPE string_table.

    "! One alternative taken apart: what it computes, and the condition it
    "! carries. "otherwise" is no condition.
    METHODS tail_of
      IMPORTING i_alt   TYPE string
      EXPORTING ev_body TYPE string
                ev_cond TYPE string.

    "! The expression over several lines: a group opens a line, each
    "! alternative starts one, and the depth is indented. The formula of a
    "! pipeline runs to a screenful on one line otherwise.
    METHODS laid_out
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_html) TYPE string.

    "! A line break and the indent of one depth.
    METHODS break
      IMPORTING i_depth        TYPE i
      RETURNING VALUE(rv_html) TYPE string.

    "! The routine a value was read in, when another value of the same name
    "! was read somewhere else; nothing when the name says it already.
    METHODS whose
      IMPORTING is_point       TYPE ts_point
      RETURNING VALUE(rv_text) TYPE string.

    "! A name on the page, linked to the statement the walk read it at.
    "! A point with no line of its own - a parameter, an unopened value -
    "! has nothing to jump to and is left as it is.
    METHODS link_to
      IMPORTING i_id           TYPE i
                i_html         TYPE string
      RETURNING VALUE(rv_html) TYPE string.

    "! How a repetition is said on the page: the table a LOOP runs over,
    "! or the bare fact of it for a DO or a WHILE.
    METHODS each_of
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! The read written short: of the field list only the column this value
    "! comes from, the tables, and the WHERE the row was chosen by. What
    "! follows - INTO, ORDER BY, UP TO - says where the row went, not where
    "! the value came from. Returns nothing when the column is not in the
    "! list, and then the statement is shown whole.
    METHODS short_select
      IMPORTING it_tok         TYPE tt_tok
                i_var          TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! The pieces of a right-hand side with the conversions folded away:
    "! CONV <type>( e ) is ( e ). The scanner splits them over two pieces,
    "! so they are joined here, before anything is drawn.
    METHODS fold_conv
      IMPORTING it_piece         TYPE zcl_smd_stmt=>tt_piece
      RETURNING VALUE(rt_piece)  TYPE zcl_smd_stmt=>tt_piece.

    "! A conversion states the type a value is read in and leaves the
    "! arithmetic alone, so neither the formula nor the derivation shows
    "! it: CONV <type>( e ) is written as ( e ).
    METHODS no_conv
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! One signature per point: what it says once it is on the screen,
    "! together with the signatures of its children - everything the view
    "! prints, and nothing it does not (the id, the level and the include
    "! are left out). Two points with the same signature say the same thing
    "! about the same value. MT_POINT is in pre-order, so a single pass
    "! backwards has every child's signature ready before its parent's.
    METHODS signs
      RETURNING VALUE(rt_sign) TYPE tt_sign.

    "! Pre-order over the tree under I_ID, with a subtree that has already
    "! been written out replaced by its own head and a note. Only a point
    "! that has children is folded: a leaf saves nothing and the note would
    "! be noise.
    METHODS emit_points
      IMPORTING i_id     TYPE i
                it_sign  TYPE tt_sign
      CHANGING  ct_sign  TYPE string_table
                ct_point TYPE tt_point.

    "! The recorded row for one variable: the last change at or before
    "! I_STEP. A row for the whole structure is only taken when the
    "! recording holds none for the component itself. EV_EARLIER says the
    "! row lies after I_STEP - the variable was never changed up to there.
    METHODS last_change
      IMPORTING i_var      TYPE string
                i_step     TYPE i
      EXPORTING ev_step    TYPE i
                er_ref     TYPE REF TO data
                ev_earlier TYPE abap_bool.

    DATA mt_read TYPE STANDARD TABLE OF ts_read WITH EMPTY KEY.

    "! What a variable held at a step of the recording, as text. Empty
    "! when the recording has no value for it, "table" or "structure"
    "! when it has one that no formula can carry.
    METHODS value_at
      IMPORTING i_var           TYPE string
                i_step          TYPE i
      RETURNING VALUE(rv_value) TYPE string.

    "! The step of the recording at which the read at node I_ID ran: the
    "! last time that line was reached up to I_UPTO, so the values its
    "! WHERE is given are the ones it saw. Zero when the recording never
    "! reached it, and then I_UPTO stands.
    METHODS read_step
      IMPORTING i_id           TYPE i
                i_upto         TYPE i
      RETURNING VALUE(rv_step) TYPE i.

    "! What a name the read is given held, following the bindings the
    "! walk already made: a formal parameter the recording has no value
    "! for is the actual it was given, and that one may have one.
    METHODS bound_value
      IMPORTING i_var    TYPE string
                i_step   TYPE i
                "! the read the name is given to, so the call above it
                "! can be asked what it was given
                i_id     TYPE i OPTIONAL
      EXPORTING ev_value TYPE string
                ev_known TYPE abap_bool
                "! the names it tried, in the order it tried them
                ev_chain TYPE string.

    METHODS replayed_value
      IMPORTING i_id    TYPE i
                i_var   TYPE string
                i_step  TYPE i
      EXPORTING ev_value TYPE string
                ev_chain TYPE string
                ev_reason TYPE string.

    "! The alternatives of one value node, written as { a | b when c }.
    METHODS branches_of
      IMPORTING i_id           TYPE i
                it_seen        TYPE string_table
      RETURNING VALUE(rv_text) TYPE string.

ENDCLASS.


CLASS zcl_smd_value_origin IMPLEMENTATION.


  METHOD constructor.
    mo_model = io_model.
    mo_debugger = io_debugger.
    mo_stmt = NEW #( io_model = io_model ).
    mo_fold = NEW #( me ).
  ENDMETHOD.


  METHOD folded_rule.
    "A conditional/iterated result has no single unconditional polynomial.
    CHECK NOT line_exists( mt_point[ kind = c_kind_cond ] )
      AND NOT line_exists( mt_point[ kind = c_kind_loop ] ).
    rv_html = mo_fold->product_form( ).
  ENDMETHOD.


  METHOD folded_line.
    CHECK NOT line_exists( mt_point[ kind = c_kind_cond ] )
      AND NOT line_exists( mt_point[ kind = c_kind_loop ] ).
    rv_html = mo_fold->inline_text( zif_smd_formula_src~root( ) ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~root.
    READ TABLE mt_point INTO DATA(ls_root) WITH KEY parent = 0.
    IF sy-subrc = 0.
      rv_id = ls_root-id.
    ENDIF.
  ENDMETHOD.


  METHOD zif_smd_formula_src~node.

    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    CHECK sy-subrc = 0.

    "a value is written by its candidate, and the statement's own text and
    "pieces live on that candidate
    DATA(lv_at) = COND i( WHEN ls_point-kind = c_kind_value
                          THEN zif_smd_formula_src~made( i_id ) ELSE i_id ).
    DATA(ls_at) = ls_point.
    IF lv_at > 0 AND lv_at <> i_id.
      READ TABLE mt_point INTO ls_at WITH KEY id = lv_at.
    ENDIF.

    rs_node = VALUE #( id     = i_id
                       var    = ls_point-var
                       value  = ls_point-value
                       text   = ls_at-text
                       pieces = fold_conv( ls_at-pieces )
                       "a value the walk did not open is as far as it goes
                       outside = COND abap_bool( WHEN ls_at-kind = c_kind_select
                                       OR ls_at-kind = c_kind_data
                                       OR ls_at-kind = c_kind_open
                                       OR ls_at-kind = c_kind_input
                                       OR ls_at-pieces IS INITIAL THEN abap_true ELSE abap_false ) ).

  ENDMETHOD.


  METHOD zif_smd_formula_src~made.

    "the one candidate that wrote it. With several branches the value has
    "no single statement behind it, and there is nothing to fold.
    DATA(lv_seen) = 0.
    LOOP AT mt_point INTO DATA(ls_cand) WHERE parent = i_id
      AND kind <> c_kind_cond AND kind <> c_kind_loop.
      IF lv_seen > 0.
        CLEAR rv_id.
        RETURN.
      ENDIF.
      lv_seen = ls_cand-id.
      rv_id   = ls_cand-id.
    ENDLOOP.

    IF rv_id = 0.
      rv_id = i_id.
    ELSE.
      READ TABLE mt_point INTO DATA(ls_next) WITH KEY id = rv_id.
      IF ls_next-kind = c_kind_call OR ls_next-kind = c_kind_param
        OR ls_next-kind = c_kind_value.
        rv_id = zif_smd_formula_src~made( rv_id ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_smd_formula_src~read_in.

    LOOP AT mt_point INTO DATA(ls_read)
      WHERE parent = i_id AND kind = c_kind_value.
      CHECK to_upper( ls_read-var ) = to_upper( i_chain ).
      rv_id = ls_read-id.
      RETURN.
    ENDLOOP.

  ENDMETHOD.


  METHOD zif_smd_formula_src~key_of.

    "two readings of the same name written by the same statement are the
    "same value
    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    CHECK sy-subrc = 0.
    DATA(ls_at) = ls_point.
    DATA(lv_at) = zif_smd_formula_src~made( i_id ).
    IF lv_at > 0 AND lv_at <> i_id.
      READ TABLE mt_point INTO ls_at WITH KEY id = lv_at.
    ENDIF.
    rv_key = |{ to_upper( ls_point-var ) }@{ ls_at-include }:{ ls_at-line }|.

  ENDMETHOD.


  METHOD zif_smd_formula_src~is_compound.
    "more than one piece means an operator stands between them
    DATA(ls_node) = zif_smd_formula_src~node( i_id ).
    rv_yes = COND abap_bool( WHEN lines( ls_node-pieces ) > 1 THEN abap_true ELSE abap_false ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~named.

    rv_html = escape( val    = to_lower( i_name )
                      format = cl_abap_format=>e_html_text ).
    IF i_value IS NOT INITIAL.
      rv_html = |{ rv_html } ({ escape( val    = i_value
                                        format = cl_abap_format=>e_html_text ) })|.
    ENDIF.
    rv_html = link_to( i_id = i_id i_html = rv_html ).

  ENDMETHOD.


  METHOD zif_smd_formula_src~mark.
    "the static walk marks nothing: it has no recorded values to doubt
    RETURN.
  ENDMETHOD.


  METHOD zif_smd_formula_src~equals.
    rv_html = `=`.
  ENDMETHOD.


  METHOD zif_smd_formula_src~source_text.
    rv_html = escape( val = i_text format = cl_abap_format=>e_html_text ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~collect.
    "the names the folded line leaves standing. The static pane has no
    "block that lists them yet, so they are only kept.
    APPEND VALUE #( name = i_name id = i_id ) TO mt_fold_name.
  ENDMETHOD.


  METHOD points.

    "The same value reached from several branches is traced afresh under
    "each of them: the guard in TRACE only stops a cycle along one path.
    "A repeated subtree carries nothing the first one does not, so the
    "second and later ones are shown as their head alone. MT_POINT itself
    "is left whole - FORMULA_OF reads it to substitute each derivation.
    DATA(lt_point_sign) = signs( ).
    DATA lt_sign TYPE string_table.
    LOOP AT mt_point INTO DATA(ls_root) WHERE parent = 0.
      emit_points( EXPORTING i_id     = ls_root-id
                             it_sign  = lt_point_sign
                   CHANGING  ct_sign  = lt_sign
                             ct_point = rt_point ).
    ENDLOOP.

  ENDMETHOD.


  METHOD signs.

    DATA(lv_i) = lines( mt_point ).
    WHILE lv_i >= 1.
      READ TABLE mt_point INTO DATA(ls_point) INDEX lv_i.
      DATA(lv_sign) =
             |{ ls_point-kind }~@~{ ls_point-var }~@~{ ls_point-part }|
          && |~@~{ ls_point-value }~@~{ ls_point-text }~@~{ ls_point-note }|
          && |~@~{ ls_point-uname }~@~{ ls_point-line }~@~{ ls_point-step }|.
      LOOP AT mt_point INTO DATA(ls_child) WHERE parent = ls_point-id.
        READ TABLE rt_sign INTO DATA(ls_kid) WITH TABLE KEY id = ls_child-id.
        IF sy-subrc = 0.
          lv_sign = |{ lv_sign }~#~{ ls_kid-sign }|.
        ENDIF.
      ENDLOOP.
      INSERT VALUE ts_sign( id = ls_point-id sign = lv_sign ) INTO TABLE rt_sign.
      SUBTRACT 1 FROM lv_i.
    ENDWHILE.

  ENDMETHOD.


  METHOD emit_points.

    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    READ TABLE mt_point TRANSPORTING NO FIELDS WITH KEY parent = i_id.
    DATA(lv_has_kids) = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).

    IF lv_has_kids = abap_true.
      READ TABLE it_sign INTO DATA(ls_sign) WITH TABLE KEY id = i_id.
      DATA(lv_sign) = ls_sign-sign.
      READ TABLE ct_sign TRANSPORTING NO FIELDS WITH KEY table_line = lv_sign.
      IF sy-subrc = 0.
        ls_point-note = COND string(
          WHEN ls_point-note IS INITIAL
          THEN `derived above, not written out again`
          ELSE |{ ls_point-note }, derived above, not written out again| ).
        APPEND ls_point TO ct_point.
        RETURN.
      ENDIF.
      APPEND lv_sign TO ct_sign.
    ENDIF.

    APPEND ls_point TO ct_point.

    "The same statement is reached twice under one node - by the value it
    "writes and by the row it reads, say. It is one step of the derivation
    "either way, so it keeps the one line and both notes go on it. Only a
    "second one that adds nothing of its own gives way: a leaf, or a
    "subtree that is the first one over again.
    DATA lt_twin TYPE HASHED TABLE OF ts_twin WITH UNIQUE KEY key.

    LOOP AT mt_point INTO DATA(ls_child) WHERE parent = i_id.

      DATA(lv_key) = |{ ls_child-kind }~@~{ ls_child-var }~@~{ ls_child-part }|
                  && |~@~{ ls_child-value }~@~{ ls_child-text }~@~{ ls_child-uname }|
                  && |~@~{ ls_child-include }~@~{ ls_child-line }~@~{ ls_child-step }|.
      READ TABLE lt_twin INTO DATA(ls_twin) WITH TABLE KEY key = lv_key.
      IF sy-subrc <> 0.
        INSERT VALUE ts_twin( key = lv_key id = ls_child-id ) INTO TABLE lt_twin.
      ELSE.
        READ TABLE mt_point TRANSPORTING NO FIELDS WITH KEY parent = ls_child-id.
        DATA(lv_leaf) = COND abap_bool( WHEN sy-subrc <> 0 THEN abap_true ELSE abap_false ).
        READ TABLE it_sign INTO DATA(ls_mine) WITH TABLE KEY id = ls_child-id.
        READ TABLE it_sign INTO DATA(ls_first) WITH TABLE KEY id = ls_twin-id.
        IF lv_leaf = abap_true OR ls_mine-sign = ls_first-sign.
          READ TABLE ct_point ASSIGNING FIELD-SYMBOL(<ls_kept>)
            WITH KEY id = ls_twin-id.
          IF sy-subrc = 0 AND ls_child-note IS NOT INITIAL
            AND <ls_kept>-note NS ls_child-note.
            <ls_kept>-note = COND string(
              WHEN <ls_kept>-note IS INITIAL
              THEN ls_child-note
              ELSE |{ <ls_kept>-note }, { ls_child-note }| ).
          ENDIF.
          CONTINUE.
        ENDIF.
      ENDIF.

      emit_points( EXPORTING i_id     = ls_child-id
                             it_sign  = it_sign
                   CHANGING  ct_sign  = ct_sign
                             ct_point = ct_point ).
    ENDLOOP.

  ENDMETHOD.


  METHOD slice.
    rt_place = mt_place.
  ENDMETHOD.


  METHOD sources.
    rt_source = mt_source.
  ENDMETHOD.


  METHOD in_slice.
    READ TABLE mt_place TRANSPORTING NO FIELDS
      WITH KEY include = i_include line = i_line.
    rv_hit = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
  ENDMETHOD.


  METHOD covers.
    rv_yes = COND abap_bool( WHEN i_name = i_base OR i_name CP |{ i_base }-*| THEN abap_true ELSE abap_false ).
  ENDMETHOD.


  METHOD names_of.

    DATA(lv_name) = to_upper( condense( i_var ) ).
    CHECK lv_name IS NOT INITIAL.
    APPEND lv_name TO rt_name.
    IF lv_name CS '-'.
      SPLIT lv_name AT '-' INTO TABLE DATA(lt_part).
      IF lines( lt_part ) >= 1 AND lt_part[ 1 ] IS NOT INITIAL.
        READ TABLE rt_name TRANSPORTING NO FIELDS WITH KEY table_line = lt_part[ 1 ].
        IF sy-subrc <> 0.
          APPEND lt_part[ 1 ] TO rt_name.
        ENDIF.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD add_point.

    ADD 1 TO mv_id.
    APPEND VALUE ts_point( id      = mv_id
                           parent  = i_parent
                           level   = i_level
                           kind    = i_kind
                           var     = i_var
                           include = is_unit-include
                           line    = i_line
                           utype   = is_unit-utype
                           uname   = is_unit-uname
                           owner   = is_unit-owner
                           text    = no_conv( i_text )
                           expr    = no_conv( i_expr )
                           cond    = i_cond
                           part    = i_part
                           value   = i_value
                           plain   = i_plain
                           step    = i_step
                           note    = i_note
                           pieces  = COND #( WHEN i_line > 0
                                             THEN mo_stmt->at(
                                                    i_include = is_unit-include
                                                    i_line    = i_line )-pieces )
                           ) TO mt_point.
    rv_id = mv_id.

    IF i_line > 0.
      READ TABLE mt_place TRANSPORTING NO FIELDS
        WITH KEY include = is_unit-include line = i_line.
      IF sy-subrc <> 0.
        APPEND VALUE ts_place( include = is_unit-include line = i_line ) TO mt_place.
      ENDIF.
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


  METHOD is_name.

    "only an identifier can be one, and never a literal, an operator or a
    "functional call's own name - the call is followed separately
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


  METHOD refs_in.

    DATA(lv_to) = i_to.
    IF lv_to <= 0 OR lv_to > lines( it_tok ).
      lv_to = lines( it_tok ).
    ENDIF.

    DATA(lv_i) = i_from.
    WHILE lv_i <= lv_to.
      READ TABLE it_tok INTO DATA(ls_tok) INDEX lv_i.
      IF sy-subrc = 0 AND is_name( ls_tok ) = abap_true.
        DATA(lv_name) = ls_tok-str.
        IF lv_name(1) = '@'.
          lv_name = substring( val = lv_name off = 1 ).
        ENDIF.
        READ TABLE rt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_name.
        IF sy-subrc <> 0.
          APPEND lv_name TO rt_name.
        ENDIF.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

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


  METHOD stmts.

    READ TABLE mt_stmt INTO DATA(ls_cache) WITH KEY include = i_include.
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
        DATA(lv_i) = ls_scan-from.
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
        ls_stmt-text = |{ text_of( ls_stmt-toks ) }.|.
        APPEND ls_stmt TO rt_stmt.
      ENDLOOP.
    ENDIF.

    APPEND VALUE ts_stmt_cache( include = i_include stmts = rt_stmt ) TO mt_stmt.

  ENDMETHOD.


  METHOD assign_of.

    CLEAR: ev_name, et_expr, ev_compound.

    DATA(lt_tok) = is_stmt-toks.
    DATA(lv_n) = lines( lt_tok ).
    CHECK lv_n >= 3.

    DATA(lv_from) = 0.
    DATA(lv_to) = 0.

    IF is_stmt-kw = 'MOVE'.
      "MOVE a TO b - the written name comes last
      DATA(lv_at) = find_tok( it_tok = lt_tok i_kw = 'TO' ).
      CHECK lv_at > 2 AND lv_at < lv_n.
      ev_name = tok( it_tok = lt_tok i_index = lv_at + 1 ).
      lv_from = 2.
      lv_to   = lv_at - 1.
    ELSE.
      DATA(lv_op) = tok( it_tok = lt_tok i_index = 2 ).
      CHECK lv_op = '=' OR lv_op = '+=' OR lv_op = '-=' OR lv_op = '*='
         OR lv_op = '/=' OR lv_op = '&&='.
      ev_name = tok( it_tok = lt_tok i_index = 1 ).
      IF lv_op <> '='.
        ev_compound = abap_true.
      ENDIF.
      lv_from = 3.
      lv_to   = lv_n.
    ENDIF.

    "an inline declaration writes the name inside the parentheses
    IF ev_name CS '('.
      SPLIT ev_name AT '(' INTO DATA(lv_head) DATA(lv_inner).
      REPLACE ALL OCCURRENCES OF ')' IN lv_inner WITH ``.
      IF lv_head = 'DATA' OR lv_head = 'FINAL' OR lv_head = 'FIELD-SYMBOL'.
        ev_name = lv_inner.
      ELSE.
        "a functional call, not an assignment target
        CLEAR ev_name.
      ENDIF.
    ENDIF.
    CHECK ev_name IS NOT INITIAL.

    "the trailing period is not part of the expression
    IF lv_to >= lv_from
      AND tok( it_tok = lt_tok i_index = lv_to ) = '.'.
      SUBTRACT 1 FROM lv_to.
    ENDIF.
    CHECK lv_to >= lv_from.

    DATA(lv_i) = lv_from.
    WHILE lv_i <= lv_to.
      READ TABLE lt_tok INTO DATA(ls_tok) INDEX lv_i.
      IF sy-subrc = 0.
        APPEND ls_tok TO et_expr.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

    "X = X + 1 keeps the value it had
    DATA(lt_read) = refs_in( et_expr ).
    READ TABLE lt_read TRANSPORTING NO FIELDS WITH KEY table_line = ev_name.
    IF sy-subrc = 0.
      ev_compound = abap_true.
    ENDIF.

    rv_yes = abap_true.

  ENDMETHOD.


  METHOD conds_at.

    TYPES: BEGIN OF lty_open,
             kw     TYPE string,
             text   TYPE string,
             branch TYPE string,
             toks   TYPE tt_tok,
             btoks  TYPE tt_tok,
             line   TYPE i,
             loop   TYPE abap_bool,
           END OF lty_open.
    DATA lt_open TYPE STANDARD TABLE OF lty_open WITH EMPTY KEY.

    LOOP AT it_stmt INTO DATA(ls_stmt)
      WHERE idx < i_index
        AND line >= is_unit-line
        AND line <= is_unit-last.

      CASE ls_stmt-kw.
        WHEN 'IF' OR 'CASE' OR 'LOOP' OR 'DO' OR 'WHILE' OR 'TRY' OR 'AT'.
          APPEND VALUE lty_open(
            kw   = ls_stmt-kw
            text = ls_stmt-text
            toks = ls_stmt-toks
            line = ls_stmt-line
            loop = COND abap_bool( WHEN ls_stmt-kw = 'LOOP' OR ls_stmt-kw = 'DO'
                         OR ls_stmt-kw = 'WHILE' THEN abap_true ELSE abap_false ) ) TO lt_open.

        WHEN 'ELSEIF' OR 'ELSE' OR 'WHEN' OR 'CATCH'.
          IF lines( lt_open ) > 0.
            READ TABLE lt_open ASSIGNING FIELD-SYMBOL(<ls_open>)
              INDEX lines( lt_open ).
            <ls_open>-branch = ls_stmt-text.
            <ls_open>-btoks  = ls_stmt-toks.
          ENDIF.

        WHEN 'ENDIF' OR 'ENDCASE' OR 'ENDLOOP' OR 'ENDDO' OR 'ENDWHILE'
          OR 'ENDTRY' OR 'ENDAT'.
          IF lines( lt_open ) > 0.
            DELETE lt_open INDEX lines( lt_open ).
          ENDIF.
      ENDCASE.

    ENDLOOP.

    LOOP AT lt_open INTO DATA(ls_open).
      "TRY carries no condition of its own - only its CATCH arms do
      CHECK ls_open-kw <> 'TRY' OR ls_open-branch IS NOT INITIAL.
      APPEND VALUE ts_cond(
        text   = ls_open-text
        branch = ls_open-branch
        toks   = COND tt_tok( WHEN ls_open-btoks IS NOT INITIAL
                              THEN ls_open-btoks ELSE ls_open-toks )
        line   = ls_open-line
        loop   = ls_open-loop ) TO rt_cond.
    ENDLOOP.

  ENDMETHOD.


  METHOD add_conds.

    LOOP AT it_cond INTO DATA(ls_cond).

      DATA(lv_text) = ls_cond-text.
      IF ls_cond-branch IS NOT INITIAL.
        lv_text = |{ lv_text } / { ls_cond-branch }|.
      ENDIF.

      DATA(lv_node) = add_point(
        i_parent = i_parent
        i_level  = i_level
        i_kind   = COND string( WHEN ls_cond-loop = abap_true
                                THEN c_kind_loop ELSE c_kind_cond )
        i_var    = ``
        is_unit  = is_unit
        i_line   = ls_cond-line
        i_text   = lv_text
        i_cond   = lv_text
        i_note   = COND string( WHEN ls_cond-loop = abap_true
                     THEN `possible iteration - order and count are not evaluated` ) ).

      "what the condition itself reads
      DATA(lt_read) = refs_in( it_tok = ls_cond-toks i_from = 2 ).
      LOOP AT lt_read INTO DATA(lv_read).
        trace( i_var    = lv_read
               is_unit  = is_unit
               i_upto   = ls_cond-line - 1
               i_parent = lv_node
               i_level  = i_level + 1
               i_left   = i_left
               it_path  = it_path ).
      ENDLOOP.

    ENDLOOP.

  ENDMETHOD.


  METHOD add_select.

    DATA(lt_tok) = is_stmt-toks.
    DATA(lv_into) = find_tok( it_tok = lt_tok i_kw = 'INTO' ).

    "the statement itself is kept: the rows it read are not in the source,
    "and the only way to see them is to read them again
    READ TABLE mt_read TRANSPORTING NO FIELDS WITH KEY id = i_parent.
    IF sy-subrc <> 0.
      DATA(lv_column) = COND string(
        WHEN lv_into > 0 AND i_target IS NOT INITIAL AND i_var CP |{ i_target }-*|
          AND tok( it_tok = lt_tok i_index = lv_into + 1 ) = 'CORRESPONDING'
        THEN substring( val = i_var off = strlen( i_target ) + 1 ) ).
      APPEND VALUE #( id = i_parent toks = lt_tok column = lv_column ) TO mt_read.
    ENDIF.

    "the tables it reads
    DATA lt_table TYPE string_table.
    DATA(lv_i) = 1.
    WHILE lv_i < lines( lt_tok ).
      DATA(lv_kw) = tok( it_tok = lt_tok i_index = lv_i ).
      IF lv_kw = 'FROM' OR lv_kw = 'JOIN'.
        DATA(lv_tab) = tok( it_tok = lt_tok i_index = lv_i + 1 ).
        IF lv_tab IS NOT INITIAL.
          READ TABLE lt_table TRANSPORTING NO FIELDS WITH KEY table_line = lv_tab.
          IF sy-subrc <> 0.
            APPEND lv_tab TO lt_table.
          ENDIF.
        ENDIF.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

    DATA(lv_tables) = concat_lines_of( table = lt_table sep = `, ` ).

    "the read itself already stands in the tree with its own line - the
    "warning belongs on it, not on a child that repeats it
    READ TABLE mt_point ASSIGNING FIELD-SYMBOL(<ls_read>) WITH KEY id = i_parent.
    IF sy-subrc = 0.
      <ls_read>-note = |rows of { lv_tables }: contents and sy-subrc |
                    && |need a run to be known|.
    ENDIF.

    DATA(lv_short) = short_select( it_tok = lt_tok i_var = i_var ).
    DATA(ls_src) = VALUE ts_source(
      var   = i_var
      text  = COND string( WHEN lv_short IS NOT INITIAL
                           THEN lv_short ELSE is_stmt-text )
      stmt  = is_stmt-text
      id    = i_parent
      owner = COND string( WHEN is_unit-owner IS NOT INITIAL
                           THEN is_unit-owner
                           ELSE CONV string( is_unit-include ) ) ).
    "the same read reached from several branches is the same source: it is
    "listed once
    READ TABLE mt_source TRANSPORTING NO FIELDS
      WITH KEY var = ls_src-var text = ls_src-text owner = ls_src-owner.
    IF sy-subrc <> 0.
      APPEND ls_src TO mt_source.
    ENDIF.


    "where the target of the INTO stands. It need not follow the keyword
    "at once - INTO CORRESPONDING FIELDS OF @rs_context - and everything
    "up to it belongs to the write, not to what the read is given
    DATA(lv_tgt) = 0.
    IF lv_into > 0.
      lv_tgt = lv_into + 1.
      DATA(lv_spell) = tok( it_tok = lt_tok i_index = lv_tgt ).
      WHILE lv_spell = 'TABLE' OR lv_spell = 'CORRESPONDING'
         OR lv_spell = 'FIELDS' OR lv_spell = 'OF' OR lv_spell = '@'.
        ADD 1 TO lv_tgt.
        lv_spell = tok( it_tok = lt_tok i_index = lv_tgt ).
      ENDWHILE.
    ENDIF.
    LOOP AT lt_tok INTO DATA(ls_tok).
      DATA(lv_at) = sy-tabix.
      "only an escaped host variable is certainly a value of the program -
      "a bare name after WHERE is a column of the table
      DATA(lv_read) = ls_tok-str.
      IF lv_read = '@'.
        lv_read = tok( it_tok = lt_tok i_index = lv_at + 1 ).
      ELSEIF lv_read CS '@'.
        REPLACE ALL OCCURRENCES OF '@' IN lv_read WITH ``.
      ELSE.
        CONTINUE.
      ENDIF.
      "the target of the INTO is the value itself, not an input
      CHECK lv_into = 0 OR lv_at < lv_into OR lv_at > lv_tgt.
      CHECK lv_read IS NOT INITIAL.
      CHECK lv_read(1) CA 'ABCDEFGHIJKLMNOPQRSTUVWXYZ_<'.
      CHECK covers( i_base = i_var i_name = lv_read ) = abap_false.
      trace( i_var    = lv_read
             is_unit  = is_unit
             i_upto   = is_stmt-line - 1
             i_parent = i_parent
             i_level  = i_level
             i_left   = i_left
             it_path  = it_path ).
    ENDLOOP.

  ENDMETHOD.


  METHOD short_bind.

    DATA(lv_depth) = 0.
    DATA(lv_open) = abap_false.
    DATA lt_arg TYPE tt_tok.

    LOOP AT is_stmt-toks INTO DATA(ls_short).

      IF ls_short-type = 'S'.
        CONTINUE.
      ENDIF.

      IF lv_open = abap_false.
        "the token that opens this call: RECEIVER->NAME( or NAME(
        CHECK ls_short-str CS '('.
        DATA(lv_called) = ls_short-str.
        REPLACE ALL OCCURRENCES OF '=>' IN lv_called WITH '->'.
        IF lv_called CS '->'.
          SPLIT lv_called AT '->' INTO DATA(lv_recv) lv_called.
        ENDIF.
        SPLIT lv_called AT '(' INTO lv_called DATA(lv_rest).
        CHECK to_upper( lv_called ) = to_upper( is_call-uname ).
        lv_open = abap_true.
        lv_depth = 1.
        CONTINUE.
      ENDIF.

      lv_depth = lv_depth + count( val = ls_short-str sub = '(' )
                          - count( val = ls_short-str sub = ')' ).
      IF lv_depth <= 0.
        EXIT.
      ENDIF.
      APPEND ls_short TO lt_arg.

    ENDLOOP.

    "one name and nothing else. Anything more is a named pair, an
    "expression or a nested call, and none of those is the short form
    CHECK lines( lt_arg ) = 1.
    CHECK is_name( lt_arg[ 1 ] ) = abap_true.

    DATA(lt_param) = mo_model->parameters_of( is_call-target ).
    LOOP AT lt_param INTO DATA(ls_only)
      WHERE kind = cl_abap_objectdescr=>importing.
      rt_bind = VALUE #( ( formal = ls_only-name
                           actual = lt_arg[ 1 ]-str
                           mode   = 'EXPORTING' ) ).
      EXIT.
    ENDLOOP.

  ENDMETHOD.


  METHOD result_method.

    DATA(lv_depth) = 0.
    LOOP AT it_expr INTO DATA(ls_tok).
      DATA(lv_head_depth) = lv_depth.
      IF ls_tok-str CS '->'.
        SPLIT ls_tok-str AT '->' INTO DATA(lv_prefix) DATA(lv_suffix).
        lv_head_depth = lv_depth - count( val = lv_prefix sub = ')' ).
      ENDIF.
      IF lv_head_depth = 0.
        IF ls_tok-str = '+' OR ls_tok-str = '-' OR ls_tok-str = '*'
          OR ls_tok-str = '/' OR ls_tok-str = '&&'.
          CLEAR rv_method.
          RETURN.
        ENDIF.
        IF ls_tok-str CS '(' AND ( ls_tok-str CS '->' OR ls_tok-str CS '=>' ).
          DATA(lv_name) = ls_tok-str.
          REPLACE ALL OCCURRENCES OF '=>' IN lv_name WITH '->'.
          SPLIT lv_name AT '->' INTO DATA(lv_receiver) lv_name.
          SPLIT lv_name AT '(' INTO rv_method DATA(lv_rest).
        ENDIF.
      ENDIF.
      IF ls_tok-type <> 'S'.
        lv_depth = lv_depth + count( val = ls_tok-str sub = '(' )
                            - count( val = ls_tok-str sub = ')' ).
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD add_call.

    DATA(lt_call) = mo_model->calls_of( is_unit ).
    DATA(ls_parsed) = mo_stmt->at( i_include = is_unit-include i_line = is_stmt-line ).
    assign_of( EXPORTING is_stmt = is_stmt
               IMPORTING ev_name = DATA(lv_written) et_expr = DATA(lt_expr) ).
    DATA(lv_result) = result_method( lt_expr ).

    "An unresolved interface denotes alternatives, never an arbitrary first
    "implementation. The loop order/count remains a condition in the tree.
    DATA lt_calls TYPE zcl_smd_flow_model=>tt_call.
    LOOP AT lt_call INTO DATA(ls_possible) WHERE line >= is_stmt-line AND line <= is_stmt-last.
      IF ls_possible-target-include IS INITIAL AND ls_possible-utype = 'METHOD'.
        DATA(lv_before) = lines( lt_calls ).
        DATA(lt_impl) = mo_model->implementors( ls_possible-owner ).
        LOOP AT lt_impl INTO DATA(lv_impl).
          DATA(lv_method) = |{ ls_possible-owner }~{ ls_possible-uname }|.
          DATA(lv_include) = mo_model->method_include( i_class = lv_impl i_method = lv_method ).
          CHECK lv_include IS NOT INITIAL.
          DATA(lt_units) = mo_model->units( lv_include ).
          READ TABLE lt_units INTO DATA(ls_target) WITH KEY utype = 'METHOD'.
          CHECK sy-subrc = 0.
          DATA(ls_variant) = ls_possible.
          ls_target-owner = lv_impl.
          ls_variant-target = ls_target.
          APPEND ls_variant TO lt_calls.
        ENDLOOP.
        IF lines( lt_calls ) > lv_before.
          CONTINUE.
        ENDIF.
      ENDIF.
      APPEND ls_possible TO lt_calls.
    ENDLOOP.

    LOOP AT lt_calls INTO DATA(ls_call).

      "For an assignment only the outer result is the value being traced;
      "constructors and calls used as arguments must not become outputs.
      IF lv_written IS NOT INITIAL.
        CHECK covers( i_base = lv_written i_name = i_var ) = abap_true.
        CHECK lv_result IS NOT INITIAL AND ls_call-uname = lv_result.
      ENDIF.

      DATA(lv_label) = COND string(
        WHEN ls_call-owner IS NOT INITIAL
        THEN |{ ls_call-owner }=>{ ls_call-uname }|
        ELSE ls_call-uname ).

      DATA(lv_node) = add_point( i_parent = i_parent
                                 i_level  = i_level
                                 i_kind   = c_kind_call
                                 i_var    = i_var
                                 is_unit  = is_unit
                                 i_line   = is_stmt-line
                                 i_text   = lv_label ).

      IF ls_call-target-include IS INITIAL.
        add_point( i_parent = lv_node
                   i_level  = i_level + 1
                   i_kind   = c_kind_open
                   i_var    = i_var
                   is_unit  = is_unit
                   i_line   = 0
                   i_text   = lv_label
                   i_note   = `the callee is not in this program - the walk stops here` ).
        CONTINUE.
      ENDIF.

      IF i_left <= 0.
        add_point( i_parent = lv_node i_level = i_level + 1
                   i_kind = c_kind_open i_var = i_var is_unit = is_unit
                   i_line = 0 i_text = i_var i_note = `call depth reached` ).
        CONTINUE.
      ENDIF.

      IF ls_call-owner <> ls_call-target-owner AND lines( lt_calls ) > 1.
        add_point( i_parent = lv_node i_level = i_level + 1
                   i_kind = c_kind_cond i_var = `` is_unit = is_unit
                   i_line = 0 i_text = |implementation { ls_call-target-owner }|
                   i_cond = |IF implementation = { ls_call-target-owner }| ).
      ENDIF.

      DATA(lt_bind) = ls_parsed-binds.
      IF lt_bind IS INITIAL.
        lt_bind = short_bind( is_stmt = is_stmt is_call = ls_call ).
      ENDIF.
      DATA(ls_frame) = VALUE ts_frame( callee = ls_call-target caller = is_unit
                                       line = is_stmt-line budget = i_left
                                       binds = lt_bind ).
      APPEND ls_frame TO mt_frame.
      DATA(lt_params) = mo_model->parameters_of( ls_call-target ).
      DATA(lv_outputs) = 0.
      LOOP AT lt_params INTO DATA(ls_param).
        DATA(lv_formal) = ``.
        IF lv_written IS NOT INITIAL.
          CHECK ls_param-kind = cl_abap_objectdescr=>returning.
          lv_formal = ls_param-name && substring( val = i_var off = strlen( lv_written ) ).
        ELSE.
          CHECK ls_param-kind = cl_abap_objectdescr=>exporting
             OR ls_param-kind = cl_abap_objectdescr=>changing
             OR ls_param-kind = cl_abap_objectdescr=>returning.
          LOOP AT ls_parsed-binds INTO DATA(ls_bind) WHERE formal = ls_param-name.
            CHECK ls_bind-mode = 'IMPORTING' OR ls_bind-mode = 'CHANGING'
               OR ls_bind-mode = 'RECEIVING'.
            CHECK covers( i_base = ls_bind-actual i_name = i_var ) = abap_true.
            lv_formal = ls_param-name && substring( val = i_var off = strlen( ls_bind-actual ) ).
            EXIT.
          ENDLOOP.
        ENDIF.
        CHECK lv_formal IS NOT INITIAL.
        ADD 1 TO lv_outputs.
        trace( i_var    = lv_formal
               is_unit  = ls_call-target
               i_upto   = ls_call-target-last
               i_parent = lv_node
               i_level  = i_level + 1
               i_left   = i_left - 1
               it_path  = it_path ).
      ENDLOOP.
      DELETE mt_frame INDEX lines( mt_frame ).
      IF lv_outputs = 0.
        add_point( i_parent = lv_node i_level = i_level + 1
                   i_kind = c_kind_open i_var = i_var is_unit = is_unit
                   i_line = 0 i_text = i_var
                   i_note = `no matching output parameter could be resolved` ).
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD trace.

    DATA(lv_guard) = |{ is_unit-include }/{ is_unit-uname }/{ i_var }/{ i_upto }|.
    READ TABLE it_path TRANSPORTING NO FIELDS WITH KEY table_line = lv_guard.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    DATA(lt_path) = it_path.
    APPEND lv_guard TO lt_path.

    DATA(lt_name) = names_of( i_var ).
    IF lt_name IS INITIAL.
      RETURN.
    ENDIF.

    DATA(lt_stmt) = stmts( is_unit-include ).
    DATA(lt_calls) = mo_model->calls_of( is_unit ).

    DATA(lv_to) = i_upto.
    IF lv_to > is_unit-last.
      lv_to = is_unit-last.
    ENDIF.

    "the value itself; every way it could have been produced hangs under it
    DATA(lv_root) = add_point( i_parent = i_parent
                               i_level  = i_level
                               i_kind   = c_kind_value
                               i_var    = i_var
                               is_unit  = is_unit
                               i_line   = 0
                               i_text   = i_var ).

    IF lt_stmt IS INITIAL.
      add_point( i_parent = lv_root
                 i_level  = i_level + 1
                 i_kind   = c_kind_open
                 i_var    = i_var
                 is_unit  = is_unit
                 i_line   = 0
                 i_text   = i_var
                 i_note   = |the source of { is_unit-include } could not be scanned| ).
      RETURN.
    ENDIF.

    TYPES: BEGIN OF lty_cand,
             stmt     TYPE ts_stmt,
             kind     TYPE string,
             part     TYPE string,
             target   TYPE string,
             expr     TYPE tt_tok,
             compound TYPE abap_bool,
             clear    TYPE abap_bool,
             conds    TYPE tt_cond,
           END OF lty_cand.
    DATA lt_cand TYPE STANDARD TABLE OF lty_cand WITH EMPTY KEY.

    LOOP AT lt_stmt INTO DATA(ls_stmt)
      WHERE line >= is_unit-line AND line <= lv_to.

      DATA ls_cand TYPE lty_cand.
      CLEAR ls_cand.
      ls_cand-stmt = ls_stmt.
      DATA(lv_hit) = abap_false.
      DATA(lv_part_only) = abap_false.

      "an assignment, whole or to one of its components
      assign_of( EXPORTING is_stmt     = ls_stmt
                 IMPORTING ev_name     = DATA(lv_written)
                           et_expr     = DATA(lt_expr)
                           ev_compound = DATA(lv_compound)
                 RECEIVING rv_yes      = DATA(lv_written_here) ).
      IF lv_written_here = abap_true.
        IF covers( i_base = lv_written i_name = i_var ) = abap_true.
          ls_cand-kind     = c_kind_calc.
          ls_cand-expr     = lt_expr.
          ls_cand-compound = lv_compound.
          lv_hit = abap_true.
          "A whole-structure copy preserves the requested component.
          IF lv_written <> i_var AND lines( lt_expr ) = 1
            AND is_name( lt_expr[ 1 ] ) = abap_true.
            ls_cand-expr[ 1 ]-str = lt_expr[ 1 ]-str
              && substring( val = i_var off = strlen( lv_written ) ).
          ENDIF.
          DATA(lv_result_method) = result_method( lt_expr ).
          IF lv_result_method IS NOT INITIAL.
            LOOP AT lt_calls TRANSPORTING NO FIELDS
              WHERE line >= ls_stmt-line AND line <= ls_stmt-last
                AND uname = lv_result_method.
              ls_cand-kind = c_kind_call.
              EXIT.
            ENDLOOP.
          ENDIF.
        ELSEIF lv_written CP |{ i_var }-*|.
          "a write to one component leaves the rest as it was: it is kept
          "beside the definitions before it, not in their place
          ls_cand-kind      = c_kind_calc.
          ls_cand-expr      = lt_expr.
          ls_cand-compound  = lv_compound.
          ls_cand-part      = substring( val = lv_written off = strlen( i_var ) ).
          lv_hit      = abap_true.
          lv_part_only = abap_true.
        ENDIF.
      ENDIF.

      "CLEAR / FREE put the initial value there
      IF lv_hit = abap_false AND ( ls_stmt-kw = 'CLEAR' OR ls_stmt-kw = 'FREE' ).
        IF covers( i_base = tok( it_tok = ls_stmt-toks i_index = 2 )
                   i_name = i_var ) = abap_true.
          ls_cand-kind  = c_kind_calc.
          ls_cand-clear = abap_true.
          lv_hit = abap_true.
        ENDIF.
      ENDIF.

      "a SELECT that reads into it
      IF lv_hit = abap_false AND ls_stmt-kw = 'SELECT'.
        DATA(lv_into) = find_tok( it_tok = ls_stmt-toks i_kw = 'INTO' ).
        IF lv_into > 0.
          DATA(lv_at) = lv_into + 1.
          WHILE tok( it_tok = ls_stmt-toks i_index = lv_at ) = 'TABLE'
             OR tok( it_tok = ls_stmt-toks i_index = lv_at ) = 'CORRESPONDING'
             OR tok( it_tok = ls_stmt-toks i_index = lv_at ) = 'FIELDS'
             OR tok( it_tok = ls_stmt-toks i_index = lv_at ) = 'OF'
             OR tok( it_tok = ls_stmt-toks i_index = lv_at ) = '@'.
            ADD 1 TO lv_at.
          ENDWHILE.
          DATA(lv_target) = tok( it_tok = ls_stmt-toks i_index = lv_at ).
          REPLACE ALL OCCURRENCES OF '@' IN lv_target WITH ``.
          IF lv_target CS '('.
            SPLIT lv_target AT '(' INTO DATA(lv_head) DATA(lv_inner).
            REPLACE ALL OCCURRENCES OF ')' IN lv_inner WITH ``.
            IF lv_head = 'DATA' OR lv_head = 'FINAL'.
              lv_target = lv_inner.
            ENDIF.
          ENDIF.
          IF covers( i_base = lv_target i_name = i_var ) = abap_true.
            ls_cand-kind = c_kind_select.
            ls_cand-target = lv_target.
            lv_hit = abap_true.
          ENDIF.
        ENDIF.
      ENDIF.

      "a call that hands it back
      IF lv_hit = abap_false.
        DATA(lv_out) = 0.
        LOOP AT ls_stmt-toks INTO DATA(ls_tok).
          DATA(lv_ix) = sy-tabix.
          IF ls_tok-str = 'IMPORTING' OR ls_tok-str = 'CHANGING'
            OR ls_tok-str = 'RECEIVING'.
            lv_out = lv_ix.
          ELSEIF lv_out > 0 AND is_name( ls_tok ) = abap_true
            AND covers( i_base = ls_tok-str i_name = i_var ) = abap_true.
            ls_cand-kind = c_kind_call.
            lv_hit = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
      ENDIF.

      CHECK lv_hit = abap_true.

      ls_cand-conds = conds_at( it_stmt = lt_stmt
                                i_index = ls_stmt-idx
                                is_unit = is_unit ).

      "a definition that always runs replaces everything before it
      IF ls_cand-conds IS INITIAL AND lv_part_only = abap_false.
        CLEAR lt_cand.
      ENDIF.
      APPEND ls_cand TO lt_cand.

    ENDLOOP.

    IF lt_cand IS INITIAL.

      "A formal input (including the old CHANGING value) belongs to this
      "invocation. Resume at the actual before the call, preserving its tail.
      READ TABLE mt_frame INTO DATA(ls_frame) INDEX lines( mt_frame ).
      IF sy-subrc = 0 AND ls_frame-callee-include = is_unit-include
        AND ls_frame-callee-uname = is_unit-uname.
        LOOP AT ls_frame-binds INTO DATA(ls_in)
          WHERE mode = 'EXPORTING' OR mode = 'CHANGING'.
          CHECK covers( i_base = ls_in-formal i_name = i_var ) = abap_true.
          DATA(lv_actual) = ls_in-actual
            && substring( val = i_var off = strlen( ls_in-formal ) ).
          DATA(lv_alias) = add_point( i_parent = lv_root i_level = i_level + 1
            i_kind = c_kind_param i_var = i_var is_unit = is_unit i_line = 0
            i_text = |{ i_var } = { lv_actual }| ).
          DELETE mt_frame INDEX lines( mt_frame ).
          trace( i_var = lv_actual is_unit = ls_frame-caller
                 i_upto = ls_frame-line - 1 i_parent = lv_alias
                 i_level = i_level + 2 i_left = ls_frame-budget it_path = lt_path ).
          APPEND ls_frame TO mt_frame.
          RETURN.
        ENDLOOP.
      ENDIF.

      "not assigned here: a parameter, a loop row, a declaration, or
      "something the scan does not read as an assignment. Said plainly
      "instead of guessed at.
      DATA(ls_src) = mo_model->source( is_unit-include ).
      READ TABLE ls_src-t_params INTO DATA(ls_par)
        WITH KEY name = is_unit-uname param = i_var.
      IF sy-subrc = 0.
        add_point( i_parent = lv_root
                   i_level  = i_level + 1
                   i_kind   = c_kind_param
                   i_var    = i_var
                   is_unit  = is_unit
                   i_line   = 0
                   i_text   = i_var
                   i_note   = |{ i_var } is a parameter of { is_unit-uname }| ).
        RETURN.
      ENDIF.

      LOOP AT lt_stmt INTO DATA(ls_loop)
        WHERE kw = 'LOOP' AND line >= is_unit-line AND line <= lv_to.
        DATA(lv_in) = find_tok( it_tok = ls_loop-toks i_kw = 'INTO' ).
        CHECK lv_in > 0.
        DATA(lv_row) = tok( it_tok = ls_loop-toks i_index = lv_in + 1 ).
        IF lv_row = 'DATA' OR lv_row CP 'DATA(*)' OR lv_row CP 'FIELD-SYMBOL(*)'.
          IF lv_row CS '('.
            SPLIT lv_row AT '(' INTO DATA(lv_h) DATA(lv_name).
            REPLACE ALL OCCURRENCES OF ')' IN lv_name WITH ``.
            lv_row = lv_name.
          ELSE.
            lv_row = tok( it_tok = ls_loop-toks i_index = lv_in + 2 ).
          ENDIF.
        ENDIF.
        CHECK covers( i_base = lv_row i_name = i_var ) = abap_true.
        DATA(lv_lnode) = add_point( i_parent = lv_root
                                    i_level  = i_level + 1
                                    i_kind   = c_kind_loop
                                    i_var    = i_var
                                    is_unit  = is_unit
                                    i_line   = ls_loop-line
                                    i_text   = ls_loop-text
                                    i_note   = `one row of the table read here` ).
        IF i_left >= 0.
          DATA(lv_att) = find_tok( it_tok = ls_loop-toks i_kw = 'AT' ).
          DATA(lt_tabname) = refs_in( it_tok = ls_loop-toks
                                      i_from = lv_att + 1
                                      i_to   = lv_in - 1 ).
          LOOP AT lt_tabname INTO DATA(lv_tabname).
            trace( i_var    = lv_tabname
                   is_unit  = is_unit
                   i_upto   = ls_loop-line - 1
                   i_parent = lv_lnode
                   i_level  = i_level + 2
                   i_left   = i_left
                   it_path  = lt_path ).
          ENDLOOP.
        ENDIF.
        RETURN.
      ENDLOOP.

      LOOP AT lt_stmt INTO DATA(ls_decl)
        WHERE ( kw = 'DATA' OR kw = 'STATICS' OR kw = 'CONSTANTS'
             OR kw = 'PARAMETERS' OR kw = 'SELECT-OPTIONS' OR kw = 'TYPES' )
          AND line >= is_unit-line AND line <= lv_to.
        CHECK covers( i_base = tok( it_tok = ls_decl-toks i_index = 2 )
                      i_name = i_var ) = abap_true.
        add_point( i_parent = lv_root
                   i_level  = i_level + 1
                   i_kind   = c_kind_input
                   i_var    = i_var
                   is_unit  = is_unit
                   i_line   = ls_decl-line
                   i_text   = ls_decl-text
                   i_note   = `its initial or entered value` ).
        RETURN.
      ENDLOOP.

      add_point( i_parent = lv_root
                 i_level  = i_level + 1
                 i_kind   = c_kind_open
                 i_var    = i_var
                 is_unit  = is_unit
                 i_line   = 0
                 i_text   = i_var
                 i_note   = |not assigned in { is_unit-uname }| ).
      RETURN.

    ENDIF.

    LOOP AT lt_cand INTO ls_cand.

      DATA(lv_node) = add_point(
        i_parent = lv_root
        i_level  = i_level + 1
        i_kind   = ls_cand-kind
        i_var    = i_var
        is_unit  = is_unit
        i_line   = ls_cand-stmt-line
        i_text   = ls_cand-stmt-text
        i_expr   = text_of( ls_cand-expr )
        i_part   = ls_cand-part ).

      IF ls_cand-kind = c_kind_calc AND lines( ls_cand-expr ) = 1
        AND is_name( ls_cand-expr[ 1 ] ) = abap_true.
        "The scanner's pieces still describe the whole-structure copy.
        READ TABLE mt_point ASSIGNING FIELD-SYMBOL(<ls_projected>) WITH KEY id = lv_node.
        <ls_projected>-pieces = VALUE #( ( chain = ls_cand-expr[ 1 ]-str ) ).
      ENDIF.

      add_conds( it_cond  = ls_cand-conds
                 is_unit  = is_unit
                 i_parent = lv_node
                 i_level  = i_level + 2
                 i_left   = i_left
                 it_path  = lt_path ).

      IF ls_cand-clear = abap_true.
        add_point( i_parent = lv_node
                   i_level  = i_level + 2
                   i_kind   = c_kind_input
                   i_var    = i_var
                   is_unit  = is_unit
                   i_line   = 0
                   i_text   = `initial value`
                   i_expr   = `initial value` ).
        CONTINUE.
      ENDIF.

      CASE ls_cand-kind.

        WHEN c_kind_select.
          add_select( is_stmt  = ls_cand-stmt
                      is_unit  = is_unit
                      i_var    = i_var
                      i_target = ls_cand-target
                      i_parent = lv_node
                      i_level  = i_level + 2
                      i_left   = i_left
                      it_path  = lt_path ).

        WHEN c_kind_call.
          add_call( is_stmt  = ls_cand-stmt
                    is_unit  = is_unit
                    i_var    = i_var
                    i_parent = lv_node
                    i_level  = i_level + 2
                    i_left   = i_left
                    it_path  = lt_path ).

        WHEN OTHERS.
          "everything the expression reads
          DATA(lt_input) = refs_in( ls_cand-expr ).
          LOOP AT lt_input INTO DATA(lv_read).
            CHECK covers( i_base = i_var i_name = lv_read ) = abap_false.
            CHECK covers( i_base = lv_read i_name = i_var ) = abap_false.

            "the formal parameter of a call is not a value this statement
            "reads: the call writes it, and what it is given stands beside
            "it as the actual, which is traced on its own. Following the
            "formal looked for an assignment of it in the calling program,
            "where there can be none, and hung "not assigned" under the
            "tree. A name that is its own actual is still read.
            DATA(lt_bind) = mo_stmt->at( i_include = is_unit-include
                                         i_line    = ls_cand-stmt-line )-binds.
            READ TABLE lt_bind INTO DATA(ls_bind) WITH KEY formal = lv_read.
            IF sy-subrc = 0 AND to_upper( ls_bind-actual ) <> to_upper( lv_read ).
              CONTINUE.
            ENDIF.

            trace( i_var    = lv_read
                   is_unit  = is_unit
                   i_upto   = ls_cand-stmt-line - 1
                   i_parent = lv_node
                   i_level  = i_level + 2
                   i_left   = i_left
                   it_path  = lt_path ).
          ENDLOOP.

          "a functional call on the same line hands a value over as well
          IF ls_cand-stmt-text CS '(' .
            add_call( is_stmt  = ls_cand-stmt
                      is_unit  = is_unit
                      i_var    = i_var
                      i_parent = lv_node
                      i_level  = i_level + 2
                      i_left   = i_left
                      it_path  = lt_path ).
          ENDIF.

      ENDCASE.

      "X = X + 1 keeps what X was before this line
      IF ls_cand-compound = abap_true.
        trace( i_var    = i_var
               is_unit  = is_unit
               i_upto   = ls_cand-stmt-line - 1
               i_parent = lv_node
               i_level  = i_level + 2
               i_left   = i_left
               it_path  = lt_path ).
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD is_plain.

    CHECK it_tok IS NOT INITIAL.

    DATA(lv_not_arith) =
      ' COND SWITCH NEW VALUE CONV EXACT REDUCE FILTER CORRESPONDING WHEN THEN ELSE' &&
      ' LET FOR BASE EXPORTING IMPORTING CHANGING RECEIVING BOOLC XSDBOOL '.

    LOOP AT it_tok INTO DATA(ls_tok).
      DATA(lv_str) = ls_tok-str.

      "a call, a component selector of a call, or an inline constructor
      IF lv_str CS '(' OR lv_str CS ')' OR lv_str CS '->' OR lv_str CS '=>'
        OR lv_str CS '~'.
        RETURN.
      ENDIF.

      IF lv_not_arith CS | { lv_str } |.
        RETURN.
      ENDIF.
    ENDLOOP.

    rv_yes = abap_true.

  ENDMETHOD.


  METHOD named.

    rv_text = COND string( WHEN is_point-value IS NOT INITIAL
                           THEN |{ is_point-var } ({ is_point-value })|
                           ELSE is_point-var ).
    rv_text = |{ rv_text }{ whose( is_point ) }|.

  ENDMETHOD.


  METHOD whose.

    "LV_PERCENT of the tax step and LV_PERCENT of the discount step are two
    "values, and a formula that calls both LV_PERCENT cannot be read. The
    "routine they were read in is said only where the name is not unique.
    CHECK is_point-var IS NOT INITIAL.
    DATA(lv_mine) = COND string( WHEN is_point-owner IS NOT INITIAL
                                 THEN is_point-owner ELSE is_point-uname ).
    CHECK lv_mine IS NOT INITIAL.

    LOOP AT mt_point INTO DATA(ls_other)
      WHERE var = is_point-var AND line > 0.
      DATA(lv_other) = COND string( WHEN ls_other-owner IS NOT INITIAL
                                    THEN ls_other-owner ELSE ls_other-uname ).
      CHECK lv_other IS NOT INITIAL AND lv_other <> lv_mine.
      rv_text = |[{ lv_mine }]|.
      RETURN.
    ENDLOOP.

  ENDMETHOD.


  METHOD last_change.

    CLEAR: ev_step, er_ref, ev_earlier.

    DATA(lv_var) = to_upper( condense( i_var ) ).
    DATA(lv_rank) = 0.
    DATA(lv_after) = 0.
    DATA lr_after TYPE REF TO data.

    LOOP AT mo_debugger->mt_vars_hist INTO DATA(ls_hist).

      DATA(lv_name) = to_upper( condense( CONV string( ls_hist-name ) ) ).
      DATA(lv_full) = to_upper( condense( |{ ls_hist-name }{ ls_hist-path }| ) ).

      "the component itself beats the structure it sits in
      DATA(lv_this) = 0.
      IF lv_full = lv_var.
        lv_this = 2.
      ELSEIF lv_name = lv_var.
        lv_this = 2.
      ELSEIF covers( i_base = lv_name i_name = lv_var ) = abap_true
          OR covers( i_base = lv_var  i_name = lv_name ) = abap_true.
        lv_this = 1.
      ENDIF.
      CHECK lv_this > 0.

      IF ls_hist-step <= i_step.
        IF lv_this > lv_rank OR ( lv_this = lv_rank AND ls_hist-step >= ev_step ).
          lv_rank = lv_this.
          ev_step = ls_hist-step.
          er_ref  = ls_hist-ref.
        ENDIF.
      ELSEIF lv_after = 0 OR ls_hist-step < lv_after.
        lv_after = ls_hist-step.
        lr_after = ls_hist-ref.
      ENDIF.

    ENDLOOP.

    CHECK ev_step = 0.

    "nothing up to here: a value that the run never changed - its first
    "recorded value is the one it had all along
    IF lv_after > 0.
      ev_earlier = abap_true.
      ev_step    = lv_after.
      er_ref     = lr_after.
    ENDIF.

  ENDMETHOD.


  METHOD value_at.

    FIELD-SYMBOLS <lv_any> TYPE any.

    last_change( EXPORTING i_var  = i_var
                           i_step = i_step
                 IMPORTING er_ref = DATA(lr_data) ).
    CHECK lr_data IS BOUND.

    "a table or a structure has no one value to write into a formula
    DATA(lo_descr) = cl_abap_typedescr=>describe_by_data_ref( lr_data ).
    CASE lo_descr->type_kind.
      WHEN cl_abap_typedescr=>typekind_table.
        rv_value = `table`.
      WHEN cl_abap_typedescr=>typekind_struct1
        OR cl_abap_typedescr=>typekind_struct2.
        rv_value = `structure`.
      WHEN OTHERS.
        ASSIGN lr_data->* TO <lv_any>.
        IF sy-subrc = 0.
          rv_value = condense( CONV string( <lv_any> ) ).
        ENDIF.
    ENDCASE.

  ENDMETHOD.


  METHOD trace_history.

    DATA(lv_guard) = |{ i_var }/{ i_upto }|.
    READ TABLE it_path TRANSPORTING NO FIELDS WITH KEY table_line = lv_guard.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    DATA(lt_path) = it_path.
    APPEND lv_guard TO lt_path.

    DATA(lt_name) = names_of( i_var ).
    IF lt_name IS INITIAL.
      RETURN.
    ENDIF.

    DATA ls_unit TYPE zcl_smd_flow_model=>ts_unit.

    "the tree has the same shape as the static one: the value, and under it
    "the step that produced it - so the formula reads both the same way
    DATA(lv_root) = add_point( i_parent = i_parent
                               i_level  = i_level
                               i_kind   = c_kind_value
                               i_var    = i_var
                               is_unit  = ls_unit
                               i_line   = 0
                               i_text   = i_var
                               i_value  = value_at( i_var  = i_var
                                                    i_step = i_upto ) ).

    "the last recorded change of that variable at or before I_UPTO. The
    "step reported is the one the history search reports as well, so both
    "features point at the same place in the recording.
    last_change( EXPORTING i_var      = i_var
                           i_step     = i_upto
                 IMPORTING ev_step    = DATA(lv_step)
                           ev_earlier = DATA(lv_earlier) ).

    IF lv_step = 0 OR lv_earlier = abap_true.
      "a value the run never changed before this point: an entered
      "parameter, a constant, something set outside the recording
      add_point( i_parent = lv_root
                 i_level  = i_level + 1
                 i_kind   = c_kind_input
                 i_var    = i_var
                 is_unit  = ls_unit
                 i_line   = 0
                 i_text   = i_var
                 i_value  = value_at( i_var = i_var i_step = i_upto )
                 i_note   = COND string(
                   WHEN lv_earlier = abap_true
                   THEN `not changed in the record`
                   ELSE `no recorded change up to this point` ) ).
      RETURN.
    ENDIF.

    READ TABLE mo_debugger->mt_steps INTO DATA(ls_step) WITH KEY step = lv_step.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ls_unit-include = ls_step-include.
    ls_unit-utype   = ls_step-eventtype.
    ls_unit-uname   = ls_step-eventname.

    "the statement that stands on the recorded line, read as tokens - the
    "recording says which line ran, the source says what it computes
    DATA ls_stmt TYPE ts_stmt.
    DATA(lt_stmt) = stmts( ls_step-include ).
    LOOP AT lt_stmt INTO DATA(ls_cand)
      WHERE line <= ls_step-line AND last >= ls_step-line.
      ls_stmt = ls_cand.
      EXIT.
    ENDLOOP.

    DATA(lv_text) = ls_stmt-text.
    IF lv_text IS INITIAL.
      DATA(ls_src) = mo_model->source( ls_step-include ).
      IF ls_src-source IS BOUND.
        FIELD-SYMBOLS <lv_line> TYPE any.
        READ TABLE ls_src-source->lines ASSIGNING <lv_line> INDEX ls_step-line.
        IF sy-subrc = 0.
          lv_text = condense( CONV string( <lv_line> ) ).
        ENDIF.
      ENDIF.
    ENDIF.

    assign_of( EXPORTING is_stmt = ls_stmt
               IMPORTING et_expr = DATA(lt_expr) ).

    DATA(lv_plain) = is_plain( lt_expr ).

    DATA(lv_node) = add_point( i_parent = lv_root
                               i_level  = i_level + 1
                               i_kind   = c_kind_calc
                               i_var    = i_var
                               is_unit  = ls_unit
                               i_line   = ls_step-line
                               i_text   = lv_text
                               i_expr   = text_of( lt_expr )
                               i_value  = value_at( i_var  = i_var
                                                    i_step = lv_step )
                               i_plain  = lv_plain
                               i_step   = lv_step ).

    IF i_left <= 1.
      RETURN.
    ENDIF.

    IF lv_plain = abap_false.
      "the value was not computed on this line - a call made it. Follow
      "what the callee handed back, where the recording kept it.
      DATA(ls_caller) = mo_model->unit_at( i_include = ls_step-include
                                           i_line    = ls_step-line ).
      IF ls_caller-include IS NOT INITIAL.
        DATA(lt_call) = mo_model->calls_of( ls_caller ).
        LOOP AT lt_call INTO DATA(ls_call)
          WHERE line = ls_step-line AND target-include IS NOT INITIAL.
          DATA(ls_callee) = mo_model->source( ls_call-target-include ).
          LOOP AT ls_callee-t_params INTO DATA(ls_param)
            WHERE name = ls_call-target-uname AND type = 'E'.
            trace_history( i_var    = ls_param-param
                           i_upto   = lv_step - 1
                           i_parent = lv_node
                           i_level  = i_level + 2
                           i_left   = i_left - 1
                           it_path  = lt_path ).
          ENDLOOP.
        ENDLOOP.
      ENDIF.
    ENDIF.

    "every value that statement reads. The tokens are taken over the
    "parser's own list: it holds keywords and literals as well, and each
    "of those would hang a dead branch off the tree.
    DATA(lt_read) = refs_in( lt_expr ).
    LOOP AT lt_read INTO DATA(lv_read).
      CHECK covers( i_base = i_var i_name = lv_read ) = abap_false.
      CHECK covers( i_base = lv_read i_name = i_var ) = abap_false.

      "a formal parameter is written by the call, not read by it - see the
      "same filter on the static walk
      DATA(lt_bind) = mo_stmt->at( i_include = ls_step-include
                                   i_line    = ls_step-line )-binds.
      READ TABLE lt_bind INTO DATA(ls_bind) WITH KEY formal = lv_read.
      IF sy-subrc = 0 AND to_upper( ls_bind-actual ) <> to_upper( lv_read ).
        CONTINUE.
      ENDIF.

      trace_history( i_var    = lv_read
                     i_upto   = lv_step - 1
                     i_parent = lv_node
                     i_level  = i_level + 2
                     i_left   = i_left - 1
                     it_path  = lt_path ).
    ENDLOOP.

  ENDMETHOD.


  METHOD analyse.

    CLEAR: mt_point, mt_place, mt_source, mt_frame, mt_read, mv_id.
    mv_var = to_upper( condense( i_var ) ).
    CHECK mv_var IS NOT INITIAL.

    IF i_source = c_src_history.
      IF mo_debugger IS NOT BOUND OR mo_debugger->mt_steps IS INITIAL.
        RETURN.
      ENDIF.
      DATA lt_hist_path TYPE string_table.
      READ TABLE mo_debugger->mt_steps INTO DATA(ls_last)
        INDEX lines( mo_debugger->mt_steps ).
      trace_history( i_var    = mv_var
                     i_upto   = ls_last-step
                     i_parent = 0
                     i_level  = 0
                     i_left   = i_depth
                     it_path  = lt_hist_path ).
      RETURN.
    ENDIF.

    DATA(lv_include) = i_include.
    IF lv_include IS INITIAL.
      lv_include = mo_model->mv_root.
    ENDIF.

    DATA(lv_line) = i_line.
    IF lv_line <= 0.
      DATA(ls_src) = mo_model->source( lv_include ).
      IF ls_src-source IS BOUND.
        lv_line = lines( ls_src-source->lines ).
      ENDIF.
    ENDIF.

    DATA(ls_unit) = mo_model->unit_at( i_include = lv_include i_line = lv_line ).
    IF ls_unit-include IS INITIAL.
      RETURN.
    ENDIF.

    DATA lt_path TYPE string_table.
    trace( i_var    = mv_var
           is_unit  = ls_unit
           i_upto   = lv_line
           i_parent = 0
           i_level  = 0
           i_left   = i_depth
           it_path  = lt_path ).

  ENDMETHOD.


  METHOD branches_of.

    DATA lt_branch TYPE string_table.

    LOOP AT mt_point INTO DATA(ls_cand) WHERE parent = i_id
      AND kind <> c_kind_cond AND kind <> c_kind_loop.

      "the branch nodes under a candidate say when it runs. A loop is not a
      "condition: it says the statement runs once per row, so it is told
      "apart instead of being read as one more AND.
      DATA lt_when TYPE string_table.
      DATA lt_each TYPE string_table.
      CLEAR: lt_when, lt_each.
      LOOP AT mt_point INTO DATA(ls_cond)
        WHERE parent = ls_cand-id
          AND ( kind = c_kind_cond OR kind = c_kind_loop ).

        IF ls_cond-kind = c_kind_loop.
          DATA(lv_each) = each_of( ls_cond-cond ).
          CHECK lv_each IS NOT INITIAL.
          READ TABLE lt_each TRANSPORTING NO FIELDS WITH KEY table_line = lv_each.
          CHECK sy-subrc <> 0.
          APPEND lv_each TO lt_each.
          CONTINUE.
        ENDIF.

        DATA(lv_when) = ls_cond-cond.
        "the keyword that opens the branch is not part of the condition
        DATA(lv_space) = find( val = lv_when sub = ` ` ).
        IF lv_space > 0.
          lv_when = substring( val = lv_when off = lv_space + 1 ).
        ENDIF.
        REPLACE ALL OCCURRENCES OF `.` IN lv_when WITH ``.
        CHECK lv_when IS NOT INITIAL.
        APPEND condense( lv_when ) TO lt_when.
      ENDLOOP.

      DATA(lv_text) = formula_of( i_id = ls_cand-id it_seen = it_seen ).
      IF ls_cand-part IS NOT INITIAL.
        lv_text = |{ lv_text } (component { ls_cand-part })|.
      ENDIF.
      "the same IF above two statements that feed each other prints twice:
      "the inner one is already said by the branch it stands in
      DATA(lv_mine) = concat_lines_of( table = lt_when sep = ` AND ` ).
      IF lv_mine IS NOT INITIAL.
        REPLACE ALL OCCURRENCES OF | when { lv_mine }| IN lv_text WITH ``.
      ENDIF.
      DATA(lv_each_all) = concat_lines_of( table = lt_each sep = `, ` ).

      "A candidate that is itself a choice brings its alternatives up into
      "this list: one list of ways the value is made reads, two nested ones
      "do not. Each of them keeps its own condition and takes this
      "candidate's on top.
      DATA(lt_alt) = COND string_table( WHEN ls_cand-part IS INITIAL
                                        THEN alts_of( lv_text ) ).
      IF lt_alt IS NOT INITIAL.
        LOOP AT lt_alt INTO DATA(lv_alt).
          tail_of( EXPORTING i_alt   = lv_alt
                   IMPORTING ev_body = DATA(lv_body)
                             ev_cond = DATA(lv_cond) ).
          IF lv_mine IS NOT INITIAL.
            lv_cond = COND string( WHEN lv_cond IS INITIAL THEN lv_mine
                                   ELSE |{ lv_cond } AND { lv_mine }| ).
          ENDIF.
          IF lv_each_all IS NOT INITIAL.
            lv_body = |{ lv_body } { lv_each_all }|.
          ENDIF.
          lv_body = COND string( WHEN lv_cond IS NOT INITIAL
                                 THEN |{ lv_body } when { lv_cond }|
                                 ELSE |{ lv_body } otherwise| ).
          APPEND lv_body TO lt_branch.
        ENDLOOP.
        CONTINUE.
      ENDIF.

      IF lv_each_all IS NOT INITIAL.
        lv_text = |{ lv_text } { lv_each_all }|.
      ENDIF.
      IF lv_mine IS NOT INITIAL.
        lv_text = |{ lv_text } when { lv_mine }|.
      ELSEIF lt_each IS INITIAL.
        lv_text = |{ lv_text } otherwise|.
      ENDIF.
      APPEND lv_text TO lt_branch.

    ENDLOOP.

    IF lt_branch IS INITIAL.
      READ TABLE mt_point INTO DATA(ls_self) WITH KEY id = i_id.
      rv_text = named( ls_self ).
      RETURN.
    ENDIF.

    IF lines( lt_branch ) = 1.
      "one way in, no need to write out that it always holds
      rv_text = lt_branch[ 1 ].
      REPLACE FIRST OCCURRENCE OF REGEX ` otherwise$` IN rv_text WITH ``.
      RETURN.
    ENDIF.

    rv_text = |\{ { concat_lines_of( table = lt_branch sep = ` | ` ) } \}|.

  ENDMETHOD.


  METHOD each_of.

    "LOOP AT <table> INTO ... : the table is what the statement is repeated
    "over. DO and WHILE name nothing, and then only the repetition is said.
    rv_text = `for each iteration`.

    DATA(lv_text) = to_upper( condense( i_text ) ).
    REPLACE ALL OCCURRENCES OF `.` IN lv_text WITH ``.
    CHECK lv_text CP 'LOOP AT *'.

    DATA(lv_rest) = condense( substring( val = lv_text off = 8 ) ).
    SPLIT lv_rest AT ` ` INTO TABLE DATA(lt_word).
    READ TABLE lt_word INTO DATA(lv_tab) INDEX 1.
    CHECK sy-subrc = 0 AND lv_tab IS NOT INITIAL.

    rv_text = |for each row of { lv_tab }|.

  ENDMETHOD.


  METHOD short_select.

    "the column is the last part of the name: LS_TARIFF-PRICE_PER_UNIT is
    "read from PRICE_PER_UNIT
    DATA(lv_col) = to_upper( condense( i_var ) ).
    WHILE lv_col CS '-'.
      SPLIT lv_col AT '-' INTO DATA(lv_head) lv_col.
    ENDWHILE.
    CHECK lv_col IS NOT INITIAL.

    "where the field list ends and where the row's destination begins
    DATA(lv_from) = 0.
    DATA(lv_stop) = 0.
    DATA(lv_i) = 1.
    WHILE lv_i <= lines( it_tok ).
      DATA(lv_kw) = tok( it_tok = it_tok i_index = lv_i ).
      IF lv_from = 0 AND lv_kw = 'FROM'.
        lv_from = lv_i.
      ELSEIF lv_from > 0 AND lv_stop = 0
        AND ( lv_kw = 'INTO' OR lv_kw = 'ORDER' OR lv_kw = 'GROUP'
           OR lv_kw = 'HAVING' OR lv_kw = 'UP' ).
        lv_stop = lv_i.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.
    CHECK lv_from > 1.
    IF lv_stop = 0.
      lv_stop = lines( it_tok ) + 1.
    ENDIF.

    "the column has to stand in the list, or this is not the read of it -
    "SELECT * and an aliased list are shown whole
    DATA(lv_named) = abap_false.
    lv_i = 2.
    WHILE lv_i < lv_from.
      IF to_upper( tok( it_tok = it_tok i_index = lv_i ) ) = lv_col.
        lv_named = abap_true.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.
    CHECK lv_named = abap_true.

    rv_text = `SELECT`.
    IF to_upper( tok( it_tok = it_tok i_index = 2 ) ) = 'SINGLE'.
      rv_text = |{ rv_text } SINGLE|.
    ENDIF.
    rv_text = |{ rv_text } { lv_col }|.

    lv_i = lv_from.
    WHILE lv_i < lv_stop.
      rv_text = |{ rv_text } { tok( it_tok = it_tok i_index = lv_i ) }|.
      ADD 1 TO lv_i.
    ENDWHILE.
    rv_text = condense( rv_text ).
    "the scanner leaves the closing period on the last token when the
    "statement ends there
    WHILE rv_text CP '*.'.
      rv_text = substring( val = rv_text len = strlen( rv_text ) - 1 ).
    ENDWHILE.
    rv_text = |{ condense( rv_text ) }.|.

  ENDMETHOD.


  METHOD fold_conv.

    "The scanner gives one piece per token, so a conversion arrives as CONV
    "and the type with its opening bracket. Together they are the bracket
    "alone; a piece that already holds both is cleaned as text.
    DATA(lv_pending) = abap_false.
    LOOP AT it_piece INTO DATA(ls_piece).

      "CONV is a word of the language and never a name, wherever the
      "scanner put it
      DATA(lv_word) = to_upper( condense( COND string(
        WHEN ls_piece-text IS NOT INITIAL
        THEN CONV string( ls_piece-text ) ELSE CONV string( ls_piece-chain ) ) ) ).

      IF lv_pending = abap_true.
        lv_pending = abap_false.
        IF strlen( lv_word ) > 1
          AND substring( val = lv_word off = strlen( lv_word ) - 1 ) = '('.
          APPEND VALUE #( text = `(` ) TO rt_piece.
          CONTINUE.
        ENDIF.
        "not a conversion after all: the word stands as it was written
        APPEND VALUE #( text = `CONV` ) TO rt_piece.
      ENDIF.

      IF lv_word = 'CONV'.
        lv_pending = abap_true.
        CONTINUE.
      ENDIF.

      IF ls_piece-chain IS INITIAL.
        APPEND VALUE #( text = no_conv( CONV string( ls_piece-text ) ) ) TO rt_piece.
      ELSE.
        APPEND ls_piece TO rt_piece.
      ENDIF.

    ENDLOOP.

    IF lv_pending = abap_true.
      APPEND VALUE #( text = `CONV` ) TO rt_piece.
    ENDIF.

  ENDMETHOD.


  METHOD no_conv.

    rv_text = i_text.
    REPLACE ALL OCCURRENCES OF REGEX `CONV\s+[A-Za-z0-9_/]+\s*\(`
      IN rv_text WITH `(` IGNORING CASE.

  ENDMETHOD.


  METHOD formula_of.

    DATA(lv_key) = |{ i_id }|.
    READ TABLE it_seen TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    DATA(lt_seen) = it_seen.
    APPEND lv_key TO lt_seen.

    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    CASE ls_point-kind.

      WHEN c_kind_value.
        rv_text = branches_of( i_id = i_id it_seen = lt_seen ).
        RETURN.

      WHEN c_kind_select OR c_kind_data OR c_kind_open.
        "a value that comes from outside the code is named, not written out
        rv_text = named( ls_point ).
        RETURN.

      WHEN c_kind_input.
        rv_text = COND string( WHEN ls_point-expr IS NOT INITIAL
                               THEN ls_point-expr ELSE named( ls_point ) ).
        RETURN.

      WHEN c_kind_call OR c_kind_param.
        "Calls and parameter bindings are transparent value transfers.
        "Several implementations remain explicit alternatives.
        READ TABLE mt_point TRANSPORTING NO FIELDS WITH KEY parent = i_id.
        IF sy-subrc = 0.
          rv_text = branches_of( i_id = i_id it_seen = lt_seen ).
        ELSE.
          rv_text = named( ls_point ).
        ENDIF.
        RETURN.

    ENDCASE.

    "an assignment: its own expression, with every value it reads written
    "into it
    IF ls_point-value IS NOT INITIAL
      AND ls_point-plain = abap_false
      AND ls_point-step > 0.
      "a COND, a constructor expression or a call: over a recording it
      "stands for the one value it produced, and that is what a formula
      "with no second reading can say about it
      rv_text = named( ls_point ).
      RETURN.
    ENDIF.

    "The right-hand side is put together from its own pieces: a piece that
    "reads a name gives way to that name's derivation, everything else
    "stands as the source wrote it. Searching for names in the finished
    "string, as the loop below does, cannot tell a read from a write - it
    "replaced the formal parameter of a call, which the call writes, and it
    "bracketed names whose derivation is the name itself. The loop is still
    "reached for a statement the scanner returned no pieces for.
    IF ls_point-pieces IS NOT INITIAL.
      LOOP AT ls_point-pieces INTO DATA(ls_piece).

        IF ls_piece-chain IS INITIAL.
          rv_text = |{ rv_text } { ls_piece-text }|.
          CONTINUE.
        ENDIF.

        DATA(lv_part) = CONV string( ls_piece-chain ).

        LOOP AT mt_point INTO DATA(ls_read)
          WHERE parent = i_id AND kind = c_kind_value.
          CHECK to_upper( ls_read-var ) = to_upper( ls_piece-chain ).
          DATA(lv_one) = formula_of( i_id = ls_read-id it_seen = lt_seen ).
          IF lv_one IS NOT INITIAL AND lv_one <> ls_read-var.
            "brackets only around an expression. Testing the substitution
            "against NAMED instead put them around a bare name too, because
            "NAMED writes the value after the name when there is one and the
            "derivation of a name that leads nowhere is the name alone.
            lv_part = COND string( WHEN lv_one CS ` ` THEN |( { lv_one } )|
                                   ELSE lv_one ).
          ENDIF.
          EXIT.
        ENDLOOP.

        rv_text = |{ rv_text } { lv_part }|.

      ENDLOOP.
      rv_text = no_conv( condense( rv_text ) ).
      RETURN.
    ENDIF.

    rv_text = COND string( WHEN ls_point-expr IS NOT INITIAL
                           THEN ls_point-expr ELSE ls_point-text ).

    LOOP AT mt_point INTO DATA(ls_child)
      WHERE parent = i_id AND kind = c_kind_value.
      DATA(lv_sub) = formula_of( i_id = ls_child-id it_seen = lt_seen ).
      CHECK lv_sub IS NOT INITIAL AND lv_sub <> ls_child-var.
      IF lv_sub NS ` ` OR lv_sub = named( ls_child ).
        "brackets belong around an expression. A single term - a number, a
        "name, a value standing for the read - needs none, and the pieces
        "above are put together by the same rule.
        rv_text = | { rv_text } |.
        REPLACE ALL OCCURRENCES OF | { ls_child-var } | IN rv_text
          WITH | { lv_sub } |.
        rv_text = condense( rv_text ).
        CONTINUE.
      ENDIF.
      rv_text = | { rv_text } |.
      REPLACE ALL OCCURRENCES OF | { ls_child-var } | IN rv_text
        WITH | ( { lv_sub } ) |.
      rv_text = condense( rv_text ).
    ENDLOOP.

  ENDMETHOD.


  METHOD formula.

    READ TABLE mt_point INTO DATA(ls_root) WITH KEY parent = 0.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    DATA lt_seen TYPE string_table.
    rv_text = |{ named( ls_root ) } = { formula_of( i_id = ls_root-id it_seen = lt_seen ) }|.

  ENDMETHOD.


  METHOD formula_html.

    "The expression is built as text and linked afterwards: the names in it
    "are the names of the points, so one pass over the finished string is
    "enough, and FORMULA itself stays plain for the fold and the tests.
    rv_html = escape( val = formula( ) format = cl_abap_format=>e_html_text ).
    CHECK rv_html IS NOT INITIAL.
    rv_html = laid_out( rv_html ).

    TYPES: BEGIN OF lty_link,
             len TYPE i,
             var TYPE string,
             id  TYPE i,
           END OF lty_link.
    DATA lt_link TYPE STANDARD TABLE OF lty_link WITH EMPTY KEY.

    "a name is linked as it is written, the routine it carries included:
    "two LV_PERCENT of different steps are two labels and two links
    LOOP AT mt_point INTO DATA(ls_point) WHERE line > 0 AND var IS NOT INITIAL.
      DATA(lv_label) = |{ ls_point-var }{ whose( ls_point ) }|.
      READ TABLE lt_link TRANSPORTING NO FIELDS WITH KEY var = lv_label.
      CHECK sy-subrc <> 0.
      APPEND VALUE lty_link( len = strlen( lv_label )
                             var = lv_label
                             id  = ls_point-id ) TO lt_link.
    ENDLOOP.

    "the longest name first, so that a component is linked whole instead of
    "through the structure it sits in
    SORT lt_link BY len DESCENDING.

    LOOP AT lt_link INTO DATA(ls_link).
      "a name ends where a name cannot go on; the test looks around the
      "match without eating it, so two names in a row are both found
      "the brackets of the routine are brackets of the pattern too
      DATA(lv_pat) = ls_link-var.
      REPLACE ALL OCCURRENCES OF `[` IN lv_pat WITH `\[`.
      REPLACE ALL OCCURRENCES OF `]` IN lv_pat WITH `\]`.
      REPLACE ALL OCCURRENCES OF REGEX
        |(^\|[^A-Z0-9_-]){ lv_pat }(?![A-Z0-9_-])|
        IN rv_html WITH |$1<a href="sapevent:SMDFPOINT_{ ls_link-id }">{ ls_link-var }</a>|.
    ENDLOOP.

  ENDMETHOD.


  METHOD alts_of.

    SPLIT condense( i_text ) AT ` ` INTO TABLE DATA(lt_word).
    DATA(lv_last) = lines( lt_word ).
    CHECK lv_last > 2.
    CHECK lt_word[ 1 ] = '{' AND lt_word[ lv_last ] = '}'.

    DATA(lv_depth) = 0.
    DATA(lv_cur) = ``.
    DATA(lv_i) = 2.
    WHILE lv_i < lv_last.
      DATA(lv_word) = lt_word[ lv_i ].

      IF lv_word = '{' OR lv_word = '('.
        ADD 1 TO lv_depth.
      ELSEIF lv_word = '}' OR lv_word = ')'.
        SUBTRACT 1 FROM lv_depth.
        "the group does not hold the whole text: leave it alone
        IF lv_depth < 0.
          CLEAR rt_alt.
          RETURN.
        ENDIF.
      ENDIF.

      IF lv_word = '|' AND lv_depth = 0.
        APPEND condense( lv_cur ) TO rt_alt.
        CLEAR lv_cur.
      ELSE.
        lv_cur = |{ lv_cur } { lv_word }|.
      ENDIF.

      ADD 1 TO lv_i.
    ENDWHILE.

    IF lv_depth <> 0.
      CLEAR rt_alt.
      RETURN.
    ENDIF.
    APPEND condense( lv_cur ) TO rt_alt.

  ENDMETHOD.


  METHOD tail_of.

    CLEAR: ev_body, ev_cond.
    SPLIT condense( i_alt ) AT ` ` INTO TABLE DATA(lt_word).

    "the alternative's own condition is the last one it carries outside any
    "bracket - what stands deeper belongs to a value written into it
    DATA(lv_depth) = 0.
    DATA(lv_at) = 0.
    DATA(lv_i) = 1.
    WHILE lv_i <= lines( lt_word ).
      DATA(lv_word) = lt_word[ lv_i ].
      IF lv_word = '{' OR lv_word = '('.
        ADD 1 TO lv_depth.
      ELSEIF lv_word = '}' OR lv_word = ')'.
        SUBTRACT 1 FROM lv_depth.
      ELSEIF lv_word = 'when' AND lv_depth = 0.
        lv_at = lv_i.
      ENDIF.
      ADD 1 TO lv_i.
    ENDWHILE.

    IF lv_at > 0.
      lv_i = 1.
      WHILE lv_i < lv_at.
        ev_body = |{ ev_body } { lt_word[ lv_i ] }|.
        ADD 1 TO lv_i.
      ENDWHILE.
      lv_i = lv_at + 1.
      WHILE lv_i <= lines( lt_word ).
        ev_cond = |{ ev_cond } { lt_word[ lv_i ] }|.
        ADD 1 TO lv_i.
      ENDWHILE.
    ELSE.
      ev_body = i_alt.
    ENDIF.

    ev_body = condense( ev_body ).
    ev_cond = condense( ev_cond ).

    "a branch with no condition of its own says so in words
    IF ev_cond IS INITIAL AND ev_body CP '* otherwise'.
      ev_body = condense( substring( val = ev_body
                                     len = strlen( ev_body ) - 10 ) ).
    ENDIF.

  ENDMETHOD.


  METHOD laid_out.

    "the groups and the bars between alternatives stand as words of their
    "own in the finished text, so laying it out is a walk over the words
    SPLIT i_text AT ` ` INTO TABLE DATA(lt_word).
    DATA(lv_depth) = 0.

    LOOP AT lt_word INTO DATA(lv_word).

      IF lv_word IS INITIAL.
        CONTINUE.
      ENDIF.

      IF lv_word = '{'.
        rv_html = |{ rv_html } \{|.
        ADD 1 TO lv_depth.
        rv_html = |{ rv_html }{ break( lv_depth ) }|.
        CONTINUE.
      ENDIF.

      IF lv_word = '}'.
        IF lv_depth > 0.
          SUBTRACT 1 FROM lv_depth.
        ENDIF.
        rv_html = |{ rv_html }{ break( lv_depth ) }\}|.
        CONTINUE.
      ENDIF.

      IF lv_word = '|' AND lv_depth > 0.
        rv_html = |{ rv_html }{ break( lv_depth ) }\||.
        CONTINUE.
      ENDIF.

      rv_html = |{ rv_html } { lv_word }|.

    ENDLOOP.

    rv_html = condense( rv_html ).

  ENDMETHOD.


  METHOD break.

    rv_html = `<br>`.
    DO i_depth TIMES.
      rv_html = |{ rv_html }&nbsp;&nbsp;|.
    ENDDO.

  ENDMETHOD.


  METHOD link_to.

    rv_html = i_html.
    CHECK i_id > 0.
    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    CHECK sy-subrc = 0 AND ls_point-line > 0.
    rv_html = |<a href="sapevent:SMDFPOINT_{ i_id }">{ i_html }</a>|.

  ENDMETHOD.


  METHOD value_known.

    last_change( EXPORTING i_var  = i_var
                           i_step = i_step
                 IMPORTING er_ref = DATA(lr_data) ).
    rv_yes = COND abap_bool( WHEN lr_data IS BOUND THEN abap_true ELSE abap_false ).

  ENDMETHOD.


  METHOD select_query.

    READ TABLE mt_read INTO DATA(ls_read) WITH KEY id = i_id.
    IF sy-subrc <> 0.
      rs_query-err = `the read is not one of this derivation`.
      RETURN.
    ENDIF.

    "the tokens as the parser wants them, and beside them what the
    "recording held for every host variable the statement names
    DATA lt_tok TYPE string_table.
    DATA lt_val TYPE zcl_smd_sql=>tt_val.

    LOOP AT ls_read-toks INTO DATA(ls_tok).
      APPEND ls_tok-str TO lt_tok.
    ENDLOOP.

    "the values the read was given are the ones of the moment it ran, not
    "of the step the user is looking at
    DATA(lv_step) = read_step( i_id = i_id i_upto = i_step ).

    LOOP AT zcl_smd_sql=>where_hosts( lt_tok ) INTO DATA(lv_name).
      bound_value( EXPORTING i_var    = lv_name
                             i_step   = lv_step
                             i_id     = i_id
                   IMPORTING ev_value = DATA(lv_value)
                             ev_known = DATA(lv_known)
                             ev_chain = DATA(lv_chain) ).
      IF lv_known = abap_false.
        replayed_value( EXPORTING i_id    = i_id
                                  i_var   = lv_name
                                  i_step  = lv_step
                        IMPORTING ev_value = lv_value
                                  ev_chain = DATA(lv_replay)
                                  ev_reason = DATA(lv_reason) ).
        IF lv_replay IS NOT INITIAL.
          lv_known = abap_true.
          lv_chain = lv_replay.
        ELSEIF lv_reason IS NOT INITIAL.
          lv_chain = |replay: { lv_reason } ({ lv_chain })|.
        ENDIF.
      ENDIF.
      APPEND VALUE #( name  = lv_name
                      value = lv_value
                      known = lv_known
                      chain = |{ lv_chain } @{ lv_step }| ) TO lt_val.
    ENDLOOP.

    rs_query = zcl_smd_sql=>parse( it_tok = lt_tok it_val = lt_val ).

  ENDMETHOD.


  METHOD replayed_value.

    CLEAR: ev_value, ev_chain, ev_reason.
    READ TABLE mt_point INTO DATA(ls_point)
      WITH KEY parent = i_id kind = c_kind_value var = i_var.
    ev_reason = |no traced input for { i_var }|.
    CHECK sy-subrc = 0.

    "Only follow an unambiguous chain of value transfers.
    DATA(lv_bindings) = i_var.
    WHILE ls_point-kind <> c_kind_select.
      DATA(lv_location) = |{ ls_point-var } in { ls_point-uname }|.
      IF ls_point-line > 0.
        lv_location = |{ lv_location }, line { ls_point-line }|.
      ENDIF.
      CASE ls_point-kind.
        WHEN c_kind_value OR c_kind_call OR c_kind_param.
        WHEN c_kind_calc.
          IF lines( ls_point-pieces ) <> 1
            OR ls_point-pieces[ 1 ]-chain IS INITIAL
            OR ls_point-pieces[ 1 ]-text IS NOT INITIAL.
            ev_reason = |{ lv_location } is calculated|.
            RETURN.
          ENDIF.
        WHEN OTHERS.
          ev_reason = COND string( WHEN ls_point-note IS NOT INITIAL THEN |{ lv_location }: { ls_point-note }|
                                   ELSE |no SELECT origin for { lv_location }| ).
          RETURN.
      ENDCASE.

      DATA(lv_parent) = ls_point-id.
      DATA(lv_parameter) = COND abap_bool( WHEN ls_point-kind = c_kind_param THEN abap_true ELSE abap_false ).
      CLEAR ls_point.
      LOOP AT mt_point INTO DATA(ls_child) WHERE parent = lv_parent.
        IF ls_point-id > 0.
          ev_reason = |several dependencies for { lv_location }|.
          RETURN.
        ENDIF.
        ls_point = ls_child.
      ENDLOOP.
      IF ls_point-id = 0.
        ev_reason = |no preceding value for { lv_location }|.
        RETURN.
      ENDIF.
      "A parameter edge follows the actual invocation used by the trace.
      "In a nested replay the enclosing call nodes may belong to a different
      "invocation, because the trace already stepped back into the caller.
      IF lv_parameter = abap_true AND ls_point-kind = c_kind_value.
        lv_bindings = |{ lv_bindings } > { ls_point-var }|.
        IF value_known( i_var = ls_point-var i_step = i_step ) = abap_true.
          ev_value = value_at( i_var = ls_point-var i_step = i_step ).
          ev_chain = lv_bindings.
          CLEAR ev_reason.
          RETURN.
        ENDIF.
      ENDIF.
    ENDWHILE.

    LOOP AT mt_point TRANSPORTING NO FIELDS WHERE parent = ls_point-id
      AND ( kind = c_kind_cond OR kind = c_kind_loop ).
      ev_reason = |SELECT at line { ls_point-line } is conditional or inside a loop|.
      RETURN.
    ENDLOOP.

    READ TABLE mt_read INTO DATA(ls_read) WITH KEY id = ls_point-id.
    ev_reason = |SELECT at line { ls_point-line } has no supported single-row target for { ls_point-var }|.
    CHECK sy-subrc = 0 AND ls_read-column IS NOT INITIAL
      AND tok( it_tok = ls_read-toks i_index = 2 ) = 'SINGLE'.
    DATA(lv_column) = ls_read-column.

    DATA(ls_query) = select_query( i_id = ls_point-id i_step = i_step ).
    ev_reason = COND string( WHEN ls_query-ok = abap_false
                             THEN |SELECT at line { ls_point-line } cannot be replayed: { ls_query-err }|
                             ELSE |SELECT at line { ls_point-line } does not read a single table| ).
    CHECK ls_query-ok = abap_true AND lines( ls_query-tables ) = 1.
    IF tok( it_tok = ls_read-toks i_index = 3 ) <> '*'.
      READ TABLE ls_query-sel TRANSPORTING NO FIELDS WITH KEY table_line = lv_column.
      ev_reason = |SELECT at line { ls_point-line } does not project { lv_column }|.
      CHECK sy-subrc = 0.
    ENDIF.
    LOOP AT ls_query-conds INTO DATA(ls_unknown) WHERE known = abap_false.
      ev_reason = |SELECT at line { ls_point-line } needs { ls_unknown-host } ({ ls_unknown-chain })|.
      RETURN.
    ENDLOOP.

    DATA(lr_tab) = zcl_smd_sql=>row_table( CHANGING cs_query = ls_query ).
    ev_reason = |SELECT at line { ls_point-line } could not create a result table: { ls_query-err }|.
    CHECK ls_query-ok = abap_true AND lr_tab IS BOUND.
    DATA(lv_where) = zcl_smd_sql=>where_of( it_cond = ls_query-conds
                                           i_extra = ls_query-extra ).
    zcl_smd_sql=>read( EXPORTING is_query = ls_query
                                 i_where  = lv_where
                                 i_rows   = 2
                       IMPORTING ev_count = DATA(lv_count)
                                 ev_error = DATA(lv_error)
                       CHANGING  cr_tab   = lr_tab ).
    ev_reason = COND string( WHEN lv_error IS NOT INITIAL THEN lv_error
                             ELSE |SELECT at line { ls_point-line } returned { lv_count } rows; expected one| ).
    CHECK lv_error IS INITIAL AND lv_count = 1.
    FIELD-SYMBOLS <lt_rows> TYPE STANDARD TABLE.
    ASSIGN lr_tab->* TO <lt_rows>.
    READ TABLE <lt_rows> ASSIGNING FIELD-SYMBOL(<ls_row>) INDEX 1.
    ev_reason = |SELECT at line { ls_point-line } returned no readable row|.
    CHECK sy-subrc = 0.
    ASSIGN COMPONENT lv_column OF STRUCTURE <ls_row> TO FIELD-SYMBOL(<lv_value>).
    ev_reason = |SELECT at line { ls_point-line } returned no readable { lv_column }|.
    CHECK sy-subrc = 0.
    TRY.
        ev_value = <lv_value>.
        ev_chain = |{ i_var } from replay of { ls_point-var } (SELECT line { ls_point-line })|.
        CLEAR ev_reason.
      CATCH cx_sy_conversion_error.
        CLEAR ev_value.
    ENDTRY.

  ENDMETHOD.


  METHOD bound_value.

    CLEAR: ev_value, ev_known, ev_chain.

    DATA(lv_var) = to_upper( condense( i_var ) ).
    ev_chain = lv_var.

    IF value_known( i_var = lv_var i_step = i_step ) = abap_true.
      ev_value = value_at( i_var = lv_var i_step = i_step ).
      ev_known = abap_true.
      RETURN.
    ENDIF.

    "the name of a formal parameter says nothing to the recording: the
    "recording holds the caller's variables. So the calls over the read
    "are walked outwards, and at every one of them the name is replaced
    "by the one the caller passed. Two levels may use the very same name
    "- IV_SCENARIO given to IV_SCENARIO - and that is a step all the
    "same: another routine, another variable.
    DATA(lv_id) = i_id.
    DO 16 TIMES.

      IF lv_id = 0.
        EXIT.
      ENDIF.

      READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = lv_id.
      IF sy-subrc <> 0.
        EXIT.
      ENDIF.

      IF ls_point-kind = c_kind_call AND ls_point-line > 0
        AND ls_point-include IS NOT INITIAL.

        DATA(lt_bind) = mo_stmt->at( i_include = ls_point-include
                                     i_line    = ls_point-line )-binds.
        LOOP AT lt_bind INTO DATA(ls_bind).
          CHECK ls_bind-actual IS NOT INITIAL.
          DATA(lv_formal) = to_upper( condense( ls_bind-formal ) ).
          DATA(lv_actual) = ``.
          IF lv_formal = lv_var.
            lv_actual = to_upper( condense( ls_bind-actual ) ).
          ELSEIF covers( i_base = lv_formal i_name = lv_var ) = abap_true.
            "a component of a structure the call was given keeps its tail
            lv_actual = to_upper( condense( ls_bind-actual ) )
                     && substring( val = lv_var off = strlen( lv_formal ) ).
          ENDIF.
          CHECK lv_actual IS NOT INITIAL.
          lv_var = lv_actual.
          ev_chain = |{ ev_chain } > { lv_var }|.
          IF value_known( i_var = lv_var i_step = i_step ) = abap_true.
            ev_value = value_at( i_var = lv_var i_step = i_step ).
            ev_known = abap_true.
            RETURN.
          ENDIF.
          EXIT.
        ENDLOOP.

      ENDIF.

      lv_id = ls_point-parent.

    ENDDO.

  ENDMETHOD.


  METHOD read_step.

    rv_step = i_upto.

    CHECK mo_debugger IS BOUND AND mo_debugger->mt_steps IS NOT INITIAL.

    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    CHECK sy-subrc = 0 AND ls_point-line > 0 AND ls_point-include IS NOT INITIAL.

    "the line may have run many times - the one that counts is the last
    "before the moment the panel is showing, and failing that the first
    "after it, which is the only run of it the recording has
    DATA(lv_after) = 0.
    DATA(lv_found) = 0.
    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step)
      WHERE include = ls_point-include AND line = ls_point-line.
      IF i_upto > 0 AND ls_step-step > i_upto.
        IF lv_after = 0.
          lv_after = ls_step-step.
        ENDIF.
        CONTINUE.
      ENDIF.
      IF ls_step-step > lv_found.
        lv_found = ls_step-step.
      ENDIF.
    ENDLOOP.

    IF lv_found > 0.
      rv_step = lv_found.
    ELSEIF lv_after > 0.
      rv_step = lv_after.
    ENDIF.

  ENDMETHOD.


ENDCLASS.
