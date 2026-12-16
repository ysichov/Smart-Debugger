"! The formula of a value as the recorded run made it - not as the source
"! says it could have been made.
"!
"! Ported from VERTEX's RECORD-FORMULA. There the record holds the whole set
"! of values at every stop, so a change has to be found by comparing a stop
"! with the one before it. Here the recording is a change log: a row is
"! written for a variable at the step its value changed. The change itself
"! therefore needs no diffing - but everything VERTEX infers around it still
"! does, and that is what is ported:
"!
"!   * MADE and SEEN are two different stops. The record keeps a value from
"!     the stop it is seen at; the statement that made it ran at the stop
"!     before. When that earlier stop is deeper in the stack, the change was
"!     made by the call, not by a statement of this routine: the walk steps
"!     out to the caller's depth.
"!   * SAP stops on the calling line again when a call returns, before the
"!     assignment. That stop is no statement of its own.
"!   * A value first seen on entering a routine is a parameter: it was given
"!     by the call's argument, and the walk goes on in the caller.
"!   * A value changed by a call came back from the routine the call ran. The
"!     last stop inside that call holds it under the routine's own name - the
"!     same component of its returning structure, else the variable that had
"!     it.
"!
"! What a statement writes and reads comes from ZCL_SMD_STMT, which does with
"! CL_CI_SCAN what VERTEX does with abaplint.
CLASS zcl_smd_rec_formula DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    "the folding reads the derivation through this
    INTERFACES zif_smd_formula_src.

    " One node of the derivation, as the panes and the diagram read it.
    TYPES: BEGIN OF ts_node,
             id        TYPE i,
             parent    TYPE i,
             level     TYPE i,
             var       TYPE string,   " the name this node stands for
             value     TYPE string,   " what the record holds for it
             before    TYPE string,   " what it held before this assignment
             text      TYPE string,   " the statement that made it
             include   TYPE program,
             line      TYPE i,
             location  TYPE string,   " routine the statement sits in
             stop      TYPE i,        " recorded step of that statement
             seen      TYPE i,        " step the value is there from
             outside   TYPE abap_bool, " not changed in the record
             pending   TYPE abap_bool, " still to run at the step shown
             parameter TYPE abap_bool,
             returned  TYPE abap_bool,
             passed    TYPE abap_bool,
             subrc     TYPE string,
             has_rhs   TYPE abap_bool,
             sql_read  TYPE abap_bool,
             "the child this line is drawn together with: a value a call
             "carried has the caller's name and the name the routine made
             "it under, and that is one step, not two
             fold_id   TYPE i,
             "its derivation is written out above, under another reader
             repeat    TYPE abap_bool,
             "an identical line stands under the same parent already
             hidden    TYPE abap_bool,
             "the node that already holds this node's answer. The record is
             "fixed, so who last wrote a name before a given stop has one
             "answer; it is walked out once and pointed at from here on.
             same_as   TYPE i,
             "the walk stopped at this line, and why: the same question is
             "being answered higher up this path, or the budget ran out.
             "Neither means the record never wrote the name.
             halt      TYPE string,
           END OF ts_node,
           tt_node TYPE STANDARD TABLE OF ts_node WITH EMPTY KEY.

    TYPES: BEGIN OF ts_read_preview,
             stop TYPE i,
             html TYPE string,
           END OF ts_read_preview,
           tt_read_preview TYPE HASHED TABLE OF ts_read_preview WITH UNIQUE KEY stop.

    "! One decision of the walk, as VERTEX's Log pane shows them: where it
    "! came from, where it went, which recorded stop it chose and why.
    TYPES: BEGIN OF ts_log,
             idx   TYPE i,
             level TYPE i,
             depth TYPE i,
             from  TYPE string,
             to    TYPE string,
             step  TYPE string,
             why   TYPE string,
           END OF ts_log,
           tt_log TYPE STANDARD TABLE OF ts_log WITH EMPTY KEY.

    "! Every decision the last BUILD made, in the order it made them.
    METHODS log
      RETURNING VALUE(rt_log) TYPE tt_log.

    METHODS constructor
      IMPORTING io_model    TYPE REF TO zcl_smd_flow_model
                io_debugger TYPE REF TO zcl_smd_debugger_base
                io_stmt     TYPE REF TO zcl_smd_stmt OPTIONAL.

    "! Builds the derivation of one variable over the whole recording. I_AT
    "! is the step the panes are shown at: a value a statement has not
    "! reached yet is marked as not computed. 0 means the last step.
    "! EV_ERROR carries what stopped it, in VERTEX's words.
    METHODS build
      IMPORTING i_var       TYPE string
                i_at        TYPE i DEFAULT 0
      EXPORTING ev_error    TYPE string.

    "! The tree as it is shown, in pre-order: a node that leads to the same
    "! code as its only child has given way to that child.
    METHODS nodes
      RETURNING VALUE(rt_node) TYPE tt_node.

    "! True when the recording kept values, not only the steps it ran.
    METHODS has_values
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! "From the run - each value, the statement that set it, and what that
    "! statement read": the tree as HTML.
    METHODS formula_pane
      IMPORTING it_reads TYPE tt_read_preview OPTIONAL
      RETURNING VALUE(rv_html) TYPE string.

    "! Replay the SELECT with the host values at its recorded stop.
    METHODS select_query
      IMPORTING i_stop TYPE i
      RETURNING VALUE(rs_query) TYPE zcl_smd_sql=>ts_query.

    "! The formula itself: the last statement with the values it read, what
    "! each computed name stands for, the result, the values it started from,
    "! and the statements in the order they ran.
    METHODS expression_pane
      RETURNING VALUE(rv_html) TYPE string.

  PRIVATE SECTION.

    " One recorded stop. INDEX runs 1..n so that the arithmetic of the
    " original - the stop before, the stop after - carries over unchanged.
    TYPES: BEGIN OF ts_step,
             index   TYPE i,
             step    TYPE i,
             depth   TYPE i,
             act     TYPE i,     " the run of the routine this stop is in
             include TYPE program,
             line    TYPE i,
             read    TYPE abap_bool,   " the recording read values at it
             owner   TYPE string,
           END OF ts_step,
           tt_step TYPE STANDARD TABLE OF ts_step WITH EMPTY KEY.

    " The derivation while it is built: children are kept by id, in the
    " order they were added. A child keeps the operand spelling from its
    " parent even when its derivation uses a different name in the caller.
    TYPES: BEGIN OF ts_int,
             node      TYPE ts_node,
             rhs       TYPE zcl_smd_stmt=>tt_piece,
             children  TYPE int4_table,
             read_name TYPE string,
           END OF ts_int,
           tt_int TYPE STANDARD TABLE OF ts_int WITH EMPTY KEY.

    " One signature per shown node: what the line prints of itself, and
    " what is written out under it. Two nodes with the same SIGN say the
    " same thing about the same value. AKIDS names what a line rests on by
    " the node that answers it, which is one and the same whether a child
    " is walked out in place or points at the answer - so names one
    " statement filled stay one line however the walk reached them.
    " MT_SHOWN is in pre-order, so one pass backwards has every child ready
    " before its parent.
    TYPES: BEGIN OF ts_sign,
             id    TYPE i,
             sign  TYPE string,
             akids TYPE string,
           END OF ts_sign,
           tt_sign TYPE HASHED TABLE OF ts_sign WITH UNIQUE KEY id.

    " One line the pane draws, by the statement it stands for.
    TYPES: BEGIN OF ts_twin,
             key TYPE string,
             id  TYPE i,
           END OF ts_twin.

    " A name drawn on another line: one statement that set several of them
    " keeps one line, the way the static pane writes it.
    TYPES: BEGIN OF ts_also,
             id   TYPE i,
             also TYPE i,
           END OF ts_also.

    TYPES: BEGIN OF ts_memo,
             key TYPE string,
             id  TYPE i,
           END OF ts_memo.

    CONSTANTS c_max_node TYPE i VALUE 400.

    DATA: mo_model    TYPE REF TO zcl_smd_flow_model,
          mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mo_stmt     TYPE REF TO zcl_smd_stmt,
          mt_step     TYPE tt_step,
          mt_int      TYPE tt_int,
          mt_shown    TYPE tt_node,
          mv_root     TYPE i,
          mv_at       TYPE i,
          mv_values   TYPE abap_bool,
          mv_count    TYPE i,
          mt_said     TYPE string_table,
          "every question the walk has settled: the name, the stop it was
          "asked at, and what the caller forced - against the node holding
          "the answer
          mt_memo     TYPE HASHED TABLE OF ts_memo WITH UNIQUE KEY key,
          "the stops whose rows are drawn already: one read, one table
          mt_card     TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line,
          "the names that gave way to another line, by that line
          mt_also     TYPE SORTED TABLE OF ts_also WITH NON-UNIQUE KEY id,
          "and the inputs a line names instead of drawing them under it
          mt_input    TYPE SORTED TABLE OF ts_also WITH NON-UNIQUE KEY id,
          mt_log      TYPE tt_log,
          mv_logvar   TYPE string,
          mv_loglev   TYPE i.

    "! Writes one line of the walk's trace.
    METHODS note
      IMPORTING i_to    TYPE string OPTIONAL
                i_step  TYPE string OPTIONAL
                i_why   TYPE string
                i_depth TYPE i DEFAULT 0.

    "! The recorded stops, 1..n. Cached.
    METHODS steps
      RETURNING VALUE(rt_step) TYPE tt_step.

    METHODS depth_of
      IMPORTING i_index         TYPE i
      RETURNING VALUE(rv_depth) TYPE i.

    "! The recorded change of a name at or before a stop - the only place the
    "! recording is searched.
    "!
    "! A name belongs to one run of one routine: LS_CONTEXT of the facade and
    "! CS_CONTEXT of a modifier are two variables, and so is IV_SCENARIO of a
    "! routine called twice. The recording keeps every one of them under its
    "! own name in one table, so the search is held to the one run of the one
    "! routine the stop is in: the recorder stamps every local with the
    "! activation of the frame it was read in, and the stop carries the same
    "! number, so the two are simply compared.
    "!
    "! Globals, class attributes and object handles do not belong to a call -
    "! the recorder keeps them by name and program alone, so they are not
    "! scoped here either. EV_OTHER counts the rows that carry the name
    "! somewhere else, so the log can say they were left.
    METHODS hist_row
      IMPORTING i_name     TYPE string
                i_index    TYPE i
                i_before   TYPE i DEFAULT 0
      EXPORTING ev_step    TYPE i
                er_ref     TYPE REF TO data
                ev_found   TYPE abap_bool
                ev_other   TYPE i.

    "! The last value a name holds in its own activation before a given
    "! step - the value an operand of the statement at that step holds when
    "! it runs. Not at it: a row on the statement's own step is what the
    "! statement itself wrote, which is its result and not its input.
    METHODS value_in_act
      IMPORTING i_name          TYPE string
                i_index         TYPE i
                i_before        TYPE i
      RETURNING VALUE(rv_value) TYPE string.

    METHODS known_in_act
      IMPORTING i_name        TYPE string
                i_index       TYPE i
                i_before      TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! What the record holds for a name at a stop: the latest change at or
    "! before it. EV_FOUND tells an empty value from no value at all.
    METHODS value_at
      IMPORTING i_name          TYPE string
                i_index         TYPE i
      RETURNING VALUE(rv_value) TYPE string.

    "! True when the recording holds a value for the name at the stop - an
    "! empty value is not the same as no value.
    METHODS value_known
      IMPORTING i_name        TYPE string
                i_index       TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! A value as the formula writes it: a table by its rows, an object as
    "! an object, a packed number without its trailing zeros.
    METHODS shown
      IMPORTING ir_data         TYPE REF TO data
      RETURNING VALUE(rv_value) TYPE string.

    "! The statement the stop is at.
    METHODS stmt_at
      IMPORTING i_index        TYPE i
      RETURNING VALUE(rs_stmt) TYPE zcl_smd_stmt=>ts_stmt.

    METHODS writes_at
      IMPORTING i_index       TYPE i
                i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The recording holds a value for the name, or a statement of it writes
    "! the name: a name it says nothing about is not followed.
    "! I_INDEX is the stop the name is read at: the recording is searched in
    "! the routine running there, so the question has to be asked where the
    "! statement stands, never at the end of the recording.
    METHODS known
      IMPORTING i_name        TYPE string
                i_index       TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The call at the stop before passes the name in: one of its
    "! parameters.
    METHODS entered
      IMPORTING i_name        TYPE string
                i_index       TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The last change of a value at or before a stop. EV_MADE is the stop
    "! whose statement made it, EV_SEEN the stop it is there from.
    METHODS change_of
      IMPORTING i_name   TYPE string
                i_upto   TYPE i
      EXPORTING ev_made  TYPE i
                ev_seen  TYPE i
                ev_after TYPE i
                ev_found TYPE abap_bool.

    "! The name a call gave the value back under, and the stop that made it
    "! inside the call.
    METHODS returned_by
      IMPORTING i_name   TYPE string
                i_seen   TYPE i
                i_made   TYPE i
      EXPORTING ev_name  TYPE string
                ev_made  TYPE i
                ev_found TYPE abap_bool.

    "! One node of the derivation and everything under it. I_FORCED_MADE
    "! says the stop and the value when the caller already knows them.
    METHODS derive
      IMPORTING i_name          TYPE string
                i_upto          TYPE i
                i_level         TYPE i
                it_walked       TYPE string_table
                i_forced_made   TYPE i DEFAULT 0
                i_forced_value  TYPE string OPTIONAL
      RETURNING VALUE(rv_id)    TYPE i.

    "! Keeps the answer to a question the walk has settled, so the next
    "! reader of the same name at the same stop is pointed at it instead of
    "! walking the same ground again. A question already there is left as
    "! it stands - the first answer is the one every later reader shares.
    METHODS memo
      IMPORTING i_key TYPE string
                i_id  TYPE i.

    "! A node that leads to the same code as its only child says nothing the
    "! child does not, and gives way to it.
    METHODS shrink
      IMPORTING i_id      TYPE i
                i_level   TYPE i
                i_parent  TYPE i
                it_above  TYPE int4_table.

    METHODS kept
      IMPORTING i_id         TYPE i
                it_above     TYPE int4_table
      RETURNING VALUE(rv_id) TYPE i.

    METHODS same_code
      IMPORTING i_a           TYPE i
                i_b           TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! One signature per shown node, its children included.
    METHODS signs
      RETURNING VALUE(rt_sign) TYPE tt_sign.

    "! Marks what the pane is not to write out twice: a line an identical
    "! one under the same parent carries anyway, and the further names of
    "! one statement, which go on its first line. A line whose derivation
    "! is written out elsewhere is not guessed at here - DERIVE says so
    "! outright, in SAME_AS.
    METHODS mark_twins
      IMPORTING i_id    TYPE i
                it_sign TYPE tt_sign.

    "! The children a line is drawn with: those of the partner it carries,
    "! which made the value, and then what its own statement read beside
    "! them.
    METHODS kids
      IMPORTING i_id         TYPE i
      RETURNING VALUE(rt_id) TYPE int4_table.

    "! The node a line is drawn from: the partner when the line carries
    "! two names for the one value, itself otherwise.
    METHODS drawn
      IMPORTING i_id           TYPE i
      RETURNING VALUE(rs_node) TYPE ts_node.

    "! Keeps a line out of the pane; it stays in the tree the other panes
    "! read.
    METHODS hide
      IMPORTING i_id TYPE i.

    " One computed name a line reads, to be opened one level down.
    TYPES: BEGIN OF ts_name,
             name   TYPE string,
             node   TYPE i,
             early  TYPE abap_bool,
             reader TYPE i,
           END OF ts_name,
           tt_name TYPE STANDARD TABLE OF ts_name WITH EMPTY KEY.

    " A place left after a name, to be filled with its subscript once every
    " value of its group is known.
    TYPES: BEGIN OF ts_mark,
             group TYPE string,
             key   TYPE string,
           END OF ts_mark,
           BEGIN OF ts_ver,
             group TYPE string,
             key   TYPE string,
             stop  TYPE i,
           END OF ts_ver.

    DATA: mt_mark  TYPE STANDARD TABLE OF ts_mark WITH EMPTY KEY,
          mt_ver   TYPE STANDARD TABLE OF ts_ver WITH EMPTY KEY,
          mv_num   TYPE abap_bool,
          mt_later   TYPE tt_name,
          mt_collect TYPE tt_name,
          mv_show    TYPE abap_bool.

    "! Where the value was made: the routine, the line and the stop; or that
    "! the recording never changed it. Ready for HTML - it carries its own
    "! separator, so a caller must not escape it again.
    METHODS where
      IMPORTING i_id           TYPE i
      RETURNING VALUE(rv_text) TYPE string.

    "! A decimal value as the formula writes it: four places at most.
    METHODS rounded
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! The value in brackets after a name, the whole value on hover.
    METHODS value_span
      IMPORTING i_value        TYPE string
      RETURNING VALUE(rv_html) TYPE string.

    "! The pieces of a right-hand side with the conversions folded away:
    "! CONV <type>( e ) is ( e ). The scanner splits them over two pieces,
    "! so they are joined here, before anything is drawn.
    METHODS fold_conv
      IMPORTING it_piece         TYPE zcl_smd_stmt=>tt_piece
      RETURNING VALUE(rt_piece)  TYPE zcl_smd_stmt=>tt_piece.

    "! A conversion states the type a value is read in and leaves the
    "! arithmetic alone, so it is not drawn: CONV <type>( e ) becomes ( e ).
    METHODS no_conv
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! Literal fragments of the source coloured; a name keeps its own styling.
    METHODS source_text
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_html) TYPE string.

    "! A name, linked to the statement that set it, with the value the
    "! recording holds for it. I_READ is the value's own node when the link
    "! leads elsewhere - to the statement that read it.
    METHODS named
      IMPORTING i_name         TYPE string
                i_value        TYPE string
                i_id           TYPE i
                i_mark         TYPE string OPTIONAL
                i_read         TYPE i DEFAULT 0
                i_known        TYPE abap_bool DEFAULT abap_true
      RETURNING VALUE(rv_html) TYPE string.

    METHODS link
      IMPORTING i_id           TYPE i
                i_label        TYPE string
                i_note         TYPE string OPTIONAL
      RETURNING VALUE(rv_html) TYPE string.

    "! What the name held before the statement ran, for the hover of that
    "! name - empty where the recording carries no values, or the name had
    "! none before.
    METHODS before_of
      IMPORTING i_before       TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS equals
      IMPORTING i_id           TYPE i
      RETURNING VALUE(rv_html) TYPE string.

    "! The node the value was really made at: a value a call changed is made
    "! where the routine computed it.
    METHODS made
      IMPORTING i_id         TYPE i
      RETURNING VALUE(rv_id) TYPE i.

    METHODS carrier_of
      IMPORTING i_id         TYPE i
      RETURNING VALUE(rv_id) TYPE i.

    METHODS key_of
      IMPORTING i_id          TYPE i
      RETURNING VALUE(rv_key) TYPE string.

    METHODS read_in
      IMPORTING i_id         TYPE i
                i_chain      TYPE string
      RETURNING VALUE(rv_id) TYPE i.

    "! Its step is a sum or a product, not one name: it is worth opening.
    METHODS is_compound
      IMPORTING i_id          TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! One step of the derivation: the right-hand side of the statement that
    "! made the value, each name with the value it read.
    METHODS step_text
      IMPORTING i_id           TYPE i
                i_collect      TYPE abap_bool DEFAULT abap_false
      RETURNING VALUE(rv_html) TYPE string.

    "! What the computed names of a step stand for, level by level.
    METHODS decoding
      IMPORTING it_name        TYPE tt_name
                it_done        TYPE string_table
      RETURNING VALUE(rv_html) TYPE string.

    METHODS decode_list
      IMPORTING it_entry       TYPE tt_name
                it_done        TYPE string_table
                i_level        TYPE i
      RETURNING VALUE(rv_html) TYPE string.

    "! Leaves a place after a name; FILL numbers it once every value of its
    "! group is known.
    METHODS mark
      IMPORTING i_name         TYPE string
                i_id           TYPE i
                i_reader       TYPE i DEFAULT 0
      RETURNING VALUE(rv_html) TYPE string.

    METHODS fill
      IMPORTING i_html         TYPE string
      RETURNING VALUE(rv_html) TYPE string.

    "! The statement that sets the name later in the run, for a value that
    "! was read before it was set.
    METHODS later_of
      IMPORTING i_id         TYPE i
      RETURNING VALUE(rv_id) TYPE i.

    METHODS read_before_set
      IMPORTING i_id           TYPE i
                i_value        TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS empty_from_select
      IMPORTING i_id           TYPE i
                i_value        TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS is_empty
      IMPORTING i_value       TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! What the run writes, by name: the first stop of each, so that a value
    "! read before it was set can say where it was set.
    METHODS written_later.

    "! One node of the formula pane and everything under it.
    DATA mo_fold TYPE REF TO zcl_smd_formula_fold.

    TYPES tt_open_nodes TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.

    METHODS pane_node
      IMPORTING i_id           TYPE i
                i_root         TYPE abap_bool DEFAULT abap_false
                it_reads       TYPE tt_read_preview
                it_open        TYPE tt_open_nodes
      RETURNING VALUE(rv_html) TYPE string.

    METHODS plain_text
      IMPORTING i_html         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS esc
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    METHODS int
      IMPORTING i_id          TYPE i
      RETURNING VALUE(rs_int) TYPE ts_int.

    "! Hangs a node under its parent, keeping the order it was added in.
    METHODS mark_child
      IMPORTING i_parent    TYPE i
                i_child     TYPE i
                i_returned  TYPE abap_bool DEFAULT abap_false
                i_passed    TYPE abap_bool DEFAULT abap_false
                i_read_name TYPE string OPTIONAL.

ENDCLASS.


CLASS zcl_smd_rec_formula IMPLEMENTATION.

  METHOD zif_smd_formula_src~root.
    rv_id = mv_root.
  ENDMETHOD.


  METHOD zif_smd_formula_src~node.
    DATA(ls_int) = int( i_id ).
    rs_node = VALUE #( id      = i_id
                       var     = ls_int-node-var
                       value   = ls_int-node-value
                       text    = ls_int-node-text
                       outside = ls_int-node-outside
                       pieces  = ls_int-rhs ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~made.
    rv_id = made( i_id ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~read_in.
    rv_id = read_in( i_id = i_id i_chain = i_chain ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~key_of.
    rv_key = key_of( i_id ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~is_compound.
    rv_yes = is_compound( i_id ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~named.
    rv_html = named( i_name  = i_name
                     i_value = i_value
                     i_id    = i_id
                     i_mark  = i_mark
                     i_known = i_known ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~mark.
    rv_html = mark( i_name = i_name i_id = i_id i_reader = i_reader ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~equals.
    rv_html = equals( i_id ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~source_text.
    rv_html = source_text( i_text ).
  ENDMETHOD.


  METHOD zif_smd_formula_src~collect.
    APPEND VALUE ts_name( name = i_name node = i_id ) TO mt_collect.
  ENDMETHOD.


  METHOD constructor.

    mo_model    = io_model.
    mo_debugger = io_debugger.
    mo_stmt     = io_stmt.
    IF mo_stmt IS NOT BOUND.
      mo_stmt = NEW zcl_smd_stmt( io_model ).
    ENDIF.

    mo_fold = NEW #( me ).
  ENDMETHOD.


  METHOD steps.

    IF mt_step IS NOT INITIAL.
      rt_step = mt_step.
      RETURN.
    ENDIF.

    CHECK mo_debugger IS BOUND.

    DATA(lv_index) = 0.
    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step).
      ADD 1 TO lv_index.
      "a stop the recording read no values at only carries the value from
      "before: the change was made later than it
      READ TABLE mo_debugger->mt_vars_hist TRANSPORTING NO FIELDS
        WITH KEY step = ls_step-step.
      "the stop names only the routine; the class it belongs to is in the
      "program name of its pool, and two modifiers answering one interface
      "are told apart by nothing else
      DATA(lv_owner) = CONV string( ls_step-eventname ).
      IF ls_step-eventtype = 'METHOD' AND ls_step-program CS '='.
        SPLIT ls_step-program AT '=' INTO DATA(lv_class) DATA(lv_pool).
        CLEAR lv_pool.
        IF lv_class IS NOT INITIAL.
          lv_owner = |{ lv_class }=>{ ls_step-eventname }|.
        ENDIF.
      ENDIF.
      APPEND VALUE ts_step( index   = lv_index
                            step    = ls_step-step
                            depth   = ls_step-stacklevel
                            act     = ls_step-activation
                            include = ls_step-include
                            line    = ls_step-line
                            owner   = lv_owner
                            read    = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ) ) TO mt_step.
    ENDLOOP.

    rt_step = mt_step.

  ENDMETHOD.


  METHOD depth_of.
    READ TABLE steps( ) INTO DATA(ls_step) WITH KEY index = i_index.
    IF sy-subrc = 0.
      rv_depth = ls_step-depth.
    ENDIF.
  ENDMETHOD.


  METHOD int.
    READ TABLE mt_int INTO rs_int WITH KEY node-id = i_id.
  ENDMETHOD.


  METHOD has_values.
    rv_yes = mv_values.
  ENDMETHOD.


  METHOD log.
    rt_log = mt_log.
  ENDMETHOD.


  METHOD note.

    APPEND VALUE ts_log( idx   = lines( mt_log ) + 1
                         level = mv_loglev
                         depth = i_depth
                         from  = mv_logvar
                         to    = i_to
                         step  = i_step
                         why   = i_why ) TO mt_log.

  ENDMETHOD.


  METHOD nodes.
    rt_node = mt_shown.
  ENDMETHOD.


  METHOD hist_row.

    CLEAR: ev_step, er_ref, ev_found, ev_other.

    DATA(lt_step) = steps( ).
    DATA(lv_index) = i_index.
    IF lv_index > lines( lt_step ).
      lv_index = lines( lt_step ).
    ENDIF.
    READ TABLE lt_step INTO DATA(ls_at) WITH KEY index = lv_index.
    CHECK sy-subrc = 0.

    DATA(lv_name) = to_upper( condense( i_name ) ).
    DATA lv_seen_rows TYPE string.

    LOOP AT mo_debugger->mt_vars_hist INTO DATA(ls_hist).

      "I_BEFORE replaces the bound by the stop the value was seen at: for a
      "parameter that stop is the entry into the routine, long before the
      "statement that reads it, so the entry value would be taken even where
      "the routine has since written the parameter.
      IF i_before > 0.
        IF ls_hist-step >= i_before.
          CONTINUE.
        ENDIF.
      ELSEIF ls_hist-step > ls_at-step.
        CONTINUE.
      ENDIF.

      "the name, whole: a component is its own row, not the structure's
      DATA(lv_full) = to_upper( condense( |{ ls_hist-name }{ ls_hist-path }| ) ).
      DATA(lv_own)  = to_upper( condense( CONV string( ls_hist-name ) ) ).
      CHECK lv_full = lv_name OR lv_own = lv_name.

      "and from this run of this routine
      DATA(lv_mine) = abap_true.
      IF ls_hist-leaf <> 'GLOBAL' AND ls_hist-leaf <> 'CLASS'
     AND ls_hist-name(3) <> '{O:'
     AND ls_hist-activation <> ls_at-act.
        CLEAR lv_mine.
        ADD 1 TO ev_other.
      ENDIF.

      "every row the name has, with the frame and the run it was recorded in,
      "so the log says which one was taken and why the others were not
      DATA(lv_row) = |[step { ls_hist-step }|.
      lv_row = |{ lv_row } act { ls_hist-activation }|.
      lv_row = |{ lv_row } st { ls_hist-stack }|.
      lv_row = |{ lv_row } { condense( CONV string( ls_hist-eventname ) ) }|.
      lv_row = |{ lv_row } { ls_hist-leaf }|.
      lv_row = |{ lv_row } = { shown( ls_hist-ref ) }|.
      IF lv_mine = abap_false.
        lv_row = |{ lv_row } LEFT|.
      ENDIF.
      lv_seen_rows = |{ lv_seen_rows } { lv_row }]|.

      CHECK lv_mine = abap_true.

      IF ls_hist-step >= ev_step.
        ev_step = ls_hist-step.
        er_ref  = ls_hist-ref.
      ENDIF.

    ENDLOOP.

    ev_found = COND abap_bool( WHEN ev_step > 0 THEN abap_true ELSE abap_false ).

    IF lv_seen_rows IS NOT INITIAL.
      DATA(lv_head) = |{ to_lower( i_name ) } at stop { ls_at-step }|.
      lv_head = |{ lv_head } (act { ls_at-act }):|.
      note( i_why = |{ lv_head }{ lv_seen_rows }| ).
    ENDIF.

  ENDMETHOD.


  METHOD value_at.

    hist_row( EXPORTING i_name  = i_name
                        i_index = i_index
              IMPORTING er_ref  = DATA(lr_data) ).
    CHECK lr_data IS BOUND.
    rv_value = shown( lr_data ).

  ENDMETHOD.


  METHOD value_known.

    hist_row( EXPORTING i_name   = i_name
                        i_index  = i_index
              IMPORTING ev_found = rv_yes ).

  ENDMETHOD.


  METHOD value_in_act.

    hist_row( EXPORTING i_name   = i_name
                        i_index  = i_index
                        i_before = i_before
              IMPORTING er_ref   = DATA(lr_data) ).
    CHECK lr_data IS BOUND.
    rv_value = shown( lr_data ).

  ENDMETHOD.


  METHOD known_in_act.

    hist_row( EXPORTING i_name   = i_name
                        i_index  = i_index
                        i_before = i_before
              IMPORTING ev_found = rv_yes ).

  ENDMETHOD.


  METHOD shown.

    FIELD-SYMBOLS <lv_any> TYPE any.

    CHECK ir_data IS BOUND.

    DATA(lo_descr) = cl_abap_typedescr=>describe_by_data_ref( ir_data ).

    CASE lo_descr->type_kind.

      WHEN cl_abap_typedescr=>typekind_table.
        FIELD-SYMBOLS <lt_any> TYPE ANY TABLE.
        ASSIGN ir_data->* TO <lt_any>.
        IF sy-subrc = 0.
          rv_value = |{ lines( <lt_any> ) } rows|.
        ENDIF.

      WHEN cl_abap_typedescr=>typekind_struct1
        OR cl_abap_typedescr=>typekind_struct2.
        rv_value = `structure`.

      WHEN cl_abap_typedescr=>typekind_oref
        OR cl_abap_typedescr=>typekind_iref.
        rv_value = `object`.

      WHEN OTHERS.
        ASSIGN ir_data->* TO <lv_any>.
        CHECK sy-subrc = 0.
        rv_value = condense( CONV string( <lv_any> ) ).
        "a packed number keeps its decimals as zeros (1200.000): the formula
        "writes it without them
        IF rv_value CS '.' AND rv_value CO '0123456789.- '.
          WHILE strlen( rv_value ) > 1 AND substring( val = rv_value
                                                      off = strlen( rv_value ) - 1 ) = '0'.
            rv_value = substring( val = rv_value len = strlen( rv_value ) - 1 ).
          ENDWHILE.
          IF strlen( rv_value ) > 1 AND substring( val = rv_value
                                                   off = strlen( rv_value ) - 1 ) = '.'.
            rv_value = substring( val = rv_value len = strlen( rv_value ) - 1 ).
          ENDIF.
        ENDIF.

    ENDCASE.

  ENDMETHOD.


  METHOD stmt_at.

    READ TABLE steps( ) INTO DATA(ls_step) WITH KEY index = i_index.
    CHECK sy-subrc = 0.
    CHECK ls_step-include IS NOT INITIAL.

    rs_stmt = mo_stmt->at( i_include = ls_step-include i_line = ls_step-line ).

    IF rs_stmt IS INITIAL.
      "no source for the include: the pane says its statements are shown by
      "line
      READ TABLE mt_said TRANSPORTING NO FIELDS
        WITH KEY table_line = ls_step-include.
      IF sy-subrc <> 0.
        APPEND CONV string( ls_step-include ) TO mt_said.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD writes_at.
    DATA(ls_stmt) = stmt_at( i_index ).
    CHECK ls_stmt IS NOT INITIAL.
    rv_yes = mo_stmt->writes( is_stmt = ls_stmt i_name = i_name ).
  ENDMETHOD.


  METHOD known.

    IF mv_values = abap_true.
      rv_yes = value_known( i_name = i_name i_index = i_index ).
      RETURN.
    ENDIF.

    LOOP AT steps( ) INTO DATA(ls_step).
      IF writes_at( i_index = ls_step-index i_name = i_name ) = abap_true.
        rv_yes = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD entered.
    DATA(ls_stmt) = stmt_at( i_index - 1 ).
    CHECK ls_stmt IS NOT INITIAL.
    READ TABLE ls_stmt-binds TRANSPORTING NO FIELDS
      WITH KEY formal = mo_stmt->head( i_name ).
    rv_yes = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
  ENDMETHOD.

  METHOD change_of.

    CLEAR: ev_made, ev_seen, ev_after, ev_found.

    DATA(lt_step) = steps( ).
    DATA(lv_upto) = i_upto.
    IF lv_upto > lines( lt_step ).
      lv_upto = lines( lt_step ).
    ENDIF.
    CHECK lv_upto >= 1.

    "--- a recording of steps alone still says which statements ran: the
    "--- value is then derived from the last of them that wrote it
    IF mv_values = abap_false.
      DATA(lv_i) = lv_upto - 1.
      WHILE lv_i >= 1.
        IF writes_at( i_index = lv_i i_name = i_name ) = abap_true.
          ev_made  = lv_i.
          ev_seen  = lv_i + 1.
          ev_after = lv_i + 1.
          ev_found = abap_true.
          RETURN.
        ENDIF.
        SUBTRACT 1 FROM lv_i.
      ENDWHILE.
      RETURN.
    ENDIF.

    "--- the recording is a change log: the row written for the name is the
    "--- stop the change is seen at. VERTEX has to find it by comparing a
    "--- stop with the one before; here it is recorded.
    hist_row( EXPORTING i_name   = i_name
                        i_index  = lv_upto
              IMPORTING ev_step  = DATA(lv_step)
                        ev_other = DATA(lv_other) ).

    IF lv_other > 0.
      note( i_why = |{ lv_other } change(s) of this name belong to another |
                 && |routine or call and were left out| ).
    ENDIF.

    IF lv_step = 0.
      note( i_why = |no change recorded for { to_lower( i_name ) } up to this stop| ).
      RETURN.
    ENDIF.

    READ TABLE lt_step INTO DATA(ls_seen) WITH KEY step = lv_step.
    CHECK sy-subrc = 0.
    DATA(lv_seen) = ls_seen-index.
    note( i_to    = |{ ls_seen-include }:{ ls_seen-line }|
          i_step  = |{ ls_seen-step }|
          i_depth = ls_seen-depth
          i_why   = |change seen here| ).

    "the statement that made it ran at the stop before
    DATA(lv_made) = lv_seen - 1.
    IF lv_made < 1.
      note( i_why = |changed at the first stop: nothing before it| ).
      RETURN.
    ENDIF.

    "a stop the recording read no values at only carries the value from
    "before: the change was made after the last stop that was read, by the
    "last statement since then that writes the name
    READ TABLE lt_step INTO DATA(ls_made) WITH KEY index = lv_made.
    IF sy-subrc = 0 AND ls_made-read = abap_false.
      DATA(lv_last) = lv_made.
      WHILE lv_last > 1.
        READ TABLE lt_step INTO DATA(ls_back) WITH KEY index = lv_last.
        IF sy-subrc <> 0 OR ls_back-read = abap_true.
          EXIT.
        ENDIF.
        SUBTRACT 1 FROM lv_last.
      ENDWHILE.
      lv_made = lv_last.
      DATA(lv_between) = lv_seen - 1.
      WHILE lv_between > lv_last.
        IF depth_of( lv_between ) = depth_of( lv_seen )
          AND writes_at( i_index = lv_between i_name = i_name ) = abap_true.
          lv_made = lv_between.
          EXIT.
        ENDIF.
        SUBTRACT 1 FROM lv_between.
      ENDWHILE.
    ENDIF.

    "a change seen on coming back from a call was made by the call: the
    "statement is the last stop at the depth the change is seen at
    DATA(lv_was) = lv_made.
    WHILE lv_made > 1 AND depth_of( lv_made ) > depth_of( lv_seen ).
      SUBTRACT 1 FROM lv_made.
    ENDWHILE.
    IF lv_made <> lv_was.
      note( i_why = |the stop before is deeper: stepped out of the call, |
                 && |{ lv_was } -> { lv_made }| ).
    ENDIF.

    "VERTEX compares a stop with the one before it, so the statement it lands
    "on always wrote the value. Here the recording says only at which stop the
    "change was seen, and the debugger may read the value later than the
    "statement that made it: the stop before can be an unrelated statement.
    "So the statement has to own the write - and where no statement of this
    "routine does, the value came out of the call that ran in between, which
    "RETURNED_BY then follows.
    IF writes_at( i_index = lv_made i_name = i_name ) = abap_false.
      DATA(ls_not) = stmt_at( lv_made ).
      note( i_why = |{ to_lower( i_name ) } is not written by "|
                 && |{ ls_not-text }": looking back| ).
      DATA(lv_level) = depth_of( lv_seen ).
      DATA(lv_try) = lv_made.
      DATA(lv_hit) = 0.
      WHILE lv_try >= 1.
        DATA(lv_deep) = depth_of( lv_try ).
        IF lv_deep < lv_level.
          "left the routine the value belongs to
          EXIT.
        ENDIF.
        IF lv_deep = lv_level
          AND writes_at( i_index = lv_try i_name = i_name ) = abap_true.
          lv_hit = lv_try.
          EXIT.
        ENDIF.
        SUBTRACT 1 FROM lv_try.
      ENDWHILE.
      IF lv_hit > 0.
        lv_made = lv_hit.
        note( i_why = |found the statement that writes it, { lv_was } -> { lv_made }| ).
      ELSE.
        note( i_why = |no statement of this routine writes it: |
                   && |the value came out of a call| ).
      ENDIF.
    ENDIF.

    "the value is there from the stop after the statement that made it
    ev_after = lv_made + 1.

    "SAP stops on the calling line again when the call returns, before the
    "assignment: that stop is no statement of its own - the call is the stop
    "before the routine was entered
    DATA(lv_entry) = lv_made - 1.
    WHILE lv_entry > 1 AND depth_of( lv_entry ) > depth_of( lv_made ).
      SUBTRACT 1 FROM lv_entry.
    ENDWHILE.
    IF lv_entry >= 1 AND lv_entry < lv_made - 1
      AND depth_of( lv_entry ) = depth_of( lv_made ).
      READ TABLE lt_step INTO DATA(ls_entry) WITH KEY index = lv_entry.
      READ TABLE lt_step INTO DATA(ls_here) WITH KEY index = lv_made.
      IF ls_entry-include = ls_here-include AND ls_entry-line = ls_here-line.
        lv_made = lv_entry.
      ENDIF.
    ENDIF.

    READ TABLE lt_step INTO DATA(ls_pick) WITH KEY index = lv_made.
    DATA(ls_how) = stmt_at( lv_made ).
    note( i_to    = |{ ls_pick-include }:{ ls_pick-line }|
          i_step  = |{ ls_pick-step }|
          i_depth = ls_pick-depth
          i_why   = COND string( WHEN ls_how-text IS NOT INITIAL
                                 THEN |made by: { ls_how-text }|
                                 ELSE |made here, no source for the include| ) ).

    ev_made  = lv_made.
    ev_seen  = lv_seen.
    ev_found = abap_true.

  ENDMETHOD.


  METHOD returned_by.

    CLEAR: ev_name, ev_made, ev_found.

    DATA(lt_step) = steps( ).
    DATA(lv_part) = mo_stmt->tail( i_name ).

    "the routine's stops: from the call to the first stop back at its depth
    DATA(lv_end) = i_made + 1.
    WHILE lv_end <= lines( lt_step ) AND depth_of( lv_end ) > depth_of( i_made ).
      ADD 1 TO lv_end.
    ENDWHILE.
    DATA(lv_inside) = lv_end - 1.
    CHECK lv_inside > i_made.

    "the routine's own name for the value: the statement that last wrote the
    "same component inside the call, or the whole structure that holds it
    IF lv_part IS NOT INITIAL.
      DATA(lv_i) = lv_end - 1.
      WHILE lv_i > i_made.
        IF depth_of( lv_i ) = depth_of( i_made ) + 1.
          DATA(ls_stmt) = stmt_at( lv_i ).
          DATA(lv_hit) = ``.
          LOOP AT ls_stmt-targets INTO DATA(lv_target).
            IF lv_target CP |*-{ lv_part }|.
              lv_hit = lv_target.
              EXIT.
            ENDIF.
          ENDLOOP.
          IF lv_hit IS INITIAL.
            LOOP AT ls_stmt-targets INTO lv_target
              WHERE table_line NS '-' AND table_line NS '('.
              DATA(lv_try) = |{ lv_target }-{ lv_part }|.
              "the structure that holds it, only if the recording has it
              CHECK value_known( i_name = lv_try i_index = lv_i ) = abap_true.
              lv_hit = lv_try.
              EXIT.
            ENDLOOP.
          ENDIF.
          IF lv_hit IS NOT INITIAL.
            ev_name  = lv_hit.
            ev_made  = lv_i.
            ev_found = abap_true.
            RETURN.
          ENDIF.
        ENDIF.
        SUBTRACT 1 FROM lv_i.
      ENDWHILE.
    ENDIF.

    CHECK mv_values = abap_true.

    "a value with no component is matched by value at the routine's last stop
    CHECK value_known( i_name = i_name i_index = i_seen ) = abap_true.
    DATA(lv_want) = value_at( i_name = i_name i_index = i_seen ).

    READ TABLE lt_step INTO DATA(ls_inside) WITH KEY index = lv_inside.
    CHECK sy-subrc = 0.

    DATA(lv_head) = mo_stmt->head( i_name ).
    DATA(lv_history_idx) = lines( mo_debugger->mt_vars_hist ).
    WHILE lv_history_idx > 0.
      READ TABLE mo_debugger->mt_vars_hist INDEX lv_history_idx INTO DATA(ls_hist).
      SUBTRACT 1 FROM lv_history_idx.
      CHECK ls_hist-step <= ls_inside-step.

      DATA(lv_cand) = to_upper( condense( CONV string( ls_hist-name ) ) ).
      CHECK lv_cand <> lv_head.
      IF lv_part IS NOT INITIAL.
        lv_cand = |{ lv_cand }-{ lv_part }|.
      ENDIF.

      CHECK value_known( i_name = lv_cand i_index = lv_inside ) = abap_true.
      CHECK value_at( i_name = lv_cand i_index = lv_inside ) = lv_want.

      change_of( EXPORTING i_name   = lv_cand
                           i_upto   = lv_inside
                 IMPORTING ev_made  = DATA(lv_made)
                           ev_found = DATA(lv_has) ).
      CHECK lv_has = abap_true.

      ev_name  = lv_cand.
      ev_made  = lv_made.
      ev_found = abap_true.
      RETURN.

    ENDWHILE.

  ENDMETHOD.


  METHOD derive.

    ADD 1 TO mv_count.
    rv_id = mv_count.

    DATA(lt_step) = steps( ).
    DATA(lv_upto) = i_upto.
    IF lv_upto > lines( lt_step ).
      lv_upto = lines( lt_step ).
    ENDIF.

    DATA(lv_caller) = mv_logvar.
    DATA(lv_calllev) = mv_loglev.
    mv_logvar = to_lower( i_name ).
    mv_loglev = i_level.
    note( i_why = |asked for { to_lower( i_name ) }, up to stop { lv_upto }| ).

    DATA ls_int TYPE ts_int.
    ls_int-node-id    = rv_id.
    ls_int-node-level = i_level.
    ls_int-node-var   = i_name.
    ls_int-node-value = value_at( i_name = i_name i_index = lv_upto ).

    "The recording is fixed: which statement last wrote this name before this
    "stop has one answer, and a value the caller forced is part of the
    "question. Asked a second time, the walk does not go over the same
    "ground - it takes the answer and says where it stands. Without this the
    "same derivation came out once per reader, and whichever reader arrived
    "after the node budget was spent was told the record never wrote the
    "name at all.
    DATA(lv_memo) = |{ to_upper( i_name ) }~@~{ lv_upto }|
                 && |~@~{ i_forced_made }~@~{ i_forced_value }|.
    READ TABLE mt_memo INTO DATA(ls_memo) WITH TABLE KEY key = lv_memo.
    IF sy-subrc = 0.
      DATA(ls_was) = int( ls_memo-id ).
      ls_int-rhs                = ls_was-rhs.
      ls_int-node-value         = ls_was-node-value.
      ls_int-node-before        = ls_was-node-before.
      ls_int-node-text          = ls_was-node-text.
      ls_int-node-include       = ls_was-node-include.
      ls_int-node-line          = ls_was-node-line.
      ls_int-node-location      = ls_was-node-location.
      ls_int-node-stop          = ls_was-node-stop.
      ls_int-node-seen          = ls_was-node-seen.
      ls_int-node-subrc         = ls_was-node-subrc.
      ls_int-node-has_rhs       = ls_was-node-has_rhs.
      ls_int-node-parameter     = ls_was-node-parameter.
      ls_int-node-sql_read      = ls_was-node-sql_read.
      ls_int-node-outside       = ls_was-node-outside.
      ls_int-node-same_as       = ls_memo-id.
      "a name the record never wrote has nothing written out under it
      "anywhere, so there is nothing to point the reader at
      ls_int-node-repeat        = COND abap_bool( WHEN ls_was-node-outside = abap_false THEN abap_true ELSE abap_false ).
      APPEND ls_int TO mt_int.
      note( i_why = |asked before: the answer is node { ls_memo-id }| ).
      mv_logvar = lv_caller.
      mv_loglev = lv_calllev.
      RETURN.
    ENDIF.

    DATA(lv_made) = 0.
    DATA(lv_seen) = 0.
    DATA(lv_after) = 0.
    DATA(lv_found) = abap_false.

    IF i_forced_made > 0.
      lv_made  = i_forced_made.
      lv_seen  = i_forced_made + 1.
      lv_after = lv_seen.
      lv_found = abap_true.
    ELSE.
      change_of( EXPORTING i_name   = i_name
                           i_upto   = lv_upto
                 IMPORTING ev_made  = lv_made
                           ev_seen  = lv_seen
                           ev_after = lv_after
                           ev_found = lv_found ).
    ENDIF.

    "the guard is the name at a stop, not the name: X = X + Y reads the X of
    "an earlier stop, which is derived too
    DATA(lv_guard) = |{ to_upper( i_name ) }@{ lv_made }|.
    DATA(lv_halt) = ``.
    IF lv_found = abap_true.
      READ TABLE it_walked TRANSPORTING NO FIELDS WITH KEY table_line = lv_guard.
      IF sy-subrc = 0.
        lv_halt = `above`.
      ENDIF.
    ENDIF.
    IF mv_count > c_max_node.
      lv_halt = `budget`.
    ENDIF.

    "Three different things, and only the first is the recording speaking:
    "the name was never written up to this stop; the same question is being
    "answered higher up this very path; the walk has spent its budget. They
    "were one flag, and the pane called all three "not changed in the
    "record" - true of the first alone.
    IF lv_found = abap_false OR lv_halt IS NOT INITIAL.
      ls_int-node-text = i_name.
      DATA(lv_why) = `not changed in the record`.
      IF lv_halt = `budget`.
        lv_why = |stopped: { c_max_node } nodes reached|.
      ELSEIF lv_halt = `above`.
        lv_why = `being derived above on this path`.
      ENDIF.
      IF lv_halt IS INITIAL.
        ls_int-node-outside = abap_true.
      ELSE.
        ls_int-node-halt = lv_halt.
      ENDIF.
      APPEND ls_int TO mt_int.
      note( i_why = lv_why ).
      "a budget stop and a path stop are where the walk stood at the time,
      "not what the recording says: they are nobody else's answer
      IF lv_halt IS INITIAL.
        memo( i_key = lv_memo i_id = rv_id ).
      ENDIF.
      mv_logvar = lv_caller.
      mv_loglev = lv_calllev.
      RETURN.
    ENDIF.

    READ TABLE lt_step INTO DATA(ls_made) WITH KEY index = lv_made.
    DATA(ls_stmt) = stmt_at( lv_made ).

    ls_int-node-include  = ls_made-include.
    ls_int-node-line     = ls_made-line.
    ls_int-node-location = ls_made-owner.
    ls_int-node-stop     = lv_made.
    ls_int-node-seen     = COND i( WHEN lv_after > 0 THEN lv_after ELSE lv_seen ).
    ls_int-node-before   = value_at( i_name = i_name i_index = lv_made ).
    IF i_forced_made > 0 AND i_forced_value IS SUPPLIED.
      ls_int-node-value = i_forced_value.
    ELSE.
      ls_int-node-value = value_at( i_name = i_name i_index = lv_seen ).
    ENDIF.

    IF value_known( i_name = 'SY-SUBRC' i_index = lv_made ) = abap_true.
      ls_int-node-subrc = value_at( i_name = 'SY-SUBRC' i_index = lv_made ).
    ENDIF.

    IF ls_stmt IS INITIAL.
      ls_int-node-text = |line { ls_made-line }|.
    ELSE.
      ls_int-node-text = ls_stmt-text.
      ls_int-rhs       = fold_conv( ls_stmt-pieces ).
      ls_int-node-has_rhs = COND abap_bool( WHEN ls_stmt-pieces IS NOT INITIAL THEN abap_true ELSE abap_false ).
    ENDIF.

    "set on entering a call: a parameter, given by the call's arguments. In
    "the expression it stays a name.
    IF mv_values = abap_true AND i_forced_made = 0
      AND depth_of( lv_seen ) > depth_of( lv_made ).
      ls_int-node-parameter = abap_true.
      ls_int-node-has_rhs   = abap_false.
      CLEAR ls_int-rhs.
      ls_int-node-text      = |parameter of { ls_int-node-text }|.
      note( i_why = |set on entering the routine: a parameter| ).
    ENDIF.
    ls_int-node-sql_read = COND abap_bool( WHEN ls_stmt-kw = 'SELECT'
                                   AND ls_int-node-parameter = abap_false THEN abap_true ELSE abap_false ).

    APPEND ls_int TO mt_int.

    DATA(lt_path) = it_walked.
    APPEND lv_guard TO lt_path.

    "--- changed by a call: the value came back from the routine it ran
    "a call ran between the statement and the stop the value is seen at: the
    "recording went deeper in between
    DATA(lv_called) = abap_false.
    IF ls_int-node-parameter = abap_false.
      DATA(lv_i) = lv_made + 1.
      WHILE lv_i < lv_seen.
        IF depth_of( lv_i ) > depth_of( lv_made ).
          lv_called = abap_true.
          EXIT.
        ENDIF.
        ADD 1 TO lv_i.
      ENDWHILE.
    ENDIF.

    IF lv_called = abap_true.
      returned_by( EXPORTING i_name   = i_name
                             i_seen   = lv_seen
                             i_made   = lv_made
                   IMPORTING ev_name  = DATA(lv_back)
                             ev_made  = DATA(lv_bmade)
                             ev_found = DATA(lv_bok) ).
      IF lv_bok = abap_false.
        note( i_why = |a call ran in between, but the record holds no name |
                   && |inside it for this value| ).
      ENDIF.
      IF lv_bok = abap_true.
        note( i_why = |the call gave it back as { to_lower( lv_back ) }| ).
        DATA(lv_child) = derive( i_name         = lv_back
                                 i_upto         = lv_bmade
                                 i_level        = i_level + 1
                                 it_walked      = lt_path
                                 i_forced_made  = lv_bmade
                                 i_forced_value = ls_int-node-value ).
        mark_child( i_parent = rv_id i_child = lv_child i_returned = abap_true ).
      ENDIF.
    ENDIF.

    "--- a parameter came from the argument the call passed it
    DATA(lv_part) = mo_stmt->tail( i_name ).
    DATA(lv_head) = mo_stmt->head( i_name ).

    IF ls_int-node-parameter = abap_true AND ls_stmt IS NOT INITIAL.
      DATA(lv_carry) = ``.
      DATA(lv_pmode) = ``.
      DATA(lv_guess) = abap_false.
      READ TABLE ls_stmt-binds INTO DATA(ls_bind) WITH KEY formal = lv_head.
      IF sy-subrc = 0.
        lv_carry = ls_bind-actual.
        lv_pmode = ls_bind-mode.
      ELSEIF ls_stmt-call = abap_true AND lines( ls_stmt-reads ) = 1.
        "A positional argument binds no name to read: the statement text
        "does not carry the routine's own parameter name, so BINDS holds
        "nothing for it - GET_SHIPMENT( IV_SCENARIO ) says what is handed
        "over, not what it is called inside. The single operand is the only
        "thing the statement hands over, but the text does not say which
        "formal takes it, so the name is a guess until the record bears it
        "out below. With two or more operands the statement cannot say even
        "that much, and the walk leaves the step as it stands.
        lv_carry = ls_stmt-reads[ 1 ].
        lv_pmode = `EXPORTING`.
        lv_guess = abap_true.
      ENDIF.

      IF lv_carry IS NOT INITIAL AND lv_part IS NOT INITIAL AND lv_carry NS '-'.
        lv_carry = |{ lv_carry }-{ lv_part }|.
      ENDIF.

      "A guessed name has to be borne out by the record. A parameter brought
      "in by a positional argument holds what the argument held, so a value
      "that differs says the guess is wrong: the one operand of the call is
      "not this name. A name the record does not carry at all -
      "LV_SCENARIO-TAX_AMOUNT, a component of a field that has none - says
      "the same thing.
      IF lv_guess = abap_true
        AND ( mv_values = abap_false
           OR value_known( i_name = lv_carry i_index = lv_made ) = abap_false
           OR value_at( i_name = lv_carry i_index = lv_made ) <> ls_int-node-value ).
        note( i_why = |the only operand is { to_lower( lv_carry ) }, but that |
                   && |is not what came in here| ).
        CLEAR lv_carry.
      ENDIF.

      "Nothing the call passes can be put against this name: either the
      "arguments are named and this one is not among them, or the only
      "operand there is holds something else. So the call brought no value
      "in for it - the name came into scope inside the routine, and the row
      "the record holds for it is that, not a write. What the call reads
      "besides is no source for it either: following those derives the
      "value from a statement that never touched the name, and a tax read
      "before the tax step had run came out of the scenario that way.
      "Where a statement can pass several operands with no name on them -
      "PERFORM USING - which of them is this name cannot be told from the
      "text, and the walk goes on as it did.
      IF lv_carry IS INITIAL
        AND ( ls_stmt-binds IS NOT INITIAL OR lv_guess = abap_true ).
        READ TABLE mt_int ASSIGNING FIELD-SYMBOL(<ls_came>)
             WITH KEY node-id = rv_id.
        IF sy-subrc = 0.
          <ls_came>-node-outside = abap_true.
        ENDIF.
        note( i_why = |the call brings nothing in for { to_lower( i_name ) }: |
                   && |it came into scope here and the record holds no write| ).
        memo( i_key = lv_memo i_id = rv_id ).
        mv_logvar = lv_caller.
        mv_loglev = lv_calllev.
        RETURN.
      ENDIF.

      IF lv_carry IS NOT INITIAL.
        "The node showed the value the parameter came in with - 0 for a tax
        "the routine had worked out before the statement that reads it. The
        "written value is recorded under the parameter's own name, but the
        "node is dated by the stop the value was seen at, and for a parameter
        "that is the entry into the routine.
        "The node is dated by the stop the value was seen at, and for a
        "parameter that is the entry into the routine - it shows the value
        "brought in, 0 for a tax the routine works out later. What the
        "operand holds is the value in force at the statement that reads it,
        "and that statement is LV_UPTO, the stop this name was asked at, not
        "LV_MADE, which for a parameter is the call in the caller.
        "A row dated after LV_UPTO belongs to a later statement - the result
        "of this one included - so the bound is LV_UPTO, inclusively.
        "MODE is the caller's side of the call, so the routine writes the
        "parameter for all of them but EXPORTING.
        DATA(lv_bound) = lv_upto + 1.
        IF mv_values = abap_true AND lv_pmode <> 'EXPORTING'
          AND known_in_act( i_name   = i_name
                            i_index  = lv_seen
                            i_before = lv_bound ) = abap_true.
          DATA(lv_out_val) = value_in_act( i_name   = i_name
                                           i_index  = lv_seen
                                           i_before = lv_bound ).
          IF lv_out_val <> ls_int-node-value.
            note( i_why = |written by the routine, not brought in: | &&
                          |{ ls_int-node-value } -> { lv_out_val }| ).
            ls_int-node-value = lv_out_val.
            READ TABLE mt_int ASSIGNING FIELD-SYMBOL(<ls_me>)
                 WITH KEY node-id = rv_id.
            IF sy-subrc = 0.
              <ls_me>-node-value = lv_out_val.
            ENDIF.
          ENDIF.
        ENDIF.

        "A value handed on and not touched is one step, not two: the name
        "inside the routine and the argument stand for the same value, made
        "by the same statement. So the walk answers with the argument's
        "derivation and leaves no node of its own for the formal name.
        "KEPT did this before, but only for the first reader and only when
        "some line above happened to carry the same statement; a reader
        "whose answer came from the memo was never collapsed at all,
        "because a line that points at an answer has no child to give way
        "to. One name per value here, and every reader gets the same shape.
        IF mv_values = abap_true
          AND value_known( i_name = lv_carry i_index = lv_made ) = abap_true
          AND value_at( i_name = lv_carry i_index = lv_made ) = ls_int-node-value.
          note( i_why = |handed on as { to_lower( lv_carry ) }, not touched: |
                     && |one step| ).
          DELETE mt_int WHERE node-id = rv_id.
          rv_id = derive( i_name    = lv_carry
                          i_upto    = lv_made
                          i_level   = i_level
                          it_walked = lt_path ).
          memo( i_key = lv_memo i_id = rv_id ).
          mv_logvar = lv_caller.
          mv_loglev = lv_calllev.
          RETURN.
        ENDIF.

        lv_child = derive( i_name    = lv_carry
                           i_upto    = lv_made
                           i_level   = i_level + 1
                           it_walked = lt_path ).
        mark_child( i_parent = rv_id i_child = lv_child i_passed = abap_true ).
        memo( i_key = lv_memo i_id = rv_id ).
        mv_logvar = lv_caller.
        mv_loglev = lv_calllev.
        RETURN.
      ENDIF.
    ENDIF.

    "--- what the statement read. A whole structure copied carries the
    "--- component the value is: LS_CONTEXT-AMOUNT is read.
    IF ls_stmt IS INITIAL.
      memo( i_key = lv_memo i_id = rv_id ).
      mv_logvar = lv_caller.
      mv_loglev = lv_calllev.
      RETURN.
    ENDIF.
    DATA(lv_whole) = abap_false.
    IF lv_part IS NOT INITIAL.
      READ TABLE ls_stmt-targets TRANSPORTING NO FIELDS WITH KEY table_line = lv_head.
      lv_whole = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
    ENDIF.

    LOOP AT ls_stmt-reads INTO DATA(lv_read).
      DATA(lv_name) = lv_read.
      IF lv_whole = abap_true AND lv_name NS '-' AND lv_name NS '('.
        "a structure copied whole carries the component - but only where the
        "recording holds that component of it; otherwise the name is read as
        "it stands, and IO_LOG does not become IO_LOG-AMOUNT
        DATA(lv_part_of) = |{ lv_name }-{ lv_part }|.
        IF value_known( i_name = lv_part_of i_index = lv_made ) = abap_true.
          lv_name = lv_part_of.
        ENDIF.
      ENDIF.
      "The value came back from the call on this line and the walk went in
      "after it: an argument of that call is an input through the call, and
      "the step inside that used it is the one that says which step that
      "was. Read here as well, it draws a second and coarser line to the
      "same place - the scenario named under every call that carried it,
      "beside the SELECT whose WHERE read it. Where the walk could not
      "follow the value inside, the arguments are all there is: they stay.
      DATA(lv_passed) = abap_false.
      IF lv_bok = abap_true AND ls_stmt-call = abap_true.
        READ TABLE ls_stmt-binds TRANSPORTING NO FIELDS WITH KEY actual = lv_read.
        IF sy-subrc = 0.
          lv_passed = abap_true.
        ELSEIF ls_stmt-binds IS INITIAL AND lines( ls_stmt-reads ) = 1.
          "nothing is named, so the one operand is the one argument
          lv_passed = abap_true.
        ENDIF.
      ENDIF.
      IF lv_passed = abap_true.
        note( i_why = |{ to_lower( lv_read ) } goes into the call: the step |
                   && |inside that used it carries it| ).
        CONTINUE.
      ENDIF.

      IF known( i_name = lv_name i_index = lv_made ) = abap_false.
        note( i_why = |reads { to_lower( lv_name ) }, which the record |
                   && |says nothing about| ).
        CONTINUE.
      ENDIF.
      lv_child = derive( i_name    = lv_name
                         i_upto    = lv_made
                         i_level   = i_level + 1
                         it_walked = lt_path ).
      mark_child( i_parent = rv_id i_child = lv_child i_read_name = lv_read ).
      mv_logvar = to_lower( i_name ).
      mv_loglev = i_level.
    ENDLOOP.

    memo( i_key = lv_memo i_id = rv_id ).
    mv_logvar = lv_caller.
    mv_loglev = lv_calllev.

  ENDMETHOD.


  METHOD memo.

    INSERT VALUE ts_memo( key = i_key id = i_id ) INTO TABLE mt_memo.

  ENDMETHOD.


  METHOD mark_child.

    CHECK i_child > 0.

    READ TABLE mt_int ASSIGNING FIELD-SYMBOL(<ls_parent>) WITH KEY node-id = i_parent.
    CHECK sy-subrc = 0.
    APPEND i_child TO <ls_parent>-children.

    READ TABLE mt_int ASSIGNING FIELD-SYMBOL(<ls_child>) WITH KEY node-id = i_child.
    CHECK sy-subrc = 0.
    <ls_child>-node-parent   = i_parent.
    <ls_child>-node-returned = i_returned.
    <ls_child>-node-passed   = i_passed.
    <ls_child>-read_name     = i_read_name.

  ENDMETHOD.


  METHOD same_code.

    DATA(ls_a) = int( i_a ).
    DATA(ls_b) = int( i_b ).
    rv_yes = COND abap_bool( WHEN ls_a-node-include IS NOT INITIAL
                      AND ls_a-node-include = ls_b-node-include
                      AND ls_a-node-line = ls_b-node-line THEN abap_true ELSE abap_false ).

  ENDMETHOD.


  METHOD signs.

    DATA(lv_i) = lines( mt_shown ).
    WHILE lv_i >= 1.
      READ TABLE mt_shown INTO DATA(ls_node) INDEX lv_i.

      "what the line says of itself - the statement it is drawn from, and
      "the name it carries beside that statement's own
      DATA(ls_draw) = drawn( ls_node-id ).
      DATA(lv_own) =
             |{ ls_node-var }~@~{ ls_draw-var }~@~{ ls_draw-value }|
          && |~@~{ ls_draw-text }~@~{ ls_draw-before }~@~{ ls_draw-include }|
          && |~@~{ ls_draw-line }~@~{ ls_draw-stop }~@~{ ls_draw-outside }|
          && |~@~{ ls_draw-pending }~@~{ ls_node-same_as }~@~{ ls_node-halt }|.

      "and what stands written out under it, and what it rests on named by
      "the node that holds the answer
      DATA(lv_kids) = ``.
      DATA(lv_akids) = ``.
      DATA(lt_kid) = kids( ls_node-id ).
      LOOP AT lt_kid INTO DATA(lv_kid).
        READ TABLE rt_sign INTO DATA(ls_kid) WITH TABLE KEY id = lv_kid.
        IF sy-subrc = 0.
          lv_kids = |{ lv_kids }~#~{ ls_kid-sign }|.
        ENDIF.
        READ TABLE mt_shown INTO DATA(ls_under) WITH KEY id = lv_kid.
        IF sy-subrc = 0.
          lv_akids = |{ lv_akids }~#~|
            && |{ COND i( WHEN ls_under-same_as > 0
                          THEN ls_under-same_as ELSE ls_under-id ) }|.
        ENDIF.
      ENDLOOP.

      INSERT VALUE ts_sign( id    = ls_node-id
                            sign  = |{ lv_own }{ lv_kids }|
                            akids = lv_akids ) INTO TABLE rt_sign.
      SUBTRACT 1 FROM lv_i.
    ENDWHILE.

  ENDMETHOD.


  METHOD kids.

    READ TABLE mt_shown INTO DATA(ls_node) WITH KEY id = i_id.

    "the partner's children made the value; they come first
    IF sy-subrc = 0 AND ls_node-fold_id > 0.
      LOOP AT mt_shown INTO DATA(ls_kid) WHERE parent = ls_node-fold_id.
        APPEND ls_kid-id TO rt_id.
      ENDLOOP.
    ENDIF.

    "then what this line's own statement read beside the value itself
    LOOP AT mt_shown INTO ls_kid WHERE parent = i_id.
      IF ls_kid-id <> ls_node-fold_id.
        APPEND ls_kid-id TO rt_id.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD drawn.

    READ TABLE mt_shown INTO rs_node WITH KEY id = i_id.
    IF sy-subrc <> 0.
      "not in the shown tree: its statement still stands in MT_INT
      rs_node = int( i_id )-node.
      RETURN.
    ENDIF.
    CHECK rs_node-fold_id > 0.
    READ TABLE mt_shown INTO DATA(ls_partner) WITH KEY id = rs_node-fold_id.
    CHECK sy-subrc = 0.
    rs_node = ls_partner.

  ENDMETHOD.


  METHOD hide.

    READ TABLE mt_shown ASSIGNING FIELD-SYMBOL(<ls_node>) WITH KEY id = i_id.
    CHECK sy-subrc = 0.
    <ls_node>-hidden = abap_true.

  ENDMETHOD.


  METHOD mark_twins.

    DATA(lt_kid) = kids( i_id ).

    "A line used to be called a repeat when what it rested on had been
    "written out above, whatever its own statement was. That reads two
    "lines standing on one unchanged input as the same step, and it marked
    "every one of them, the first included, so the note pointed at nothing.
    "DERIVE now answers each question once and says which node holds the
    "answer, so there is nothing left to guess here.
    DATA lt_here TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    DATA lt_stmt TYPE HASHED TABLE OF ts_twin WITH UNIQUE KEY key.

    LOOP AT lt_kid INTO DATA(lv_kid).

      READ TABLE it_sign INTO DATA(ls_kid) WITH TABLE KEY id = lv_kid.

      "the very same line stands under this one already
      INSERT ls_kid-sign INTO TABLE lt_here.
      IF sy-subrc <> 0.
        hide( lv_kid ).
        CONTINUE.
      ENDIF.

      "an input the record never changed carries no derivation at all:
      "every statement that reads it would get a line of its own saying
      "the same thing. It is named on the line of the statement instead.
      DATA(ls_draw) = drawn( lv_kid ).
      IF ls_draw-outside = abap_true.
        hide( lv_kid ).
        INSERT VALUE ts_also( id = i_id also = lv_kid ) INTO TABLE mt_input.
        CONTINUE.
      ENDIF.

      "One statement, one line. A read fills several names at one stop,
      "and so does a structure moved whole: that is one step of the
      "derivation, reached once per name. The names stand side by side on
      "the first of them - and only where they rest on the same thing, so
      "that nothing is lost with the lines that give way.
      IF ls_draw-stop > 0.
        DATA(lv_key) = |{ ls_draw-include }~@~{ ls_draw-line }|
                    && |~@~{ ls_draw-stop }~@~{ ls_draw-text }~@~{ ls_kid-akids }|.
        READ TABLE lt_stmt INTO DATA(ls_stmt) WITH TABLE KEY key = lv_key.
        IF sy-subrc = 0.
          hide( lv_kid ).
          INSERT VALUE ts_also( id = ls_stmt-id also = lv_kid ) INTO TABLE mt_also.
          CONTINUE.
        ENDIF.
        INSERT VALUE ts_twin( key = lv_key id = lv_kid ) INTO TABLE lt_stmt.
      ENDIF.

      mark_twins( i_id = lv_kid it_sign = it_sign ).
    ENDLOOP.

  ENDMETHOD.


  METHOD kept.

    rv_id = i_id.

    DO 20 TIMES.
      DATA(ls_int) = int( rv_id ).
      IF ls_int-node-sql_read = abap_true OR lines( ls_int-children ) <> 1.
        EXIT.
      ENDIF.
      DATA(lv_only) = ls_int-children[ 1 ].

      DATA(lv_give) = same_code( i_a = rv_id i_b = lv_only ).
      IF lv_give = abap_false AND ls_int-node-parameter = abap_true.
        LOOP AT it_above INTO DATA(lv_up).
          IF same_code( i_a = lv_up i_b = rv_id ) = abap_true.
            lv_give = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
      ENDIF.
      IF lv_give = abap_false.
        EXIT.
      ENDIF.

      rv_id = lv_only.
    ENDDO.

  ENDMETHOD.


  METHOD shrink.

    DATA(lv_id) = kept( i_id = i_id it_above = it_above ).
    DATA(ls_int) = int( lv_id ).

    DATA(ls_node) = ls_int-node.
    ls_node-level  = i_level.
    ls_node-parent = i_parent.
    "a value is there from the stop it is seen at - a call's result only
    "once the call returns
    IF ls_node-seen > 0 AND ls_node-seen > mv_at.
      ls_node-pending = abap_true.
    ENDIF.
    APPEND ls_node TO mt_shown.
    DATA(lv_me) = lines( mt_shown ).

    DATA(lt_above) = it_above.
    APPEND lv_id TO lt_above.

    LOOP AT ls_int-children INTO DATA(lv_child).
      shrink( i_id     = lv_child
              i_level  = i_level + 1
              i_parent = ls_node-id
              it_above = lt_above ).
    ENDLOOP.

    "--- the value travelled through a call: the caller's name, the name
    "--- the routine made it under, and one statement between them. Both
    "--- lines carry the one value, so they are drawn as one. The call
    "--- statement reads more than the value alone - its other arguments
    "--- keep their place under the line.
    CHECK ls_node-outside = abap_false.
    DATA(lv_nth) = 0.
    DATA(lv_pos) = 0.
    LOOP AT ls_int-children INTO DATA(lv_kid).
      ADD 1 TO lv_pos.
      DATA(ls_edge) = int( lv_kid )-node.
      IF ls_edge-returned = abap_true OR ls_edge-passed = abap_true.
        IF lv_nth > 0.
          RETURN.      "two of them: no single step to draw
        ENDIF.
        lv_nth = lv_pos.
      ENDIF.
    ENDLOOP.
    CHECK lv_nth > 0.

    "the shown child of that one - KEPT may have given way further down
    DATA(lv_at) = 0.
    LOOP AT mt_shown INTO DATA(ls_only) WHERE parent = ls_node-id.
      ADD 1 TO lv_at.
      IF lv_at = lv_nth.
        EXIT.
      ENDIF.
    ENDLOOP.
    CHECK lv_at = lv_nth
      AND ls_only-fold_id = 0
      AND ls_only-outside = abap_false
      AND ls_only-value   = ls_node-value
      AND ls_only-pending = ls_node-pending.
    READ TABLE mt_shown ASSIGNING FIELD-SYMBOL(<ls_me>) INDEX lv_me.
    CHECK sy-subrc = 0.
    <ls_me>-fold_id = ls_only-id.

  ENDMETHOD.


  METHOD build.

    CLEAR: ev_error, mt_int, mt_shown, mt_said, mv_root, mv_count,
           mt_log, mv_logvar, mv_loglev, mt_also, mt_input, mt_memo.

    DATA(lv_var) = to_upper( condense( i_var ) ).
    IF lv_var IS INITIAL.
      ev_error = `Choose a value in Variables first.`.
      RETURN.
    ENDIF.

    DATA(lt_step) = steps( ).
    IF lt_step IS INITIAL.
      ev_error = `Nothing is recorded yet.`.
      RETURN.
    ENDIF.

    "a recording of steps alone - no values - still says which statements ran
    mv_values = COND abap_bool( WHEN mo_debugger->mt_vars_hist IS NOT INITIAL THEN abap_true ELSE abap_false ).

    mv_at = i_at.
    IF mv_at <= 0 OR mv_at > lines( lt_step ).
      mv_at = lines( lt_step ).
    ENDIF.

    "the formula is the one the whole recording gives; at an earlier stop the
    "part computed by then has its values, a statement still to run has none
    DATA lt_walked TYPE string_table.
    mv_root = derive( i_name    = lv_var
                      i_upto    = lines( lt_step )
                      i_level   = 0
                      it_walked = lt_walked ).

    DATA lt_above TYPE int4_table.
    shrink( i_id     = mv_root
            i_level  = 0
            i_parent = 0
            it_above = lt_above ).

    "An identical line under one parent, and the further names of a single
    "statement, are still only visible once the tree is shrunk.
    READ TABLE mt_shown INTO DATA(ls_top) INDEX 1.
    IF sy-subrc = 0.
      mark_twins( i_id = ls_top-id it_sign = signs( ) ).
    ENDIF.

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


  METHOD where.

    DATA(ls_int) = int( i_id ).

    IF ls_int-node-outside = abap_true.
      rv_text = `not changed in the record`.
      RETURN.
    ENDIF.

    DATA(lv_at) = ls_int-node-location.
    IF lv_at CS '->'.
      SPLIT lv_at AT '->' INTO lv_at DATA(lv_rest).
      CLEAR lv_rest.
    ENDIF.
    IF lv_at IS INITIAL.
      lv_at = ls_int-node-include.
    ENDIF.

    READ TABLE steps( ) INTO DATA(ls_step) WITH KEY index = ls_int-node-stop.
    "the name is escaped here: the whole is HTML, so no caller escapes it
    "again - that turned the separator into a literal &#183;
    rv_text = |{ esc( lv_at ) }:{ ls_int-node-line } &#183; stop { ls_step-step }|.

  ENDMETHOD.


  METHOD rounded.

    rv_text = i_text.
    CHECK rv_text CS '.'.
    CHECK rv_text CO '0123456789.-'.

    SPLIT rv_text AT '.' INTO DATA(lv_whole) DATA(lv_frac).
    CHECK lv_frac IS NOT INITIAL.
    CHECK strlen( lv_frac ) > 4.

    "four places at most; the whole value stays on hover
    TRY.
        DATA(lv_num) = CONV decfloat34( rv_text ).
      CATCH cx_sy_conversion_no_number.
        rv_text = i_text.
        RETURN.
    ENDTRY.
    rv_text = condense( |{ lv_num DECIMALS = 4 }| ).

    "and without the zeros four places leave behind
    WHILE rv_text CS '.' AND strlen( rv_text ) > 1
      AND substring( val = rv_text off = strlen( rv_text ) - 1 ) = '0'.
      rv_text = substring( val = rv_text len = strlen( rv_text ) - 1 ).
    ENDWHILE.
    IF strlen( rv_text ) > 1
      AND substring( val = rv_text off = strlen( rv_text ) - 1 ) = '.'.
      rv_text = substring( val = rv_text len = strlen( rv_text ) - 1 ).
    ENDIF.

  ENDMETHOD.


  METHOD value_span.

    DATA(lv_text) = COND string( WHEN i_value IS INITIAL THEN `empty` ELSE i_value ).
    DATA(lv_short) = rounded( lv_text ).

    IF lv_short = lv_text.
      rv_html = |<span class="rf-value"> ({ esc( lv_short ) })</span>|.
    ELSE.
      rv_html = |<span class="rf-value" title="{ esc( lv_text ) }">|
             && | ({ esc( lv_short ) })</span>|.
    ENDIF.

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


  METHOD source_text.

    "the words of the language, the literals and the numbers of a statement,
    "coloured; a name is linked and keeps its own styling
    DATA(lv_kw) =
      ' SELECT SINGLE FROM WHERE INTO CORRESPONDING FIELDS OF TABLE DATA NEW VALUE' &&
      ' CONV WHEN THEN ELSE IF ENDIF CASE ENDCASE COND SWITCH CHANGING EXPORTING' &&
      ' IMPORTING RECEIVING RETURNING ABAP_TRUE ABAP_FALSE REDUCE FOR LET BASE '.

    SPLIT i_text AT ` ` INTO TABLE DATA(lt_word).
    LOOP AT lt_word INTO DATA(lv_word).
      DATA(lv_piece) = ``.
      IF lv_word IS INITIAL.
        CONTINUE.
      ELSEIF lv_word(1) = `'` OR lv_word(1) = '`'.
        lv_piece = |<span class="rf-string">{ esc( lv_word ) }</span>|.
      ELSEIF lv_word CO '0123456789.,-' AND lv_word CA '0123456789'.
        lv_piece = |<span class="rf-number">{ esc( lv_word ) }</span>|.
      ELSEIF lv_kw CS | { to_upper( lv_word ) } |.
        lv_piece = |<span class="rf-keyword">{ esc( lv_word ) }</span>|.
      ELSE.
        lv_piece = esc( lv_word ).
      ENDIF.
      IF rv_html IS INITIAL.
        rv_html = lv_piece.
      ELSE.
        rv_html = |{ rv_html } { lv_piece }|.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD link.

    DATA(ls_int) = int( i_id ).

    IF i_id = 0 OR ls_int-node-include IS INITIAL.
      rv_html = i_label.
      RETURN.
    ENDIF.

    DATA(lv_title) = |Open the statement that set it: { where( i_id ) }|.
    IF i_note IS NOT INITIAL.
      lv_title = |{ lv_title } &#183; { i_note }|.
    ENDIF.
    "the title is an attribute: a quote of a value would end it early
    REPLACE ALL OCCURRENCES OF '"' IN lv_title WITH '&quot;'.

    rv_html = |<a class="pt" href="sapevent:SMDFGO_{ ls_int-node-include }_|
           && |{ ls_int-node-line }_{ ls_int-node-stop }" title="{ lv_title }">|
           && |{ i_label }</a>|.

  ENDMETHOD.


  METHOD before_of.

    CHECK mv_show = abap_true AND i_before IS NOT INITIAL.
    rv_text = |before this assignment: { esc( i_before ) }|.

  ENDMETHOD.


  METHOD equals.

    DATA(ls_int) = int( i_id ).
    IF ls_int-node-pending = abap_true.
      rv_html = `<span class="rf-pending">=</span>`.
    ELSE.
      rv_html = `<span class="rf-assigned">=</span>`.
    ENDIF.

  ENDMETHOD.


  METHOD is_empty.
    DATA(lv_text) = condense( i_value ).
    rv_yes = COND abap_bool( WHEN lv_text IS INITIAL
                      OR ( lv_text CO '0.,' AND lv_text CA '0' ) THEN abap_true ELSE abap_false ).
  ENDMETHOD.


  METHOD written_later.

    CLEAR mt_later.

    "only a write of a value counts: a structure filled with the field empty
    "does not set it. A line the walk halted at names no statement of its
    "own, so it writes nothing.
    LOOP AT mt_shown INTO DATA(ls_node)
      WHERE outside = abap_false AND halt IS INITIAL.
      CHECK is_empty( ls_node-value ) = abap_false.

      DATA(lt_key) = VALUE string_table( ( to_upper( ls_node-var ) ) ).
      DATA(lv_tail) = mo_stmt->tail( ls_node-var ).
      IF lv_tail IS NOT INITIAL.
        APPEND |~{ lv_tail }| TO lt_key.
      ENDIF.

      LOOP AT lt_key INTO DATA(lv_key).
        READ TABLE mt_later ASSIGNING FIELD-SYMBOL(<ls_old>)
          WITH KEY name = lv_key.
        IF sy-subrc = 0.
          DATA(ls_old) = int( <ls_old>-node ).
          IF ls_old-node-stop > ls_node-stop.
            <ls_old>-node = ls_node-id.
          ENDIF.
        ELSE.
          APPEND VALUE ts_name( name = lv_key node = ls_node-id ) TO mt_later.
        ENDIF.
      ENDLOOP.

    ENDLOOP.

  ENDMETHOD.


  METHOD later_of.

    CHECK i_id > 0.
    DATA(ls_int) = int( i_id ).

    READ TABLE mt_later INTO DATA(ls_later)
      WITH KEY name = to_upper( ls_int-node-var ).
    IF sy-subrc <> 0.
      DATA(lv_tail) = mo_stmt->tail( ls_int-node-var ).
      CHECK lv_tail IS NOT INITIAL.
      READ TABLE mt_later INTO ls_later WITH KEY name = |~{ lv_tail }|.
      CHECK sy-subrc = 0.
    ENDIF.

    rv_id = ls_later-node.

  ENDMETHOD.


  METHOD read_before_set.

    CHECK i_id > 0.
    CHECK is_empty( i_value ) = abap_true.

    DATA(lv_later) = later_of( i_id ).
    CHECK lv_later > 0 AND lv_later <> i_id.

    DATA(ls_later) = int( lv_later ).
    CHECK is_empty( ls_later-node-value ) = abap_false.

    DATA(ls_int) = int( i_id ).
    IF ls_int-node-outside = abap_false AND ls_later-node-stop <= ls_int-node-stop.
      RETURN.
    ENDIF.

    READ TABLE steps( ) INTO DATA(ls_step) WITH KEY index = ls_later-node-stop.
    rv_text = |Read before it was set: the run sets |
           && |{ to_lower( ls_later-node-var ) } later, at stop { ls_step-step }|.

  ENDMETHOD.


  METHOD empty_from_select.

    CHECK i_id > 0.
    DATA(ls_int) = int( i_id ).
    CHECK ls_int-node-outside = abap_false.
    CHECK to_upper( ls_int-node-text ) CP 'SELECT*'.

    IF ls_int-node-subrc IS NOT INITIAL AND ls_int-node-subrc <> '0'.
      rv_text = |SELECT found nothing (sy-subrc { ls_int-node-subrc }): |
             && |the value stayed as it was|.
      RETURN.
    ENDIF.

    CHECK is_empty( i_value ) = abap_true.
    IF ls_int-node-subrc IS INITIAL.
      rv_text = `SELECT gave an empty value`.
    ELSE.
      rv_text = `SELECT found a row whose field is empty (sy-subrc 0)`.
    ENDIF.

  ENDMETHOD.


  METHOD named.

    DATA(lv_own) = COND i( WHEN i_read > 0 THEN i_read ELSE i_id ).
    DATA(lv_label) = link( i_id = i_id
                           i_label = |{ esc( to_lower( i_name ) ) }{ i_mark }| ).

    DATA(lv_why) = read_before_set( i_id = lv_own i_value = i_value ).
    IF lv_why IS INITIAL.
      lv_why = empty_from_select( i_id = lv_own i_value = i_value ).
    ENDIF.

    DATA(lv_shown) = ``.
    DATA(ls_int) = int( i_id ).
    IF mv_show = abap_true AND i_known = abap_true
      AND NOT ( i_id > 0 AND ls_int-node-pending = abap_true ).
      lv_shown = value_span( i_value ).
    ENDIF.

    IF lv_why IS NOT INITIAL.
      rv_html = |<span class="rf-empty" title="{ esc( lv_why ) }">|
             && |{ lv_label }{ lv_shown }</span>|.
    ELSE.
      rv_html = |{ lv_label }{ lv_shown }|.
    ENDIF.

  ENDMETHOD.


  METHOD carrier_of.

    DATA(ls_int) = int( i_id ).

    "the value a call gave back, or the argument a parameter was given
    LOOP AT ls_int-children INTO DATA(lv_child).
      DATA(ls_child) = int( lv_child ).
      IF ls_child-node-outside = abap_false
        AND ( ls_child-node-returned = abap_true OR ls_child-node-passed = abap_true ).
        rv_id = lv_child.
        RETURN.
      ENDIF.
    ENDLOOP.

    DATA(lv_tail) = mo_stmt->tail( ls_int-node-var ).
    CHECK lv_tail IS NOT INITIAL.

    LOOP AT ls_int-children INTO lv_child.
      ls_child = int( lv_child ).
      CHECK ls_child-node-outside = abap_false.
      CHECK mo_stmt->tail( ls_child-node-var ) = lv_tail.
      "a name the statement itself reads is no carrier. The node carries
      "the name of the routine it was read in, which for a value handed
      "on as a parameter is not the name the statement spells - so the
      "component decides, not the whole name: without this
      "CS_CONTEXT-AMOUNT = CS_CONTEXT-AMOUNT + CS_CONTEXT-TAX_AMOUNT was
      "read as the same value passed on, and MADE walked past every
      "statement that built the amount up down to the first one.
      "READ_NAME is no test here. A structure copied whole is read under
      "the structure's name, and the child is the component of it that
      "carries the value: RS_RESULT = LS_CONTEXT hands the value on, it
      "does not compute it, and LS_CONTEXT-AMOUNT is where MADE has to go
      "on. Matched against the operand, that copy ended the walk and the
      "formula said LS_RESULT-AMOUNT = LS_CONTEXT with the sum that made
      "it one fold further down.
      DATA(lv_reads) = abap_false.
      LOOP AT ls_int-rhs INTO DATA(ls_piece).
        CHECK ls_piece-chain IS NOT INITIAL.
        IF ls_piece-chain = ls_child-node-var
          OR mo_stmt->tail( ls_piece-chain ) = lv_tail.
          lv_reads = abap_true.
          EXIT.
        ENDIF.
      ENDLOOP.
      CHECK lv_reads = abap_false.
      rv_id = lv_child.
      RETURN.
    ENDLOOP.

  ENDMETHOD.


  METHOD made.

    rv_id = i_id.
    DATA lt_seen TYPE int4_table.

    DO 20 TIMES.
      DATA(ls_int) = int( rv_id ).
      IF ls_int-node-outside = abap_true.
        EXIT.
      ENDIF.
      READ TABLE lt_seen TRANSPORTING NO FIELDS WITH KEY table_line = rv_id.
      IF sy-subrc = 0.
        EXIT.
      ENDIF.
      APPEND rv_id TO lt_seen.
      "A repeated node has no children of its own.
      DATA(lv_next) = ls_int-node-same_as.
      IF lv_next = 0.
        lv_next = carrier_of( rv_id ).
      ENDIF.
      IF lv_next = 0.
        EXIT.
      ENDIF.
      rv_id = lv_next.
    ENDDO.

  ENDMETHOD.


  METHOD key_of.
    DATA(ls_int) = int( made( i_id ) ).
    rv_key = |{ ls_int-node-var }@{ ls_int-node-stop }|.
  ENDMETHOD.


  METHOD read_in.
    DATA(ls_int) = int( i_id ).
    LOOP AT ls_int-children INTO DATA(lv_child).
      DATA(ls_child) = int( lv_child ).
      IF ls_child-read_name = i_chain.
        rv_id = lv_child.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD is_compound.

    DATA(lv_at) = made( i_id ).
    DATA(ls_int) = int( lv_at ).
    CHECK ls_int-node-outside = abap_false.
    CHECK ls_int-rhs IS NOT INITIAL.

    "only the shape of the step is asked for here: neither its values nor a
    "place for a subscript, which would leave a mark that is never drawn and
    "count as another value of its group
    DATA(lv_keep) = mv_show.
    DATA(lv_keepn) = mv_num.
    CLEAR: mv_show, mv_num.
    DATA(lv_text) = plain_text( step_text( lv_at ) ).
    mv_show = lv_keep.
    mv_num  = lv_keepn.

    rv_yes = COND abap_bool( WHEN lv_text CS ` ` THEN abap_true ELSE abap_false ).

  ENDMETHOD.


  METHOD mark.

    CHECK mv_num = abap_true.
    CHECK i_id > 0.

    DATA(lv_at) = made( i_id ).
    DATA(ls_at) = int( lv_at ).
    DATA(lv_low) = to_lower( i_name ).

    "a component belongs to a structure handed on from routine to routine and
    "is one variable wherever it is read; a plain name is each routine's own
    DATA(lv_group) = lv_low.
    IF lv_low NS '-'.
      DATA(lv_in) = COND i( WHEN ls_at-node-outside = abap_true AND i_reader > 0
                            THEN i_reader ELSE lv_at ).
      DATA(ls_in) = int( lv_in ).
      DATA(lv_rout) = ls_in-node-location.
      IF lv_rout CS '->'.
        SPLIT lv_rout AT '->' INTO lv_rout DATA(lv_rest).
        CLEAR lv_rest.
      ENDIF.
      lv_group = |{ lv_low }\|{ lv_rout }|.
    ENDIF.

    DATA(lv_key) = COND string( WHEN ls_at-node-outside = abap_true
                                THEN `given` ELSE key_of( lv_at ) ).

    READ TABLE mt_ver TRANSPORTING NO FIELDS
      WITH KEY group = lv_group key = lv_key.
    IF sy-subrc <> 0.
      APPEND VALUE ts_ver( group = lv_group
                           key   = lv_key
                           stop  = COND i( WHEN ls_at-node-outside = abap_true
                                           THEN -1 ELSE ls_at-node-stop ) ) TO mt_ver.
    ENDIF.

    APPEND VALUE ts_mark( group = lv_group key = lv_key ) TO mt_mark.
    rv_html = |<!--m{ lines( mt_mark ) }-->|.

  ENDMETHOD.


  METHOD fill.

    CONSTANTS lc_sub TYPE string VALUE '&#8320;&#8321;&#8322;&#8323;&#8324;&#8325;&#8326;&#8327;&#8328;&#8329;'.

    rv_html = i_html.

    LOOP AT mt_mark INTO DATA(ls_mark).
      DATA(lv_ix) = sy-tabix.

      "the values of the group, in the order they were made
      DATA(lt_ver) = mt_ver.
      DELETE lt_ver WHERE group <> ls_mark-group.
      SORT lt_ver BY stop ASCENDING.

      DATA(lv_text) = ``.
      IF lines( lt_ver ) > 1.
        READ TABLE lt_ver TRANSPORTING NO FIELDS WITH KEY key = ls_mark-key.
        DATA(lv_no) = sy-tabix.
        DATA(lv_digits) = |{ lv_no }|.
        DATA(lv_d) = 1.
        WHILE lv_d <= strlen( lv_digits ).
          DATA(lv_digit) = substring( val = lv_digits off = lv_d - 1 len = 1 ).
          DATA(lv_one) = CONV i( lv_digit ).
          lv_text = |{ lv_text }{ substring( val = lc_sub off = lv_one * 7 len = 7 ) }|.
          ADD 1 TO lv_d.
        ENDWHILE.
      ENDIF.

      REPLACE ALL OCCURRENCES OF |<!--m{ lv_ix }-->| IN rv_html WITH lv_text.
    ENDLOOP.

  ENDMETHOD.


  METHOD step_text.

    DATA(lv_at) = made( i_id ).
    DATA(ls_at) = int( lv_at ).

    IF ls_at-node-outside = abap_true OR ls_at-rhs IS INITIAL.
      rv_html = named( i_name  = ls_at-node-var
                       i_value = ls_at-node-value
                       i_id    = lv_at
                       i_mark  = mark( i_name = ls_at-node-var i_id = lv_at ) ).
      RETURN.
    ENDIF.

    LOOP AT ls_at-rhs INTO DATA(ls_piece).

      DATA(lv_piece) = ``.

      IF ls_piece-chain IS INITIAL.
        lv_piece = source_text( ls_piece-text ).
      ELSE.
        DATA(lv_child) = read_in( i_id = lv_at i_chain = ls_piece-chain ).
        DATA(ls_child) = int( lv_child ).

        DATA(lv_soon) = abap_false.
        IF lv_child > 0 AND ls_child-node-outside = abap_false.
          IF is_compound( lv_child ) = abap_true AND i_collect = abap_true.
            APPEND VALUE ts_name( name = ls_piece-chain node = lv_child ) TO mt_collect.
          ENDIF.
        ENDIF.
        IF lv_child > 0 AND is_compound( lv_child ) = abap_false
          AND read_before_set( i_id = made( lv_child )
                               i_value = ls_child-node-value ) IS NOT INITIAL.
          lv_soon = abap_true.
          IF i_collect = abap_true.
            APPEND VALUE ts_name( name   = ls_piece-chain
                                  node   = lv_child
                                  early  = abap_true
                                  reader = lv_at ) TO mt_collect.
          ENDIF.
        ENDIF.

        IF lv_soon = abap_true.
          lv_piece = named( i_name  = ls_piece-chain
                            i_value = ls_child-node-value
                            i_id    = lv_at
                            i_mark  = mark( i_name = ls_piece-chain i_id = lv_child )
                            i_read  = made( lv_child ) ).
        ELSE.
          lv_piece = named( i_name  = ls_piece-chain
                            i_value = ls_child-node-value
                            i_id    = COND i( WHEN lv_child > 0
                                              THEN made( lv_child ) ELSE 0 )
                            i_mark  = mark( i_name = ls_piece-chain i_id = lv_child )
                            i_known = COND abap_bool( WHEN lv_child > 0 THEN abap_true ELSE abap_false ) ).
        ENDIF.
      ENDIF.

      IF rv_html IS INITIAL.
        rv_html = lv_piece.
      ELSE.
        rv_html = |{ rv_html } { lv_piece }|.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD decoding.

    DATA(lt_done) = it_done.
    rv_html = decode_list( it_entry = it_name it_done = lt_done i_level = 0 ).

  ENDMETHOD.


  METHOD decode_list.

    CHECK i_level < 8.
    CHECK it_entry IS NOT INITIAL.

    DATA(lt_done) = it_done.
    DATA(lv_items) = ``.

    LOOP AT it_entry INTO DATA(ls_entry).

      DATA(lv_key) = COND string( WHEN ls_entry-early = abap_true
                                  THEN |early:{ key_of( ls_entry-node ) }|
                                  ELSE key_of( ls_entry-node ) ).
      READ TABLE lt_done TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
      IF sy-subrc = 0.
        CONTINUE.
      ENDIF.
      APPEND lv_key TO lt_done.

      DATA(lv_at) = made( ls_entry-node ).
      DATA(ls_node) = int( ls_entry-node ).
      DATA(lv_parts) = ``.
      DATA(lv_line) = ``.

      IF ls_entry-early = abap_true.
        "no statement made it; under it, the statement that set it later
        DATA(lv_later) = later_of( lv_at ).
        DATA(lv_said) = ``.
        IF lv_later > 0.
          READ TABLE lt_done TRANSPORTING NO FIELDS
            WITH KEY table_line = key_of( lv_later ).
          IF sy-subrc = 0.
            lv_said = ` (above)`.
          ENDIF.
        ENDIF.
        DATA(lv_name) = named( i_name  = ls_entry-name
                               i_value = ls_node-node-value
                               i_id    = ls_entry-reader
                               i_mark  = mark( i_name   = ls_entry-name
                                               i_id     = ls_entry-node
                                               i_reader = ls_entry-reader )
                               i_read  = lv_at ).
        lv_line = |<code>{ lv_name }</code> <span class="edge">|
               && |{ esc( read_before_set( i_id = lv_at
                                           i_value = ls_node-node-value ) ) }|
               && |{ lv_said }</span>|.
        IF lv_later > 0.
          lv_parts = decode_list(
            it_entry = VALUE tt_name( ( name = ls_entry-name node = lv_later ) )
            it_done  = lt_done
            i_level  = i_level + 1 ).
        ENDIF.
      ELSE.
        CLEAR mt_collect.
        DATA(lv_text) = step_text( i_id = lv_at i_collect = abap_true ).
        DATA(lt_inner) = mt_collect.
        lv_name = named( i_name  = ls_entry-name
                         i_value = ls_node-node-value
                         i_id    = lv_at
                         i_mark  = mark( i_name   = ls_entry-name
                                         i_id     = ls_entry-node
                                         i_reader = lv_at ) ).
        lv_line = |<code>{ lv_name } { equals( lv_at ) } { lv_text }</code>|.
        lv_parts = decode_list( it_entry = lt_inner
                                it_done  = lt_done
                                i_level  = i_level + 1 ).
      ENDIF.

      IF lv_parts IS NOT INITIAL.
        lv_items = |{ lv_items }<li class="more"><details><summary>{ lv_line }|
                && |</summary>{ lv_parts }</details></li>|.
      ELSE.
        lv_items = |{ lv_items }<li>{ lv_line }</li>|.
      ENDIF.

    ENDLOOP.

    CHECK lv_items IS NOT INITIAL.
    rv_html = |<ul class="expression-decode">{ lv_items }</ul>|.

  ENDMETHOD.


  METHOD select_query.

    DATA(ls_stmt) = stmt_at( i_stop ).
    IF ls_stmt-kw <> 'SELECT'.
      rs_query-err = `no SELECT at this recorded stop`.
      RETURN.
    ENDIF.

    DATA lt_tokens TYPE string_table.
    LOOP AT ls_stmt-toks INTO DATA(ls_token).
      APPEND ls_token-str TO lt_tokens.
    ENDLOOP.

    DATA lt_values TYPE zcl_smd_sql=>tt_val.
    LOOP AT zcl_smd_sql=>where_hosts( lt_tokens ) INTO DATA(lv_host).
      hist_row( EXPORTING i_name = lv_host i_index = i_stop
                IMPORTING er_ref = DATA(lr_value) ).
      APPEND VALUE #( name  = lv_host
                      value = shown( lr_value )
                      known = COND abap_bool( WHEN lr_value IS BOUND THEN abap_true ELSE abap_false )
                      chain = |{ lv_host } @stop { i_stop }| ) TO lt_values.
    ENDLOOP.
    rs_query = zcl_smd_sql=>parse( it_tok = lt_tokens it_val = lt_values ).

  ENDMETHOD.


  METHOD pane_node.

    DATA(ls_int) = int( i_id ).
    DATA(ls_node) = ls_int-node.

    "the shown tree carries the level and the parent; the nodes under it are
    "the shown children of this one
    READ TABLE mt_shown INTO DATA(ls_shown) WITH KEY id = i_id.
    IF sy-subrc = 0.
      ls_node = ls_shown.
    ENDIF.

    "a value a call carried has two names for the one value: the caller's,
    "and the one the routine made it under. The statement that made it is
    "the one worth reading, and it is drawn once, with both names on it.
    DATA(ls_draw) = drawn( i_id ).
    DATA(lv_alias) = ``.
    IF ls_draw-id <> i_id.
      lv_alias = |{ link( i_id    = i_id
                          i_label = |<b>{ esc( ls_node-var ) }</b>|
                          i_note  = before_of( ls_node-before ) ) }|
              && | <span class="edge">&#8801;</span> |.
    ENDIF.

    DATA(lv_value) = COND string( WHEN ls_draw-pending = abap_true
                                  THEN `not computed yet`
                                  ELSE esc( ls_draw-value ) ).

    DATA(lv_caption) = |<span class="formula-expression">{ lv_alias }|
      && |{ link( i_id    = ls_draw-id
                  i_label = |<b>{ esc( ls_draw-var ) }</b>|
                  i_note  = before_of( ls_draw-before ) ) }|.
    IF mv_show = abap_true.
      lv_caption = |{ lv_caption } { equals( ls_draw-id ) } { lv_value }|.
    ENDIF.

    "the other names this one statement set, on the line with it
    LOOP AT mt_also INTO DATA(ls_also) WHERE id = i_id.
      DATA(ls_more) = drawn( ls_also-also ).
      lv_caption = |{ lv_caption }, |
        && |{ link( i_id    = ls_more-id
                    i_label = |<b>{ esc( ls_more-var ) }</b>|
                    i_note  = before_of( ls_more-before ) ) }|.
      IF mv_show = abap_true.
        lv_caption = |{ lv_caption } { equals( ls_more-id ) } |
          && |{ COND string( WHEN ls_more-pending = abap_true
                             THEN `not computed yet`
                             ELSE esc( ls_more-value ) ) }|.
      ENDIF.
    ENDLOOP.

    lv_caption = |{ lv_caption }</span>|.

    DATA(lv_rows) = ``.

    "this line points at the node that holds its answer: the derivation
    "stands there, and so do the rows of a read it rests on
    DATA(lv_point) = COND abap_bool( WHEN ls_node-repeat = abap_true
                           OR ls_draw-repeat = abap_true THEN abap_true ELSE abap_false ).

    "The rows of one read are drawn once, under the line it first appears
    "on. This line reaches the same read at the same stop, for another of
    "the columns it filled: one stop is one execution of one statement, so
    "the statement and the place it stands at are character for character
    "the line above's, and the only thing this line has of its own is the
    "name and what it holds. The card is claimed by the first line drawn,
    "so a claim already made is what says the rows are above.
    DATA(lv_above) = abap_false.
    IF ls_draw-sql_read = abap_true.
      READ TABLE it_reads TRANSPORTING NO FIELDS WITH TABLE KEY stop = ls_draw-stop.
      IF sy-subrc = 0 AND line_exists( mt_card[ table_line = ls_draw-stop ] ).
        lv_above = abap_true.
      ENDIF.
    ENDIF.

    "The derivation stands written out above, under the statement that
    "read the value first: once is enough. The line says the name, what it
    "holds and that the working is above - the statement belongs to the
    "line that carries the working, and printing it again is the longest
    "part of a line whose whole content is "not here". The note goes by the
    "line as drawn, so a folded pair carries it when its partner is the one
    "whose answer was settled earlier.
    IF lv_point = abap_true.
      rv_html = |<div class="formula-leaf" data-level="{ ls_node-level }">|
        && |{ lv_caption } <span class="ext">derived above, not written |
        && |out again</span></div>|.
      RETURN.
    ENDIF.

    IF ls_draw-outside = abap_true OR ls_node-halt IS NOT INITIAL.
      DATA(lv_why) = ``.
      IF ls_node-halt = `above`.
        lv_why = `being derived above this line`.
      ELSEIF ls_node-halt IS NOT INITIAL.
        lv_why = |walk stopped here: { c_max_node } nodes|.
      ELSEIF mv_show = abap_true.
        lv_why = where( ls_draw-id ).
      ELSE.
        lv_why = `not written in the record`.
      ENDIF.
      lv_caption = |{ lv_caption } <span class="edge">{ lv_why }</span>|.
    ELSEIF lv_above = abap_true.
      lv_caption = |{ lv_caption } <span class="ext">rows above</span>|.
    ELSE.
      IF ls_draw-sql_read = abap_true.
        DATA(lv_sql_title) = esc( ls_draw-text ).
        REPLACE ALL OCCURRENCES OF '"' IN lv_sql_title WITH '&quot;'.
        lv_caption = |{ lv_caption } <span class="k-sql" title="{ lv_sql_title }">SELECT</span> |
          && |<a class="k-db" href="sapevent:SMDFSQL_{ ls_draw-stop }">[rows]</a>|.
      ELSE.
        "the line says where the value was made; the statement itself is
        "on the hover, and the place is a link into the code - the same
        "sapevent anchor every other jump of this panel is made of
        DATA(lv_stmt_title) = esc( condense( ls_draw-text ) ).
        REPLACE ALL OCCURRENCES OF '"' IN lv_stmt_title WITH '&quot;'.
        DATA(ls_src) = int( ls_draw-id ).
        lv_caption = |{ lv_caption } <a class="src" title="{ lv_stmt_title }"|
          && | href="sapevent:SMDFGO_{ ls_src-node-include }_|
          && |{ ls_src-node-line }_{ ls_src-node-stop }">{ where( ls_draw-id ) }</a>|.
      ENDIF.
      "What the name held before it ran is on the hover of the name it
      "belongs to - one name, one place, one earlier value. On the line it
      "took more room than the statement itself and broke it over two
      "rows, for something that is read now and then. What stays is what
      "the line is about: the names, what they hold, where the value was
      "made, and the inputs it read.

      "the inputs it read: no derivation under them, so they are named
      "here and not drawn as lines of their own
      DATA(lv_inputs) = ``.
      LOOP AT mt_input INTO DATA(ls_input) WHERE id = i_id.
        DATA(ls_in) = drawn( ls_input-also ).
        DATA(lv_named) = esc( ls_in-var ).
        IF mv_show = abap_true AND ls_in-value IS NOT INITIAL.
          lv_named = |{ lv_named } = { esc( ls_in-value ) }|.
        ENDIF.
        lv_inputs = COND string( WHEN lv_inputs IS INITIAL THEN lv_named
                                 ELSE |{ lv_inputs }, { lv_named }| ).
      ENDLOOP.
      IF lv_inputs IS NOT INITIAL.
        lv_caption = |{ lv_caption } <span class="edge">|
          && |{ COND string( WHEN mv_show = abap_true
                             THEN `unchanged in the record: `
                             ELSE `not written in the record: ` ) }|
          && |{ lv_inputs }</span>|.
      ENDIF.

      "one read, one table: the rows stand under the line the read first
      "appears on, and this is that line - a line reaching a read already
      "drawn took the branch above and never gets here.
      IF ls_draw-sql_read = abap_true.
        READ TABLE it_reads INTO DATA(ls_read) WITH TABLE KEY stop = ls_draw-stop.
        IF sy-subrc = 0.
          INSERT ls_draw-stop INTO TABLE mt_card.
          lv_rows = ls_read-html.
        ENDIF.
      ENDIF.
    ENDIF.

    DATA(lv_children) = ``.
    DATA(lt_kid) = kids( i_id ).
    LOOP AT lt_kid INTO DATA(lv_kid).
      READ TABLE mt_shown INTO DATA(ls_child) WITH KEY id = lv_kid.
      IF sy-subrc <> 0 OR ls_child-hidden = abap_true.
        CONTINUE.
      ENDIF.
      lv_children = |{ lv_children }{ pane_node( i_id = lv_kid
                                               it_reads = it_reads
                                               it_open = it_open ) }|.
    ENDLOOP.

    IF lv_children IS NOT INITIAL.
      DATA(lv_open) = COND string( WHEN i_root = abap_true
                                  OR line_exists( it_open[ table_line = i_id ] )
                                  THEN ` open` ).
      rv_html = |<details class="formula-node" data-level="{ ls_node-level }"|
        && |{ lv_open }>|
        && |<summary>{ lv_caption }</summary>|
        && |<div class="formula-children">{ lv_rows }{ lv_children }</div></details>|.
    ELSE.
      rv_html = |<div class="formula-leaf" data-level="{ ls_node-level }">|
        && |{ lv_caption }{ lv_rows }</div>|.
    ENDIF.

  ENDMETHOD.


  METHOD formula_pane.

    CHECK mv_root > 0.

    mv_show = mv_values.
    CLEAR: mv_num, mt_card.
    written_later( ).

    DATA(lv_head) = `From the run - each value, the statement that set it, `
                 && `and what that statement read`.
    IF mv_values = abap_true.
      lv_head = |{ lv_head }, with the values the record holds|.
    ELSE.
      lv_head = |{ lv_head }; recorded without values (Rec steps)|.
    ENDIF.

    DATA(lv_missing) = ``.
    IF mt_said IS NOT INITIAL.
      DATA(lv_list) = ``.
      LOOP AT mt_said INTO DATA(lv_one).
        IF lv_list IS INITIAL.
          lv_list = lv_one.
        ELSE.
          lv_list = |{ lv_list }, { lv_one }|.
        ENDIF.
      ENDLOOP.
      lv_missing = |<p class="edge">No source for { esc( lv_list ) }: |
                && |its statements are shown by line.</p>|.
    ENDIF.

    DATA lt_open TYPE tt_open_nodes.
    DATA lt_stops TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
    LOOP AT mt_shown INTO DATA(ls_sql) WHERE sql_read = abap_true.
      INSERT ls_sql-stop INTO TABLE lt_stops.
      DATA(lv_node) = ls_sql-id.
      WHILE lv_node > 0.
        INSERT lv_node INTO TABLE lt_open.
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        READ TABLE mt_shown INTO DATA(ls_ancestor) WITH KEY id = lv_node.
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        lv_node = ls_ancestor-parent.
      ENDWHILE.
    ENDLOOP.

    "the rows under a read are read again now, with the values the
    "recording holds for its WHERE - said here once, for all of them
    DATA(lv_selects) = COND string(
      WHEN lt_stops IS INITIAL THEN `No recorded SELECT in this derivation`
      ELSE |Recorded SELECT statements: { lines( lt_stops ) }; the rows |
        && |under them are a database replay using the recorded inputs| ).
    rv_html = |<p class="edge">{ esc( lv_head ) }</p>{ lv_missing }|
           && |<p class="edge">{ esc( lv_selects ) }</p>|
           && |{ pane_node( i_id = mv_root i_root = abap_true
                            it_reads = it_reads it_open = lt_open ) }|.

  ENDMETHOD.


  METHOD expression_pane.

    CHECK mv_root > 0.

    mv_show = mv_values.
    CLEAR: mt_mark, mt_ver, mt_collect.
    mv_num = abap_true.

    DATA(ls_root) = int( mv_root ).

    IF ls_root-node-outside = abap_true.
      rv_html = |<p class="edge">{ esc( ls_root-node-var ) } was not |
             && |{ COND string( WHEN mv_values = abap_true
                                THEN `changed` ELSE `written` ) } in the record.</p>|.
      RETURN.
    ENDIF.

    "--- every statement that contributed, in the order it ran. A line the
    "--- walk halted at stands for a question answered elsewhere, and that
    "--- answer is in this list already.
    DATA lt_change TYPE tt_node.
    LOOP AT mt_shown INTO DATA(ls_node)
      WHERE outside = abap_false AND halt IS INITIAL.
      READ TABLE lt_change TRANSPORTING NO FIELDS
        WITH KEY stop = ls_node-stop var = ls_node-var.
      IF sy-subrc <> 0.
        APPEND ls_node TO lt_change.
      ENDIF.
    ENDLOOP.
    SORT lt_change BY stop ASCENDING.

    "--- the values it started from
    DATA lt_input TYPE tt_node.
    LOOP AT mt_shown INTO ls_node WHERE outside = abap_true.
      READ TABLE lt_input TRANSPORTING NO FIELDS WITH KEY var = ls_node-var.
      IF sy-subrc <> 0.
        APPEND ls_node TO lt_input.
      ENDIF.
    ENDLOOP.

    written_later( ).

    "--- the formula: the last statement alone, with the values it read
    CLEAR mt_collect.
    DATA(lv_head) = named( i_name  = ls_root-node-var
                           i_value = ls_root-node-value
                           i_id    = mv_root
                           i_mark  = mark( i_name = ls_root-node-var
                                           i_id   = mv_root ) ).
    DATA(lv_top) = step_text( i_id = mv_root i_collect = abap_true ).
    DATA(lt_name) = mt_collect.

    DATA(lt_done) = VALUE string_table( ( key_of( mv_root ) ) ).
    DATA(lv_decoded) = decoding( it_name = lt_name it_done = lt_done ).

    DATA(lv_result) = ``.
    IF mv_values = abap_true.
      IF ls_root-node-pending = abap_true.
        lv_result = `<p class="edge">Not computed yet at this stop</p>`.
      ELSE.
        DATA(lv_total) = ls_root-node-value.
        DATA(lv_short) = rounded( lv_total ).
        IF lv_short = lv_total.
          lv_result = |<p class="edge">= { esc( lv_short ) }</p>|.
        ELSE.
          lv_result = |<p class="edge" title="{ esc( lv_total ) }">= |
                   && |{ esc( lv_short ) }</p>|.
        ENDIF.
      ENDIF.
    ENDIF.

    "--- the same as one rule. Its own where opens what it reads afresh: it
    "--- explains another formula, not the one above.
    CLEAR mt_collect.
    DATA(lv_product) = mo_fold->product_form( ).
    DATA(lv_pdecoded) = decoding( it_name = mt_collect it_done = lt_done ).

    "--- and the whole derivation as one line, behind Optimized
    CLEAR mt_collect.
    DATA(lv_inline) = mo_fold->inline_text( mv_root ).
    DATA(lv_idecoded) = decoding( it_name = mt_collect it_done = lt_done ).

    DATA(lv_body) = |<div class="rf-step"><p><code>{ lv_head } |
                 && |{ equals( mv_root ) } { lv_top }</code></p>|.
    IF lv_decoded IS NOT INITIAL.
      lv_body = |{ lv_body }<p class="edge">where</p>{ lv_decoded }|.
    ENDIF.
    lv_body = |{ lv_body }{ lv_product }|.
    IF lv_pdecoded IS NOT INITIAL.
      lv_body = |{ lv_body }<p class="edge">where</p>{ lv_pdecoded }|.
    ENDIF.
    lv_body = |{ lv_body }{ lv_result }</div>|.

    lv_body = |{ lv_body }<details class="rf-inline"><summary>Optimized - the |
           && |whole derivation as one line</summary><p><code>{ lv_head } |
           && |{ equals( mv_root ) } { lv_inline }</code></p>|.
    IF lv_idecoded IS NOT INITIAL.
      lv_body = |{ lv_body }<p class="edge">where</p>{ lv_idecoded }|.
    ENDIF.
    lv_body = |{ lv_body }{ lv_result }</details>|.

    "--- where the values come from
    DATA(lv_given) = ``.
    LOOP AT lt_input INTO ls_node.
      IF mv_values = abap_true.
        lv_given = |{ lv_given }<li><code>{ esc( to_lower( ls_node-var ) ) } = |
          && |{ esc( COND string( WHEN ls_node-value IS INITIAL
                                  THEN `(empty)` ELSE ls_node-value ) ) }</code> |
          && |<span class="edge">{ where( ls_node-id ) }</span></li>|.
      ELSE.
        lv_given = |{ lv_given }<li><code>{ esc( to_lower( ls_node-var ) ) }</code> |
          && |<span class="edge">not written in the record</span></li>|.
      ENDIF.
    ENDLOOP.

    "--- the statements, in the order they ran
    DATA(lv_steps) = ``.
    DATA lt_stmt_seen TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    DATA lt_fields TYPE string_table.
    LOOP AT lt_change INTO ls_node.

      "one statement, one step. A SELECT fills several fields at one stop,
      "and so do a structure move and a call that changes a structure -
      "the record keeps all of those component by component, and one
      "command listed six times is still one command
      DATA(lv_stmt_key) = |{ ls_node-stop }/{ ls_node-include }/|
                       && |{ ls_node-line }/{ ls_node-text }|.
      INSERT lv_stmt_key INTO TABLE lt_stmt_seen.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      CLEAR lt_fields.
      LOOP AT lt_change INTO DATA(ls_field)
        WHERE stop = ls_node-stop AND include = ls_node-include
          AND line = ls_node-line AND text = ls_node-text.
        DATA(lv_field) = named( i_name  = ls_field-var
                                i_value = ls_field-value
                                i_id    = ls_field-id ).
        IF mv_values = abap_false OR ls_field-pending = abap_true.
          lv_field = |{ lv_field } (value unavailable)|.
        ENDIF.
        APPEND lv_field TO lt_fields.
      ENDLOOP.

      "the derivation of a single target is the point of the step, so it
      "stays on the line. The statement as written never does: it is long,
      "it is the same on every field it set, and the hover holds it
      DATA(lv_what) = ``.
      IF lines( lt_fields ) = 1 AND ls_node-has_rhs = abap_true.
        DATA(lv_keep) = mv_show.
        DATA(lv_keepn) = mv_num.
        CLEAR: mv_show, mv_num.
        lv_what = | { equals( ls_node-id ) } { step_text( ls_node-id ) }|.
        mv_show = lv_keep.
        mv_num  = lv_keepn.
      ENDIF.

      lv_steps = |{ lv_steps }<li title="{ esc( condense( ls_node-text ) ) }">|
        && |<code>{ concat_lines_of( table = lt_fields sep = `, ` ) }|
        && |{ lv_what }</code> <span class="edge">|
        && |{ where( ls_node-id ) }</span></li>|.
    ENDLOOP.

    rv_html = fill( lv_body ).
    IF lv_given IS NOT INITIAL.
      rv_html = |{ rv_html }<p class="edge">Where the values come from</p>|
             && |<ul class="expression-where">{ lv_given }</ul>|.
    ENDIF.
    IF lv_steps IS NOT INITIAL.
      rv_html = |{ rv_html }<p class="edge">The statements, in the order they ran</p>|
             && |<ol class="expression-steps">{ lv_steps }</ol>|.
    ENDIF.

    CLEAR mv_num.

  ENDMETHOD.





























ENDCLASS.
