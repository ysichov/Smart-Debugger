"! The flow trees in the left panel, beside the source.
"!
"! Four trees of the same program - classes, routines, control structure,
"! statements - built by ZCL_SMD_FLOW_MODEL from the source, so they are
"! there before the first step. Clicking a node goes to the recorded step
"! for that line when the recording has one, and otherwise just positions
"! the source view.
"!
"! On top of that the three value views: FLOW is the tree itself,
"! Derivation lists the assignments a chosen variable was built from, and
"! Formula writes them out as one expression. Full / BSE switches between
"! the whole tree and only the part that contributes to that variable.
"!
"! The panel shares its container with the hit list of the history search:
"! one of the two is visible at a time, the Flow and Search buttons swap
"! them.
CLASS zcl_smd_flow_view DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    "how many rows of a read the panel draws under its line
    CONSTANTS c_rows_shown TYPE i VALUE 5.

    CONSTANTS: c_view_flow    TYPE string VALUE 'FLOW',
               c_view_deriv   TYPE string VALUE 'DERIV',
               c_view_formula TYPE string VALUE 'FORMULA',
               c_view_log     TYPE string VALUE 'LOG'.

    DATA mo_html TYPE REF TO cl_gui_html_viewer READ-ONLY.

    METHODS constructor
      IMPORTING io_debugger  TYPE REF TO zcl_smd_debugger_base
                io_container TYPE REF TO cl_gui_container.

    "! Rebuilds the model and redraws. Called when the panel is opened and
    "! whenever one of its controls is used.
    METHODS refresh.

    METHODS set_visible
      IMPORTING i_visible TYPE abap_bool.

    METHODS hnd_sapevent FOR EVENT sapevent OF cl_gui_html_viewer
      IMPORTING action frame getdata postdata query_table.

    "! The variables tree got a new pick, or lost one. The panel follows
    "! those picks, so it redraws - while it is on screen; hidden, it
    "! redraws when it is shown again.
    METHODS hnd_selection FOR EVENT selection_changed
      OF zcl_smd_debugger_base.

  PRIVATE SECTION.

    DATA: mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mo_model    TYPE REF TO zcl_smd_flow_model,
          mo_origin   TYPE REF TO zcl_smd_value_origin,
          mo_rec      TYPE REF TO zcl_smd_rec_formula,
          mv_recerr   TYPE string,
          mv_mode     TYPE string,
          mv_source   TYPE string,
          mv_view     TYPE string,
          mv_bse      TYPE abap_bool,
          mv_depth    TYPE i,
          mv_var      TYPE string,
          "! The empty entry of the list was chosen: the panel follows no
          "! variable until one is picked again. Without it every redraw
          "! would put the first pick back and the entry could not stick.
          mv_off      TYPE abap_bool,
          mv_visible  TYPE abap_bool,
          "! Mode, source and depth of the tree the fold set belongs to.
          mv_shape    TYPE string,
          "! The variables marked in the tree: what the list offers.
          mt_vars     TYPE string_table,
          "! The same set as the previous refresh saw it. A name that was
          "! not in it is a fresh click, and that is what the user wants.
          mt_picked   TYPE string_table,
          "! The nodes whose children are folded away. Node ids come from
          "! the build, so the set is dropped whenever the tree is built
          "! differently - the ids of the old tree mean nothing in the new.
          mt_fold     TYPE STANDARD TABLE OF i WITH EMPTY KEY,
          mt_nodes    TYPE zcl_smd_flow_model=>tt_node.

    "What the rows under a read look like, once they have been read.
    TYPES: BEGIN OF ts_rows,
             id   TYPE i,
             html TYPE string,
             complete TYPE abap_bool,
           END OF ts_rows.

    "The derivation the kept rows belong to: another variable, another
    "shape or another step of the recording makes them someone else's.
    DATA: mv_read_key TYPE string,
          mt_rows     TYPE STANDARD TABLE OF ts_rows WITH EMPTY KEY.

    METHODS render.

    METHODS show
      IMPORTING i_html TYPE string.

    METHODS tree_html
      RETURNING VALUE(rv_html) TYPE string.

    "! Names the source the two views read, for their own messages.
    METHODS reach_text
      RETURNING VALUE(rv_text) TYPE string.

    METHODS points_html
      RETURNING VALUE(rv_html) TYPE string.

    "! Every decision the walk over the recording made - what VERTEX's Log
    "! pane shows, and the only way to see why a value was traced to the
    "! statement it was traced to.
    METHODS log_html
      RETURNING VALUE(rv_html) TYPE string.

    METHODS formula_html
      RETURNING VALUE(rv_html) TYPE string.

    METHODS controls_html
      RETURNING VALUE(rv_html) TYPE string.

    "! The variables the session is following: the ones double-clicked in
    "! the variables tree. That tree is the one place a variable is
    "! picked - with its whole structure already open in it - so the
    "! panel never builds a list of its own, it only offers the picks
    "! back, to step through them one at a time.
    METHODS pick_vars.

    METHODS mark_bse.

    METHODS goto_node
      IMPORTING i_id TYPE i.

    "! Reads the database again for the read at that node and opens its
    "! rows in a window of their own.
    METHODS run_read
      IMPORTING i_id TYPE i.

    "! Takes the read at that node apart and runs it once.
    METHODS build_read
      IMPORTING i_id     TYPE i
                i_rows   TYPE i DEFAULT zcl_smd_sql=>c_max_rows
      EXPORTING es_query TYPE zcl_smd_sql=>ts_query
                er_tab   TYPE REF TO data
                ev_error TYPE string.

    "! The first rows of that read, drawn under its line - the one thing
    "! the source cannot say. Read once per derivation and kept, so a
    "! redraw does not go to the database again; a read that cannot be
    "! replayed puts its reason there instead.
    METHODS rows_html
      IMPORTING i_id           TYPE i
                i_indent       TYPE i
      RETURNING VALUE(rs_rows) TYPE ts_rows.

    METHODS jump
      IMPORTING i_include TYPE program
                i_line    TYPE i.

    CLASS-METHODS escape
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! The statement without the name the line already carries in front of
    "! it: a line about CS_CONTEXT-AMOUNT whose statement reads
    "! CS_CONTEXT-AMOUNT = CS_CONTEXT-AMOUNT + X says that name once, not
    "! twice over. Only the name the statement itself assigns is dropped -
    "! where the line is about a component of it, the whole left-hand side
    "! is what tells how the component got there, and it stays.
    CLASS-METHODS without_target
      IMPORTING i_target       TYPE string
                i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! One entry of a choice: the action its pick sends, the word it
    "! carries, and what it means spelled out - the word has to stay
    "! short, so the rest goes in the hover.
    TYPES: BEGIN OF ts_option,
             action TYPE string,
             text   TYPE string,
             hint   TYPE string,
             active TYPE abap_bool,
           END OF ts_option,
           tt_option TYPE STANDARD TABLE OF ts_option WITH EMPTY KEY.

    "! One choice of the panel as a list box. The chosen entry stands in
    "! the closed box, so a choice takes the room of one word instead of
    "! one per entry.
    CLASS-METHODS choice
      IMPORTING it_option      TYPE tt_option
      RETURNING VALUE(rv_html) TYPE string.

ENDCLASS.



CLASS zcl_smd_flow_view IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = io_debugger.
    mv_mode   = zcl_smd_flow_model=>c_mode_methods.
    mv_view   = c_view_flow.
    mv_source = zcl_smd_flow_model=>c_src_static.
    mv_depth  = 4.

    CREATE OBJECT mo_html
      EXPORTING
        parent = io_container
      EXCEPTIONS
        OTHERS = 1.
    IF sy-subrc <> 0.
      CLEAR mo_html.
      RETURN.
    ENDIF.

    mo_html->set_registered_events(
      VALUE #( ( eventid = mo_html->m_id_sapevent ) ) ).
    SET HANDLER me->hnd_sapevent FOR mo_html.
    SET HANDLER me->hnd_selection FOR mo_debugger.

  ENDMETHOD.


  METHOD set_visible.

    CHECK mo_html IS BOUND.
    mv_visible = i_visible.
    IF i_visible = abap_true.
      mo_html->set_visible( abap_true ).
    ELSE.
      mo_html->set_visible( abap_false ).
    ENDIF.

  ENDMETHOD.


  METHOD hnd_selection.

    CHECK mv_visible = abap_true.

    refresh( ).

  ENDMETHOD.


  METHOD escape.

    rv_text = i_text.
    REPLACE ALL OCCURRENCES OF '&' IN rv_text WITH '&amp;'.
    REPLACE ALL OCCURRENCES OF '<' IN rv_text WITH '&lt;'.
    REPLACE ALL OCCURRENCES OF '>' IN rv_text WITH '&gt;'.
    REPLACE ALL OCCURRENCES OF '"' IN rv_text WITH '&quot;'.

  ENDMETHOD.


  METHOD without_target.

    rv_text = i_text.

    DATA(lv_at) = find( val = rv_text sub = '=' ).
    IF lv_at < 1 OR lv_at + 1 >= strlen( rv_text ).
      RETURN.
    ENDIF.

    DATA(lv_lhs) = to_upper( condense( substring( val = rv_text len = lv_at ) ) ).
    "an inline declaration names the same target: DATA(LV_X) is LV_X
    IF lv_lhs CP 'DATA(*)' OR lv_lhs CP 'FINAL(*)' OR lv_lhs CP '@DATA(*)'.
      lv_lhs = substring( val = lv_lhs
                          off = find( val = lv_lhs sub = '(' ) + 1 ).
      lv_lhs = substring( val = lv_lhs len = strlen( lv_lhs ) - 1 ).
    ENDIF.
    IF lv_lhs <> to_upper( condense( i_target ) ).
      RETURN.
    ENDIF.

    rv_text = condense( substring( val = rv_text off = lv_at + 1 ) ).

  ENDMETHOD.


  METHOD choice.

    rv_html = |<select onchange="location.href='sapevent:'+this.value">|.
    LOOP AT it_option INTO DATA(ls_option).
      rv_html = rv_html
        && |<option value="{ ls_option-action }"|
        && COND string( WHEN ls_option-active = abap_true THEN ' selected' )
        && COND string( WHEN ls_option-hint IS NOT INITIAL
                        THEN | title="{ escape( ls_option-hint ) }"| )
        && |>{ escape( ls_option-text ) }</option>|.
    ENDLOOP.
    rv_html = rv_html && |</select>|.

  ENDMETHOD.


  METHOD refresh.

    CHECK mo_html IS BOUND.

    IF mo_model IS NOT BOUND.
      mo_model = NEW zcl_smd_flow_model( mo_debugger ).
    ENDIF.

    "a recording is the better source once there is one, but only the user
    "decides to switch - the static tree is what the panel opens with
    IF mv_source = zcl_smd_flow_model=>c_src_history
      AND mo_model->has_history( ) = abap_false.
      mv_source = zcl_smd_flow_model=>c_src_static.
    ENDIF.

    "node ids are handed out by the build, so they only mean the same
    "thing while the tree is built the same way
    DATA(lv_shape) = |{ mv_mode }/{ mv_source }/{ mv_depth }|.
    IF lv_shape <> mv_shape.
      CLEAR mt_fold.
      mv_shape = lv_shape.
    ENDIF.

    mt_nodes = mo_model->build( i_mode   = mv_mode
                                i_depth  = mv_depth
                                i_source = mv_source ).

    pick_vars( ).

    "the slice is computed whenever a variable is chosen: with BSE on it
    "filters the tree, with BSE off it only colours it
    IF mv_var IS NOT INITIAL.
      IF mv_source = zcl_smd_flow_model=>c_src_history.
        "the recorded run makes the value; the source only says how
        IF mo_rec IS NOT BOUND.
          mo_rec = NEW zcl_smd_rec_formula( io_model    = mo_model
                                            io_debugger = mo_debugger ).
        ENDIF.
        CLEAR mv_recerr.
        mo_rec->build( EXPORTING i_var    = mv_var
                       IMPORTING ev_error = mv_recerr ).
      ELSE.
        IF mo_origin IS NOT BOUND.
          mo_origin = NEW zcl_smd_value_origin( io_model    = mo_model
                                                io_debugger = mo_debugger ).
        ENDIF.
        mo_origin->analyse( i_var    = mv_var
                            i_depth  = mv_depth
                            i_source = zcl_smd_value_origin=>c_src_static ).
      ENDIF.
      mark_bse( ).
    ENDIF.

    "the rows under a read were read with the values of one variable at
    "one step - they say nothing about another
    DATA(lv_key) = |{ lv_shape }/{ mv_var }/{ mo_debugger->m_hist_step }|.
    IF lv_key <> mv_read_key.
      CLEAR mt_rows.
      mv_read_key = lv_key.
    ENDIF.

    render( ).

  ENDMETHOD.


  METHOD pick_vars.

    DATA lt_now TYPE string_table.

    LOOP AT mo_debugger->mt_selected_var INTO DATA(ls_sel).
      DATA(lv_name) = to_upper( condense( ls_sel-name ) ).
      CHECK lv_name IS NOT INITIAL.
      READ TABLE lt_now TRANSPORTING NO FIELDS WITH KEY table_line = lv_name.
      IF sy-subrc <> 0.
        APPEND lv_name TO lt_now.
      ENDIF.
    ENDLOOP.

    "a name that was not marked at the last refresh is a fresh click in
    "the tree, and that is the one the user has just asked about - which
    "also takes the panel off the empty entry
    LOOP AT lt_now INTO lv_name.
      READ TABLE mt_picked TRANSPORTING NO FIELDS WITH KEY table_line = lv_name.
      IF sy-subrc <> 0.
        mv_var = lv_name.
        CLEAR mv_off.
      ENDIF.
    ENDLOOP.

    mt_vars   = lt_now.
    mt_picked = lt_now.

    "the choice stands while it stays marked; unmarking it falls back to
    "whatever is still picked
    IF mv_var IS NOT INITIAL.
      READ TABLE mt_vars TRANSPORTING NO FIELDS WITH KEY table_line = mv_var.
      IF sy-subrc <> 0.
        CLEAR mv_var.
      ENDIF.
    ENDIF.

    IF mv_var IS INITIAL AND mv_off = abap_false AND mt_vars IS NOT INITIAL.
      mv_var = mt_vars[ 1 ].
    ENDIF.

  ENDMETHOD.


  METHOD mark_bse.

    FIELD-SYMBOLS <ls_node> TYPE zcl_smd_flow_model=>ts_node.

    DATA(lv_hist) = COND abap_bool( WHEN mv_source = zcl_smd_flow_model=>c_src_history THEN abap_true ELSE abap_false ).
    IF lv_hist = abap_true.
      CHECK mo_rec IS BOUND.
      DATA(lt_rec) = mo_rec->nodes( ).
    ELSE.
      CHECK mo_origin IS BOUND.
    ENDIF.

    LOOP AT mt_nodes ASSIGNING <ls_node>.
      CLEAR <ls_node>-bse.
      CHECK <ls_node>-include IS NOT INITIAL AND <ls_node>-line > 0.
      IF lv_hist = abap_true.
        READ TABLE lt_rec TRANSPORTING NO FIELDS
          WITH KEY include = <ls_node>-include line = <ls_node>-line.
        <ls_node>-bse = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
      ELSE.
        <ls_node>-bse = mo_origin->in_slice( i_include = <ls_node>-include
                                             i_line    = <ls_node>-line ).
      ENDIF.
    ENDLOOP.

    "a node that leads to a contributing statement belongs to the slice too.
    "The table is in pre-order, so a parent always comes before its children.
    DATA(lv_index) = lines( mt_nodes ).
    WHILE lv_index > 0.
      READ TABLE mt_nodes ASSIGNING <ls_node> INDEX lv_index.
      IF sy-subrc = 0 AND <ls_node>-bse = abap_true AND <ls_node>-parent > 0.
        DATA(lv_parent) = <ls_node>-parent.
        READ TABLE mt_nodes ASSIGNING <ls_node> WITH KEY id = lv_parent.
        IF sy-subrc = 0.
          <ls_node>-bse = abap_true.
        ENDIF.
      ENDIF.
      SUBTRACT 1 FROM lv_index.
    ENDWHILE.

  ENDMETHOD.


  METHOD controls_html.

    "how the tree is built is a question only the tree answers, so the
    "choice stands beside FLOW and only while FLOW is what is shown
    DATA(lv_modes) = ``.
    IF mv_view = c_view_flow.
      lv_modes = choice( VALUE #(
        ( action = 'SMDFMODE_CLASSES'    text = 'Classes'
          active = COND abap_bool( WHEN mv_mode = zcl_smd_flow_model=>c_mode_classes THEN abap_true ELSE abap_false ) )
        ( action = 'SMDFMODE_METHODS'    text = 'Methods'
          active = COND abap_bool( WHEN mv_mode = zcl_smd_flow_model=>c_mode_methods THEN abap_true ELSE abap_false ) )
        ( action = 'SMDFMODE_LOGIC'      text = 'Logic'
          hint   = 'Logic and calculations'
          active = COND abap_bool( WHEN mv_mode = zcl_smd_flow_model=>c_mode_logic THEN abap_true ELSE abap_false ) )
        ( action = 'SMDFMODE_STATEMENTS' text = 'All'
          hint   = 'All statements'
          active = COND abap_bool( WHEN mv_mode = zcl_smd_flow_model=>c_mode_statements THEN abap_true ELSE abap_false ) ) ) ).
    ENDIF.

    DATA(lt_view) = VALUE tt_option(
      ( action = 'SMDFVIEW_FLOW'    text = 'FLOW'
        active = COND abap_bool( WHEN mv_view = c_view_flow THEN abap_true ELSE abap_false ) )
      ( action = 'SMDFVIEW_DERIV'   text = 'Derivation'
        active = COND abap_bool( WHEN mv_view = c_view_deriv THEN abap_true ELSE abap_false ) )
      ( action = 'SMDFVIEW_FORMULA' text = 'Formula'
        active = COND abap_bool( WHEN mv_view = c_view_formula THEN abap_true ELSE abap_false ) ) ).
    IF mv_source = zcl_smd_flow_model=>c_src_history.
      APPEND VALUE #( action = 'SMDFVIEW_LOG' text = 'Log'
                      active = COND abap_bool( WHEN mv_view = c_view_log THEN abap_true ELSE abap_false ) ) TO lt_view.
    ENDIF.
    DATA(lv_views) = choice( lt_view ).

    "BSE narrows the tree to what the chosen variable rests on, so with
    "no variable chosen there is nothing to narrow it to, and outside FLOW
    "there is no tree it could narrow
    DATA(lv_scope) = ``.
    IF mv_var IS NOT INITIAL AND mv_view = c_view_flow.
      lv_scope = |<label><input type="checkbox"|
              && COND string( WHEN mv_bse = abap_true THEN ' checked' )
              && | onclick="location.href='sapevent:|
              && COND string( WHEN mv_bse = abap_true
                              THEN 'SMDFSCOPE_FULL' ELSE 'SMDFSCOPE_BSE' )
              && |'"> BSE</label>|.
    ENDIF.

    DATA(lt_src) = VALUE tt_option(
      ( action = 'SMDFSRC_STATIC' text = 'Static'
        active = COND abap_bool( WHEN mv_source = zcl_smd_flow_model=>c_src_static THEN abap_true ELSE abap_false ) ) ).
    IF mo_model IS BOUND AND mo_model->has_history( ) = abap_true.
      APPEND VALUE #( action = 'SMDFSRC_HISTORY' text = 'History'
                      active = COND abap_bool( WHEN mv_source = zcl_smd_flow_model=>c_src_history THEN abap_true ELSE abap_false ) )
        TO lt_src.
    ENDIF.
    DATA(lv_src) = choice( lt_src ).

    "a variable is picked by double-clicking it in the variables tree,
    "which already stands open with every field of a structure in it -
    "the list only steps through the picks, one at a time
    DATA lv_vars TYPE string.
    IF mt_vars IS INITIAL.
      lv_vars = |<span class="ext">double-click a variable in the tree</span>|.
    ELSE.
      lv_vars = |<select onchange="location.href='sapevent:SMDFVAR_'+this.value">|
             "the empty entry is how the panel is switched off: it follows
             "no variable until one is picked again
             && |<option value="0"{ COND string( WHEN mv_var IS INITIAL
                                                  THEN ' selected' ) }>&nbsp;</option>|.
      LOOP AT mt_vars INTO DATA(lv_one).
        DATA(lv_index) = sy-tabix.
        DATA(lv_sel) = COND string( WHEN lv_one = mv_var THEN ' selected' ELSE '' ).
        lv_vars = lv_vars
               && |<option value="{ lv_index }"{ lv_sel }>{ escape( lv_one ) }</option>|.
      ENDLOOP.
      lv_vars = lv_vars && |</select>|.
    ENDIF.

    "as deep as this program goes, not a fixed nine. One more than the
    "tree reaches is offered while a call is still left unopened
    DATA(lv_max) = mo_model->max_depth( ).
    IF lv_max < mv_depth.
      lv_max = mv_depth.
    ENDIF.
    DATA(lv_depth) = |<select onchange="location.href='sapevent:SMDFDEPTH_'+this.value">|.
    DO lv_max TIMES.
      DATA(lv_d) = sy-index.
      DATA(lv_dsel) = COND string( WHEN lv_d = mv_depth THEN ' selected' ELSE '' ).
      lv_depth = lv_depth && |<option value="{ lv_d }"{ lv_dsel }>{ lv_d }</option>|.
    ENDDO.
    lv_depth = lv_depth && |</select>|.

    rv_html = |<div class="bar">{ lv_views } { lv_modes } { lv_src } { lv_scope }</div>|
           && |<div class="bar">{ lv_vars }<span class="sep"></span>|
           && |Depth: calls { lv_depth }</div>|.

  ENDMETHOD.


  METHOD tree_html.

    IF mt_nodes IS INITIAL.
      IF mv_source = zcl_smd_flow_model=>c_src_history.
        rv_html = |<p class="note">Nothing recorded yet - run the program first, |
               && |or switch back to Static.</p>|.
      ELSE.
        rv_html = |<p class="note">Nothing to show: the source of |
               && |{ escape( CONV string( mo_model->mv_root ) ) } could not be parsed.</p>|.
      ENDIF.
      RETURN.
    ENDIF.

    "a node somebody hangs under can be folded; everything under a folded
    "node is left out. Parents come before their children, so one pass
    "carries the hiding down the whole subtree
    DATA lt_parent TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.
    LOOP AT mt_nodes INTO DATA(ls_any).
      IF ls_any-parent <> 0.
        INSERT ls_any-parent INTO TABLE lt_parent.
      ENDIF.
    ENDLOOP.
    DATA lt_hidden TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.

    LOOP AT mt_nodes INTO DATA(ls_node).

      READ TABLE lt_hidden TRANSPORTING NO FIELDS
        WITH KEY table_line = ls_node-parent.
      DATA(lv_hide) = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
      IF lv_hide = abap_false.
        READ TABLE mt_fold TRANSPORTING NO FIELDS
          WITH KEY table_line = ls_node-parent.
        lv_hide = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
      ENDIF.
      IF lv_hide = abap_true.
        INSERT ls_node-id INTO TABLE lt_hidden.
        CONTINUE.
      ENDIF.

      IF mv_bse = abap_true AND ls_node-bse = abap_false.
        CONTINUE.
      ENDIF.
      "with the filter off the slice is still worth seeing: the rows the
      "chosen variable rests on are marked instead of being kept alone
      DATA(lv_rowcls) = COND string( WHEN mv_bse = abap_false
                                       AND ls_node-bse = abap_true
                                     THEN ' bse' ).

      DATA(lv_indent) = ls_node-level * 14.
      DATA(lv_class) = SWITCH string( ls_node-kind
                         WHEN 'P' THEN 'prog'
                         WHEN 'C' THEN 'clas'
                         WHEN 'U' THEN 'unit'
                         WHEN 'B' THEN 'blk'
                         ELSE 'stmt' ).

      "no line number: the click goes to the line, and that is where it
      "is worth reading
      DATA(lv_label) = escape( ls_node-text ).
      DATA(lv_pick) = ``.
      IF ls_node-kind = 'U' AND ls_node-intf IS NOT INITIAL.
        "an interface call several Z classes answer: the tree cannot know
        "which one runs, so the choice is offered right here
        DATA(lt_impl) = mo_model->implementors( ls_node-intf ).
        IF lines( lt_impl ) > 1.
          DATA(lv_chosen) = mo_model->impl_of( ls_node-intf ).
          lv_pick = | <select class="pick" onchange="location.href=|
                 && |'sapevent:SMDFIMPL_{ ls_node-id }_'+this.value">|
                 && |<option value="0"{ COND string( WHEN lv_chosen IS INITIAL THEN ' selected' ELSE '' ) }>which class?</option>|.
          LOOP AT lt_impl INTO DATA(lv_impl).
            DATA(lv_ix) = sy-tabix.
            DATA(lv_selected) = COND string( WHEN lv_impl = lv_chosen THEN ' selected' ELSE '' ).
            lv_pick = |{ lv_pick }<option value="{ lv_ix }"{ lv_selected }>|
                   && |{ escape( lv_impl ) }</option>|.
          ENDLOOP.
          lv_pick = |{ lv_pick }</select>|.
        ENDIF.
      ENDIF.
      IF ls_node-kind = 'U' AND ls_node-include IS INITIAL AND lv_pick IS INITIAL.
        lv_label = |{ lv_label } <span class="ext">target unresolved</span>|.
      ENDIF.

      READ TABLE lt_parent TRANSPORTING NO FIELDS WITH KEY table_line = ls_node-id.
      DATA(lv_fold) = |<span class="fold">&nbsp;</span>|.
      IF sy-subrc = 0.
        READ TABLE mt_fold TRANSPORTING NO FIELDS WITH KEY table_line = ls_node-id.
        lv_fold = |<a class="fold" href="sapevent:SMDFFOLD_{ ls_node-id }">|
               && |{ COND string( WHEN sy-subrc = 0 THEN '+' ELSE '-' ) }</a>|.
      ENDIF.

      rv_html = rv_html
        && |<div class="row{ lv_rowcls }" style="margin-left:{ lv_indent }px">|
        && lv_fold
        && |<a class="{ lv_class }" href="sapevent:SMDFNODE_{ ls_node-id }">{ lv_label }</a>|
        && lv_pick
        && |</div>|.

    ENDLOOP.

  ENDMETHOD.


  METHOD reach_text.
    rv_text = COND string(
      WHEN mv_source = zcl_smd_flow_model=>c_src_history
      THEN `the recording`
      ELSE `the static analysis` ).
  ENDMETHOD.


  METHOD points_html.

    IF mv_source = zcl_smd_flow_model=>c_src_history.
      IF mv_var IS INITIAL.
        rv_html = |<p class="note">Choose a variable.</p>|.
      ELSEIF mv_recerr IS NOT INITIAL.
        rv_html = |<p class="note">{ escape( mv_recerr ) }</p>|.
      ELSEIF mo_rec IS BOUND.
        DATA lt_reads TYPE zcl_smd_rec_formula=>tt_read_preview.
        DATA(lt_nodes) = mo_rec->nodes( ).
        LOOP AT lt_nodes INTO DATA(ls_node) WHERE sql_read = abap_true.
          IF line_exists( lt_reads[ stop = ls_node-stop ] ).
            CONTINUE.
          ENDIF.
          DATA(ls_preview) = rows_html( i_id = ls_node-stop i_indent = 14 ).
          INSERT VALUE #( stop = ls_node-stop html = ls_preview-html ) INTO TABLE lt_reads.
        ENDLOOP.
        rv_html = mo_rec->formula_pane( it_reads = lt_reads ).
      ENDIF.
      RETURN.
    ENDIF.

    IF mo_origin IS NOT BOUND OR mv_var IS INITIAL.
      rv_html = |<p class="note">Choose a variable.</p>|.
      RETURN.
    ENDIF.

    DATA(lt_point) = mo_origin->points( ).
    IF lt_point IS INITIAL.
      rv_html = |<p class="note">{ escape( mv_var ) } is not assigned anywhere |
             && |{ reach_text( ) } can reach.</p>|.
      RETURN.
    ENDIF.

    "one read fills several fields, and the walk reaches it once per
    "field. The lines are the same line, so the fields are listed on one
    "of them and the statement moves into the hover
    DATA lt_joined TYPE HASHED TABLE OF i WITH UNIQUE KEY table_line.

    LOOP AT lt_point INTO DATA(ls_point).
      DATA(lv_parent) = ls_point-parent.
      DATA(lv_level) = 0.
      WHILE lv_parent <> 0.
        READ TABLE lt_point INTO DATA(ls_parent) WITH KEY id = lv_parent.
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        IF mv_source = zcl_smd_flow_model=>c_src_static
          AND ( ls_parent-kind = zcl_smd_value_origin=>c_kind_call
             OR ls_parent-kind = zcl_smd_value_origin=>c_kind_param
             OR ( ls_parent-kind = zcl_smd_value_origin=>c_kind_value
                  AND ls_parent-parent <> 0 ) ).
          lv_parent = ls_parent-parent.
          CONTINUE.
        ENDIF.
        lv_level = lv_level + 1.
        lv_parent = ls_parent-parent.
      ENDWHILE.
      IF mv_source = zcl_smd_flow_model=>c_src_static
        AND ( ls_point-kind = zcl_smd_value_origin=>c_kind_call
           OR ls_point-kind = zcl_smd_value_origin=>c_kind_param
           OR ( ls_point-kind = zcl_smd_value_origin=>c_kind_value
                AND ls_point-parent <> 0 ) ).
        CONTINUE.
      ENDIF.
      READ TABLE lt_joined TRANSPORTING NO FIELDS WITH KEY table_line = ls_point-id.
      IF sy-subrc = 0.
        CONTINUE.
      ENDIF.

      DATA(lv_vars) = ``.

      IF ls_point-var IS NOT INITIAL
        AND ls_point-kind = zcl_smd_value_origin=>c_kind_select.

        "the fields of one read reach the tree by separate ways, so they
        "hang under separate parents - the statement is what makes them
        "one line, not where the walk came from. The line is drawn at the
        "first of them, and what hangs under any of them keeps its place
        "right below, a level deeper, where it reads as its own
        LOOP AT lt_point INTO DATA(ls_same)
          WHERE kind = ls_point-kind AND include = ls_point-include
            AND line = ls_point-line AND text = ls_point-text
            AND var IS NOT INITIAL.
          IF ls_same-id <> ls_point-id.
            INSERT ls_same-id INTO TABLE lt_joined.
          ENDIF.
          lv_vars = COND string( WHEN lv_vars IS INITIAL THEN ls_same-var
                                 ELSE |{ lv_vars }, { ls_same-var }| ).
        ENDLOOP.

        IF lv_vars = ls_point-var.
          CLEAR lv_vars.           "it stands alone after all
        ENDIF.

      ENDIF.

      DATA(lv_indent) = lv_level * 14.

      DATA(lv_kcls) = SWITCH string( ls_point-kind
        WHEN zcl_smd_value_origin=>c_kind_value  THEN 'k-val'
        WHEN zcl_smd_value_origin=>c_kind_select THEN 'k-sql'
        WHEN zcl_smd_value_origin=>c_kind_data   THEN 'k-db'
        WHEN zcl_smd_value_origin=>c_kind_call   THEN 'k-call'
        WHEN zcl_smd_value_origin=>c_kind_cond   THEN 'k-cond'
        WHEN zcl_smd_value_origin=>c_kind_loop   THEN 'k-cond'
        WHEN zcl_smd_value_origin=>c_kind_param  THEN 'k-par'
        WHEN zcl_smd_value_origin=>c_kind_input  THEN 'k-in'
        WHEN zcl_smd_value_origin=>c_kind_open   THEN 'k-open'
        ELSE 'k-calc' ).

      DATA(lv_label) = ``.
      IF ls_point-kind = zcl_smd_value_origin=>c_kind_cond
        OR ls_point-kind = zcl_smd_value_origin=>c_kind_loop.
        lv_label = |<i>{ escape( ls_point-text ) }</i>|.
      ELSEIF lv_vars IS NOT INITIAL.
        lv_label = |<b>{ escape( lv_vars ) }</b>|.
      ELSEIF ls_point-var IS NOT INITIAL.
        lv_label = |<b>{ escape( ls_point-var ) }</b>|.
        IF ls_point-part IS NOT INITIAL.
          lv_label = |{ lv_label }<span class="ln">{ escape( ls_point-part ) }</span>|.
        ENDIF.
        IF ls_point-value IS NOT INITIAL.
          lv_label = |{ lv_label } <span class="k-sql">({ escape( ls_point-value ) })</span>|.
        ENDIF.
      ELSE.
        lv_label = escape( ls_point-text ).
      ENDIF.

      DATA(lv_at) = ``.
      IF ls_point-line > 0.
        IF lv_vars IS INITIAL
          AND ls_point-kind <> zcl_smd_value_origin=>c_kind_cond
          AND ls_point-kind <> zcl_smd_value_origin=>c_kind_loop
          AND ls_point-var IS NOT INITIAL.
          lv_label = |{ lv_label } = { escape( without_target(
                           i_target = |{ ls_point-var }{ ls_point-part }|
                           i_text   = ls_point-text ) ) }|.
        ENDIF.
        "Show the full SELECT even when the row has room for only part of it.
        DATA(lv_hover) = COND string(
          WHEN ls_point-kind = zcl_smd_value_origin=>c_kind_select
          THEN condense( ls_point-text )
          ELSE ls_point-uname ).
        IF lv_hover IS NOT INITIAL.
          lv_at = | title="{ escape( lv_hover ) }"|.
        ENDIF.
        IF ls_point-step > 0.
          lv_label = |{ lv_label } <span class="ln">step { ls_point-step }</span>|.
        ENDIF.
      ENDIF.
      DATA(ls_rows) = COND ts_rows(
        WHEN ls_point-kind = zcl_smd_value_origin=>c_kind_select
        THEN rows_html( i_id = ls_point-id i_indent = lv_indent + 14 ) ).
      IF ls_point-note IS NOT INITIAL AND ls_rows-complete = abap_false.
        lv_label = |{ lv_label } <span class="ext">{ escape( ls_point-note ) }</span>|.
      ENDIF.
      rv_html = rv_html
        && |<div class="row" style="margin-left:{ lv_indent }px">|
        && |<a class="{ lv_kcls }"{ lv_at } href="sapevent:SMDFPOINT_{ ls_point-id }">{ lv_label }</a>|.
      IF ls_point-kind = zcl_smd_value_origin=>c_kind_select.
        rv_html = rv_html
          && | <a class="k-db" title="read it again, with the values of the |
          && |recording in its WHERE" href="sapevent:SMDFSQL_{ ls_point-id }">|
          && |[rows]</a>|.
      ENDIF.
      rv_html = rv_html && |</div>| && ls_rows-html.
    ENDLOOP.

  ENDMETHOD.


  METHOD formula_html.

    IF mv_source = zcl_smd_flow_model=>c_src_history.
      IF mv_var IS INITIAL.
        rv_html = |<p class="note">Choose a variable.</p>|.
      ELSEIF mv_recerr IS NOT INITIAL.
        rv_html = |<p class="note">{ escape( mv_recerr ) }</p>|.
      ELSEIF mo_rec IS BOUND.
        rv_html = mo_rec->expression_pane( ).
      ENDIF.
      RETURN.
    ENDIF.

    IF mo_origin IS NOT BOUND OR mv_var IS INITIAL.
      rv_html = |<p class="note">Choose a variable.</p>|.
      RETURN.
    ENDIF.

    DATA(lv_formula) = mo_origin->formula( ).
    IF lv_formula IS INITIAL.
      rv_html = |<p class="note">No formula: { escape( mv_var ) } is not assigned |
             && |anywhere { reach_text( ) } can reach.</p>|.
      RETURN.
    ENDIF.

    rv_html = |<p class="note">Expression - the derivation written out, |
           && |nothing simplified</p>|
           && |<div class="formula">{ mo_origin->formula_html( ) }</div>|.

    "and the same derivation folded - the rule it builds up by, and the
    "whole of it on one line. Both come out of ZCL_SMD_FORMULA_FOLD, the
    "same arithmetic the recorded formula is folded with.
    DATA(lv_rule) = mo_origin->folded_rule( ).
    IF lv_rule IS NOT INITIAL.
      rv_html = rv_html && lv_rule.
    ENDIF.

    DATA(lv_line) = mo_origin->folded_line( ).
    IF lv_line IS NOT INITIAL.
      rv_html = rv_html
             && |<p class="note">Optimized - the whole derivation as one line</p>|
             && |<div class="formula">{ lv_line }</div>|.
    ENDIF.

    DATA(lt_source) = mo_origin->sources( ).
    IF lt_source IS NOT INITIAL.

      "one read, one line: a SELECT fills several variables at once, and
      "repeating it beside each of them is the same statement over and
      "over. The names come first, then where the read stands; the
      "statement itself is in the hover, and the line is one jump - to
      "the read, which is what they share
      TYPES: BEGIN OF ts_read,
               stmt  TYPE string,
               owner TYPE string,
               id    TYPE i,
               vars  TYPE string_table,
             END OF ts_read.
      DATA lt_read TYPE STANDARD TABLE OF ts_read WITH EMPTY KEY.

      LOOP AT lt_source INTO DATA(ls_source).
        DATA(lv_stmt) = COND string( WHEN ls_source-stmt IS NOT INITIAL
                                     THEN ls_source-stmt
                                     ELSE ls_source-text ).
        READ TABLE lt_read ASSIGNING FIELD-SYMBOL(<ls_read>)
          WITH KEY stmt = lv_stmt owner = ls_source-owner.
        IF sy-subrc <> 0.
          APPEND VALUE ts_read( stmt  = lv_stmt
                                owner = ls_source-owner
                                id    = ls_source-id ) TO lt_read
                 ASSIGNING <ls_read>.
        ENDIF.
        READ TABLE <ls_read>-vars TRANSPORTING NO FIELDS
          WITH KEY table_line = ls_source-var.
        IF sy-subrc <> 0.
          APPEND ls_source-var TO <ls_read>-vars.
        ENDIF.
        IF <ls_read>-id = 0.
          <ls_read>-id = ls_source-id.
        ENDIF.
      ENDLOOP.

      rv_html = rv_html && |<p class="note">Where the values come from</p>|.
      LOOP AT lt_read INTO DATA(ls_read).
        DATA(lv_name) =
          |<b>{ escape( concat_lines_of( table = ls_read-vars sep = `, ` ) ) }</b>|.
        IF ls_read-id > 0.
          lv_name = |<a href="sapevent:SMDFPOINT_{ ls_read-id }">{ lv_name }</a>|.
        ENDIF.
        rv_html = rv_html
          && |<div class="row" title="{ escape( ls_read-stmt ) }">{ lv_name } |
          && |<span class="ln">{ escape( ls_read-owner ) }</span></div>|.
      ENDLOOP.
    ENDIF.

    "the tree itself is the Derivation view; the formula pane ends with
    "the reads it rests on
  ENDMETHOD.


  METHOD render.

    DATA(lv_body) = ``.
    CASE mv_view.
      WHEN c_view_deriv.
        lv_body = points_html( ).
      WHEN c_view_formula.
        lv_body = formula_html( ).
      WHEN c_view_log.
        lv_body = log_html( ).
      WHEN OTHERS.
        lv_body = tree_html( ).
    ENDCASE.

    DATA(lv_html) =
         |<html><head><meta charset="utf-8"><style>|
      && |body\{font:12px Arial,sans-serif;margin:4px;color:#222\}|
      && |.bar\{margin:2px 0;white-space:nowrap\}|
      && |.sep\{display:inline-block;width:10px\}|
      && |.row\{white-space:nowrap;line-height:16px\}|
      && |.row a\{text-decoration:none\}|
      && |.prog\{color:#000;font-weight:bold\}|
      && |.clas\{color:#1a7f37;font-weight:bold\}|
      && |.unit\{color:#2f6fb5\}|
      && |.blk\{color:#8a5a00\}|
      && |.stmt\{color:#444\}|
      && |.ln\{color:#999\}|
      && |.ext\{color:#b00\}|
      && |.row.bse\{background:#dbeafe\}|
      && |.k-val\{color:#000;font-weight:bold\}|
      && |.k-calc\{color:#444\}|
      && |.k-sql\{color:#1a7f37\}|
      && |.k-db\{color:#8a5a00\}|
      && |.k-call\{color:#2f6fb5\}|
      && |.k-cond\{color:#7a4fb5\}|
      && |.k-par\{color:#2f6fb5\}|
      && |.k-in\{color:#666\}|
      && |.k-open\{color:#b00\}|
      && |.fold\{display:inline-block;width:10px;color:#888;font-weight:bold\}|
      && |.pick\{margin-left:4px;font:11px Arial;color:#1a7f37\}|
      && |.note\{color:#666\}|
      && |.formula\{border:1px solid #bbb;background:#fbfbf0;padding:4px;margin:4px 0;|
      && |white-space:normal\}|
      && |select\{font:12px Arial\}|
      && |.pt\{color:#0b57d0;text-decoration:none\}|
      && |.pt:hover\{text-decoration:underline\}|
      && |.edge\{color:#888;font-size:11px\}|
      && |.src\{color:#888;font-size:11px;text-decoration:none\}|
      && |.src:hover\{text-decoration:underline\}|
      && |.rf-value\{color:#1a7f37\}|
      && |.rf-empty\{background:#fde8e8;border-radius:2px\}|
      && |.rf-assigned\{color:#1a7f37;font-weight:bold\}|
      && |.rf-pending\{color:#b00;font-weight:bold\}|
      && |.rf-keyword\{color:#7a3e9d\}|
      && |.rf-string\{color:#b35c00\}|
      && |.rf-number\{color:#0b57d0\}|
      && |.rf-step\{border:1px solid #bbb;background:#fbfbf0;padding:4px;margin:4px 0\}|
      && |.formula-node>summary\{cursor:pointer\}|
      && |.formula-children\{margin-left:14px;border-left:1px dotted #ccc;|
      && |padding-left:6px\}|
      && |.formula-leaf\{margin-left:2px\}|
      && |.formula-expression\{font-weight:normal\}|
      && |ul.expression-decode\{margin:2px 0 2px 14px;padding:0;|
      && |list-style:none\}|
      && |ul.expression-decode li\{margin:1px 0\}|
      && |ul.expression-where,ol.expression-steps\{margin:2px 0 2px 18px;padding:0\}|
      && |table.rows\{border-collapse:collapse;font:11px Consolas,monospace;|
      && |margin:2px 0 4px 0\}|
      && |table.rows th\{text-align:left;color:#444;border-bottom:1px solid #ccc;|
      && |padding:1px 6px;font-weight:normal\}|
      && |table.rows td\{padding:1px 6px;border-bottom:1px solid #eee;|
      && |white-space:nowrap\}|
      && |table.rows .selected\{color:#1a7f37\}|
      && |table.log\{border-collapse:collapse;font:11px Consolas,monospace\}|
      && |table.log th\{text-align:left;color:#666;border-bottom:1px solid #ccc;|
      && |padding:1px 6px\}|
      && |table.log td\{padding:1px 6px;vertical-align:top;|
      && |border-bottom:1px solid #eee\}|
      && |table.log tr:hover td\{background:#f4f7ff\}|
      && |</style></head><body>|
      && controls_html( )
      && |<hr style="border:0;border-top:1px solid #ddd">|
      && lv_body
      && |</body></html>|.

    show( lv_html ).

  ENDMETHOD.


  METHOD show.

    DATA: lt_html   TYPE STANDARD TABLE OF w3html WITH EMPTY KEY,
          lv_url    TYPE cnht_url,
          lv_offset TYPE i.

    CHECK mo_html IS BOUND.

    WHILE lv_offset < strlen( i_html ).
      DATA(lv_len) = strlen( i_html ) - lv_offset.
      IF lv_len > 255.
        lv_len = 255.
      ENDIF.
      APPEND i_html+lv_offset(lv_len) TO lt_html.
      ADD lv_len TO lv_offset.
    ENDWHILE.

    mo_html->load_data( IMPORTING assigned_url = lv_url
                        CHANGING  data_table   = lt_html ).
    mo_html->show_data( url = lv_url ).

  ENDMETHOD.


  METHOD jump.

    CHECK i_include IS NOT INITIAL AND i_line > 0.

    "the recorded step for that line, when the run has been there
    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step)
      WHERE include = i_include AND line = i_line.
      mo_debugger->goto_hist_step( ls_step-step ).
      RETURN.
    ENDLOOP.

    "no step there - position the source view on the line
    mo_debugger->mo_window->set_program( i_include ).
    mo_debugger->mo_window->set_program_line( i_line ).

  ENDMETHOD.


  METHOD build_read.

    CLEAR: es_query, er_tab, ev_error.

    IF mv_source = zcl_smd_flow_model=>c_src_history AND mo_rec IS BOUND.
      es_query = mo_rec->select_query( i_id ).
    ELSEIF mo_origin IS BOUND AND mv_source <> zcl_smd_flow_model=>c_src_history.
      es_query = mo_origin->select_query( i_id   = i_id
                                          i_step = mo_debugger->m_hist_step ).
    ELSE.
      ev_error = `the derivation is not built`.
      RETURN.
    ENDIF.
    IF es_query-ok = abap_false.
      ev_error = es_query-err.
      RETURN.
    ENDIF.

    IF mv_source = zcl_smd_flow_model=>c_src_history.
      LOOP AT es_query-conds INTO DATA(ls_missing) WHERE known = abap_false.
        ev_error = |Database replay needs the recorded value of { ls_missing-host }|.
        RETURN.
      ENDLOOP.
    ENDIF.

    LOOP AT es_query-tables INTO DATA(lv_tab).
      IF zcl_smd_sql=>kind_of( CONV tabname( lv_tab ) ) IS INITIAL.
        ev_error = |{ lv_tab } is no table, view or CDS entity of this system|.
        RETURN.
      ENDIF.
    ENDLOOP.

    er_tab = zcl_smd_sql=>row_table( CHANGING cs_query = es_query ).
    IF es_query-ok = abap_false.
      ev_error = es_query-err.
      RETURN.
    ENDIF.

    DATA(lv_where) = zcl_smd_sql=>where_of( it_cond = es_query-conds
                                            i_extra = es_query-extra ).

    zcl_smd_sql=>read( EXPORTING is_query = es_query
                                 i_where  = lv_where
                                 i_rows   = i_rows
                       IMPORTING ev_error = ev_error
                       CHANGING  cr_tab   = er_tab ).

  ENDMETHOD.


  METHOD rows_html.

    FIELD-SYMBOLS: <lt_tab> TYPE STANDARD TABLE,
                   <lv_any> TYPE any.

    READ TABLE mt_rows INTO rs_rows WITH KEY id = i_id.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.

    rs_rows-id = i_id.
    DATA(lv_html) = ``.

    "the panel draws a few rows, so it reads a few - one more than it
    "shows, which is what says there are others
    build_read( EXPORTING i_id     = i_id
                          i_rows   = c_rows_shown + 1
                IMPORTING es_query = DATA(ls_query)
                          er_tab   = DATA(lr_tab)
                          ev_error = DATA(lv_error) ).

    IF lv_error IS NOT INITIAL.
      lv_html = |<div class="row" style="margin-left:{ i_indent }px">|
             && |<span class="ext">{ escape( lv_error ) }</span></div>|.
      rs_rows-html = lv_html.
      APPEND rs_rows TO mt_rows.
      RETURN.
    ENDIF.

    DATA(lt_col) = zcl_smd_sql=>preview_columns( ls_query ).

    ASSIGN lr_tab->* TO <lt_tab>.
    IF <lt_tab> IS NOT ASSIGNED OR lt_col IS INITIAL.
      RETURN.
    ENDIF.

    IF <lt_tab> IS INITIAL.
      lv_html = |<div class="row" style="margin-left:{ i_indent }px">|
             && |<span class="note">no row answers this read now</span></div>|.
      rs_rows-html = lv_html.
      APPEND rs_rows TO mt_rows.
      RETURN.
    ENDIF.

    lv_html = |<div style="margin-left:{ i_indent }px">|.

    "a condition the recording had no value for was left out: without
    "saying so the rows would look like the ones the program read
    DATA(lv_open) = ``.
    LOOP AT ls_query-conds INTO DATA(ls_open) WHERE known = abap_false.
      DATA(lv_said) = |{ ls_open-sql } { to_lower( ls_open-opt ) } | &&
                      |{ ls_open-host } ({ ls_open-chain })|.
      lv_open = COND string( WHEN lv_open IS INITIAL THEN lv_said
                             ELSE |{ lv_open }, { lv_said }| ).
    ENDLOOP.
    "and what every condition did become, so a value that is there but
    "empty is not mistaken for one that was never found
    DATA(lv_all) = ``.
    LOOP AT ls_query-conds INTO DATA(ls_any).
      "a condition the recording had no value for is named on its own line
      "right below; writing "known" on all the others only says that again
      "a literal came from the statement and not from a name the walk
      "looked up: there is no chain to name behind it
      DATA(lv_one) = |{ ls_any-sql } { to_lower( ls_any-opt ) } '{ ls_any-low }'|
                  && |{ COND string( WHEN ls_any-known = abap_false
                                     THEN ` unknown` ) }|
                  && |{ COND string( WHEN ls_any-host IS NOT INITIAL
                                     THEN | ({ ls_any-chain })| ) }|.
      lv_all = COND string( WHEN lv_all IS INITIAL THEN lv_one
                            ELSE |{ lv_all }, { lv_one }| ).
    ENDLOOP.
    "a WHERE that is not a list of ANDs is kept as its own text, with the
    "recorded values already in it. It is no less the condition the rows
    "were read against, and left out the window shows rows and no filter
    IF ls_query-extra IS NOT INITIAL.
      lv_all = COND string( WHEN lv_all IS INITIAL THEN ls_query-extra
                            ELSE |{ lv_all }, { ls_query-extra }| ).
    ENDIF.
    IF lv_all IS NOT INITIAL.
      lv_html = lv_html
        && |<div class="row"><span class="note">where: { escape( lv_all ) }|
        && |</span></div>|.
    ENDIF.

    IF lv_open IS NOT INITIAL.
      lv_html = lv_html
        && |<div class="row"><span class="ext">no value in the recording, |
        && |left out of this read: { escape( lv_open ) }</span></div>|.
    ENDIF.

    lv_html = lv_html && |<table class="rows"><tr>|.
    DATA lt_selected TYPE string_table.
    lt_selected = COND #( WHEN ls_query-select_all = abap_true THEN lt_col
                          ELSE ls_query-sel ).
    LOOP AT lt_col INTO DATA(lv_col).
      DATA(lv_cell_attr) = COND string( WHEN line_exists( lt_selected[ table_line = lv_col ] )
                                       THEN ` class="selected"` ).
      lv_html = lv_html && |<th{ lv_cell_attr }>{ escape( lv_col ) }</th>|.
    ENDLOOP.
    lv_html = lv_html && |</tr>|.

    LOOP AT <lt_tab> ASSIGNING FIELD-SYMBOL(<ls_row>).
      IF sy-tabix > c_rows_shown.
        EXIT.
      ENDIF.
      lv_html = lv_html && |<tr>|.
      LOOP AT lt_col INTO lv_col.
        DATA(lv_text) = ``.
        ASSIGN COMPONENT lv_col OF STRUCTURE <ls_row> TO <lv_any>.
        IF sy-subrc = 0.
          TRY.
              lv_text = condense( CONV string( <lv_any> ) ).
            CATCH cx_root.
              lv_text = `?`.
          ENDTRY.
        ENDIF.
        lv_cell_attr = COND string( WHEN line_exists( lt_selected[ table_line = lv_col ] )
                                    THEN ` class="selected"` ).
        lv_html = lv_html && |<td{ lv_cell_attr }>{ escape( lv_text ) }</td>|.
      ENDLOOP.
      lv_html = lv_html && |</tr>|.
    ENDLOOP.
    lv_html = lv_html && |</table>|.

    IF lines( <lt_tab> ) > c_rows_shown.
      lv_html = lv_html
        && |<div class="row"><span class="note">more rows - [rows] opens |
        && |them</span></div>|.
    ENDIF.
    lv_html = lv_html && |</div>|.

    rs_rows-html = lv_html.
    rs_rows-complete = COND abap_bool( WHEN lv_open IS INITIAL THEN abap_true ELSE abap_false ).
    APPEND rs_rows TO mt_rows.

  ENDMETHOD.


  METHOD run_read.

    build_read( EXPORTING i_id     = i_id
                IMPORTING es_query = DATA(ls_query)
                          er_tab   = DATA(lr_tab)
                          ev_error = DATA(lv_error) ).

    IF lv_error IS NOT INITIAL.
      "a popup over the debugger is easily missed - the reason goes where
      "the rows would have stood
      DELETE mt_rows WHERE id = i_id.
      APPEND VALUE #( id   = i_id
                      html = |<div class="row"><span class="ext">|
                          && |{ escape( lv_error ) }</span></div>| ) TO mt_rows.
      render( ).
      RETURN.
    ENDIF.

    NEW zcl_smd_sql_viewer(
      is_query          = ls_query
      ir_tab            = lr_tab
      i_additional_name = COND string( WHEN mv_var IS NOT INITIAL
                                       THEN |read of { mv_var }|
                                       ELSE `read of the program` )
      io_window         = mo_debugger->mo_window ).

  ENDMETHOD.


  METHOD goto_node.

    READ TABLE mt_nodes INTO DATA(ls_node) WITH KEY id = i_id.
    CHECK sy-subrc = 0.
    IF ls_node-step > 0.
      mo_debugger->goto_hist_step( ls_node-step ).
      RETURN.
    ENDIF.
    IF ls_node-include IS INITIAL.
      jump( i_include = ls_node-call_include i_line = ls_node-call_line ).
    ELSE.
      jump( i_include = ls_node-include i_line = ls_node-line ).
    ENDIF.

  ENDMETHOD.


  METHOD hnd_sapevent.

    DATA(lv_action) = CONV string( action ).

    IF lv_action CP 'SMDFMODE_*'.
      mv_mode = lv_action+9.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFVIEW_*'.
      mv_view = lv_action+9.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFSRC_STATIC'.
      mv_source = zcl_smd_flow_model=>c_src_static.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFSRC_HISTORY'.
      mv_source = zcl_smd_flow_model=>c_src_history.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFSCOPE_FULL'.
      CLEAR mv_bse.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFSCOPE_BSE'.
      mv_bse = abap_true.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFVAR_*'.
      DATA(lv_pick) = CONV i( lv_action+8 ).
      IF lv_pick = 0.
        CLEAR mv_var.           "the empty entry
        mv_off = abap_true.
      ELSE.
        READ TABLE mt_vars INTO DATA(lv_chosen) INDEX lv_pick.
        IF sy-subrc = 0.
          mv_var = lv_chosen.
          CLEAR mv_off.
        ENDIF.
      ENDIF.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFDEPTH_*'.
      mv_depth = CONV i( lv_action+10 ).
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFIMPL_*'.
      SPLIT lv_action+9 AT '_' INTO DATA(lv_node) DATA(lv_pos).
      READ TABLE mt_nodes INTO DATA(ls_pick) WITH KEY id = CONV i( lv_node ).
      IF sy-subrc = 0.
        DATA(lt_cand) = mo_model->implementors( ls_pick-intf ).
        READ TABLE lt_cand INTO DATA(lv_cls) INDEX CONV i( lv_pos ).
        IF sy-subrc = 0.
          mo_model->set_impl( i_intf = ls_pick-intf i_class = lv_cls ).
          "another callee changes what the tree holds, and with it the ids
          CLEAR mt_fold.
          refresh( ).
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFGO_*'.
      "the link is INCLUDE_LINE_STOP, and an include name holds underscores
      "of its own - so the two numbers are taken off the end, and whatever
      "is left in front is the name
      SPLIT lv_action+7 AT '_' INTO TABLE DATA(lt_part).
      DATA(lv_last) = lines( lt_part ).
      IF lv_last >= 3.
        DATA(lv_ln) = lt_part[ lv_last - 1 ].
        DATA lt_inc_parts TYPE string_table.
        DATA lv_inc_count TYPE i.
        CLEAR lt_inc_parts.
        lv_inc_count = lv_last - 2.
        APPEND LINES OF lt_part FROM 1 TO lv_inc_count TO lt_inc_parts.
        DATA(lv_inc) = concat_lines_of( table = lt_inc_parts sep = `_` ).
        jump( i_include = CONV program( lv_inc ) i_line = CONV i( lv_ln ) ).
      ENDIF.
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFFOLD_*'.
      "folding is a matter of drawing only - the tree itself stays as it
      "was built, so the node ids keep their meaning
      DATA(lv_fold) = CONV i( lv_action+9 ).
      READ TABLE mt_fold TRANSPORTING NO FIELDS WITH KEY table_line = lv_fold.
      IF sy-subrc = 0.
        DELETE mt_fold INDEX sy-tabix.
      ELSE.
        APPEND lv_fold TO mt_fold.
      ENDIF.
      render( ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFNODE_*'.
      goto_node( CONV i( lv_action+9 ) ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFSQL_*'.
      run_read( CONV i( lv_action+8 ) ).
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFPOINT_*'.
      CHECK mo_origin IS BOUND.
      DATA(lv_id) = CONV i( lv_action+10 ).
      DATA(lt_point) = mo_origin->points( ).
      READ TABLE lt_point INTO DATA(ls_point) WITH KEY id = lv_id.
      IF sy-subrc = 0.
        IF ls_point-step > 0.
          mo_debugger->goto_hist_step( ls_point-step ).
        ELSE.
          jump( i_include = ls_point-include i_line = ls_point-line ).
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

  ENDMETHOD.


  METHOD log_html.

    IF mv_source <> zcl_smd_flow_model=>c_src_history.
      rv_html = |<p class="note">The log is kept for the recorded run only.</p>|.
      RETURN.
    ENDIF.
    IF mo_rec IS NOT BOUND OR mv_var IS INITIAL.
      rv_html = |<p class="note">Choose a variable.</p>|.
      RETURN.
    ENDIF.

    DATA(lt_log) = mo_rec->log( ).
    IF lt_log IS INITIAL.
      rv_html = |<p class="note">Nothing was walked.</p>|.
      RETURN.
    ENDIF.

    rv_html = |<p class="note">{ lines( lt_log ) } decisions, in the order the |
           && |walk made them</p>|
           && |<table class="log"><tr><th>#</th><th>lvl</th><th>depth</th>|
           && |<th>from</th><th>to</th><th>step</th><th>why</th></tr>|.

    LOOP AT lt_log INTO DATA(ls_log).
      rv_html = rv_html
        && |<tr><td>{ ls_log-idx }</td><td>{ ls_log-level }</td>|
        && |<td>{ COND string( WHEN ls_log-depth > 0
                               THEN |{ ls_log-depth }| ELSE `` ) }</td>|
        && |<td>{ escape( ls_log-from ) }</td>|
        && |<td>{ escape( ls_log-to ) }</td>|
        && |<td>{ escape( ls_log-step ) }</td>|
        && |<td>{ escape( ls_log-why ) }</td></tr>|.
    ENDLOOP.

    rv_html = rv_html && |</table>|.

  ENDMETHOD.


ENDCLASS.
