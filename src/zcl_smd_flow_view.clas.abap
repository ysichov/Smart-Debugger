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

  PRIVATE SECTION.

    "! One entry of the variable list. The list is a flattened tree: a
    "! structure the user opened is followed by its components, one level
    "! deeper, in place.
    TYPES: BEGIN OF ts_var,
             name  TYPE string,   " the whole chain, CS_CONTEXT-AMOUNT
             short TYPE string,   " what the list shows, AMOUNT
             level TYPE i,
             open  TYPE abap_bool,
           END OF ts_var,
           tt_var TYPE STANDARD TABLE OF ts_var WITH EMPTY KEY.

    DATA: mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mo_model    TYPE REF TO zcl_smd_flow_model,
          mo_vtype    TYPE REF TO zcl_smd_var_type,
          mo_origin   TYPE REF TO zcl_smd_value_origin,
          mo_rec      TYPE REF TO zcl_smd_rec_formula,
          mv_recerr   TYPE string,
          mv_mode     TYPE string,
          mv_source   TYPE string,
          mv_view     TYPE string,
          mv_bse      TYPE abap_bool,
          mv_depth    TYPE i,
          mv_var      TYPE string,
          mt_vars     TYPE tt_var,
          "! The structures the user opened, by their whole chain.
          mt_open     TYPE string_table,
          mt_nodes    TYPE zcl_smd_flow_model=>tt_node.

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

    "! Lays the names out as the flattened tree MT_VARS, opening the
    "! structures MT_OPEN names.
    METHODS build_vars
      IMPORTING it_name TYPE string_table.

    METHODS add_var
      IMPORTING i_name  TYPE string
                i_level TYPE i.

    "! True when an opened structure already carries NAME as one of its
    "! components, so the flat list must not offer it a second time.
    METHODS under_open
      IMPORTING i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The components of NAME, empty when it has none or when nothing
    "! says what its type is.
    METHODS components_of
      IMPORTING i_name         TYPE string
      RETURNING VALUE(rt_comp) TYPE zcl_smd_var_type=>tt_comp.

    "! True when a declaration says what NAME is. False means the type is
    "! unknown - a DATA(x) = ... the compiler typed from its expression -
    "! which the list says out loud instead of showing an empty structure.
    METHODS has_type
      IMPORTING i_name        TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    METHODS mark_bse.

    METHODS goto_node
      IMPORTING i_id TYPE i.

    METHODS jump
      IMPORTING i_include TYPE program
                i_line    TYPE i.

    CLASS-METHODS escape
      IMPORTING i_text         TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    CLASS-METHODS tab
      IMPORTING i_active       TYPE abap_bool
                i_action       TYPE string
                i_text         TYPE string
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

  ENDMETHOD.


  METHOD set_visible.

    CHECK mo_html IS BOUND.
    IF i_visible = abap_true.
      mo_html->set_visible( abap_true ).
    ELSE.
      mo_html->set_visible( abap_false ).
    ENDIF.

  ENDMETHOD.


  METHOD escape.

    rv_text = i_text.
    REPLACE ALL OCCURRENCES OF '&' IN rv_text WITH '&amp;'.
    REPLACE ALL OCCURRENCES OF '<' IN rv_text WITH '&lt;'.
    REPLACE ALL OCCURRENCES OF '>' IN rv_text WITH '&gt;'.
    REPLACE ALL OCCURRENCES OF '"' IN rv_text WITH '&quot;'.

  ENDMETHOD.


  METHOD tab.

    DATA(lv_class) = COND string( WHEN i_active = abap_true THEN 'tab on' ELSE 'tab' ).
    rv_html = |<a class="{ lv_class }" href="sapevent:{ i_action }">{ escape( i_text ) }</a>|.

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

    mt_nodes = mo_model->build( i_mode   = mv_mode
                                i_depth  = mv_depth
                                i_source = mv_source ).

    DATA lt_name TYPE string_table.

    IF mv_source = zcl_smd_flow_model=>c_src_history.
      LOOP AT mo_debugger->mt_vars_hist INTO DATA(ls_hist).
        DATA(lv_hist_name) = to_upper( condense( CONV string( ls_hist-name ) ) ).
        CHECK lv_hist_name IS NOT INITIAL.
        READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_hist_name.
        IF sy-subrc <> 0.
          APPEND lv_hist_name TO lt_name.
        ENDIF.
      ENDLOOP.
      SORT lt_name.
    ELSE.
      lt_name = mo_model->variables( mv_depth ).
    ENDIF.

    "once the search criteria name variables, those are the only ones the
    "panel offers: they are what the session is after. With no criteria
    "there is nothing to narrow to, so the whole list stays.
    DATA(lt_crit) = zcl_smd_hist_search=>criteria_names( ).
    IF lt_crit IS NOT INITIAL.
      lt_name = lt_crit.
    ENDIF.

    build_vars( lt_name ).

    IF mv_var IS NOT INITIAL.
      READ TABLE mt_vars TRANSPORTING NO FIELDS WITH KEY name = mv_var.
      IF sy-subrc <> 0.
        CLEAR mv_var. "the criteria changed under the old choice
      ENDIF.
    ENDIF.

    IF mv_var IS INITIAL AND mt_vars IS NOT INITIAL.
      mv_var = mt_vars[ 1 ]-name.
    ENDIF.

    IF mv_var IS NOT INITIAL
      AND ( mv_bse = abap_true OR mv_view <> c_view_flow ).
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

    render( ).

  ENDMETHOD.


  METHOD build_vars.

    CLEAR mt_vars.

    IF mo_vtype IS NOT BOUND AND mo_model IS BOUND.
      mo_vtype = NEW zcl_smd_var_type( io_model = mo_model ).
    ENDIF.

    LOOP AT it_name INTO DATA(lv_name).
      IF under_open( lv_name ) = abap_true.
        CONTINUE.
      ENDIF.
      add_var( i_name = lv_name i_level = 0 ).
    ENDLOOP.

  ENDMETHOD.


  METHOD under_open.

    LOOP AT mt_open INTO DATA(lv_open).
      DATA(lv_inside) = |{ lv_open }-*|.
      IF i_name CP lv_inside.
        rv_yes = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD add_var.

    READ TABLE mt_open TRANSPORTING NO FIELDS WITH KEY table_line = i_name.
    DATA(lv_open) = xsdbool( sy-subrc = 0 ).

    "a component shows its own name: the chain it hangs from is already
    "on the line above it
    DATA(lv_short) = i_name.
    IF i_level > 0.
      SPLIT i_name AT '-' INTO TABLE DATA(lt_seg).
      IF lt_seg IS NOT INITIAL.
        lv_short = lt_seg[ lines( lt_seg ) ].
      ENDIF.
    ENDIF.

    APPEND VALUE ts_var(
      name  = i_name
      short = lv_short
      level = i_level
      open  = lv_open ) TO mt_vars.

    IF lv_open = abap_false.
      RETURN.
    ENDIF.

    DATA(lt_comp) = components_of( i_name ).
    LOOP AT lt_comp INTO DATA(ls_comp).
      add_var( i_name = ls_comp-name i_level = i_level + 1 ).
    ENDLOOP.

  ENDMETHOD.


  METHOD components_of.

    IF mo_vtype IS NOT BOUND OR mo_model IS NOT BOUND OR i_name IS INITIAL.
      RETURN.
    ENDIF.

    rt_comp = mo_vtype->components_of( i_name  = i_name
                                       is_unit = mo_model->unit_of( i_name ) ).

  ENDMETHOD.


  METHOD has_type.

    IF mo_vtype IS NOT BOUND OR mo_model IS NOT BOUND OR i_name IS INITIAL.
      RETURN.
    ENDIF.

    rv_yes = xsdbool( mo_vtype->descr_of( i_name  = i_name
                                          is_unit = mo_model->unit_of( i_name ) ) IS BOUND ).

  ENDMETHOD.


  METHOD mark_bse.

    FIELD-SYMBOLS <ls_node> TYPE zcl_smd_flow_model=>ts_node.

    DATA(lv_hist) = xsdbool( mv_source = zcl_smd_flow_model=>c_src_history ).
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
        <ls_node>-bse = xsdbool( sy-subrc = 0 ).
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

    DATA(lv_modes) =
         tab( i_active = xsdbool( mv_mode = zcl_smd_flow_model=>c_mode_classes )
              i_action = 'SMDFMODE_CLASSES'    i_text = 'Classes' )
      && tab( i_active = xsdbool( mv_mode = zcl_smd_flow_model=>c_mode_methods )
              i_action = 'SMDFMODE_METHODS'    i_text = 'Methods' )
      && tab( i_active = xsdbool( mv_mode = zcl_smd_flow_model=>c_mode_logic )
              i_action = 'SMDFMODE_LOGIC'      i_text = 'Logic' )
      && tab( i_active = xsdbool( mv_mode = zcl_smd_flow_model=>c_mode_statements )
              i_action = 'SMDFMODE_STATEMENTS' i_text = 'Statements' ).

    DATA(lv_views) =
         tab( i_active = xsdbool( mv_view = c_view_flow )
              i_action = 'SMDFVIEW_FLOW'    i_text = 'FLOW' )
      && tab( i_active = xsdbool( mv_view = c_view_deriv )
              i_action = 'SMDFVIEW_DERIV'   i_text = 'Derivation' )
      && tab( i_active = xsdbool( mv_view = c_view_formula )
              i_action = 'SMDFVIEW_FORMULA' i_text = 'Formula' )
      && COND string( WHEN mv_source = zcl_smd_flow_model=>c_src_history
                      THEN tab( i_active = xsdbool( mv_view = c_view_log )
                                i_action = 'SMDFVIEW_LOG' i_text = 'Log' ) ).

    DATA(lv_scope) =
         tab( i_active = xsdbool( mv_bse = abap_false )
              i_action = 'SMDFSCOPE_FULL' i_text = 'Full' )
      && tab( i_active = xsdbool( mv_bse = abap_true )
              i_action = 'SMDFSCOPE_BSE'  i_text = 'BSE' ).

    DATA(lv_src) = tab( i_active = xsdbool( mv_source = zcl_smd_flow_model=>c_src_static )
                        i_action = 'SMDFSRC_STATIC' i_text = 'Static' ).
    IF mo_model IS BOUND AND mo_model->has_history( ) = abap_true.
      lv_src = lv_src
        && tab( i_active = xsdbool( mv_source = zcl_smd_flow_model=>c_src_history )
                i_action = 'SMDFSRC_HISTORY' i_text = 'History' ).
    ENDIF.

    DATA(lv_vars) = |<select onchange="location.href='sapevent:SMDFVAR_'+this.value">|.
    LOOP AT mt_vars INTO DATA(ls_var).
      DATA(lv_index) = sy-tabix.
      DATA(lv_sel) = COND string( WHEN ls_var-name = mv_var THEN ' selected' ELSE '' ).
      "the option text carries the depth: SELECT draws no tree, so the
      "components of an opened structure are set in under it
      DATA(lv_pad) = ``.
      DO ls_var-level TIMES.
        lv_pad = lv_pad && |&nbsp;&nbsp;&nbsp;|.
      ENDDO.
      lv_vars = lv_vars && |<option value="{ lv_index }"{ lv_sel }>|
             && |{ lv_pad }{ escape( ls_var-short ) }</option>|.
    ENDLOOP.
    lv_vars = lv_vars && |</select>|.

    "the chosen variable is opened and closed from here: a structure of a
    "recorded or declared type knows its own fields, so the list reaches
    "them without the program having run
    DATA(lv_open) = ``.
    READ TABLE mt_vars WITH KEY name = mv_var INTO DATA(ls_sel).
    IF sy-subrc = 0.
      IF ls_sel-open = abap_true.
        lv_open = | <a class="tab" href="sapevent:SMDFCOLL">[-]</a>|.
      ELSEIF components_of( mv_var ) IS NOT INITIAL.
        lv_open = | <a class="tab" href="sapevent:SMDFEXPD">[+]</a>|.
      ELSEIF has_type( mv_var ) = abap_false.
        lv_open = | <span class="ext">type unknown</span>|.
      ENDIF.
    ENDIF.

    DATA(lv_depth) = |<select onchange="location.href='sapevent:SMDFDEPTH_'+this.value">|.
    DO 9 TIMES.
      DATA(lv_d) = sy-index.
      DATA(lv_dsel) = COND string( WHEN lv_d = mv_depth THEN ' selected' ELSE '' ).
      lv_depth = lv_depth && |<option value="{ lv_d }"{ lv_dsel }>{ lv_d }</option>|.
    ENDDO.
    lv_depth = lv_depth && |</select>|.

    rv_html = |<div class="bar">{ lv_modes }<span class="sep"></span>{ lv_src }</div>|
           && |<div class="bar">{ lv_views }<span class="sep"></span>{ lv_scope }</div>|
           && |<div class="bar">{ lv_vars }{ lv_open }<span class="sep"></span>|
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

    LOOP AT mt_nodes INTO DATA(ls_node).

      IF mv_bse = abap_true AND ls_node-bse = abap_false.
        CONTINUE.
      ENDIF.

      DATA(lv_indent) = ls_node-level * 14.
      DATA(lv_class) = SWITCH string( ls_node-kind
                         WHEN 'P' THEN 'prog'
                         WHEN 'C' THEN 'clas'
                         WHEN 'U' THEN 'unit'
                         WHEN 'B' THEN 'blk'
                         ELSE 'stmt' ).

      DATA(lv_label) = escape( ls_node-text ).
      IF ls_node-line > 0.
        lv_label = |{ lv_label } <span class="ln">{ ls_node-line }</span>|.
      ENDIF.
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

      rv_html = rv_html
        && |<div class="row" style="margin-left:{ lv_indent }px">|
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
        rv_html = mo_rec->formula_pane( ).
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

      IF ls_point-line > 0.
        IF ls_point-kind <> zcl_smd_value_origin=>c_kind_cond
          AND ls_point-kind <> zcl_smd_value_origin=>c_kind_loop
          AND ls_point-var IS NOT INITIAL.
          lv_label = |{ lv_label } = { escape( ls_point-text ) }|.
        ENDIF.
        lv_label = |{ lv_label } <span class="ln">{ ls_point-uname }:{ ls_point-line }</span>|.
        IF ls_point-step > 0.
          lv_label = |{ lv_label } <span class="ln">step { ls_point-step }</span>|.
        ENDIF.
      ENDIF.
      IF ls_point-note IS NOT INITIAL.
        lv_label = |{ lv_label } <span class="ext">{ escape( ls_point-note ) }</span>|.
      ENDIF.
      rv_html = rv_html
        && |<div class="row" style="margin-left:{ lv_indent }px">|
        && |<a class="{ lv_kcls }" href="sapevent:SMDFPOINT_{ ls_point-id }">{ lv_label }</a>|
        && |</div>|.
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
      rv_html = rv_html && |<p class="note">Where the values come from</p>|.
      LOOP AT lt_source INTO DATA(ls_source).
        DATA(lv_name) = |<b>{ escape( ls_source-var ) }</b>|.
        IF ls_source-id > 0.
          lv_name = |<a href="sapevent:SMDFPOINT_{ ls_source-id }">{ lv_name }</a>|.
        ENDIF.
        rv_html = rv_html
          && |<div class="row">{ lv_name } |
          && |<span class="k-sql">&#8592; { escape( ls_source-text ) }</span> |
          && |<span class="ln">{ escape( ls_source-owner ) }</span></div>|.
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
      && |.tab\{display:inline-block;padding:1px 6px;margin-right:2px;border:1px solid #bbb;|
      && |border-radius:3px;text-decoration:none;color:#333;background:#f4f4f4\}|
      && |.tab.on\{background:#2f6fb5;border-color:#2f6fb5;color:#fff\}|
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
      && |.k-val\{color:#000;font-weight:bold\}|
      && |.k-calc\{color:#444\}|
      && |.k-sql\{color:#1a7f37\}|
      && |.k-db\{color:#8a5a00\}|
      && |.k-call\{color:#2f6fb5\}|
      && |.k-cond\{color:#7a4fb5\}|
      && |.k-par\{color:#2f6fb5\}|
      && |.k-in\{color:#666\}|
      && |.k-open\{color:#b00\}|
      && |.pick\{margin-left:4px;font:11px Arial;color:#1a7f37\}|
      && |.note\{color:#666\}|
      && |.formula\{border:1px solid #bbb;background:#fbfbf0;padding:4px;margin:4px 0;|
      && |white-space:normal\}|
      && |select\{font:12px Arial\}|
      && |.pt\{color:#0b57d0;text-decoration:none\}|
      && |.pt:hover\{text-decoration:underline\}|
      && |.edge\{color:#888;font-size:11px\}|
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
      DATA(lv_index) = CONV i( lv_action+8 ).
      READ TABLE mt_vars INTO DATA(ls_pick_var) INDEX lv_index.
      IF sy-subrc = 0.
        mv_var = ls_pick_var-name.
      ENDIF.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFEXPD'.
      IF mv_var IS NOT INITIAL.
        READ TABLE mt_open TRANSPORTING NO FIELDS WITH KEY table_line = mv_var.
        IF sy-subrc <> 0.
          APPEND mv_var TO mt_open.
        ENDIF.
      ENDIF.
      refresh( ).
      RETURN.
    ENDIF.

    IF lv_action = 'SMDFCOLL'.
      IF mv_var IS NOT INITIAL.
        "closing a structure closes what was opened inside it
        DATA(lv_inside) = |{ mv_var }-*|.
        DELETE mt_open WHERE table_line = mv_var
                          OR table_line CP lv_inside.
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
        DATA(lv_inc) = concat_lines_of( table = VALUE string_table(
                         FOR i = 1 UNTIL i > lv_last - 2 ( lt_part[ i ] ) )
                       sep = `_` ).
        jump( i_include = CONV program( lv_inc ) i_line = CONV i( lv_ln ) ).
      ENDIF.
      RETURN.
    ENDIF.

    IF lv_action CP 'SMDFNODE_*'.
      goto_node( CONV i( lv_action+9 ) ).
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
