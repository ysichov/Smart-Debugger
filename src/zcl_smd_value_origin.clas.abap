"! Where a value comes from, read off the source.
"!
"! Starting from one variable, the analysis walks backwards: the statement
"! that last assigned it, the variables that statement reads, the statement
"! that assigned each of those, and so on. When the assigning statement is a
"! call, the walk continues inside the callee, through its exporting and
"! returning parameters.
"!
"! Two things come out of it:
"!   * the set of statements that contribute to the value - the BSE slice,
"!     which ZCL_SMD_FLOW_VIEW uses to grey out everything else;
"!   * a derivation tree, where every node is one assignment and its children
"!     are the values it was built from. Read bottom-up that tree is the
"!     formula of the variable.
"!
"! It is a static analysis of the written code, not a replay of a run: it
"! says what could have produced the value, in the order the source implies.
CLASS zcl_smd_value_origin DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    " One contributing assignment.
    TYPES: BEGIN OF ts_point,
             id      TYPE i,
             parent  TYPE i,
             level   TYPE i,
             var     TYPE string,
             include TYPE program,
             line    TYPE i,
             utype   TYPE string,
             uname   TYPE string,
             text    TYPE string,
             step    TYPE i,        " recorded step, 0 when the walk is static
             note    TYPE string,   " why the walk stopped, when it did
           END OF ts_point,
           tt_point TYPE STANDARD TABLE OF ts_point WITH EMPTY KEY.

    TYPES: BEGIN OF ts_place,
             include TYPE program,
             line    TYPE i,
           END OF ts_place,
           tt_place TYPE STANDARD TABLE OF ts_place WITH EMPTY KEY.

    CONSTANTS: c_src_static  TYPE string VALUE 'STATIC',
               c_src_history TYPE string VALUE 'HISTORY'.

    METHODS constructor
      IMPORTING io_model    TYPE REF TO zcl_smd_flow_model
                io_debugger TYPE REF TO zcl_smd_debugger_base.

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

    "! The derivation written out as one expression, innermost first.
    METHODS formula
      RETURNING VALUE(rv_text) TYPE string.

  PRIVATE SECTION.

    DATA: mo_model    TYPE REF TO zcl_smd_flow_model,
          mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mt_point  TYPE tt_point,
          mt_place  TYPE tt_place,
          mv_id     TYPE i,
          mv_var    TYPE string.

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

    METHODS add_point
      IMPORTING i_parent     TYPE i
                i_level      TYPE i
                i_var        TYPE string
                is_unit      TYPE zcl_smd_flow_model=>ts_unit
                i_line       TYPE i
                i_text       TYPE string
                i_note       TYPE string OPTIONAL
                i_step       TYPE i OPTIONAL
      RETURNING VALUE(rv_id) TYPE i.

    " Base name of a variable reference: LS_X-FIELD and a field symbol with
    " a component both come back as the whole name and as the part before
    " the first '-', because the parser records assignments to either form.
    METHODS names_of
      IMPORTING i_var          TYPE string
      RETURNING VALUE(rt_name) TYPE string_table.

    METHODS formula_of
      IMPORTING i_id           TYPE i
      RETURNING VALUE(rv_text) TYPE string.

ENDCLASS.



CLASS zcl_smd_value_origin IMPLEMENTATION.


  METHOD constructor.
    mo_model = io_model.
    mo_debugger = io_debugger.
  ENDMETHOD.


  METHOD points.
    rt_point = mt_point.
  ENDMETHOD.


  METHOD slice.
    rt_place = mt_place.
  ENDMETHOD.


  METHOD in_slice.
    READ TABLE mt_place TRANSPORTING NO FIELDS
      WITH KEY include = i_include line = i_line.
    rv_hit = xsdbool( sy-subrc = 0 ).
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
                           var     = i_var
                           include = is_unit-include
                           line    = i_line
                           utype   = is_unit-utype
                           uname   = is_unit-uname
                           text    = i_text
                           step    = i_step
                           note    = i_note ) TO mt_point.
    rv_id = mv_id.

    IF i_line > 0.
      READ TABLE mt_place TRANSPORTING NO FIELDS
        WITH KEY include = is_unit-include line = i_line.
      IF sy-subrc <> 0.
        APPEND VALUE ts_place( include = is_unit-include line = i_line ) TO mt_place.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD analyse.

    CLEAR: mt_point, mt_place, mv_id.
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


  METHOD trace.

    DATA(lv_guard) = |{ is_unit-include }/{ is_unit-uname }/{ i_var }/{ i_upto }|.
    READ TABLE it_path TRANSPORTING NO FIELDS WITH KEY table_line = lv_guard.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    DATA(lt_path) = it_path.
    APPEND lv_guard TO lt_path.

    DATA(ls_src) = mo_model->source( is_unit-include ).
    IF ls_src-source IS NOT BOUND.
      RETURN.
    ENDIF.

    DATA(lt_name) = names_of( i_var ).
    IF lt_name IS INITIAL.
      RETURN.
    ENDIF.

    DATA(lv_to) = i_upto.
    IF lv_to > is_unit-last OR lv_to = 0.
      lv_to = is_unit-last.
    ENDIF.

    "the last assignment of this variable at or before LV_TO
    DATA(lv_at) = 0.
    LOOP AT ls_src-t_calculated INTO DATA(ls_calc)
      WHERE line >= is_unit-line AND line <= lv_to.
      DATA(lv_calc) = to_upper( condense( ls_calc-name ) ).
      READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_calc.
      IF sy-subrc = 0 AND ls_calc-line > lv_at.
        lv_at = ls_calc-line.
      ENDIF.
    ENDLOOP.

    IF lv_at = 0.
      "not assigned here: a parameter, a global, or something the parser
      "does not see as an assignment. Said plainly instead of guessed at.
      add_point( i_parent = i_parent
                 i_level  = i_level
                 i_var    = i_var
                 is_unit  = is_unit
                 i_line   = 0
                 i_text   = i_var
                 i_note   = |not assigned in { is_unit-uname }| ).
      RETURN.
    ENDIF.

    DATA(lv_text) = ``.
    FIELD-SYMBOLS <lv_line> TYPE any.
    READ TABLE ls_src-source->lines ASSIGNING <lv_line> INDEX lv_at.
    IF sy-subrc = 0.
      lv_text = condense( CONV string( <lv_line> ) ).
    ENDIF.

    DATA(lv_node) = add_point( i_parent = i_parent
                               i_level  = i_level
                               i_var    = i_var
                               is_unit  = is_unit
                               i_line   = lv_at
                               i_text   = lv_text ).

    IF i_left <= 1.
      RETURN.
    ENDIF.

    "the statement on that line - is it a call?
    READ TABLE ls_src-t_keytokens INTO DATA(ls_kw) WITH KEY line = lv_at.
    IF sy-subrc = 0 AND ls_kw-to_evname IS NOT INITIAL.

      DATA(ls_caller_unit) = is_unit.
      DATA(lt_call) = mo_model->calls_of( ls_caller_unit ).
      READ TABLE lt_call INTO DATA(ls_call) WITH KEY line = lv_at.
      IF sy-subrc = 0 AND ls_call-target-include IS NOT INITIAL.

        "the value left the callee through an exporting or returning
        "parameter - continue there
        DATA(ls_callee_src) = mo_model->source( ls_call-target-include ).
        LOOP AT ls_callee_src-t_params INTO DATA(ls_param)
          WHERE name = ls_call-target-uname AND type = 'E'.
          trace( i_var    = ls_param-param
                 is_unit  = ls_call-target
                 i_upto   = ls_call-target-last
                 i_parent = lv_node
                 i_level  = i_level + 1
                 i_left   = i_left - 1
                 it_path  = lt_path ).
        ENDLOOP.
      ENDIF.
    ENDIF.

    "every variable read on that line
    LOOP AT ls_src-t_composed INTO DATA(ls_comp) WHERE line = lv_at.
      DATA(lv_read) = to_upper( condense( ls_comp-name ) ).
      CHECK lv_read IS NOT INITIAL.
      READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_read.
      IF sy-subrc = 0.
        CONTINUE. "the variable itself
      ENDIF.
      trace( i_var    = lv_read
             is_unit  = is_unit
             i_upto   = lv_at - 1
             i_parent = lv_node
             i_level  = i_level + 1
             i_left   = i_left - 1
             it_path  = lt_path ).
    ENDLOOP.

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

    "the last recorded change of that variable at or before I_UPTO. The
    "step reported is the one the history search reports as well, so both
    "features point at the same place in the recording.
    DATA(lv_step) = 0.
    LOOP AT mo_debugger->mt_vars_hist INTO DATA(ls_hist)
      WHERE step <= i_upto.
      DATA(lv_name) = to_upper( condense( CONV string( ls_hist-name ) ) ).
      READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_name.
      IF sy-subrc <> 0.
        DATA(lv_full) = to_upper( condense( |{ ls_hist-name }{ ls_hist-path }| ) ).
        READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_full.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
      ENDIF.
      IF ls_hist-step > lv_step.
        lv_step = ls_hist-step.
      ENDIF.
    ENDLOOP.

    DATA ls_unit TYPE zcl_smd_flow_model=>ts_unit.

    IF lv_step = 0.
      add_point( i_parent = i_parent
                 i_level  = i_level
                 i_var    = i_var
                 is_unit  = ls_unit
                 i_line   = 0
                 i_text   = i_var
                 i_note   = 'no recorded change up to this point' ).
      RETURN.
    ENDIF.

    READ TABLE mo_debugger->mt_steps INTO DATA(ls_step) WITH KEY step = lv_step.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ls_unit-include = ls_step-include.
    ls_unit-utype   = ls_step-eventtype.
    ls_unit-uname   = ls_step-eventname.

    DATA(ls_src) = mo_model->source( ls_step-include ).
    DATA(lv_text) = ``.
    IF ls_src-source IS BOUND.
      FIELD-SYMBOLS <lv_line> TYPE any.
      READ TABLE ls_src-source->lines ASSIGNING <lv_line> INDEX ls_step-line.
      IF sy-subrc = 0.
        lv_text = condense( CONV string( <lv_line> ) ).
      ENDIF.
    ENDIF.

    DATA(lv_node) = add_point( i_parent = i_parent
                               i_level  = i_level
                               i_var    = i_var
                               is_unit  = ls_unit
                               i_line   = ls_step-line
                               i_text   = lv_text
                               i_step   = lv_step ).

    IF i_left <= 1.
      RETURN.
    ENDIF.

    "what that statement reads, as the source parser saw it
    LOOP AT ls_src-t_composed INTO DATA(ls_comp) WHERE line = ls_step-line.
      DATA(lv_read) = to_upper( condense( ls_comp-name ) ).
      CHECK lv_read IS NOT INITIAL.
      READ TABLE lt_name TRANSPORTING NO FIELDS WITH KEY table_line = lv_read.
      IF sy-subrc = 0.
        CONTINUE.
      ENDIF.
      trace_history( i_var    = lv_read
                     i_upto   = lv_step - 1
                     i_parent = lv_node
                     i_level  = i_level + 1
                     i_left   = i_left - 1
                     it_path  = lt_path ).
    ENDLOOP.

  ENDMETHOD.


  METHOD formula_of.

    READ TABLE mt_point INTO DATA(ls_point) WITH KEY id = i_id.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    DATA lt_child TYPE string_table.
    LOOP AT mt_point INTO DATA(ls_child) WHERE parent = i_id.
      APPEND formula_of( ls_child-id ) TO lt_child.
    ENDLOOP.

    IF ls_point-line = 0.
      rv_text = ls_point-var.
      RETURN.
    ENDIF.

    rv_text = |{ ls_point-var } = { ls_point-text }|.
    IF lt_child IS NOT INITIAL.
      DATA(lv_inner) = ``.
      LOOP AT lt_child INTO DATA(lv_child).
        IF lv_inner IS INITIAL.
          lv_inner = lv_child.
        ELSE.
          lv_inner = |{ lv_inner }, { lv_child }|.
        ENDIF.
      ENDLOOP.
      rv_text = |{ rv_text } [ { lv_inner } ]|.
    ENDIF.

  ENDMETHOD.


  METHOD formula.

    READ TABLE mt_point INTO DATA(ls_root) WITH KEY parent = 0.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    rv_text = formula_of( ls_root-id ).

  ENDMETHOD.


ENDCLASS.
