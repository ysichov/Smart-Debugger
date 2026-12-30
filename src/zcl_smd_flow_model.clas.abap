"! Static flow model of the program on display: which routine calls which,
"! and what the control structure of every routine looks like.
"!
"! The model is built from the source, not from the recording, so the trees
"! are complete before the first debugger step - branches that have not run
"! yet are in the tree too. The recording is only used afterwards, to turn a
"! node into a step (see ZCL_SMD_FLOW_VIEW).
"!
"! Everything comes out of what the project already parses:
"! ZCL_SMD_SOURCE_PARSER fills ZCL_SMD_WINDOW=>MT_SOURCE with the statements
"! of an include (T_KEYTOKENS, with the call target of every statement), and
"! ZCL_SMD_CODE_SCHEME=>OUTLINE reports the nesting of every line. Includes
"! that are only reached through a call are parsed on demand.
CLASS zcl_smd_flow_model DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    " Where the tree comes from: the written source, or the recording of a
    " run that already happened.
    CONSTANTS: c_src_static  TYPE string VALUE 'STATIC',
               c_src_history TYPE string VALUE 'HISTORY'.

    CONSTANTS: c_mode_classes    TYPE string VALUE 'CLASSES',
               c_mode_methods    TYPE string VALUE 'METHODS',
               c_mode_logic      TYPE string VALUE 'LOGIC',
               c_mode_statements TYPE string VALUE 'STATEMENTS'.

    " One routine of one include. The body of a report outside any FORM or
    " METHOD is a unit too, with UTYPE 'PROGRAM'.
    TYPES: BEGIN OF ts_unit,
             include TYPE program,
             utype   TYPE string,   " PROGRAM / METHOD / FORM / FUNCTION
             uname   TYPE string,
             owner   TYPE string,   " class name, or the program name
             line    TYPE i,        " first line of the routine
             last    TYPE i,        " last line of the routine
           END OF ts_unit,
           tt_unit TYPE STANDARD TABLE OF ts_unit WITH EMPTY KEY.

    " A node of the tree. PARENT is 0 for the root; the table is in
    " pre-order, so a renderer can walk it straight through.
    TYPES: BEGIN OF ts_node,
             id      TYPE i,
             parent  TYPE i,
             level   TYPE i,
             kind    TYPE char1,    " P program  C class  U routine
                                    " B block    S statement
             text    TYPE string,
             include TYPE program,
             line    TYPE i,
             utype   TYPE string,
             uname   TYPE string,
             owner   TYPE string,
             intf    TYPE string,
             call_include TYPE program,
             call_line    TYPE i,
             step    TYPE i,       " recorded step, 0 when the tree is static
             bse     TYPE abap_bool,
           END OF ts_node,
           tt_node TYPE STANDARD TABLE OF ts_node WITH EMPTY KEY.

    " A resolved call: the statement it sits on and the routine it reaches.
    " TARGET-INCLUDE is empty when the callee could not be resolved (an
    " object reference of an unknown type, standard code, a dynamic call);
    " such a call is shown as a leaf, never silently dropped.
    TYPES: BEGIN OF ts_call,
             line    TYPE i,
             include TYPE program,
             text    TYPE string,
             utype   TYPE string,
             uname   TYPE string,
             owner   TYPE string,
             intf    TYPE string,
             target  TYPE ts_unit,
           END OF ts_call,
           tt_call TYPE STANDARD TABLE OF ts_call WITH EMPTY KEY.

    DATA mv_root TYPE program READ-ONLY.

    METHODS constructor
      IMPORTING io_debugger TYPE REF TO zcl_smd_debugger_base.

    "! Tree of the whole program in one of the four modes.
    METHODS build
      IMPORTING i_mode          TYPE string
                i_depth         TYPE i DEFAULT 4
                i_source        TYPE string DEFAULT c_src_static
      RETURNING VALUE(rt_nodes) TYPE tt_node.

    "! True when a run has been recorded, so the history source is available.
    METHODS has_history
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The deepest call nesting there is to show: of the recording, when
    "! the tree comes from one, and otherwise of the call graph of the
    "! program, walked whole. It is what the depth to draw with is chosen
    "! from, so the choice is the program's own instead of a fixed nine.
    METHODS max_depth
      RETURNING VALUE(rv_depth) TYPE i.

    "! Parsed source of an include, parsing it on first use.
    METHODS source
      IMPORTING i_include     TYPE program
      RETURNING VALUE(rs_src) TYPE zcl_smd_window=>ts_progs.

    "! All routines of an include.
    METHODS units
      IMPORTING i_include      TYPE program
      RETURNING VALUE(rt_unit) TYPE tt_unit.

    "! The routine a line belongs to.
    METHODS unit_at
      IMPORTING i_include     TYPE program
                i_line        TYPE i
      RETURNING VALUE(rs_unit) TYPE ts_unit.

    "! Calls made by one routine, already resolved to their callee.
    METHODS calls_of
      IMPORTING is_unit        TYPE ts_unit
      RETURNING VALUE(rt_call) TYPE tt_call.

    TYPES: BEGIN OF ts_parameter,
             name TYPE string,
             kind TYPE c LENGTH 1,
           END OF ts_parameter,
           tt_parameter TYPE STANDARD TABLE OF ts_parameter WITH EMPTY KEY.

    "Method includes contain bodies, not the global class signature.
    METHODS parameters_of
      IMPORTING is_unit TYPE ts_unit
      RETURNING VALUE(rt_parameter) TYPE tt_parameter.

    "! Variable names the static parser saw being assigned anywhere in the
    "! reachable program - the choice offered by the variable list.
    METHODS variables
      IMPORTING i_depth        TYPE i DEFAULT 4
      RETURNING VALUE(rt_name) TYPE string_table.

    " Include that holds the body of one method. A class pool's main program
    " only carries INCLUDE statements - every method lives in its own CM
    " include - so the body is asked for by name. Alias and interface names
    " are resolved by the service, and an inherited method answers with the
    " include of the class that implements it.
    CLASS-METHODS method_include
      IMPORTING i_class           TYPE string
                i_method          TYPE string
      RETURNING VALUE(rv_include) TYPE program.

    "! Z classes that implement an interface, in name order. Empty when
    "! I_INTF is not an interface or nothing custom implements it.
    METHODS implementors
      IMPORTING i_intf          TYPE string
      RETURNING VALUE(rt_class) TYPE string_table.

    "! Picks the class an interface call runs into, for the trees that
    "! follow it. Only needed when several Z classes implement the
    "! interface - with exactly one, that one is taken on its own.
    METHODS set_impl
      IMPORTING i_intf  TYPE string
                i_class TYPE string.

    "! The class chosen with SET_IMPL, or the single Z implementation.
    "! Empty when no implementation can be picked.
    METHODS impl_of
      IMPORTING i_intf          TYPE string
      RETURNING VALUE(rv_class) TYPE string.

  PRIVATE SECTION.

    " The statements that change the course of the run without changing a
    " value. Nothing is assigned, so the calculation filter of the logic
    " view would drop them - and they are exactly what that view is about.
    CONSTANTS c_flow TYPE string VALUE ' RETURN EXIT CONTINUE CHECK STOP LEAVE REJECT RAISE '.

    TYPES: BEGIN OF ts_impl,
             intf   TYPE string,
             class  TYPE string,
             chosen TYPE abap_bool,
           END OF ts_impl.

    TYPES: BEGIN OF ts_cache,
             include TYPE program,
             units   TYPE tt_unit,
             calls   TYPE tt_call,
             filled  TYPE abap_bool,
           END OF ts_cache.

    CONSTANTS: c_quote TYPE c LENGTH 1 VALUE '''',
               c_btick TYPE c LENGTH 1 VALUE '`'.

    DATA: mo_debugger TYPE REF TO zcl_smd_debugger_base,
          mt_impl     TYPE STANDARD TABLE OF ts_impl WITH EMPTY KEY,
          mt_cache    TYPE STANDARD TABLE OF ts_cache WITH EMPTY KEY,
          mt_nodes    TYPE tt_node,
          mv_id       TYPE i,
          mv_mode     TYPE string,
          mv_source   TYPE string,
          "the deepest call nesting the recording holds, counted as the
          "history tree is built
          mv_reached  TYPE i,
          "how deep the call graph of the program goes, found by walking
          "it whole. It does not depend on the depth the tree is drawn
          "with, so it is walked once and kept until the calls change
          mv_full     TYPE i.

    "! The deepest chain of calls under one routine, the whole call graph
    "! walked. IT_PATH holds the routines already entered, so recursion
    "! ends where it closes instead of running forever.
    METHODS probe_depth
      IMPORTING is_unit         TYPE ts_unit
                it_path         TYPE string_table
      RETURNING VALUE(rv_depth) TYPE i.

    METHODS add_node
      IMPORTING i_parent     TYPE i
                i_level      TYPE i
                i_kind       TYPE char1
                i_text       TYPE string
                i_include    TYPE program OPTIONAL
                i_line       TYPE i OPTIONAL
                i_utype      TYPE string OPTIONAL
                i_uname      TYPE string OPTIONAL
                i_owner      TYPE string OPTIONAL
                i_step       TYPE i OPTIONAL
      RETURNING VALUE(rv_id) TYPE i.

    "! Builds the tree out of the recording instead of the source.
    METHODS build_history.

    "! Label and owner of one recorded frame.
    METHODS frame_label
      IMPORTING is_step  TYPE zcl_smd_appl=>t_step_counter
      EXPORTING ev_label TYPE string
                ev_owner TYPE string
                ev_key   TYPE string.

    "! Walks one routine: its control structure (LOGIC / STATEMENTS) and the
    "! routines it calls, down to I_LEFT further call levels.
    METHODS expand
      IMPORTING is_unit  TYPE ts_unit
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    "! Emits the callee of one call under I_PARENT and recurses into it.
    METHODS expand_call
      IMPORTING is_call  TYPE ts_call
                i_parent TYPE i
                i_level  TYPE i
                i_left   TYPE i
                it_path  TYPE string_table.

    " Calls made by one statement, read off the scanner tokens rather than
    " taken from the parser's TO_EVNAME: that one reports the type of a
    " constructor expression (COND char12( ... )) as a method, and loses the
    " method of a chain (NEW zcl_x( )->run( ... )).
    METHODS scan_calls
      IMPORTING is_src        TYPE zcl_smd_window=>ts_progs
                is_kw         TYPE zcl_smd_window=>ts_kword
                is_unit       TYPE ts_unit
      RETURNING VALUE(rt_hit) TYPE tt_call.

    " Class behind a reference: ME, a declared TYPE REF TO, or empty.
    METHODS class_of_ref
      IMPORTING is_src          TYPE zcl_smd_window=>ts_progs
                is_unit         TYPE ts_unit
                i_ref           TYPE string
      RETURNING VALUE(rv_class) TYPE string.

    " Class a reference was filled with inside the routine: an inline
    " DATA(lo_x) = NEW zcl_y( ), a CREATE OBJECT ... TYPE, or the class
    " returned by the method on the right-hand side. There is no declaration
    " to read for those, so the assignment is the only source.
    METHODS assigned_class
      IMPORTING is_src          TYPE zcl_smd_window=>ts_progs
                is_unit         TYPE ts_unit
                i_ref           TYPE string
      RETURNING VALUE(rv_class) TYPE string.

    " Class of the RETURNING parameter of one method, read from the type
    " description. Empty when the method returns no reference.
    METHODS returning_class
      IMPORTING i_class         TYPE string
                i_method        TYPE string
                i_parameter     TYPE string OPTIONAL
      RETURNING VALUE(rv_class) TYPE string.

    "! Include that holds the body of a function module.
    METHODS function_include
      IMPORTING i_function        TYPE string
      RETURNING VALUE(rv_include) TYPE program.

    METHODS line_text
      IMPORTING is_src         TYPE zcl_smd_window=>ts_progs
                i_line         TYPE i
      RETURNING VALUE(rv_text) TYPE string.

    "! True when a block holds a statement of its own between its opening
    "! and its closing line. The lines a multi-line statement runs over
    "! carry no word, so they do not make a block non-empty.
    METHODS has_body
      IMPORTING it_outline   TYPE zcl_smd_code_scheme=>tt_line
                i_from       TYPE i
                i_to         TYPE i
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    METHODS unit_key
      IMPORTING is_unit       TYPE ts_unit
      RETURNING VALUE(rv_key) TYPE string.

ENDCLASS.



CLASS zcl_smd_flow_model IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = io_debugger.
    CHECK mo_debugger IS BOUND AND mo_debugger->mo_window IS BOUND.
    mv_root = mo_debugger->mo_window->m_prg-program.
    IF mv_root CP '*=CP'
      AND mo_debugger->ms_stack-program = mv_root
      AND mo_debugger->ms_stack-eventtype = 'METHOD'
      AND mo_debugger->ms_stack-include IS NOT INITIAL.
      mv_root = mo_debugger->ms_stack-include.
    ENDIF.
    IF mv_root IS INITIAL.
      mv_root = mo_debugger->mo_window->m_prg-include.
    ENDIF.

  ENDMETHOD.


  METHOD method_include.

    DATA ls_mtdkey TYPE seocpdkey.

    ls_mtdkey-clsname = to_upper( i_class ).
    ls_mtdkey-cpdname = to_upper( i_method ).

    CALL METHOD cl_oo_classname_service=>get_method_include
      EXPORTING
        mtdkey               = ls_mtdkey
      RECEIVING
        result               = rv_include
      EXCEPTIONS
        class_not_existing   = 1
        method_not_existing  = 2
        OTHERS               = 3.
    IF sy-subrc <> 0.
      CLEAR rv_include.
    ENDIF.

  ENDMETHOD.


  METHOD source.

    READ TABLE mo_debugger->mo_window->mt_source
      WITH KEY include = i_include INTO rs_src.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.

    TRY.
        zcl_smd_source_parser=>parse_tokens( i_program = i_include
                                             io_debugger = mo_debugger ).
      CATCH cx_root.
        "an include that cannot be read stays unknown - its node is a leaf
        CLEAR rs_src.
        RETURN.
    ENDTRY.

    READ TABLE mo_debugger->mo_window->mt_source
      WITH KEY include = i_include INTO rs_src.
    IF sy-subrc <> 0.
      CLEAR rs_src.
    ENDIF.

  ENDMETHOD.


  METHOD line_text.

    FIELD-SYMBOLS <lv_line> TYPE any.

    CHECK is_src-source IS BOUND.
    READ TABLE is_src-source->lines ASSIGNING <lv_line> INDEX i_line.
    CHECK sy-subrc = 0.
    rv_text = <lv_line>.
    CONDENSE rv_text.

  ENDMETHOD.


  METHOD has_body.

    LOOP AT it_outline TRANSPORTING NO FIELDS
      WHERE line > i_from AND line < i_to AND word IS NOT INITIAL.
      rv_yes = abap_true.
      EXIT.
    ENDLOOP.

  ENDMETHOD.


  METHOD unit_key.

    rv_key = |{ is_unit-include }|
          && |/{ is_unit-utype }|
          && |/{ is_unit-uname }|.

  ENDMETHOD.


  METHOD units.

    FIELD-SYMBOLS <ls_cache> TYPE ts_cache.

    READ TABLE mt_cache ASSIGNING <ls_cache> WITH KEY include = i_include.
    IF sy-subrc = 0 AND <ls_cache>-filled = abap_true.
      rt_unit = <ls_cache>-units.
      RETURN.
    ENDIF.

    DATA(ls_src) = source( i_include ).
    IF ls_src-source IS NOT BOUND.
      RETURN.
    ENDIF.

    DATA(lt_outline) = zcl_smd_code_scheme=>outline( it_source = ls_src-source->lines
                                                     it_kw     = ls_src-t_keytokens
                                                     io_scan   = ls_src-scan ).

    DATA(lv_class) = ``.
    LOOP AT lt_outline INTO DATA(ls_line).
      IF ls_line-word = 'CLASS'.
        "CLASS zcl_x IMPLEMENTATION / DEFINITION - remember the owner
        DATA lt_words TYPE string_table.
        SPLIT condense( ls_line-text ) AT space INTO TABLE lt_words.
        IF lines( lt_words ) >= 2.
          lv_class = to_upper( lt_words[ 2 ] ).
        ENDIF.
      ENDIF.
      CHECK ls_line-kind = 'O'.
      CHECK ls_line-word = 'METHOD' OR ls_line-word = 'FORM'
         OR ls_line-word = 'FUNCTION' OR ls_line-word = 'MODULE'.
      CLEAR lt_words.
      SPLIT condense( ls_line-text ) AT space INTO TABLE lt_words.
      CHECK lines( lt_words ) >= 2.
      DATA(ls_unit) = VALUE ts_unit( include = i_include
                                     utype   = ls_line-word
                                     uname   = to_upper( lt_words[ 2 ] ) ).
      REPLACE ALL OCCURRENCES OF '.' IN ls_unit-uname WITH ''.
      ls_unit-line = ls_line-line.
      ls_unit-last = ls_line-all.
      IF ls_line-word = 'METHOD'.
        ls_unit-owner = lv_class.
        "a method written as "METHOD if_x~do." keeps its interface prefix
        IF ls_unit-owner IS INITIAL.
          ls_unit-owner = i_include.
        ENDIF.
      ELSE.
        ls_unit-owner = i_include.
      ENDIF.
      APPEND ls_unit TO rt_unit.
    ENDLOOP.

    "the report body: everything that is not inside one of those routines
    DATA(ls_body) = VALUE ts_unit( include = i_include
                                   utype   = 'PROGRAM'
                                   uname   = CONV string( i_include )
                                   owner   = CONV string( i_include )
                                   line    = 1
                                   last    = lines( ls_src-source->lines ) ).
    INSERT ls_body INTO rt_unit INDEX 1.

    READ TABLE mt_cache ASSIGNING <ls_cache> WITH KEY include = i_include.
    IF sy-subrc <> 0.
      APPEND INITIAL LINE TO mt_cache ASSIGNING <ls_cache>.
      <ls_cache>-include = i_include.
    ENDIF.
    <ls_cache>-units = rt_unit.
    <ls_cache>-filled = abap_true.

  ENDMETHOD.


  METHOD unit_at.

    DATA(lt_unit) = units( i_include ).
    LOOP AT lt_unit INTO DATA(ls_unit) WHERE utype <> 'PROGRAM'.
      IF ls_unit-line <= i_line AND ls_unit-last >= i_line.
        rs_unit = ls_unit.
        RETURN.
      ENDIF.
    ENDLOOP.
    READ TABLE lt_unit INTO rs_unit WITH KEY utype = 'PROGRAM'.
    IF sy-subrc <> 0.
      CLEAR rs_unit.
    ENDIF.

  ENDMETHOD.


  METHOD class_of_ref.

    DATA lt_part TYPE string_table.

    DATA(lv_ref) = to_upper( condense( i_ref ) ).
    CHECK lv_ref IS NOT INITIAL.

    IF lv_ref = 'ME'.
      rv_class = is_unit-owner.
      RETURN.
    ENDIF.

    LOOP AT is_src-tt_tabs INTO DATA(ls_tab) WHERE name = lv_ref.
      DATA(lv_type) = to_upper( ls_tab-type ).
      CHECK lv_type CS 'REF TO'.
      SPLIT lv_type AT 'REF TO' INTO TABLE lt_part.
      CHECK lines( lt_part ) >= 2.
      rv_class = condense( lt_part[ 2 ] ).
      RETURN.
    ENDLOOP.

    rv_class = assigned_class( is_src  = is_src
                               is_unit = is_unit
                               i_ref   = lv_ref ).
    IF rv_class IS INITIAL AND is_unit-utype = 'METHOD'.
      rv_class = returning_class( i_class     = is_unit-owner
                                  i_method    = is_unit-uname
                                  i_parameter = lv_ref ).
    ENDIF.

  ENDMETHOD.


  METHOD assigned_class.

    DATA: lt_tok  TYPE string_table,
          lt_part TYPE string_table,
          lv_one  TYPE string,
          lv_from TYPE i,
          lv_to   TYPE i.

    LOOP AT is_src-t_keytokens INTO DATA(ls_kw)
      WHERE line >= is_unit-line AND line <= is_unit-last.

      CLEAR lt_tok.
      LOOP AT is_src-scan->tokens INTO DATA(ls_token)
        FROM ls_kw-from TO ls_kw-to.
        DATA(lv_tok) = to_upper( ls_token-str ).
        REPLACE ALL OCCURRENCES OF '(' IN lv_tok WITH ''.
        REPLACE ALL OCCURRENCES OF ')' IN lv_tok WITH ''.
        APPEND lv_tok TO lt_tok.
      ENDLOOP.
      IF lines( lt_tok ) < 3.
        CONTINUE.
      ENDIF.

      "----------------------------------- CREATE OBJECT lo_x TYPE zcl_y
      IF lt_tok[ 1 ] = 'CREATE' AND lt_tok[ 2 ] = 'OBJECT' AND lt_tok[ 3 ] = i_ref.
        LOOP AT lt_tok INTO lv_one FROM 4.
          IF lv_one = 'TYPE' AND sy-tabix < lines( lt_tok ).
            rv_class = lt_tok[ sy-tabix + 1 ].
            EXIT.
          ENDIF.
        ENDLOOP.
        IF rv_class IS NOT INITIAL.
          RETURN.
        ENDIF.
        CONTINUE.
      ENDIF.

      "--------------------------- lo_x = ... / DATA(lo_x) = ... The left
      "side is one token or three, depending on how the scanner split the
      "inline declaration, so it is compared as one joined word.
      DATA(lv_eq) = 0.
      LOOP AT lt_tok INTO lv_one.
        IF lv_one = '='.
          lv_eq = sy-tabix.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_eq < 2 OR lv_eq > 3.
        CONTINUE.
      ENDIF.
      lv_to = lv_eq - 1.
      lv_from = lv_eq + 1.
      DATA(lv_lhs) = ``.
      LOOP AT lt_tok INTO lv_one TO lv_to.
        lv_lhs = lv_lhs && lv_one.
      ENDLOOP.
      IF lv_lhs <> i_ref
        AND lv_lhs <> |DATA{ i_ref }|
        AND lv_lhs <> |FINAL{ i_ref }|.
        CONTINUE.
      ENDIF.

      "NEW zcl_y( )
      LOOP AT lt_tok INTO lv_one FROM lv_from.
        IF lv_one = 'NEW' AND sy-tabix < lines( lt_tok ).
          rv_class = lt_tok[ sy-tabix + 1 ].
          EXIT.
        ENDIF.
      ENDLOOP.
      IF rv_class IS NOT INITIAL.
        RETURN.
      ENDIF.

      "The reference carries what the right-hand side returns. Only a call
      "that names its class on the spot is followed - zcl_x=>m( ) or a
      "method of the routine's own class. Going after lo_y->m( ) would mean
      "resolving one reference through another, which can run in a circle.
      LOOP AT lt_tok INTO lv_one FROM lv_from.
        IF lv_one CS '->'.
          RETURN.
        ENDIF.
        IF lv_one CS '=>'.
          SPLIT lv_one AT '=>' INTO TABLE lt_part.
          IF lines( lt_part ) >= 2.
            rv_class = returning_class( i_class  = lt_part[ 1 ]
                                        i_method = lt_part[ 2 ] ).
          ENDIF.
          RETURN.
        ENDIF.
        IF lv_one CO 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
          AND lv_one IS NOT INITIAL
          AND is_unit-owner IS NOT INITIAL.
          rv_class = returning_class( i_class  = is_unit-owner
                                      i_method = lv_one ).
          RETURN.
        ENDIF.
      ENDLOOP.
      RETURN.

    ENDLOOP.

  ENDMETHOD.


  METHOD returning_class.

    DATA: lo_type TYPE REF TO cl_abap_typedescr,
          lo_obj  TYPE REF TO cl_abap_objectdescr,
          lo_par  TYPE REF TO cl_abap_typedescr,
          lo_ref  TYPE REF TO cl_abap_refdescr.

    DATA(lv_class) = to_upper( condense( i_class ) ).
    DATA(lv_method) = to_upper( condense( i_method ) ).
    CHECK lv_class IS NOT INITIAL AND lv_method IS NOT INITIAL.

    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = lv_class
      RECEIVING  p_descr_ref    = lo_type
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    TRY.
        lo_obj ?= lo_type.
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.

    READ TABLE lo_obj->methods INTO DATA(ls_mtd) WITH KEY name = lv_method.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    LOOP AT ls_mtd-parameters INTO DATA(ls_par).
      IF i_parameter IS INITIAL.
        CHECK ls_par-parm_kind = cl_abap_objectdescr=>returning.
      ELSE.
        CHECK ls_par-name = i_parameter.
      ENDIF.
      lo_obj->get_method_parameter_type(
        EXPORTING  p_method_name    = lv_method
                   p_parameter_name = ls_par-name
        RECEIVING  p_descr_ref      = lo_par
        EXCEPTIONS OTHERS           = 1 ).
      IF sy-subrc <> 0.
        EXIT.
      ENDIF.
      IF lo_par->kind = cl_abap_typedescr=>kind_ref.
        TRY.
            lo_ref ?= lo_par.
            rv_class = lo_ref->get_referenced_type( )->get_relative_name( ).
          CATCH cx_sy_move_cast_error.
            CLEAR rv_class.
        ENDTRY.
      ENDIF.
      EXIT.
    ENDLOOP.

  ENDMETHOD.


  METHOD scan_calls.

    DATA: lt_part TYPE string_table,
          ls_hit  TYPE ts_call.

    CHECK is_src-scan IS BOUND.

    DATA(lv_prev) = ``.
    "the class the chain is currently standing on: NEW zcl_x( )->run( )
    "names the class on one token and the method on the next
    DATA(lv_chain) = ``.
    DATA(lv_pos) = 0.

    LOOP AT is_src-scan->tokens INTO DATA(ls_token)
      FROM is_kw-from TO is_kw-to.

      lv_pos = lv_pos + 1.
      DATA(lv_raw) = to_upper( ls_token-str ).
      DATA(lv_bare) = lv_raw.
      REPLACE ALL OCCURRENCES OF '(' IN lv_bare WITH ''.
      REPLACE ALL OCCURRENCES OF ')' IN lv_bare WITH ''.

      CLEAR ls_hit.
      ls_hit-line = is_kw-line.

      "--------------------------------------------------- PERFORM subroutine
      IF is_kw-name = 'PERFORM' AND lv_pos = 2.
        ls_hit-utype = 'FORM'.
        ls_hit-uname = lv_bare.
        APPEND ls_hit TO rt_hit.
        lv_prev = lv_raw.
        CONTINUE.
      ENDIF.

      "------------------------------------------------ CALL FUNCTION 'NAME'
      IF is_kw-name = 'CALL' AND lv_prev = 'FUNCTION'.
        ls_hit-utype = 'FUNCTION'.
        ls_hit-uname = lv_bare.
        REPLACE ALL OCCURRENCES OF c_quote IN ls_hit-uname WITH ''.
        REPLACE ALL OCCURRENCES OF c_btick IN ls_hit-uname WITH ''.
        APPEND ls_hit TO rt_hit.
        lv_prev = lv_raw.
        CONTINUE.
      ENDIF.

      "--------------------------------------------- NEW zcl_x( ) / TYPE zcl_x
      IF lv_prev = 'NEW' OR lv_prev = 'TYPE'.
        IF lv_bare IS NOT INITIAL
          AND lv_bare CO 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_/'.
          lv_chain = lv_bare.
          "NEW zcl_x( ) and CREATE OBJECT reach the constructor - reported
          "only when the class really has one, see CALLS_OF
          IF is_kw-name = 'CREATE' OR lv_prev = 'NEW'.
            ls_hit-utype = 'METHOD'.
            ls_hit-uname = 'CONSTRUCTOR'.
            ls_hit-owner = lv_chain.
            APPEND ls_hit TO rt_hit.
          ENDIF.
        ENDIF.
        lv_prev = lv_raw.
        CONTINUE.
      ENDIF.

      "----------------------------------------------- class=>m( ) / ref->m( )
      DATA(lv_sep) = ``.
      IF lv_raw CS '=>'.
        lv_sep = '=>'.
      ELSEIF lv_raw CS '->'.
        lv_sep = '->'.
      ENDIF.

      IF lv_sep IS NOT INITIAL.
        SPLIT lv_raw AT lv_sep INTO TABLE lt_part.
        IF lines( lt_part ) >= 2.
          DATA(lv_left) = lt_part[ 1 ].
          DATA(lv_right) = lt_part[ 2 ].
          REPLACE ALL OCCURRENCES OF '(' IN lv_left WITH ''.
          REPLACE ALL OCCURRENCES OF ')' IN lv_left WITH ''.
          "a name followed by '(' is a call; lo_x->attribute and
          "zcl_x=>c_const are not
          DATA(lv_is_call) = COND abap_bool( WHEN lv_right CS '(' THEN abap_true ELSE abap_false ).
          REPLACE ALL OCCURRENCES OF '(' IN lv_right WITH ''.
          REPLACE ALL OCCURRENCES OF ')' IN lv_right WITH ''.

          "CALL METHOD lo_x->run - no parenthesis, still a call
          IF is_kw-name = 'CALL' AND lv_prev = 'METHOD'.
            lv_is_call = abap_true.
          ENDIF.

          IF lv_is_call = abap_true AND lv_right IS NOT INITIAL.
            DATA(lv_class) = ``.
            IF lv_sep = '=>'.
              lv_class = lv_left.
            ELSEIF lv_left IS NOT INITIAL
              AND lv_left CO 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_/<>'.
              lv_class = class_of_ref( is_src  = is_src
                                       is_unit = is_unit
                                       i_ref   = lv_left ).
            ENDIF.
            IF lv_class IS INITIAL AND lv_left IS INITIAL.
              "a chained call: the class was named earlier in the statement
              lv_class = lv_chain.
            ENDIF.
            ls_hit-utype = 'METHOD'.
            ls_hit-uname = lv_right.
            ls_hit-owner = lv_class.
            APPEND ls_hit TO rt_hit.
            IF lv_class IS NOT INITIAL.
              lv_chain = lv_class.
            ENDIF.
          ENDIF.
        ENDIF.
      ENDIF.

      lv_prev = lv_raw.
    ENDLOOP.

  ENDMETHOD.


  METHOD function_include.

    DATA: lv_pname    TYPE tfdir-pname,
          lv_number   TYPE tfdir-include,
          lv_function TYPE tfdir-funcname.

    lv_function = to_upper( i_function ).
    SELECT SINGLE pname include FROM tfdir
      INTO (lv_pname, lv_number)
      WHERE funcname = lv_function.
    CHECK sy-subrc = 0 AND lv_pname IS NOT INITIAL.

    "SAPLZFG -> LZFGU01
    DATA(lv_area) = CONV string( lv_pname+4 ).
    CONCATENATE 'L' lv_area 'U' lv_number INTO rv_include.
    CONDENSE rv_include NO-GAPS.

  ENDMETHOD.


  METHOD parameters_of.

    IF is_unit-utype = 'METHOD' AND is_unit-owner IS NOT INITIAL.
      DATA lo_type TYPE REF TO cl_abap_typedescr.
      cl_abap_typedescr=>describe_by_name(
        EXPORTING p_name = is_unit-owner
        RECEIVING p_descr_ref = lo_type
        EXCEPTIONS type_not_found = 1 OTHERS = 2 ).
      IF sy-subrc = 0.
        TRY.
            DATA(lo_object) = CAST cl_abap_objectdescr( lo_type ).
            READ TABLE lo_object->methods INTO DATA(ls_method)
              WITH KEY name = is_unit-uname.
            IF sy-subrc = 0.
              LOOP AT ls_method-parameters INTO DATA(ls_parameter).
                APPEND VALUE #( name = ls_parameter-name
                                kind = ls_parameter-parm_kind ) TO rt_parameter.
              ENDLOOP.
              RETURN.
            ENDIF.
          CATCH cx_sy_move_cast_error.
        ENDTRY.
      ENDIF.
    ENDIF.

    "Local routines retain their declared parameter direction as well.
    DATA(ls_source) = source( is_unit-include ).
    LOOP AT ls_source-t_params INTO DATA(ls_param)
      WHERE name = is_unit-uname AND param IS NOT INITIAL.
      DATA(lv_parameter) = ls_param-param.
      REPLACE FIRST OCCURRENCE OF REGEX `^(VALUE|REFERENCE)\(([^)]+)\)$`
        IN lv_parameter WITH `$2`.
      APPEND VALUE #( name = lv_parameter
                      kind = COND #( WHEN ls_param-direction IS NOT INITIAL
                                      THEN ls_param-direction ELSE ls_param-type ) ) TO rt_parameter.
    ENDLOOP.

  ENDMETHOD.


  METHOD calls_of.

    FIELD-SYMBOLS <ls_cache> TYPE ts_cache.

    READ TABLE mt_cache ASSIGNING <ls_cache> WITH KEY include = is_unit-include.
    IF sy-subrc = 0.
      LOOP AT <ls_cache>-calls INTO DATA(ls_cached)
        WHERE line >= is_unit-line AND line <= is_unit-last.
        APPEND ls_cached TO rt_call.
      ENDLOOP.
      IF rt_call IS NOT INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    DATA(ls_src) = source( is_unit-include ).
    CHECK ls_src-source IS BOUND.

    LOOP AT ls_src-t_keytokens INTO DATA(ls_kw)
      WHERE line >= is_unit-line AND line <= is_unit-last.

      DATA(lt_hit) = scan_calls( is_src  = ls_src
                                 is_kw   = ls_kw
                                 is_unit = is_unit ).
      CHECK lt_hit IS NOT INITIAL.

      LOOP AT lt_hit INTO DATA(ls_call).

        ls_call-text = line_text( is_src = ls_src i_line = ls_call-line ).
        ls_call-include = is_unit-include.
        CLEAR ls_call-target.

        CASE ls_call-utype.

          WHEN 'FORM'.
            ls_call-owner = is_unit-include.
            DATA(lt_unit) = units( is_unit-include ).
            READ TABLE lt_unit INTO DATA(ls_target)
              WITH KEY utype = 'FORM' uname = ls_call-uname.
            IF sy-subrc = 0.
              ls_call-target = ls_target.
            ENDIF.

          WHEN 'METHOD'.
            DATA(lv_class) = ls_call-owner.
            IF lv_class IS INITIAL AND ls_call-uname CS '~'.
              SPLIT ls_call-uname AT '~' INTO lv_class DATA(lv_interface_method).
              ls_call-owner = lv_class.
              ls_call-uname = lv_interface_method.
            ENDIF.
            IF lv_class IS NOT INITIAL
              AND mo_debugger->is_z_or_custom_code( lv_class ) = abap_true.
              DATA(lv_mname) = ls_call-uname.
              "an interface has no body - follow the call into the class
              "that implements it, and ask for the method under its
              "interface name
              IF implementors( lv_class ) IS NOT INITIAL.
                ls_call-intf = lv_class.
              ENDIF.
              DATA(lv_impl) = impl_of( lv_class ).
              IF lv_impl IS NOT INITIAL.
                IF lv_mname NS '~'.
                  lv_mname = |{ lv_class }~{ lv_mname }|.
                ENDIF.
                lv_class = lv_impl.
              ENDIF.
              DATA(lv_minc) = method_include( i_class  = lv_class
                                              i_method = lv_mname ).
              IF lv_minc IS INITIAL AND lv_impl IS NOT INITIAL.
                "an alias, or the interface method named plainly
                lv_minc = method_include( i_class  = lv_class
                                          i_method = ls_call-uname ).
              ENDIF.
              IF lv_minc IS NOT INITIAL.
                lt_unit = units( lv_minc ).
                "one method per include - the first routine in it is the one
                READ TABLE lt_unit INTO ls_target WITH KEY utype = 'METHOD'.
                IF sy-subrc <> 0.
                  READ TABLE lt_unit INTO ls_target WITH KEY utype = 'PROGRAM'.
                ENDIF.
                IF sy-subrc = 0.
                  "the include carries no CLASS statement, so the owner has
                  "to come from the call site
                  ls_target-owner = lv_class.
                  ls_call-target = ls_target.
                  IF lv_impl IS NOT INITIAL.
                    "the tree names the class that runs, not the interface
                    ls_call-owner = lv_class.
                  ENDIF.
                ENDIF.
              ENDIF.
              "a class without an own constructor is not a call at all -
              "reporting it would put a node there that does not exist
              IF ls_call-uname = 'CONSTRUCTOR' AND ls_call-target-include IS INITIAL.
                CONTINUE.
              ENDIF.
            ENDIF.

          WHEN 'FUNCTION'.
            ls_call-owner = ls_call-uname.
            IF mo_debugger->is_z_or_custom_code( ls_call-uname ) = abap_true.
              DATA(lv_finc) = function_include( ls_call-uname ).
              IF lv_finc IS NOT INITIAL.
                lt_unit = units( lv_finc ).
                READ TABLE lt_unit INTO ls_target
                  WITH KEY utype = 'FUNCTION' uname = ls_call-uname.
                IF sy-subrc = 0.
                  ls_call-target = ls_target.
                ELSE.
                  READ TABLE lt_unit INTO ls_target WITH KEY utype = 'PROGRAM'.
                  IF sy-subrc = 0.
                    ls_call-target = ls_target.
                  ENDIF.
                ENDIF.
              ENDIF.
            ENDIF.

        ENDCASE.

        "the same routine reached twice from one statement is one node
        READ TABLE rt_call TRANSPORTING NO FIELDS
          WITH KEY line = ls_call-line utype = ls_call-utype
                   uname = ls_call-uname owner = ls_call-owner.
        IF sy-subrc = 0.
          CONTINUE.
        ENDIF.
        APPEND ls_call TO rt_call.

      ENDLOOP.
    ENDLOOP.

    READ TABLE mt_cache ASSIGNING <ls_cache> WITH KEY include = is_unit-include.
    IF sy-subrc <> 0.
      APPEND INITIAL LINE TO mt_cache ASSIGNING <ls_cache>.
      <ls_cache>-include = is_unit-include.
    ENDIF.
    LOOP AT rt_call INTO ls_call.
      READ TABLE <ls_cache>-calls TRANSPORTING NO FIELDS
        WITH KEY line = ls_call-line uname = ls_call-uname.
      IF sy-subrc <> 0.
        APPEND ls_call TO <ls_cache>-calls.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD implementors.

    DATA lt_impl TYPE STANDARD TABLE OF seoclsname WITH EMPTY KEY.
    DATA lv_intf TYPE seoclsname.

    READ TABLE mt_impl TRANSPORTING NO FIELDS WITH KEY intf = i_intf.
    IF sy-subrc = 0.
      "already asked - an interface with no Z implementation is held as
      "one row with an empty class, so the select runs once per name
      LOOP AT mt_impl INTO DATA(ls_known)
        WHERE intf = i_intf AND class IS NOT INITIAL.
        APPEND ls_known-class TO rt_class.
      ENDLOOP.
      RETURN.
    ENDIF.

    lv_intf = to_upper( i_intf ).
    SELECT clsname FROM seometarel
      INTO TABLE @lt_impl
      WHERE refclsname = @lv_intf
        AND version    = 1
        AND reltype    = 1
      ORDER BY clsname.

    LOOP AT lt_impl INTO DATA(lv_class).
      IF mo_debugger->is_z_or_custom_code( lv_class ) = abap_true.
        APPEND CONV string( lv_class ) TO rt_class.
      ENDIF.
    ENDLOOP.

    IF rt_class IS INITIAL.
      APPEND VALUE ts_impl( intf = i_intf ) TO mt_impl.
      RETURN.
    ENDIF.
    LOOP AT rt_class INTO DATA(lv_name).
      APPEND VALUE ts_impl( intf = i_intf class = lv_name ) TO mt_impl.
    ENDLOOP.

  ENDMETHOD.


  METHOD set_impl.

    LOOP AT mt_impl ASSIGNING FIELD-SYMBOL(<ls_impl>) WHERE intf = i_intf.
      <ls_impl>-chosen = COND abap_bool( WHEN <ls_impl>-class = i_class THEN abap_true ELSE abap_false ).
    ENDLOOP.
    "the calls of every routine were resolved with the old choice, and
    "so was the depth walked over them
    CLEAR: mt_cache, mv_full.

  ENDMETHOD.


  METHOD impl_of.

    READ TABLE mt_impl INTO DATA(ls_impl)
      WITH KEY intf = i_intf chosen = abap_true.
    IF sy-subrc = 0.
      rv_class = ls_impl-class.
      RETURN.
    ENDIF.

    DATA(lt_class) = implementors( i_intf ).
    IF lines( lt_class ) = 1.
      rv_class = lt_class[ 1 ].
    ENDIF.

  ENDMETHOD.


  METHOD add_node.

    ADD 1 TO mv_id.
    APPEND VALUE ts_node( id      = mv_id
                          parent  = i_parent
                          level   = i_level
                          kind    = i_kind
                          text    = i_text
                          include = i_include
                          line    = i_line
                          utype   = i_utype
                          uname   = i_uname
                          owner   = i_owner
                          step    = i_step ) TO mt_nodes.
    rv_id = mv_id.

  ENDMETHOD.


  METHOD build.

    CLEAR: mt_nodes, mv_id, mv_reached.
    mv_mode = i_mode.
    mv_source = i_source.

    IF i_source = c_src_history.
      IF has_history( ) = abap_false.
        RETURN.
      ENDIF.
      build_history( ).
      IF i_mode = c_mode_classes.
        DELETE mt_nodes WHERE kind <> 'P' AND kind <> 'C'.
      ENDIF.
      rt_nodes = mt_nodes.
      RETURN.
    ENDIF.

    DATA(lt_unit) = units( mv_root ).
    IF lt_unit IS INITIAL.
      RETURN.
    ENDIF.

    DATA(ls_stack) = mo_debugger->ms_stack.
    DATA ls_body TYPE ts_unit.
    IF ls_stack-include = mv_root AND ls_stack-program CP '*=CP'
      AND ls_stack-eventtype = 'METHOD'.
      ls_body = unit_at( i_include = mv_root i_line = ls_stack-line ).
      IF ls_body-utype = 'METHOD'.
        SPLIT ls_stack-program AT '=' INTO ls_body-owner DATA(lv_pool_suffix).
      ENDIF.
    ENDIF.
    IF ls_body-include IS INITIAL.
      READ TABLE lt_unit INTO ls_body WITH KEY utype = 'PROGRAM'.
    ENDIF.
    IF ls_body-include IS INITIAL.
      RETURN.
    ENDIF.

    DATA(lv_root_text) = COND string(
      WHEN ls_body-utype = 'METHOD' THEN |{ ls_body-owner }=>{ ls_body-uname }|
      ELSE CONV string( mv_root ) ).
    DATA(lv_root_line) = COND i(
      WHEN ls_body-utype = 'METHOD' THEN ls_stack-line ELSE 1 ).
    DATA(lv_root) = add_node( i_parent  = 0
                              i_level   = 0
                              i_kind    = 'P'
                              i_text    = lv_root_text
                              i_include = mv_root
                              i_line    = lv_root_line
                              i_utype   = 'PROGRAM'
                              i_uname   = CONV string( mv_root )
                              i_owner   = CONV string( mv_root ) ).

    DATA lt_path TYPE string_table.
    APPEND unit_key( ls_body ) TO lt_path.

    IF mv_full = 0.
      mv_full = probe_depth( is_unit = ls_body it_path = lt_path ).
    ENDIF.

    expand( is_unit  = ls_body
            i_parent = lv_root
            i_level  = 1
            i_left   = i_depth
            it_path  = lt_path ).

    "in CLASSES mode only the program and the classes are kept; the routine
    "nodes under them were needed to find the classes, not to be shown
    IF i_mode = c_mode_classes.
      DELETE mt_nodes WHERE kind <> 'P' AND kind <> 'C'.
    ENDIF.

    rt_nodes = mt_nodes.

  ENDMETHOD.


  METHOD expand.

    DATA(lt_call) = calls_of( is_unit ).

    IF mv_mode = c_mode_classes OR mv_mode = c_mode_methods.
      LOOP AT lt_call INTO DATA(ls_call).
        expand_call( is_call  = ls_call
                     i_parent = i_parent
                     i_level  = i_level
                     i_left   = i_left
                     it_path  = it_path ).
      ENDLOOP.
      RETURN.
    ENDIF.

    "LOGIC / STATEMENTS: the control structure of this routine, with the
    "calls sitting inside the branch they are written in
    DATA(ls_src) = source( is_unit-include ).
    CHECK ls_src-source IS BOUND.

    DATA(lt_outline) = zcl_smd_code_scheme=>outline( it_source = ls_src-source->lines
                                                     it_kw     = ls_src-t_keytokens
                                                     io_scan   = ls_src-scan ).

    TYPES: BEGIN OF lty_open,
             depth TYPE i,
             node  TYPE i,
             "the opener's own line, to tell an empty block from a full one
             line  TYPE i,
           END OF lty_open.
    DATA lt_open TYPE STANDARD TABLE OF lty_open WITH EMPTY KEY.

    LOOP AT lt_outline INTO DATA(ls_line)
      WHERE line >= is_unit-line AND line <= is_unit-last.

      "the routine header itself is already the parent node
      IF ls_line-line = is_unit-line.
        CONTINUE.
      ENDIF.

      DATA(lv_word) = ls_line-word.
      IF lv_word IS INITIAL.
        CONTINUE.
      ENDIF.
      IF zcl_smd_code_scheme=>c_decls CS | { lv_word } |.
        CONTINUE.
      ENDIF.

      "the block a closer ends, while it is still on the stack
      DATA(lv_open_line) = 0.
      IF ls_line-kind = 'C'.
        READ TABLE lt_open INTO DATA(ls_closing) WITH KEY depth = ls_line-depth + 1.
        IF sy-subrc = 0.
          lv_open_line = ls_closing-line.
        ENDIF.
      ENDIF.

      "parent = innermost block still open above this line. An entry's
      "DEPTH is the depth of the block's content, so a line at that very
      "depth is inside it and leaves it standing - only a shallower line
      "closes it
      DELETE lt_open WHERE depth > ls_line-depth.
      DATA(lv_parent) = i_parent.
      DATA(lv_level) = i_level.
      READ TABLE lt_open INTO DATA(ls_open) INDEX lines( lt_open ).
      IF sy-subrc = 0.
        lv_parent = ls_open-node.
        lv_level = i_level + lines( lt_open ).
      ENDIF.

      IF ls_line-kind = 'C'.
        "ENDMETHOD / ENDFORM close the routine itself, and the routine is
        "already a node of its own
        IF ls_line-line >= is_unit-last.
          CONTINUE.
        ENDIF.
        "a block with nothing inside says nothing: an ENDSELECT sitting
        "right behind the SELECT it closes is noise. Continuation lines of
        "the opening statement carry no word of their own, so they do not
        "count as content
        IF lv_open_line > 0 AND has_body( it_outline = lt_outline
                                          i_from     = lv_open_line
                                          i_to       = ls_line-line ) = abap_false.
          CONTINUE.
        ENDIF.
        "the closer belongs where its opener stands: the block it ends was
        "just dropped from LT_OPEN, so the parent and the indent are the
        "opener's own
        add_node( i_parent  = lv_parent
                  i_level   = lv_level
                  i_kind    = 'B'
                  i_text    = line_text( is_src = ls_src i_line = ls_line-line )
                  i_include = is_unit-include
                  i_line    = ls_line-line
                  i_utype   = is_unit-utype
                  i_uname   = is_unit-uname
                  i_owner   = is_unit-owner ).
        CONTINUE.
      ENDIF.

      DATA(lv_is_call) = abap_false.
      READ TABLE lt_call INTO DATA(ls_at_line) WITH KEY line = ls_line-line.
      IF sy-subrc = 0.
        lv_is_call = abap_true.
      ENDIF.

      IF ls_line-kind = 'O' OR ls_line-kind = 'B'.
        DATA(lv_node) = add_node( i_parent  = lv_parent
                                  i_level   = lv_level
                                  i_kind    = 'B'
                                  i_text    = line_text( is_src = ls_src i_line = ls_line-line )
                                  i_include = is_unit-include
                                  i_line    = ls_line-line
                                  i_utype   = is_unit-utype
                                  i_uname   = is_unit-uname
                                  i_owner   = is_unit-owner ).
        APPEND VALUE lty_open( depth = ls_line-depth + 1
                               node  = lv_node
                               line  = ls_line-line ) TO lt_open.
        IF lv_is_call = abap_true.
          expand_call( is_call  = ls_at_line
                       i_parent = lv_node
                       i_level  = lv_level + 1
                       i_left   = i_left
                       it_path  = it_path ).
        ENDIF.
        CONTINUE.
      ENDIF.

      IF lv_is_call = abap_true.
        expand_call( is_call  = ls_at_line
                     i_parent = lv_parent
                     i_level  = lv_level
                     i_left   = i_left
                     it_path  = it_path ).
        CONTINUE.
      ENDIF.

      IF mv_mode <> c_mode_statements AND c_flow NS | { lv_word } |.
        "LOGIC keeps, beside the branches and the exits, the statements
        "that change a value - the calculation the run is about. The
        "source parser already lists what every line writes, in
        "T_CALCULATED, and that list is what the recording itself uses
        READ TABLE ls_src-t_calculated TRANSPORTING NO FIELDS
          WITH KEY line = ls_line-line.
        CHECK sy-subrc = 0.
      ENDIF.

      add_node( i_parent  = lv_parent
                i_level   = lv_level
                i_kind    = 'S'
                i_text    = line_text( is_src = ls_src i_line = ls_line-line )
                i_include = is_unit-include
                i_line    = ls_line-line
                i_utype   = is_unit-utype
                i_uname   = is_unit-uname
                i_owner   = is_unit-owner ).

    ENDLOOP.

  ENDMETHOD.


  METHOD expand_call.

    DATA(lv_entry) = is_call-target-line.
    IF is_call-utype = 'METHOD' AND is_call-target-include IS NOT INITIAL.
      CLEAR lv_entry.
      DATA(lo_stmt) = NEW zcl_smd_stmt( io_model = me ).
      DATA(lt_stmt) = lo_stmt->all( is_call-target-include ).
      DATA(lv_in_macro) = abap_false.
      LOOP AT lt_stmt INTO DATA(ls_stmt)
        WHERE line >= is_call-target-line AND line <= is_call-target-last.
        IF ls_stmt-kw = 'DEFINE'.
          lv_in_macro = abap_true.
        ELSEIF ls_stmt-kw = 'END-OF-DEFINITION'.
          lv_in_macro = abap_false.
          CONTINUE.
        ENDIF.
        CHECK lv_in_macro = abap_false.
        CASE ls_stmt-kw.
          WHEN 'METHOD' OR 'ENDMETHOD' OR 'DATA' OR 'TYPES' OR 'CONSTANTS'
            OR 'STATICS' OR 'FIELD-SYMBOLS' OR 'TABLES' OR 'RANGES'.
            CONTINUE.
        ENDCASE.
        "Inline declarations start with DATA( or FINAL( and execute.
        lv_entry = ls_stmt-line.
        EXIT.
      ENDLOOP.
    ENDIF.

    DATA(lv_label) = ``.
    CASE is_call-utype.
      WHEN 'METHOD'.
        IF is_call-owner IS NOT INITIAL.
          lv_label = |{ is_call-owner }=>{ is_call-uname }|.
        ELSE.
          lv_label = |{ is_call-uname }|.
        ENDIF.
      WHEN 'FORM'.
        lv_label = |FORM { is_call-uname }|.
      WHEN 'FUNCTION'.
        lv_label = |FUNCTION { is_call-uname }|.
      WHEN OTHERS.
        lv_label = is_call-uname.
    ENDCASE.

    DATA(lv_parent) = i_parent.
    DATA(lv_level) = i_level.

    IF mv_mode = c_mode_classes.
      "one node per class, and only when the class changes
      READ TABLE mt_nodes INTO DATA(ls_parent) WITH KEY id = i_parent.
      IF sy-subrc = 0 AND ls_parent-owner <> is_call-owner
        AND is_call-owner IS NOT INITIAL.
        "reuse the class node if this parent already has one
        READ TABLE mt_nodes INTO DATA(ls_known)
          WITH KEY parent = i_parent kind = 'C' owner = is_call-owner.
        IF sy-subrc = 0.
          lv_parent = ls_known-id.
        ELSE.
          lv_parent = add_node( i_parent  = i_parent
                                i_level   = i_level
                                i_kind    = 'C'
                                i_text    = is_call-owner
                                i_include = is_call-target-include
                                i_line    = lv_entry
                                i_utype   = is_call-utype
                                i_uname   = is_call-uname
                                i_owner   = is_call-owner ).
        ENDIF.
        lv_level = i_level + 1.
      ENDIF.
    ENDIF.

    DATA lv_target TYPE program.
    lv_target = is_call-target-include.

    DATA(lv_node) = add_node( i_parent  = lv_parent
                              i_level   = lv_level
                              i_kind    = 'U'
                              i_text    = lv_label
                              i_include = lv_target
                              i_line    = lv_entry
                              i_utype   = is_call-utype
                              i_uname   = is_call-uname
                              i_owner   = is_call-owner ).

    mt_nodes[ id = lv_node ]-intf = is_call-intf.
    mt_nodes[ id = lv_node ]-call_include = is_call-include.
    mt_nodes[ id = lv_node ]-call_line = is_call-line.

    "unresolved callee: a leaf, labelled with what the source says
    IF is_call-target-include IS INITIAL.
      RETURN.
    ENDIF.

    IF i_left <= 1.
      RETURN.
    ENDIF.

    DATA(lv_key) = unit_key( is_call-target ).
    READ TABLE it_path TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
    IF sy-subrc = 0.
      "recursion - stop here rather than loop
      RETURN.
    ENDIF.

    DATA(lt_path) = it_path.
    APPEND lv_key TO lt_path.

    expand( is_unit  = is_call-target
            i_parent = lv_node
            i_level  = lv_level + 1
            i_left   = i_left - 1
            it_path  = lt_path ).

  ENDMETHOD.



  METHOD has_history.
    rv_yes = COND abap_bool( WHEN mo_debugger->mt_steps IS NOT INITIAL THEN abap_true ELSE abap_false ).
  ENDMETHOD.


  METHOD max_depth.

    rv_depth = COND i( WHEN mv_source = c_src_history
                       THEN mv_reached ELSE mv_full ).
    IF rv_depth < 1.
      rv_depth = 1.
    ENDIF.

  ENDMETHOD.


  METHOD probe_depth.

    DATA(lt_call) = calls_of( is_unit ).

    LOOP AT lt_call INTO DATA(ls_call).

      "an unresolved callee is as far as this branch goes
      DATA(lv_here) = 1.

      IF ls_call-target-include IS NOT INITIAL.
        DATA(lv_key) = unit_key( ls_call-target ).
        READ TABLE it_path TRANSPORTING NO FIELDS WITH KEY table_line = lv_key.
        IF sy-subrc <> 0.
          "the path is what keeps recursion from running forever: a
          "routine already standing in the chain is not entered again
          DATA(lt_path) = it_path.
          APPEND lv_key TO lt_path.
          lv_here = 1 + probe_depth( is_unit = ls_call-target
                                     it_path = lt_path ).
        ENDIF.
      ENDIF.

      IF lv_here > rv_depth.
        rv_depth = lv_here.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD frame_label.

    DATA lt_part TYPE string_table.

    CLEAR: ev_label, ev_owner, ev_key.

    CASE is_step-eventtype.
      WHEN 'METHOD'.
        SPLIT is_step-program AT '=' INTO TABLE lt_part.
        IF lines( lt_part ) >= 1 AND lt_part[ 1 ] IS NOT INITIAL.
          ev_owner = lt_part[ 1 ].
        ELSE.
          ev_owner = is_step-program.
        ENDIF.
        ev_label = |{ ev_owner }=>{ is_step-eventname }|.
      WHEN 'FUNCTION'.
        ev_owner = is_step-program.
        ev_label = |FUNCTION { is_step-eventname }|.
      WHEN OTHERS.
        ev_owner = is_step-program.
        ev_label = |{ is_step-program }:{ is_step-eventname }|.
    ENDCASE.

    ev_key = |{ is_step-program }/{ is_step-eventtype }/{ is_step-eventname }|.

  ENDMETHOD.


  METHOD build_history.

    TYPES: BEGIN OF lty_frame,
             level  TYPE i,
             key    TYPE string,
             owner  TYPE string,
             node   TYPE i,
             "the line last written out for this frame. One statement the
             "run visits twice over with nothing in between - a SELECT that
             "comes back for the next row - belongs in the tree once
             shown  TYPE i,
             "the nesting the unit's own body sits at, so the indent counts
             "from the method and not from the program
             base   TYPE i,
             based  TYPE abap_bool,
             "closing lines of the blocks the run is inside, innermost last.
             "ENDIF, ENDLOOP and ENDSELECT mostly reach the history as no
             "step of their own, so they are written out from here when a
             "later line shows the run has left the block
             closes TYPE STANDARD TABLE OF i WITH EMPTY KEY,
           END OF lty_frame.

    DATA: lt_frame TYPE STANDARD TABLE OF lty_frame WITH EMPTY KEY,
          ls_frame TYPE lty_frame.

    DATA(lv_root) = add_node( i_parent  = 0
                              i_level   = 0
                              i_kind    = 'P'
                              i_text    = CONV string( mv_root )
                              i_include = mv_root
                              i_line    = 1
                              i_utype   = 'PROGRAM'
                              i_uname   = CONV string( mv_root )
                              i_owner   = CONV string( mv_root ) ).

    DATA(lv_last_line) = 0.
    DATA(lv_last_include) = ``.

    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step).

      "standard code is stepped straight out of - it would only add frames
      "that are gone again on the next step
      IF mo_debugger->is_z_or_custom_code( i_program = ls_step-program i_include = ls_step-include ) = abap_false.
        CONTINUE.
      ENDIF.

      frame_label( EXPORTING is_step  = ls_step
                   IMPORTING ev_label = DATA(lv_label)
                             ev_owner = DATA(lv_owner)
                             ev_key   = DATA(lv_key) ).

      DATA(lv_level) = ls_step-stacklevel.
      DELETE lt_frame WHERE level > lv_level.

      READ TABLE lt_frame INTO DATA(ls_top) INDEX lines( lt_frame ).
      DATA(lv_same) = abap_false.
      IF sy-subrc = 0 AND ls_top-level = lv_level AND ls_top-key = lv_key.
        lv_same = abap_true.
      ELSEIF sy-subrc = 0 AND ls_top-level = lv_level.
        "another routine now occupies this level - the old one has returned
        DELETE lt_frame INDEX lines( lt_frame ).
      ENDIF.

      IF lv_same = abap_false.
        READ TABLE lt_frame INTO DATA(ls_caller) INDEX lines( lt_frame ).
        DATA(lv_parent) = COND i( WHEN sy-subrc = 0 THEN ls_caller-node ELSE lv_root ).
        DATA(lv_depth) = lines( lt_frame ) + 1.
        IF lv_depth > mv_reached.
          mv_reached = lv_depth.
        ENDIF.

        IF mv_mode = c_mode_classes AND lv_owner IS NOT INITIAL.
          DATA(lv_parent_owner) = COND string( WHEN sy-subrc = 0 THEN ls_caller-owner
                                               ELSE CONV string( mv_root ) ).
          IF lv_parent_owner <> lv_owner.
            READ TABLE mt_nodes INTO DATA(ls_known)
              WITH KEY parent = lv_parent kind = 'C' owner = lv_owner.
            IF sy-subrc = 0.
              lv_parent = ls_known-id.
            ELSE.
              lv_parent = add_node( i_parent  = lv_parent
                                    i_level   = lv_depth
                                    i_kind    = 'C'
                                    i_text    = lv_owner
                                    i_include = ls_step-include
                                    i_line    = ls_step-line
                                    i_utype   = ls_step-eventtype
                                    i_uname   = ls_step-eventname
                                    i_owner   = lv_owner
                                    i_step    = ls_step-step ).
            ENDIF.
            lv_depth = lv_depth + 1.
          ENDIF.
        ENDIF.

        CLEAR ls_frame.
        ls_frame-level = lv_level.
        ls_frame-key   = lv_key.
        ls_frame-owner = lv_owner.
        ls_frame-node  = add_node( i_parent  = lv_parent
                                   i_level   = lv_depth
                                   i_kind    = 'U'
                                   i_text    = lv_label
                                   i_include = ls_step-include
                                   i_line    = ls_step-line
                                   i_utype   = ls_step-eventtype
                                   i_uname   = ls_step-eventname
                                   i_owner   = lv_owner
                                   i_step    = ls_step-step ).
        APPEND ls_frame TO lt_frame.
        CLEAR: lv_last_line, lv_last_include.
      ENDIF.

      CHECK mv_mode = c_mode_logic OR mv_mode = c_mode_statements.

      "the executed line itself, once per visit
      IF lv_last_include = ls_step-include AND lv_last_line = ls_step-line.
        CONTINUE.
      ENDIF.
      lv_last_include = ls_step-include.
      lv_last_line = ls_step-line.

      READ TABLE lt_frame ASSIGNING FIELD-SYMBOL(<ls_cur>) INDEX lines( lt_frame ).
      CHECK sy-subrc = 0.

      DATA(ls_src) = source( ls_step-include ).
      CHECK ls_src-source IS BOUND.

      DATA(lv_text) = line_text( is_src = ls_src i_line = ls_step-line ).
      CHECK lv_text IS NOT INITIAL.

      DATA(lt_outline) = zcl_smd_code_scheme=>outline( it_source = ls_src-source->lines
                                                       it_kw     = ls_src-t_keytokens
                                                       io_scan   = ls_src-scan ).
      READ TABLE lt_outline INTO DATA(ls_out) WITH KEY line = ls_step-line.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      READ TABLE mt_nodes INTO DATA(ls_owner_node) WITH KEY id = <ls_cur>-node.
      CHECK sy-subrc = 0.

      "the first line of the unit sets what counts as "not nested" here
      IF <ls_cur>-based = abap_false.
        <ls_cur>-base  = ls_out-depth.
        <ls_cur>-based = abap_true.
      ENDIF.
      DATA(lv_indent) = ls_out-depth - <ls_cur>-base.
      IF lv_indent < 0.
        lv_indent = 0.
      ENDIF.

      "blocks the run has left: write their closers out, innermost first
      WHILE lines( <ls_cur>-closes ) > 0.
        DATA(lv_close) = <ls_cur>-closes[ lines( <ls_cur>-closes ) ].
        IF ls_step-line < lv_close.
          EXIT.
        ENDIF.
        DELETE <ls_cur>-closes INDEX lines( <ls_cur>-closes ).
        IF ls_step-line = lv_close.
          "the closer came as a step of its own - it is written out below
          EXIT.
        ENDIF.
        READ TABLE lt_outline INTO DATA(ls_close) WITH KEY line = lv_close.
        CHECK sy-subrc = 0.
        DATA(lv_closetext) = line_text( is_src = ls_src i_line = lv_close ).
        CHECK lv_closetext IS NOT INITIAL.
        DATA(lv_closeind) = ls_close-depth - <ls_cur>-base.
        IF lv_closeind < 0.
          lv_closeind = 0.
        ENDIF.
        add_node( i_parent  = <ls_cur>-node
                  i_level   = ls_owner_node-level + 1 + lv_closeind
                  i_kind    = COND char1( WHEN mv_mode = c_mode_logic THEN 'B' ELSE 'S' )
                  i_text    = lv_closetext
                  i_include = ls_step-include
                  i_line    = lv_close
                  i_utype   = ls_step-eventtype
                  i_uname   = ls_step-eventname
                  i_owner   = <ls_cur>-owner
                  i_step    = ls_step-step ).
        CLEAR <ls_cur>-shown.
      ENDWHILE.

      IF mv_mode = c_mode_logic.
        "the shape of the run - the branches it went through - and, beside
        "them, the statements that actually change a value
        IF ls_out-kind <> 'O' AND ls_out-kind <> 'B'
           AND ls_out-kind <> 'S' AND ls_out-kind <> 'C'
           AND c_flow NS | { ls_out-word } |.
          READ TABLE ls_src-t_calculated TRANSPORTING NO FIELDS
            WITH KEY line = ls_step-line.
          IF sy-subrc <> 0.
            CONTINUE.
          ENDIF.
        ENDIF.
      ENDIF.

      "one statement, one line in the tree, however often the run comes
      "back to it with nothing of its own in between
      IF <ls_cur>-shown = ls_step-line.
        CONTINUE.
      ENDIF.
      <ls_cur>-shown = ls_step-line.

      add_node( i_parent  = <ls_cur>-node
                i_level   = ls_owner_node-level + 1 + lv_indent
                i_kind    = COND char1( WHEN mv_mode = c_mode_logic THEN 'B' ELSE 'S' )
                i_text    = lv_text
                i_include = ls_step-include
                i_line    = ls_step-line
                i_utype   = ls_step-eventtype
                i_uname   = ls_step-eventname
                i_owner   = <ls_cur>-owner
                i_step    = ls_step-step ).

      "and the block it opens is remembered, so its closer is not lost
      IF ls_out-kind = 'O'.
        DATA(lv_next) = ls_out-all + 1.
        READ TABLE lt_outline INTO DATA(ls_probe) WITH KEY line = lv_next.
        IF sy-subrc = 0 AND ls_probe-kind = 'C'
          AND has_body( it_outline = lt_outline
                        i_from     = ls_out-line
                        i_to       = lv_next ) = abap_true.
          IF lines( <ls_cur>-closes ) = 0
            OR <ls_cur>-closes[ lines( <ls_cur>-closes ) ] <> lv_next.
            APPEND lv_next TO <ls_cur>-closes.
          ENDIF.
        ENDIF.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD variables.

    DATA(lt_nodes) = build( i_mode = c_mode_methods i_depth = i_depth ).
    DATA(lo_stmt) = NEW zcl_smd_stmt( io_model = me ).
    DATA lt_done TYPE string_table.

    LOOP AT lt_nodes INTO DATA(ls_node) WHERE include IS NOT INITIAL.
      READ TABLE lt_done TRANSPORTING NO FIELDS
        WITH KEY table_line = ls_node-include.
      IF sy-subrc = 0.
        CONTINUE.
      ENDIF.
      APPEND CONV string( ls_node-include ) TO lt_done.

      DATA(lt_stmt) = lo_stmt->all( ls_node-include ).
      LOOP AT lt_stmt INTO DATA(ls_stmt).
        APPEND LINES OF ls_stmt-targets TO rt_name.
      ENDLOOP.
    ENDLOOP.

    SORT rt_name.
    DELETE ADJACENT DUPLICATES FROM rt_name.

  ENDMETHOD.


ENDCLASS.
