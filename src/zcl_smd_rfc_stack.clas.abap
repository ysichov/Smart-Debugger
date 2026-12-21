"! Keeps stack levels continuous across a synchronous RFC.
"!
"! A function called with DESTINATION runs in a session of its own, and its
"! stack starts again from the bottom: a call made at level 10 stands at
"! level 6. Taken as it is, that reads as a return from the caller. Here the
"! called function stands one level below the line that called it.
CLASS zcl_smd_rfc_stack DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    TYPES: BEGIN OF ts_frame,
             stacklevel TYPE i,
             line TYPE i,
             eventtype  TYPE string,
             eventname  TYPE string,
             program    TYPE string,
             include    TYPE string,
           END OF ts_frame,
           tt_frames TYPE STANDARD TABLE OF ts_frame WITH EMPTY KEY.

    TYPES: BEGIN OF ts_statement,
             line TYPE i,
             name TYPE string,
           END OF ts_statement,
           tt_statements TYPE STANDARD TABLE OF ts_statement WITH EMPTY KEY,
           tt_lines TYPE STANDARD TABLE OF i WITH EMPTY KEY.

    TYPES: BEGIN OF ts_guard,
             step TYPE i,
             caller TYPE ts_frame,
             call_line TYPE i,
             targets TYPE tt_lines,
             owned TYPE tt_lines,
           END OF ts_guard,
           tt_guards TYPE STANDARD TABLE OF ts_guard WITH EMPTY KEY.
    CLASS-METHODS bridge_pair IMPORTING frames TYPE tt_frames
                              RETURNING VALUE(rv_yes) TYPE abap_bool.
    CLASS-METHODS at_bridge IMPORTING guard TYPE ts_guard
                                      top TYPE ts_frame
                                      line TYPE i
                            RETURNING VALUE(rv_yes) TYPE abap_bool.
    CLASS-METHODS returned IMPORTING guard TYPE ts_guard
                                     top TYPE ts_frame
                                     line TYPE i
                           RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The lines where the program can go on after the statement of a line.
    "! The end of a branch is returned together with what follows it: a
    "! break-point is not always possible at the end itself.
    CLASS-METHODS next_lines
      IMPORTING it_statements   TYPE tt_statements
                i_line          TYPE i
      RETURNING VALUE(rt_lines) TYPE tt_lines .
    "! Takes the stack of a stop as the debugger gives it, the current frame first.
    "! @parameter i_call | Names the call that was stepped from when its line has
    "! DESTINATION, another name for each call; empty otherwise
    METHODS follow
      IMPORTING it_stack TYPE tt_frames
                i_call   TYPE string OPTIONAL .
    "! Nothing to return to from here inside this session: a step out or over
    "! would run the rest of it, the called function included.
    METHODS is_bottom
      RETURNING VALUE(rv_bottom) TYPE abap_bool .
    METHODS is_called
      RETURNING VALUE(rv_called) TYPE abap_bool .
    "! The continuous level of a frame of the stack followed last.
    METHODS level
      IMPORTING i_level         TYPE i
      RETURNING VALUE(rv_level) TYPE i .

  PROTECTED SECTION.
  PRIVATE SECTION.

    "! The program that receives an RFC and calls the function.
    CONSTANTS c_server TYPE string VALUE 'SAPMSSY1' ##NO_TEXT.

    " A caller that waits for an RFC: the lowest block of its session and the
    " continuous level it calls from.
    TYPES: BEGIN OF ts_waiting,
             root   TYPE string,
             level  TYPE i,
             remote TYPE abap_bool,
           END OF ts_waiting.

    DATA mt_waiting TYPE STANDARD TABLE OF ts_waiting WITH EMPTY KEY .
    DATA mv_root TYPE string .
    DATA mv_remote TYPE abap_bool .
    DATA mv_bottom TYPE abap_bool .
    DATA mv_call TYPE string .
    DATA mv_top TYPE i .
    "! Levels at the bottom of the stack that only receive the call.
    DATA mv_server TYPE i .
ENDCLASS.



CLASS zcl_smd_rfc_stack IMPLEMENTATION.


  METHOD bridge_pair.
    "The GUI shows RFC above the suspended caller on the same statement.
    CHECK lines( frames ) >= 2.
    DATA(top) = frames[ 1 ].
    DATA(caller) = frames[ 2 ].
    CHECK top-eventtype = 'RFC' AND caller-eventtype <> 'RFC'
      AND top-program IS NOT INITIAL AND top-program = caller-program
      AND top-include = caller-include AND top-line > 0 AND top-line = caller-line.
    rv_yes = abap_true.
  ENDMETHOD.

  METHOD at_bridge.
    "SAP can expose the waiting caller as RFC on the original CALL line.
    CHECK top-eventtype = 'RFC' AND top-program = guard-caller-program
      AND top-include = guard-caller-include AND line = guard-call_line.
    rv_yes = abap_true.
  ENDMETHOD.

  METHOD returned.
    "The stop can still carry the RFC event type at the return target.
    "Release our temporary breakpoints before checking user breakpoints.
    IF top-program = guard-caller-program AND top-include = guard-caller-include
       AND top-eventname = guard-caller-eventname AND line > 0 AND line <> guard-call_line
       AND ( top-eventtype = 'RFC' OR top-eventtype = guard-caller-eventtype )
       AND ( top-stacklevel = guard-caller-stacklevel
          OR ( top-eventtype = 'RFC' AND top-stacklevel = guard-caller-stacklevel + 1 ) )
       AND line_exists( guard-targets[ table_line = line ] ).
      rv_yes = abap_true.
      RETURN.
    ENDIF.
    "A transient stack with the original root is not proof of return.
    CHECK top-program = guard-caller-program AND top-include = guard-caller-include
      AND top-eventtype = guard-caller-eventtype AND top-eventname = guard-caller-eventname
      AND top-stacklevel = guard-caller-stacklevel AND line > 0 AND line <> guard-call_line.
    rv_yes = abap_true.
  ENDMETHOD.

  METHOD next_lines.

    DATA ls_statement TYPE ts_statement.
    DATA lv_skip TYPE abap_bool.
    DATA lv_inner TYPE i.
    DATA lv_from TYPE i.

    READ TABLE it_statements WITH KEY line = i_line TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    lv_from = sy-tabix + 1.

    LOOP AT it_statements INTO ls_statement FROM lv_from.
      IF ls_statement-line = i_line.
        CONTINUE.
      ENDIF.
      IF lv_skip = abap_true.
        "a branch that is not entered
        CASE ls_statement-name.
          WHEN 'IF' OR 'CASE' OR 'TRY'.
            lv_inner = lv_inner + 1.
            CONTINUE.
          WHEN 'ENDIF' OR 'ENDCASE' OR 'ENDTRY'.
            IF lv_inner > 0.
              lv_inner = lv_inner - 1.
              CONTINUE.
            ENDIF.
            CLEAR lv_skip.
          WHEN OTHERS.
            CONTINUE.
        ENDCASE.
      ENDIF.
      CASE ls_statement-name.
        WHEN 'ELSE' OR 'ELSEIF' OR 'WHEN' OR 'CATCH' OR 'CLEANUP'.
          lv_skip = abap_true.
        WHEN 'ENDIF' OR 'ENDCASE' OR 'ENDTRY' OR 'TRY'.
          APPEND ls_statement-line TO rt_lines.
        WHEN OTHERS.
          APPEND ls_statement-line TO rt_lines.
          RETURN.
      ENDCASE.
    ENDLOOP.

  ENDMETHOD.


  METHOD follow.

    DATA ls_frame TYPE ts_frame.
    DATA ls_waiting TYPE ts_waiting.
    DATA lv_root TYPE string.
    DATA lv_remote TYPE abap_bool.
    DATA lv_lowest TYPE i.
    DATA lv_index TYPE i.
    DATA lv_database TYPE abap_bool.

    IF it_stack IS INITIAL.
      RETURN.
    ENDIF.

    CLEAR mv_server.
    "from the bottom up: what only receives the call, then the first real block
    lv_index = lines( it_stack ).
    "A report with a logical database has SYSTEM-EXIT at its bottom too, with the
    "form %_ROOT of the database on it. Nothing is called remotely there: the
    "levels are those of the debugger.
    READ TABLE it_stack INDEX lv_index INTO ls_frame.
    IF lv_index > 1 AND ls_frame-program <> c_server AND ls_frame-eventname = 'SYSTEM-EXIT'.
      lv_root = |{ ls_frame-program }/{ ls_frame-eventtype }/{ ls_frame-eventname }|.
      READ TABLE it_stack INDEX lv_index - 1 INTO ls_frame.
      IF ls_frame-eventtype = 'FORM' AND ls_frame-eventname = '%_ROOT'.
        lv_database = abap_true.
        lv_lowest = lv_index.
        CLEAR lv_index.
      ELSE.
        CLEAR lv_root.
      ENDIF.
    ENDIF.
    WHILE lv_index > 0.
      READ TABLE it_stack INDEX lv_index INTO ls_frame.
      IF ls_frame-program = c_server OR ls_frame-include = '<SYSINI>' OR ls_frame-eventname = 'SYSTEM-EXIT'.
        lv_remote = abap_true.
        mv_server = ls_frame-stacklevel.
      ELSEIF ls_frame-program IS INITIAL OR ls_frame-eventtype CS 'SCREEN'.
        "a screen or a transaction, not a block
      ELSEIF lv_remote = abap_true AND ls_frame-eventtype = 'FORM'.
        "the generated form around the function
        mv_server = ls_frame-stacklevel.
      ELSE.
        IF ls_frame-eventtype = 'FUNCTION'.
          "nothing local can have a function at its bottom
          lv_remote = abap_true.
        ENDIF.
        lv_root = |{ ls_frame-program }/{ ls_frame-eventtype }/{ ls_frame-eventname }|.
        lv_lowest = lv_index.
        EXIT.
      ENDIF.
      lv_index = lv_index - 1.
    ENDWHILE.

    IF lv_root IS INITIAL OR lv_root <> mv_root.
      READ TABLE mt_waiting WITH KEY root = lv_root INTO ls_waiting.
      IF sy-subrc = 0.
        "back in a session that was waiting
        lv_index = sy-tabix.
        DELETE mt_waiting FROM lv_index.
        mv_root = lv_root.
        mv_remote = ls_waiting-remote.
      ELSEIF mv_root IS NOT INITIAL
         AND ( i_call IS NOT INITIAL AND i_call <> mv_call
            OR lv_remote = abap_true AND mv_remote = abap_false ).
        "a called session
        ls_waiting-root = mv_root.
        ls_waiting-level = mv_top.
        ls_waiting-remote = mv_remote.
        APPEND ls_waiting TO mt_waiting.
        mv_call = i_call.
        mv_root = lv_root.
        mv_remote = abap_true.
      ELSEIF lv_root IS NOT INITIAL.
        IF lv_remote = abap_false AND ( i_call IS INITIAL OR i_call <> mv_call ).
          "another program altogether
          CLEAR: mt_waiting, mv_remote.
        ELSEIF lv_remote = abap_true.
          mv_remote = abap_true.
        ENDIF.
        mv_root = lv_root.
      ENDIF.
    ENDIF.

    mv_bottom = boolc( lv_root IS INITIAL AND lv_remote = abap_true
                    OR mt_waiting IS NOT INITIAL AND mv_server = 0 AND lv_lowest = 1 ).
    IF lv_database = abap_true.
      "A step out of a database form would run past the GET events of the report,
      "so these forms are stepped through until one is reached.
      mv_bottom = abap_true.
      LOOP AT it_stack INTO ls_frame WHERE stacklevel > 1.
        IF ls_frame-eventtype <> 'FORM' OR ls_frame-eventname CP '%_GET_*'.
          mv_bottom = abap_false.
          EXIT.
        ENDIF.
      ENDLOOP.
    ENDIF.
    IF lv_root IS NOT INITIAL.
      READ TABLE it_stack INDEX 1 INTO ls_frame.
      mv_top = level( ls_frame-stacklevel ).
    ENDIF.

  ENDMETHOD.


  METHOD is_bottom.

    rv_bottom = mv_bottom.

  ENDMETHOD.


  METHOD is_called.

    rv_called = boolc( mt_waiting IS NOT INITIAL ).

  ENDMETHOD.


  METHOD level.

    DATA ls_waiting TYPE ts_waiting.

    rv_level = i_level.
    IF mt_waiting IS INITIAL.
      RETURN.
    ENDIF.
    READ TABLE mt_waiting INDEX lines( mt_waiting ) INTO ls_waiting.
    rv_level = i_level - mv_server.
    IF rv_level < 1.
      rv_level = 1.
    ENDIF.
    rv_level = rv_level + ls_waiting-level.

  ENDMETHOD.
ENDCLASS.
