CLASS ltcl_rfc DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mo_stack TYPE REF TO zcl_smd_rfc_stack.
    METHODS setup.
    "the stack of a BAdI method that calls from level 10
    METHODS dialog IMPORTING i_top TYPE i DEFAULT 10 RETURNING VALUE(rv_level) TYPE i.
    "its function with DESTINATION 'NONE': the function itself is at level 6
    METHODS remote IMPORTING i_top TYPE i DEFAULT 6 i_name TYPE string DEFAULT `Z_UPDATE` i_call TYPE string OPTIONAL
                   PREFERRED PARAMETER i_top
                   RETURNING VALUE(rv_level) TYPE i.
    METHODS without_rfc FOR TESTING.
    METHODS into_and_back FOR TESTING.
    METHODS straight_into FOR TESTING.
    METHODS nested FOR TESTING.
    METHODS abap_frames_only FOR TESTING.
    METHODS program_start FOR TESTING.
    METHODS unknown_start FOR TESTING.
    METHODS starts_inside FOR TESTING.
    METHODS confirm_return FOR TESTING.
    METHODS rfc_pair FOR TESTING.
    METHODS lines_after_a_call FOR TESTING.
    METHODS another_program FOR TESTING.
    METHODS logical_database FOR TESTING.
    "the report ZREP read by a logical database: its frames from level 1 up to i_top
    METHODS database IMPORTING i_top TYPE i RETURNING VALUE(rv_level) TYPE i.
ENDCLASS.

CLASS ltcl_rfc IMPLEMENTATION.

  METHOD setup.
    mo_stack = NEW #( ).
  ENDMETHOD.

  METHOD dialog.
    DATA lt_stack TYPE zcl_smd_rfc_stack=>tt_frames.
    DATA(lv_level) = i_top.
    WHILE lv_level > 2.
      APPEND VALUE #( stacklevel = lv_level eventtype = `METHOD` eventname = `IN_UPDATE` program = `ZCL_IM` ) TO lt_stack.
      lv_level = lv_level - 1.
    ENDWHILE.
    APPEND VALUE #( stacklevel = 2 eventtype = `MODULE (PAI)` eventname = `POST_INPUT_CHECKS` program = `MP001400` ) TO lt_stack.
    APPEND VALUE #( stacklevel = 1 eventtype = `PAI SCREEN` eventname = `2064` program = `MP001400` ) TO lt_stack.
    mo_stack->follow( lt_stack ).
    rv_level = mo_stack->level( i_top ).
  ENDMETHOD.

  METHOD remote.
    DATA lt_stack TYPE zcl_smd_rfc_stack=>tt_frames.
    lt_stack = VALUE #(
      ( stacklevel = 7 eventtype = `FORM` eventname = `SPLIT` program = `SAPLZHR` )
      ( stacklevel = 6 eventtype = `FUNCTION` eventname = i_name program = `SAPLZHR` )
      ( stacklevel = 5 eventtype = `FORM` eventname = i_name program = `SAPLZHR` )
      ( stacklevel = 4 eventtype = `FORM` eventname = `REMOTE_FUNCTION_CALL` program = `SAPMSSY1` )
      ( stacklevel = 3 eventtype = `MODULE (PBO)` eventname = `%_RFC_START` program = `SAPMSSY1` )
      ( stacklevel = 2 eventtype = `PBO SCREEN` eventname = `3004` program = `SAPMSSY1` )
      ( stacklevel = 1 eventtype = `TRANSACTION` eventname = `()` ) ).
    DELETE lt_stack WHERE stacklevel > i_top.
    mo_stack->follow( it_stack = lt_stack i_call = i_call ).
    rv_level = mo_stack->level( i_top ).
  ENDMETHOD.

  METHOD without_rfc.
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( 11 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( 9 ) exp = 9 ).
  ENDMETHOD.

  METHOD into_and_back.
    dialog( ).
    cl_abap_unit_assert=>assert_equals( act = remote( 3 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 4 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 5 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 7 ) exp = 12 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 5 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 3 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
    "the next pass of the loop calls again
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( 9 ) exp = 9 ).
  ENDMETHOD.

  METHOD straight_into.
    dialog( ).
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
  ENDMETHOD.

  METHOD nested.
    dialog( ).
    remote( 6 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 7 ) exp = 12 ).
    remote( 3 ).
    cl_abap_unit_assert=>assert_equals( act = remote( i_top = 6 i_name = `Z_INNER` i_call = `2` ) exp = 13 ).
    remote( 3 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 7 ) exp = 12 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
  ENDMETHOD.

  METHOD abap_frames_only.
    "a stack that leaves the server out altogether
    dialog( ).
    mo_stack->follow( VALUE #( ( stacklevel = 1 eventtype = `FUNCTION` eventname = `Z_UPDATE` program = `SAPLZHR` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->level( 1 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
  ENDMETHOD.

  METHOD program_start.
    "the first stop of the called session, and the last one
    dialog( ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_false ).
    mo_stack->follow( i_call = `1` it_stack = VALUE #( ( stacklevel = 1 eventtype = `EVENT` eventname = `X` program = `SAPLZHR` include = `<SYSINI>` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->level( 1 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_false ).
    mo_stack->follow( VALUE #( ( stacklevel = 1 eventtype = `EVENT` eventname = `SYSTEM-EXIT` program = `SAPMSSY1` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_called( ) exp = abap_false ).
  ENDMETHOD.

  METHOD unknown_start.
    "the line of the call says it, whatever the session begins with
    dialog( ).
    mo_stack->follow( i_call = `1` it_stack = VALUE #( ( stacklevel = 1 eventtype = `EVENT` eventname = `X` program = `SAPSTART` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->level( 1 ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = remote( i_top = 6 i_call = `1` ) exp = 11 ).
    cl_abap_unit_assert=>assert_equals( act = dialog( ) exp = 10 ).
  ENDMETHOD.

  METHOD rfc_pair.
    DATA frames TYPE zcl_smd_rfc_stack=>tt_frames.
    frames = VALUE #( ( stacklevel = 11 eventtype = 'RFC' program = 'ZCL_IM' include = 'CM003' line = 1067 )
                      ( stacklevel = 10 eventtype = 'METHOD' program = 'ZCL_IM' include = 'CM003' line = 1067 ) ).
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_rfc_stack=>bridge_pair( frames ) exp = abap_true ).
    frames[ 2 ]-line = 1079.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>bridge_pair( frames ) ).
    DELETE frames INDEX 1.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>bridge_pair( frames ) ).
  ENDMETHOD.

  METHOD confirm_return.
    DATA ls_guard TYPE zcl_smd_rfc_stack=>ts_guard.
    ls_guard-caller = VALUE #( program = 'ZCL_IM' include = 'ZCL_IMCM001'
      eventtype = 'METHOD' eventname = 'IN_UPDATE' stacklevel = 10 ).
    ls_guard-call_line = 1067.
    DATA(top) = ls_guard-caller.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1067 ) ).
    APPEND 1079 TO ls_guard-targets.
    top-eventtype = 'RFC'.
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1079 ) exp = abap_true ).
    top-stacklevel = 11.
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1079 ) exp = abap_true ).
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1080 ) ).
    top-stacklevel = 10.
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_rfc_stack=>at_bridge( guard = ls_guard top = top line = 1067 ) exp = abap_true ).
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1067 ) ).
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>at_bridge( guard = ls_guard top = top line = 1079 ) ).
    top = ls_guard-caller.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>at_bridge( guard = ls_guard top = top line = 1067 ) ).
    top-stacklevel = 11.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1079 ) ).
    top-stacklevel = 10.
    top-eventname = 'OTHER'.
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1079 ) ).
    top = ls_guard-caller.
    cl_abap_unit_assert=>assert_equals( act = zcl_smd_rfc_stack=>returned( guard = ls_guard top = top line = 1079 ) exp = abap_true ).
  ENDMETHOD.

  METHOD lines_after_a_call.
    DATA(lt_lines) = zcl_smd_rfc_stack=>next_lines( i_line = 1067 it_statements = VALUE #(
      ( line = 1062 name = `IF` ) ( line = 1067 name = `CALL` ) ( line = 1079 name = `IF` ) ( line = 1080 name = `APPEND` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_lines ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_lines[ 1 ] exp = 1079 ).
    "the last statement of a branch: the other branch is not entered
    lt_lines = zcl_smd_rfc_stack=>next_lines( i_line = 2 it_statements = VALUE #(
      ( line = 1 name = `IF` ) ( line = 2 name = `CALL` ) ( line = 3 name = `ELSE` ) ( line = 4 name = `IF` ) ( line = 5 name = `ENDIF` )
      ( line = 6 name = `ENDIF` ) ( line = 7 name = `ENDLOOP` ) ( line = 8 name = `CLEAR` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_lines ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lt_lines[ 1 ] exp = 6 ).
    cl_abap_unit_assert=>assert_equals( act = lt_lines[ 2 ] exp = 7 ).
    cl_abap_unit_assert=>assert_initial( zcl_smd_rfc_stack=>next_lines( i_line = 9 it_statements = VALUE #( ( line = 1 name = `IF` ) ) ) ).
  ENDMETHOD.

  METHOD starts_inside.
    "no caller was seen: the levels are those of the debugger
    cl_abap_unit_assert=>assert_equals( act = remote( 6 ) exp = 6 ).
    cl_abap_unit_assert=>assert_equals( act = remote( 3 ) exp = 3 ).
  ENDMETHOD.

  METHOD another_program.
    dialog( ).
    remote( 6 ).
    mo_stack->follow( VALUE #( ( stacklevel = 1 eventtype = `EVENT` eventname = `START-OF-SELECTION` program = `ZREP` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->level( 1 ) exp = 1 ).
  ENDMETHOD.

  METHOD database.
    DATA lt_stack TYPE zcl_smd_rfc_stack=>tt_frames.
    lt_stack = VALUE #(
      ( stacklevel = 9 eventtype = `METHOD` eventname = `GET_INSTANCE` program = `CL_HRSEN` )
      ( stacklevel = 8 eventtype = `FORM` eventname = `F_GET_WAGETYPE` program = `ZREP` )
      ( stacklevel = 7 eventtype = `FORM` eventname = `F_GET_PERNR` program = `ZREP` )
      ( stacklevel = 6 eventtype = `FORM` eventname = `%_GET_PERAS` program = `ZREP` )
      ( stacklevel = 5 eventtype = `FORM` eventname = `PUT_PERAS` program = `SAPDBPNPCE` )
      ( stacklevel = 4 eventtype = `FORM` eventname = `PUT_GROUP` program = `SAPDBPNPCE` )
      ( stacklevel = 3 eventtype = `FORM` eventname = `PUT_PERSON` program = `SAPDBPNPCE` )
      ( stacklevel = 2 eventtype = `FORM` eventname = `%_ROOT` program = `SAPDBPNPCE` )
      ( stacklevel = 1 eventtype = `EVENT` eventname = `SYSTEM-EXIT` program = `ZREP` include = `<SYSINI>` ) ).
    DELETE lt_stack WHERE stacklevel > i_top.
    mo_stack->follow( lt_stack ).
    rv_level = mo_stack->level( i_top ).
  ENDMETHOD.

  METHOD logical_database.
    mo_stack->follow( VALUE #( ( stacklevel = 1 eventtype = `EVENT` eventname = `START-OF-SELECTION` program = `ZREP` ) ) ).
    database( 1 ).
    "the database forms are stepped through until they reach a GET event
    cl_abap_unit_assert=>assert_equals( act = database( 2 ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_called( ) exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = database( 5 ) exp = 5 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_true ).
    "from there on the stack is an ordinary one, and a call can be left
    cl_abap_unit_assert=>assert_equals( act = database( 6 ) exp = 6 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = database( 8 ) exp = 8 ).
    cl_abap_unit_assert=>assert_equals( act = database( 9 ) exp = 9 ).
    cl_abap_unit_assert=>assert_equals( act = mo_stack->is_bottom( ) exp = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = database( 8 ) exp = 8 ).
  ENDMETHOD.

ENDCLASS.
