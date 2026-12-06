"! The static type of a variable of the flow panel's variable list.
"!
"! The list offers the names the parser saw written. A deep structure has
"! to be opened to reach its fields, and nothing of a recording is needed
"! for that: the declaration already says what the variable is.
"!
"! Where the type is taken from, in this order:
"!   - a parameter of the method the variable sits in, or an attribute of
"!     its class, from the class descriptor
"!   - a parameter of the function module, from FUPARAREF
"!   - a parameter of the FORM, from the FORM statement itself
"!   - a DATA / CLASS-DATA / STATICS / CONSTANTS / FIELD-SYMBOLS /
"!     PARAMETERS declaration of the include
"!
"! A variable the compiler types from an expression - a plain
"! DATA(lv_x) = ... - has no static type at all. DESCR_OF returns an
"! unbound reference for it; it is not the same as a type that turned out
"! to be elementary, and the panel has to keep the two apart.
CLASS zcl_smd_var_type DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES: BEGIN OF ts_comp,
             name  TYPE string,     " the whole chain, CS_CONTEXT-AMOUNT
             short TYPE string,     " the component alone, AMOUNT
             deep  TYPE abap_bool,  " it has components of its own
           END OF ts_comp,
           tt_comp TYPE STANDARD TABLE OF ts_comp WITH EMPTY KEY.

    METHODS constructor
      IMPORTING io_model TYPE REF TO zcl_smd_flow_model.

    "! The static type of NAME, which may be a chain into a structure.
    "! Unbound when no declaration says what it is.
    METHODS descr_of
      IMPORTING i_name          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! The components one level below NAME. Empty both when NAME is not a
    "! structure and when its type is unknown - DESCR_OF tells those apart.
    METHODS components_of
      IMPORTING i_name         TYPE string
                is_unit        TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(rt_comp) TYPE tt_comp.

  PRIVATE SECTION.

    DATA: mo_model TYPE REF TO zcl_smd_flow_model,
          mo_stmt  TYPE REF TO zcl_smd_stmt.

    "! The type of the first segment of a chain.
    METHODS root_descr
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! Class and method the unit really is. A method body lives in its own
    "! CM include, which carries no CLASS statement at all, so the outline
    "! the unit comes from can only name the include - the repository is
    "! the one that knows which method of which class that include holds.
    METHODS method_key
      IMPORTING is_unit       TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(rs_key) TYPE seocpdkey.

    "! A parameter of the method, or an attribute of the class.
    METHODS by_class
      IMPORTING i_root          TYPE string
                i_class         TYPE string
                i_method        TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! A parameter of the function module, from the repository.
    METHODS by_function
      IMPORTING i_root          TYPE string
                i_func          TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! A parameter of the FORM: the only routine kind whose signature the
    "! repository does not carry, so its own statement is read.
    METHODS by_form
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! A declaration of the include.
    METHODS by_declaration
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! The type the tokens after TYPE / LIKE name, as a descriptor.
    "! I_TABLE wraps it in a standard table, for TYPE TABLE OF.
    METHODS from_tokens
      IMPORTING it_tok          TYPE zcl_smd_stmt=>tt_tok
                i_from          TYPE i
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! A type by name: global first, then one declared inside the class,
    "! then one declared inside the program.
    METHODS type_by_name
      IMPORTING i_type          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    METHODS by_name
      IMPORTING i_type          TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_datadescr.

    "! The structure behind a descriptor. A table answers with its line
    "! type, which is what the list means by opening an internal table.
    "! A reference does not: the reference is not the structure, and
    "! following it would show fields the variable does not have.
    METHODS struct_of
      IMPORTING io_descr         TYPE REF TO cl_abap_datadescr
      RETURNING VALUE(ro_struct) TYPE REF TO cl_abap_structdescr.

    METHODS is_declaration
      IMPORTING i_kw          TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

ENDCLASS.



CLASS zcl_smd_var_type IMPLEMENTATION.


  METHOD constructor.

    mo_model = io_model.
    mo_stmt  = NEW zcl_smd_stmt( io_model = io_model ).

  ENDMETHOD.


  METHOD descr_of.

    SPLIT i_name AT '-' INTO TABLE DATA(lt_seg).
    DELETE lt_seg WHERE table_line IS INITIAL.
    IF lt_seg IS INITIAL.
      RETURN.
    ENDIF.

    ro_descr = root_descr( i_root  = lt_seg[ 1 ]
                           is_unit = is_unit ).

    LOOP AT lt_seg INTO DATA(lv_seg) FROM 2.

      IF ro_descr IS NOT BOUND.
        RETURN.
      ENDIF.

      DATA(lo_struct) = struct_of( ro_descr ).
      CLEAR ro_descr.
      IF lo_struct IS NOT BOUND.
        RETURN.
      ENDIF.

      lo_struct->get_component_type(
        EXPORTING p_name                 = lv_seg
        RECEIVING p_descr_ref            = ro_descr
        EXCEPTIONS component_not_found   = 1
                   unsupported_input_type = 2
                   OTHERS                 = 3 ).
      IF sy-subrc <> 0.
        CLEAR ro_descr.
        RETURN.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD components_of.

    DATA(lo_descr) = descr_of( i_name = i_name is_unit = is_unit ).
    IF lo_descr IS NOT BOUND.
      RETURN.
    ENDIF.

    DATA(lo_struct) = struct_of( lo_descr ).
    IF lo_struct IS NOT BOUND.
      RETURN.
    ENDIF.

    "COMPONENTS, not GET_COMPONENTS: it flattens .INCLUDE structures, whose
    "fields belong to the including structure and are reached by their own
    "name - which is also the name the variable list has to offer
    LOOP AT lo_struct->components INTO DATA(ls_comp).

      DATA lo_sub TYPE REF TO cl_abap_datadescr.
      CLEAR lo_sub.
      lo_struct->get_component_type(
        EXPORTING p_name                 = ls_comp-name
        RECEIVING p_descr_ref            = lo_sub
        EXCEPTIONS component_not_found   = 1
                   unsupported_input_type = 2
                   OTHERS                 = 3 ).
      IF sy-subrc <> 0.
        CLEAR lo_sub.
      ENDIF.

      APPEND VALUE ts_comp(
        name  = |{ i_name }-{ ls_comp-name }|
        short = CONV string( ls_comp-name )
        deep  = xsdbool( lo_sub IS BOUND AND struct_of( lo_sub ) IS BOUND )
        ) TO rt_comp.

    ENDLOOP.

  ENDMETHOD.


  METHOD root_descr.

    IF is_unit-utype = 'METHOD'.
      DATA(ls_key) = method_key( is_unit ).
      IF ls_key-clsname IS NOT INITIAL.
        ro_descr = by_class( i_root   = i_root
                             i_class  = CONV string( ls_key-clsname )
                             i_method = CONV string( ls_key-cpdname ) ).
        IF ro_descr IS BOUND.
          RETURN.
        ENDIF.
      ENDIF.
    ENDIF.

    IF is_unit-utype = 'FUNCTION' AND is_unit-uname IS NOT INITIAL.
      ro_descr = by_function( i_root = i_root
                              i_func = is_unit-uname ).
      IF ro_descr IS BOUND.
        RETURN.
      ENDIF.
    ENDIF.

    IF is_unit-utype = 'FORM'.
      ro_descr = by_form( i_root = i_root is_unit = is_unit ).
      IF ro_descr IS BOUND.
        RETURN.
      ENDIF.
    ENDIF.

    ro_descr = by_declaration( i_root = i_root is_unit = is_unit ).

  ENDMETHOD.


  METHOD method_key.

    "the outline found a CLASS statement of its own - a local class, or a
    "class pool read whole - and that name is the one to use. OWNER falls
    "back to the include when it found none, and that is not a class
    IF is_unit-owner IS NOT INITIAL
      AND is_unit-owner <> CONV string( is_unit-include ).
      rs_key-clsname = is_unit-owner.
      rs_key-cpdname = is_unit-uname.
      RETURN.
    ENDIF.

    cl_oo_classname_service=>get_method_by_include(
      EXPORTING  incname             = is_unit-include
      RECEIVING  mtdkey              = DATA(ls_mtdkey)
      EXCEPTIONS class_not_existing  = 1
                 method_not_existing = 2
                 OTHERS              = 3 ).
    IF sy-subrc = 0 AND ls_mtdkey-clsname IS NOT INITIAL.
      rs_key = ls_mtdkey.
    ENDIF.

  ENDMETHOD.


  METHOD by_class.

    DATA lo_type TYPE REF TO cl_abap_typedescr.

    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = i_class
      RECEIVING  p_descr_ref    = lo_type
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    DATA lo_object TYPE REF TO cl_abap_objectdescr.
    TRY.
        lo_object = CAST cl_abap_objectdescr( lo_type ).
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.

    IF i_method IS NOT INITIAL.
      lo_object->get_method_parameter_type(
        EXPORTING  p_method_name       = i_method
                   p_parameter_name    = i_root
        RECEIVING  p_descr_ref         = ro_descr
        EXCEPTIONS parameter_not_found = 1
                   method_not_found    = 2
                   OTHERS              = 3 ).
      IF sy-subrc = 0 AND ro_descr IS BOUND.
        RETURN.
      ENDIF.
      CLEAR ro_descr.
    ENDIF.

    lo_object->get_attribute_type(
      EXPORTING  p_name              = i_root
      RECEIVING  p_descr_ref         = ro_descr
      EXCEPTIONS attribute_not_found = 1
                 OTHERS              = 2 ).
    IF sy-subrc <> 0.
      CLEAR ro_descr.
    ENDIF.

  ENDMETHOD.


  METHOD by_function.

    DATA: lv_func  TYPE rs38l_fnam,
          lv_param TYPE rs38l_par_,
          lv_struc TYPE rs38l_typ.

    lv_func  = i_func.
    lv_param = i_root.

    SELECT SINGLE structure FROM fupararef
      INTO @lv_struc
      WHERE funcname  = @lv_func
        AND r3state   = 'A'
        AND parameter = @lv_param.
    IF sy-subrc <> 0 OR lv_struc IS INITIAL.
      RETURN.
    ENDIF.

    ro_descr = by_name( CONV string( lv_struc ) ).

  ENDMETHOD.


  METHOD by_form.

    DATA(lt_stmt) = mo_stmt->all( is_unit-include ).

    LOOP AT lt_stmt INTO DATA(ls_stmt)
      WHERE kw = 'FORM' AND line >= is_unit-line.

      "the FORM the unit starts with, not a later one
      IF is_unit-last > 0 AND ls_stmt-line > is_unit-last.
        EXIT.
      ENDIF.

      LOOP AT ls_stmt-toks INTO DATA(ls_tok).
        DATA(lv_i) = sy-tabix.
        IF ls_tok-str <> i_root.
          CONTINUE.
        ENDIF.
        DATA(lv_next) = COND string(
          WHEN lv_i < lines( ls_stmt-toks )
          THEN ls_stmt-toks[ lv_i + 1 ]-str ).
        IF lv_next <> 'TYPE' AND lv_next <> 'LIKE'.
          CONTINUE.
        ENDIF.
        ro_descr = from_tokens( it_tok  = ls_stmt-toks
                                i_from  = lv_i + 1
                                is_unit = is_unit ).
        RETURN.
      ENDLOOP.

      EXIT.

    ENDLOOP.

  ENDMETHOD.


  METHOD by_declaration.

    DATA: lv_kw    TYPE string,
          lv_chain TYPE string,
          lv_open  TYPE abap_bool,
          lv_from  TYPE i.

    DATA(lt_stmt) = mo_stmt->all( is_unit-include ).

    LOOP AT lt_stmt INTO DATA(ls_stmt).

      "DATA: a TYPE x, b TYPE y - the scanner repeats the keyword only on
      "the first part, so the chain carries it to the ones that follow
      IF lv_open = abap_true.
        lv_kw   = lv_chain.
        lv_from = 1.
      ELSE.
        lv_kw   = ls_stmt-kw.
        lv_chain = lv_kw.
        lv_from = 2.
      ENDIF.
      lv_open = xsdbool( ls_stmt-term = ',' ).

      IF is_declaration( lv_kw ) = abap_false.
        CONTINUE.
      ENDIF.
      IF lines( ls_stmt-toks ) < lv_from.
        CONTINUE.
      ENDIF.
      IF ls_stmt-toks[ lv_from ]-str <> i_root.
        CONTINUE.
      ENDIF.

      ro_descr = from_tokens( it_tok  = ls_stmt-toks
                              i_from  = lv_from
                              is_unit = is_unit ).
      RETURN.

    ENDLOOP.

  ENDMETHOD.


  METHOD from_tokens.

    DATA: lv_after TYPE abap_bool,
          lv_table TYPE abap_bool,
          lv_type  TYPE string.

    DATA(lv_i) = i_from.
    WHILE lv_i <= lines( it_tok ).

      DATA(lv_str) = it_tok[ lv_i ]-str.

      IF lv_after = abap_false.
        IF lv_str = 'TYPE' OR lv_str = 'LIKE'.
          lv_after = abap_true.
        ENDIF.
      ELSE.
        CASE lv_str.
          WHEN 'REF' OR 'TO' OR 'STANDARD' OR 'SORTED' OR 'HASHED'
            OR 'OF' OR 'RANGE' OR 'LINE'.
            "a word of the type clause, not the type
          WHEN 'TABLE'.
            lv_table = abap_true.
          WHEN OTHERS.
            lv_type = lv_str.
            EXIT.
        ENDCASE.
      ENDIF.

      ADD 1 TO lv_i.
    ENDWHILE.

    IF lv_type IS INITIAL.
      RETURN.
    ENDIF.

    ro_descr = type_by_name( i_type = lv_type is_unit = is_unit ).
    IF ro_descr IS NOT BOUND OR lv_table = abap_false.
      RETURN.
    ENDIF.

    TRY.
        ro_descr = cl_abap_tabledescr=>create( p_line_type = ro_descr ).
      CATCH cx_sy_table_creation.
        CLEAR ro_descr.
    ENDTRY.

  ENDMETHOD.


  METHOD type_by_name.

    ro_descr = by_name( i_type ).
    IF ro_descr IS BOUND.
      RETURN.
    ENDIF.

    IF is_unit-owner IS NOT INITIAL.
      ro_descr = by_name( |{ is_unit-owner }=>{ i_type }| ).
      IF ro_descr IS BOUND.
        RETURN.
      ENDIF.
    ENDIF.

    IF mo_model IS BOUND AND mo_model->mv_root IS NOT INITIAL.
      ro_descr = by_name( |\\PROGRAM={ mo_model->mv_root }\\TYPE={ i_type }| ).
    ENDIF.

  ENDMETHOD.


  METHOD by_name.

    DATA lo_type TYPE REF TO cl_abap_typedescr.

    IF i_type IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = i_type
      RECEIVING  p_descr_ref    = lo_type
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    TRY.
        ro_descr = CAST cl_abap_datadescr( lo_type ).
      CATCH cx_sy_move_cast_error.
        CLEAR ro_descr.
    ENDTRY.

  ENDMETHOD.


  METHOD struct_of.

    IF io_descr IS NOT BOUND.
      RETURN.
    ENDIF.

    DATA(lo_descr) = io_descr.

    TRY.
        lo_descr = CAST cl_abap_tabledescr( lo_descr )->get_table_line_type( ).
      CATCH cx_sy_move_cast_error.
    ENDTRY.

    TRY.
        ro_struct = CAST cl_abap_structdescr( lo_descr ).
      CATCH cx_sy_move_cast_error.
        CLEAR ro_struct.
    ENDTRY.

  ENDMETHOD.


  METHOD is_declaration.

    rv_yes = xsdbool( i_kw = 'DATA'          OR i_kw = 'CLASS-DATA'
                   OR i_kw = 'STATICS'       OR i_kw = 'CONSTANTS'
                   OR i_kw = 'FIELD-SYMBOLS' OR i_kw = 'PARAMETERS' ).

  ENDMETHOD.


ENDCLASS.
