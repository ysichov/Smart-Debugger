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
"!   - an inline DATA( x ) = ... : the type its expression gives, which
"!     follows the same rules VERTEX's own analysis uses - the RETURNING
"!     parameter of the method called, and REF TO the class of a bare
"!     NEW. The receiver of OBJ->METH( ) is resolved the same way, so a
"!     chain of inline declarations is followed to its end.
"!
"! What the compiler types from an expression this does not read - a
"! calculation, a table expression, CORRESPONDING - has no type here.
"! DESCR_OF is unbound for it, which is not the same as a type that
"! turned out not to be a structure, and the panel keeps the two apart.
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
    "! Unbound when nothing says what it is. An object reference answers
    "! with the class it holds: known, and not a structure.
    METHODS descr_of
      IMPORTING i_name          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The components one level below NAME. Empty both when NAME is not a
    "! structure and when its type is unknown - DESCR_OF tells those apart.
    METHODS components_of
      IMPORTING i_name         TYPE string
                is_unit        TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(rt_comp) TYPE tt_comp.

  PRIVATE SECTION.

    DATA: mo_model TYPE REF TO zcl_smd_flow_model,
          mo_stmt  TYPE REF TO zcl_smd_stmt,
          "! Guards the walk along OBJ->METH( ) receivers.
          mv_depth TYPE i.

    METHODS root_descr
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    METHODS root_type
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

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
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! A parameter of the function module, from the repository.
    METHODS by_function
      IMPORTING i_root          TYPE string
                i_func          TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! A parameter of the FORM: the only routine kind whose signature the
    "! repository does not carry, so its own statement is read.
    METHODS by_form
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! A declaration of the include, written out or inline.
    METHODS by_declaration
      IMPORTING i_root          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The type the tokens after TYPE / LIKE name, as a descriptor.
    METHODS from_tokens
      IMPORTING it_tok          TYPE zcl_smd_stmt=>tt_tok
                i_from          TYPE i
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The type the right-hand side of an inline declaration gives.
    METHODS from_expression
      IMPORTING i_text          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The type of what a method hands back.
    METHODS returning_type
      IMPORTING i_class         TYPE string
                i_method        TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The class an object reference holds.
    METHODS receiver_class
      IMPORTING i_name          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(rv_class) TYPE string.

    "! The name an inline DATA( x ) or FINAL( x ) token declares; empty
    "! for every other token. Empty too when the scanner put the name in
    "! the token that follows, which the caller then reads.
    METHODS inline_name
      IMPORTING i_str          TYPE string
      RETURNING VALUE(rv_name) TYPE string.

    "! A type by name: global first, then one declared inside the class,
    "! then one declared inside the program.
    METHODS type_by_name
      IMPORTING i_type          TYPE string
                is_unit         TYPE zcl_smd_flow_model=>ts_unit
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    METHODS by_name
      IMPORTING i_type          TYPE string
      RETURNING VALUE(ro_descr) TYPE REF TO cl_abap_typedescr.

    "! The structure behind a descriptor. A table answers with its line
    "! type, which is what the list means by opening an internal table.
    "! A reference does not: the reference is not the structure, and
    "! following it would show fields the variable does not have.
    METHODS struct_of
      IMPORTING io_descr         TYPE REF TO cl_abap_typedescr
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
        EXPORTING  p_name                 = lv_seg
        RECEIVING  p_descr_ref            = DATA(lo_comp)
        EXCEPTIONS component_not_found    = 1
                   unsupported_input_type = 2
                   OTHERS                 = 3 ).
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      ro_descr = lo_comp.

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
        EXPORTING  p_name                 = ls_comp-name
        RECEIVING  p_descr_ref            = lo_sub
        EXCEPTIONS component_not_found    = 1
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

    "OBJ->METH( ) is answered by the type OBJ holds, which may itself be
    "an inline declaration - the walk is bounded here, not by the source
    IF mv_depth > 4.
      RETURN.
    ENDIF.

    mv_depth = mv_depth + 1.
    ro_descr = root_type( i_root = i_root is_unit = is_unit ).
    mv_depth = mv_depth - 1.

  ENDMETHOD.


  METHOD root_type.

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

    DATA lo_found TYPE REF TO cl_abap_datadescr.

    IF i_method IS NOT INITIAL.
      lo_object->get_method_parameter_type(
        EXPORTING  p_method_name       = i_method
                   p_parameter_name    = i_root
        RECEIVING  p_descr_ref         = lo_found
        EXCEPTIONS parameter_not_found = 1
                   method_not_found    = 2
                   OTHERS              = 3 ).
      IF sy-subrc = 0 AND lo_found IS BOUND.
        ro_descr = lo_found.
        RETURN.
      ENDIF.
      CLEAR lo_found.
    ENDIF.

    lo_object->get_attribute_type(
      EXPORTING  p_name              = i_root
      RECEIVING  p_descr_ref         = lo_found
      EXCEPTIONS attribute_not_found = 1
                 OTHERS              = 2 ).
    IF sy-subrc = 0.
      ro_descr = lo_found.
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
        lv_kw    = ls_stmt-kw.
        lv_chain = lv_kw.
        lv_from  = 2.
      ENDIF.
      lv_open = xsdbool( ls_stmt-term = ',' ).

      IF is_declaration( lv_kw ) = abap_true
        AND lines( ls_stmt-toks ) >= lv_from
        AND ls_stmt-toks[ lv_from ]-str = i_root.
        ro_descr = from_tokens( it_tok  = ls_stmt-toks
                                i_from  = lv_from
                                is_unit = is_unit ).
        RETURN.
      ENDIF.

      "DATA( x ) = ... anywhere in the statement: the name is inside the
      "token, or in the one after it when the scanner split them
      LOOP AT ls_stmt-toks INTO DATA(ls_tok).
        DATA(lv_at) = sy-tabix.
        DATA(lv_name) = inline_name( ls_tok-str ).
        IF lv_name IS INITIAL.
          CONTINUE.
        ENDIF.
        IF lv_name = '?' AND lv_at < lines( ls_stmt-toks ).
          lv_name = ls_stmt-toks[ lv_at + 1 ]-str.
          REPLACE ALL OCCURRENCES OF ')' IN lv_name WITH ``.
        ENDIF.
        IF lv_name <> i_root.
          CONTINUE.
        ENDIF.
        "everything after the assignment is the expression
        DATA(lv_eq) = 0.
        DO lines( ls_stmt-toks ) TIMES.
          IF sy-index > lv_at AND ls_stmt-toks[ sy-index ]-str = '='.
            lv_eq = sy-index.
            EXIT.
          ENDIF.
        ENDDO.
        IF lv_eq = 0.
          EXIT.
        ENDIF.
        ro_descr = from_expression(
          i_text  = mo_stmt->text_of( it_tok = ls_stmt-toks i_from = lv_eq + 1 )
          is_unit = is_unit ).
        RETURN.
      ENDLOOP.

    ENDLOOP.

  ENDMETHOD.


  METHOD inline_name.

    IF i_str CP 'DATA(*'.
      rv_name = substring( val = i_str off = 5 ).
    ELSEIF i_str CP 'FINAL(*'.
      rv_name = substring( val = i_str off = 6 ).
    ELSE.
      RETURN.
    ENDIF.

    REPLACE ALL OCCURRENCES OF ')' IN rv_name WITH ``.
    CONDENSE rv_name NO-GAPS.

    "the scanner wrote "DATA(" and put the name in the next token - say so
    "rather than answer with a name that is not there
    IF rv_name IS INITIAL.
      rv_name = '?'.
    ENDIF.

  ENDMETHOD.


  METHOD from_expression.

    DATA: lv_class  TYPE string,
          lv_method TYPE string.

    DATA(lv_text) = condense( i_text ).

    "NEW cls( )->meth( ): the value is what METH hands back
    FIND PCRE '^NEW\s+([\w/]+)\s*\(.*\)\s*->\s*([\w~/]+)\s*\('
      IN lv_text IGNORING CASE SUBMATCHES lv_class lv_method.
    IF sy-subrc = 0.
      ro_descr = returning_type( i_class  = to_upper( lv_class )
                                 i_method = to_upper( lv_method ) ).
      RETURN.
    ENDIF.

    "NEW cls( ) and nothing after it: the value is the object made
    IF NOT lv_text CS '->'.
      FIND PCRE '^NEW\s+([\w/]+)\s*\(' IN lv_text IGNORING CASE
        SUBMATCHES lv_class.
      IF sy-subrc = 0.
        ro_descr = by_name( to_upper( lv_class ) ).
        RETURN.
      ENDIF.
    ENDIF.

    "cls=>meth( )
    FIND PCRE '^([\w/]+)\s*=>\s*([\w~/]+)\s*\('
      IN lv_text IGNORING CASE SUBMATCHES lv_class lv_method.
    IF sy-subrc = 0.
      ro_descr = returning_type( i_class  = to_upper( lv_class )
                                 i_method = to_upper( lv_method ) ).
      RETURN.
    ENDIF.

    "obj->meth( ): the class is the one OBJ holds
    DATA lv_recv TYPE string.
    FIND PCRE '^([\w/<>]+)\s*->\s*([\w~/]+)\s*\('
      IN lv_text IGNORING CASE SUBMATCHES lv_recv lv_method.
    IF sy-subrc = 0.
      ro_descr = returning_type(
        i_class  = receiver_class( i_name  = to_upper( lv_recv )
                                   is_unit = is_unit )
        i_method = to_upper( lv_method ) ).
    ENDIF.

  ENDMETHOD.


  METHOD returning_type.

    IF i_class IS INITIAL OR i_method IS INITIAL.
      RETURN.
    ENDIF.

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

    DATA ls_method TYPE abap_methdescr.
    DATA lv_found TYPE abap_bool.

    READ TABLE lo_object->methods INTO ls_method WITH KEY name = i_method.
    IF sy-subrc = 0.
      lv_found = abap_true.
    ELSE.
      "a method taken from an interface is listed as IF_X~METH
      DATA(lv_mask) = |*~{ i_method }|.
      LOOP AT lo_object->methods INTO ls_method WHERE name CP lv_mask.
        lv_found = abap_true.
        EXIT.
      ENDLOOP.
    ENDIF.
    IF lv_found = abap_false.
      RETURN.
    ENDIF.

    READ TABLE ls_method-parameters INTO DATA(ls_param)
      WITH KEY parm_kind = cl_abap_objectdescr=>returning.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    lo_object->get_method_parameter_type(
      EXPORTING  p_method_name       = ls_method-name
                 p_parameter_name    = ls_param-name
      RECEIVING  p_descr_ref         = DATA(lo_ret)
      EXCEPTIONS parameter_not_found = 1
                 method_not_found    = 2
                 OTHERS              = 3 ).
    IF sy-subrc = 0.
      ro_descr = lo_ret.
    ENDIF.

  ENDMETHOD.


  METHOD receiver_class.

    DATA(lo_descr) = root_descr( i_root = i_name is_unit = is_unit ).
    IF lo_descr IS NOT BOUND.
      RETURN.
    ENDIF.

    TRY.
        rv_class = CAST cl_abap_objectdescr( lo_descr )->get_relative_name( ).
      CATCH cx_sy_move_cast_error.
    ENDTRY.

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

      lv_i = lv_i + 1.
    ENDWHILE.

    IF lv_type IS INITIAL.
      RETURN.
    ENDIF.

    ro_descr = type_by_name( i_type = lv_type is_unit = is_unit ).
    IF ro_descr IS NOT BOUND OR lv_table = abap_false.
      RETURN.
    ENDIF.

    DATA lo_line TYPE REF TO cl_abap_datadescr.
    TRY.
        lo_line = CAST cl_abap_datadescr( ro_descr ).
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.

    TRY.
        ro_descr = cl_abap_tabledescr=>create( p_line_type = lo_line ).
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

    IF i_type IS INITIAL.
      RETURN.
    ENDIF.

    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = i_type
      RECEIVING  p_descr_ref    = DATA(lo_type)
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc = 0.
      ro_descr = lo_type.
    ENDIF.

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
