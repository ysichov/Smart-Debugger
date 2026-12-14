"! A SELECT of the inspected program, read again against the database.
"!
"! The static derivation stops at a read: the rows it returned are not in
"! the source. This class takes the statement apart - the tables it reads,
"! the join it reads them over, the conditions of its WHERE - puts the
"! recorded values of the host variables into those conditions, and runs
"! the read once more, so the rows can be looked at.
"!
"! It is the read of the moment the recording was at, not the read the
"! program made: the table may have changed since. Nothing is written.
CLASS zcl_smd_sql DEFINITION
  PUBLIC
  CREATE PUBLIC.

  PUBLIC SECTION.

    "What a name of the FROM clause stands for in the dictionary.
    TYPES tv_kind TYPE c LENGTH 1.

    CONSTANTS: c_kind_table TYPE tv_kind VALUE 'T',
               c_kind_view  TYPE tv_kind VALUE 'V',
               c_kind_cds   TYPE tv_kind VALUE 'C'.

    "! How many rows one replay brings back at most.
    CONSTANTS c_max_rows TYPE i VALUE 500.

    "A host variable and what it held in the recording.
    TYPES: BEGIN OF ts_val,
             name  TYPE string,
             value TYPE string,
             known TYPE abap_bool,
             "the names the walk followed to look the value up
             chain TYPE string,
           END OF ts_val,
           tt_val TYPE STANDARD TABLE OF ts_val WITH EMPTY KEY.

    "One column of the result: the name it carries in the result
    "structure, and how the database is asked for it.
    TYPES: BEGIN OF ts_field,
             comp TYPE string,
             sql  TYPE string,
           END OF ts_field,
           tt_field TYPE STANDARD TABLE OF ts_field WITH EMPTY KEY.

    "One condition of the WHERE, as the selector shows it.
    TYPES: BEGIN OF ts_cond,
             comp  TYPE string,   " the column in the result structure
             sql   TYPE string,   " alias~field, as the database knows it
             sign  TYPE string,   " I or E, as a select-option has it
             opt   TYPE string,   " EQ, NE, GT, GE, LT, LE, BT, CP, LK
             low   TYPE string,
             high  TYPE string,
             host  TYPE string,   " the host variable it came from
             chain TYPE string,   " the names the value was looked up under
             known TYPE abap_bool, " its value was in the recording
           END OF ts_cond,
           tt_cond TYPE STANDARD TABLE OF ts_cond WITH EMPTY KEY.

    "One read, taken apart.
    TYPES: BEGIN OF ts_query,
             from   TYPE string,        " the FROM clause, join and all
             tables TYPE string_table,  " the tables it names
             alias  TYPE string,        " the alias of the first table
             fields TYPE tt_field,
             "the columns the statement itself asks for, as the result
             "structure names them. Empty when it reads them all
             sel    TYPE string_table,
             select_all TYPE abap_bool,
             filter_cols TYPE string_table,
             conds  TYPE tt_cond,
             "the part of the WHERE that is not one column against one
             "value - kept word for word and always ANDed in
             extra  TYPE string,
             ok     TYPE abap_bool,
             err    TYPE string,
           END OF ts_query.

    "! Takes one SELECT apart. IT_TOK is the statement as the scanner read
    "! it, one token per row; IT_VAL the values of the host variables.
    "! A read that cannot be replayed comes back with OK = false and ERR
    "! saying why - nothing is guessed in its place.
    CLASS-METHODS parse
      IMPORTING it_tok          TYPE string_table
                it_val          TYPE tt_val OPTIONAL
      RETURNING VALUE(rs_query) TYPE ts_query.

    "! The distinct host variables of the WHERE clause, in source order.
    CLASS-METHODS where_hosts
      IMPORTING it_tok TYPE string_table
      RETURNING VALUE(rt_names) TYPE string_table.

    "! Columns to show in the row preview, including the WHERE fields.
    CLASS-METHODS preview_columns
      IMPORTING is_query TYPE ts_query
      RETURNING VALUE(rt_columns) TYPE string_table.

    "! What the name stands for in the dictionary, blank when nothing.
    CLASS-METHODS kind_of
      IMPORTING i_name         TYPE tabname
      RETURNING VALUE(rv_kind) TYPE tv_kind.

    "! The result structure of the query and its column list. Fills
    "! CS_QUERY-FIELDS; clears OK and sets ERR when a table is unknown.
    CLASS-METHODS row_table
      CHANGING  cs_query      TYPE ts_query
      RETURNING VALUE(rr_tab) TYPE REF TO data.

    "! The conditions written as one WHERE, the extra part ANDed in.
    CLASS-METHODS where_of
      IMPORTING it_cond         TYPE tt_cond
                i_extra         TYPE string OPTIONAL
      RETURNING VALUE(rv_where) TYPE string.

    "! Runs the read. EV_ERROR carries what the database said; it is not
    "! swallowed and the table is left as it was.
    CLASS-METHODS read
      IMPORTING is_query TYPE ts_query
                i_where  TYPE string
                i_rows   TYPE i DEFAULT c_max_rows
      EXPORTING ev_count TYPE i
                ev_error TYPE string
      CHANGING  cr_tab   TYPE REF TO data.

  PRIVATE SECTION.

    CONSTANTS c_clause TYPE string
      VALUE ' WHERE INTO UP GROUP ORDER HAVING FOR APPENDING BYPASSING CLIENT CONNECTION '.

    "! The token at I_INDEX, in upper case, empty beyond the end.
    CLASS-METHODS tok
      IMPORTING it_tok        TYPE string_table
                i_index       TYPE i
      RETURNING VALUE(rv_tok) TYPE string.

    "! True when the token opens a clause of its own - that is where the
    "! FROM and the WHERE end.
    CLASS-METHODS is_clause
      IMPORTING i_tok         TYPE string
      RETURNING VALUE(rv_yes) TYPE abap_bool.

    "! The host variable a token stands for, empty when it is none.
    CLASS-METHODS host_of
      IMPORTING it_tok         TYPE string_table
                i_index        TYPE i
      EXPORTING ev_next        TYPE i
      RETURNING VALUE(rv_name) TYPE string.

    "! The value a literal token stands for - a character literal without
    "! its quotes, a number as it is written. EV_YES tells a literal from a
    "! name, so that an empty literal is not read as none.
    CLASS-METHODS lit_of
      IMPORTING i_tok           TYPE string
      EXPORTING ev_yes          TYPE abap_bool
      RETURNING VALUE(rv_value) TYPE string.

    "! The value of a host variable over the recording.
    CLASS-METHODS val_of
      IMPORTING it_val          TYPE tt_val
                i_name          TYPE string
      EXPORTING ev_known        TYPE abap_bool
                ev_chain        TYPE string
      RETURNING VALUE(rv_value) TYPE string.

    "! The comparison written as a select-option code, empty when the
    "! operator is none this class can carry.
    CLASS-METHODS opt_of
      IMPORTING i_tok         TYPE string
      RETURNING VALUE(rv_opt) TYPE string.

    "! A component name for ALIAS~FIELD that is unique in the result.
    CLASS-METHODS comp_name
      IMPORTING it_field       TYPE tt_field
                i_alias        TYPE string
                i_field        TYPE string
                i_single       TYPE abap_bool
      RETURNING VALUE(rv_name) TYPE string.

    "! One condition written out, empty when it carries no value.
    CLASS-METHODS part_of
      IMPORTING is_cond        TYPE ts_cond
      RETURNING VALUE(rv_part) TYPE string.

    "! An ABAP pattern as the database spells it.
    CLASS-METHODS like_of
      IMPORTING i_value        TYPE string
      RETURNING VALUE(rv_text) TYPE string.

    "! A value as the database wants to read it in a dynamic WHERE.
    CLASS-METHODS quoted
      IMPORTING i_value         TYPE string
      RETURNING VALUE(rv_text)  TYPE string.

ENDCLASS.



CLASS zcl_smd_sql IMPLEMENTATION.


  METHOD tok.

    READ TABLE it_tok INTO DATA(lv_tok) INDEX i_index.
    IF sy-subrc = 0.
      rv_tok = to_upper( condense( lv_tok ) ).
    ENDIF.

  ENDMETHOD.


  METHOD is_clause.

    rv_yes = COND abap_bool( WHEN i_tok IS NOT INITIAL AND c_clause CS | { i_tok } | THEN abap_true ELSE abap_false ).

  ENDMETHOD.


  METHOD kind_of.

    DATA: lv_class TYPE dd02l-tabclass,
          lv_appl  TYPE dd02l-applclass.

    SELECT SINGLE tabclass applclass INTO (lv_class, lv_appl)
      FROM dd02l
      WHERE tabname = i_name.
    CHECK sy-subrc = 0.

    CASE lv_class.
      WHEN 'TRANSP' OR 'CLUSTER' OR 'POOL'.
        rv_kind = c_kind_table.
      WHEN 'VIEW'.
        rv_kind = COND #( WHEN lv_appl = 'SDGV' THEN c_kind_cds ELSE c_kind_view ).
    ENDCASE.

  ENDMETHOD.


  METHOD host_of.

    ev_next = i_index.
    DATA(lv_tok) = tok( it_tok = it_tok i_index = i_index ).
    IF lv_tok = '@'.
      rv_name = tok( it_tok = it_tok i_index = i_index + 1 ).
      ev_next = i_index + 1.
    ELSEIF lv_tok CS '@'.
      rv_name = lv_tok.
      REPLACE ALL OCCURRENCES OF '@' IN rv_name WITH ``.
    ENDIF.

  ENDMETHOD.


  METHOD lit_of.

    CLEAR: ev_yes, rv_value.
    DATA(lv_tok) = condense( i_tok ).
    DATA(lv_len) = strlen( lv_tok ).
    CHECK lv_len > 0.

    "a character literal carries its value between quotes, and a quote of
    "the value itself is written twice. PART_OF puts the quotes back the
    "way the database wants them, so what is kept here is the value.
    IF lv_len >= 2 AND lv_tok(1) = `'`
      AND substring( val = lv_tok off = lv_len - 1 len = 1 ) = `'`.
      rv_value = substring( val = lv_tok off = 1 len = lv_len - 2 ).
      REPLACE ALL OCCURRENCES OF `''` IN rv_value WITH `'`.
      "PART_OF reads an empty LOW as no condition at all, and a condition
      "quietly dropped reads the table wider than the program read it. An
      "empty literal is left to the caller to refuse out loud.
      ev_yes = COND abap_bool( WHEN rv_value IS NOT INITIAL THEN abap_true ELSE abap_false ).
      RETURN.
    ENDIF.

    "a whole number stands for itself
    IF lv_tok CO '0123456789'
      OR ( lv_len > 1 AND lv_tok(1) = '-'
           AND substring( val = lv_tok off = 1 ) CO '0123456789' ).
      ev_yes = abap_true.
      rv_value = lv_tok.
    ENDIF.

  ENDMETHOD.


  METHOD val_of.

    CLEAR: ev_known, ev_chain.
    READ TABLE it_val INTO DATA(ls_val) WITH KEY name = to_upper( i_name ).
    IF sy-subrc = 0.
      rv_value = ls_val-value.
      ev_known = ls_val-known.
      ev_chain = ls_val-chain.
    ENDIF.

  ENDMETHOD.


  METHOD opt_of.

    rv_opt = SWITCH string( i_tok
      WHEN '=' OR 'EQ' THEN 'EQ'
      WHEN '<>' OR '><' OR 'NE' THEN 'NE'
      WHEN '>' OR 'GT' THEN 'GT'
      WHEN '>=' OR '=>' OR 'GE' THEN 'GE'
      WHEN '<' OR 'LT' THEN 'LT'
      WHEN '<=' OR '=<' OR 'LE' THEN 'LE'
      WHEN 'LIKE' THEN 'LK' ).

  ENDMETHOD.


  METHOD comp_name.

    rv_name = COND string( WHEN i_single = abap_true OR i_alias IS INITIAL
                           THEN i_field
                           ELSE |{ i_alias }_{ i_field }| ).
    rv_name = to_upper( rv_name ).
    IF strlen( rv_name ) > 30.
      rv_name = rv_name(30).
    ENDIF.

    "two tables of one join can carry the same column, and a cut name can
    "meet another - the result structure needs them apart
    DATA(lv_try) = rv_name.
    DATA(lv_nr) = 1.
    WHILE line_exists( it_field[ comp = lv_try ] ).
      lv_nr = lv_nr + 1.
      DATA(lv_tag) = |{ lv_nr }|.
      DATA(lv_cut) = 30 - strlen( lv_tag ).
      lv_try = COND string( WHEN strlen( rv_name ) > lv_cut
                            THEN |{ rv_name(lv_cut) }{ lv_tag }|
                            ELSE |{ rv_name }{ lv_tag }| ).
    ENDWHILE.
    rv_name = lv_try.

  ENDMETHOD.


  METHOD quoted.

    rv_text = i_value.
    REPLACE ALL OCCURRENCES OF `'` IN rv_text WITH `''`.
    rv_text = |'{ rv_text }'|.

  ENDMETHOD.


  METHOD parse.

    DATA: ls_field TYPE ts_field,
          lv_host  TYPE string,
          lv_value TYPE string,
          lv_known TYPE abap_bool,
          lv_skip  TYPE i.

    "FOR ALL ENTRIES rests on a table the recording holds row by row; the
    "read cannot be put back together from one set of values
    LOOP AT it_tok INTO DATA(lv_any).
      IF to_upper( lv_any ) = 'ENTRIES'.
        rs_query-err = `the read uses FOR ALL ENTRIES - it cannot be replayed`.
        RETURN.
      ENDIF.
    ENDLOOP.

    "the FROM clause: everything up to the next clause of its own, join
    "and all. The tables and their aliases are picked out of it on the way
    DATA(lv_i) = 1.
    DATA(lv_from) = 0.
    DATA(lv_count) = lines( it_tok ).
    WHILE lv_i <= lv_count.
      IF tok( it_tok = it_tok i_index = lv_i ) = 'FROM'.
        lv_from = lv_i.
        EXIT.
      ENDIF.
      lv_i = lv_i + 1.
    ENDWHILE.
    IF lv_from = 0.
      rs_query-err = `the statement names no table`.
      RETURN.
    ENDIF.

    DATA lt_from TYPE string_table.
    DATA lt_alias TYPE string_table.
    lv_i = lv_from + 1.
    WHILE lv_i <= lv_count.
      DATA(lv_tok) = tok( it_tok = it_tok i_index = lv_i ).
      IF is_clause( lv_tok ) = abap_true.
        EXIT.
      ENDIF.
      APPEND lv_tok TO lt_from.
      lv_i = lv_i + 1.
    ENDWHILE.
    DATA(lv_where) = lv_i.

    "a table stands right after FROM or JOIN; an alias right after it,
    "with or without the AS
    DATA(lv_j) = 1.
    WHILE lv_j <= lines( lt_from ).
      DATA(lv_prev) = COND string( WHEN lv_j = 1 THEN `FROM`
                                   ELSE lt_from[ lv_j - 1 ] ).
      IF lv_j = 1 OR lv_prev = 'JOIN'.
        DATA(lv_tab) = lt_from[ lv_j ].
        APPEND lv_tab TO rs_query-tables.
        DATA(lv_alias) = lv_tab.
        IF lv_j + 1 <= lines( lt_from ).
          DATA(lv_next) = lt_from[ lv_j + 1 ].
          IF lv_next = 'AS' AND lv_j + 2 <= lines( lt_from ).
            lv_alias = lt_from[ lv_j + 2 ].
            lv_j = lv_j + 2.
          ELSEIF lv_next <> 'ON' AND lv_next <> 'INNER' AND lv_next <> 'LEFT'
             AND lv_next <> 'RIGHT' AND lv_next <> 'OUTER' AND lv_next <> 'JOIN'
             AND lv_next <> 'CROSS'.
            lv_alias = lv_next.
            lv_j = lv_j + 1.
          ENDIF.
        ENDIF.
        APPEND lv_alias TO lt_alias.
      ENDIF.
      lv_j = lv_j + 1.
    ENDWHILE.

    IF rs_query-tables IS INITIAL.
      rs_query-err = `the statement names no table`.
      RETURN.
    ENDIF.
    rs_query-from  = concat_lines_of( table = lt_from sep = ` ` ).
    rs_query-alias = lt_alias[ 1 ].

    "the result keeps every column of every table it reads: the read of
    "the program may take a few of them, the window shows the row
    DATA(lv_single) = COND abap_bool( WHEN lines( rs_query-tables ) = 1 THEN abap_true ELSE abap_false ).
    LOOP AT rs_query-tables INTO lv_tab.
      DATA(lv_at) = sy-tabix.
      zcl_smd_rtti=>create_struc_handle( EXPORTING i_tname  = CONV tabname( lv_tab )
                                         IMPORTING e_handle = DATA(lo_struc) ).
      IF lo_struc IS NOT BOUND.
        rs_query-err = |{ lv_tab } is not in the dictionary|.
        CLEAR rs_query-fields.
        RETURN.
      ENDIF.
      DATA(lt_comp) = lo_struc->get_components( ).
      LOOP AT lt_comp INTO DATA(ls_comp).
        CLEAR ls_field.
        ls_field-comp = comp_name( it_field = rs_query-fields
                                   i_alias  = lt_alias[ lv_at ]
                                   i_field  = CONV string( ls_comp-name )
                                   i_single = lv_single ).
        ls_field-sql  = COND string( WHEN lv_single = abap_true
                                     THEN CONV string( ls_comp-name )
                                     ELSE |{ lt_alias[ lv_at ] }~{ ls_comp-name }| ).
        APPEND ls_field TO rs_query-fields.
      ENDLOOP.
    ENDLOOP.

    "the columns the statement itself asks for - what the user sees in
    "the source, and what a short look at the rows should show. A list
    "this parser does not follow (an aggregate, an expression) leaves the
    "set empty, which means every column of the tables
    lv_i = 2.
    WHILE lv_i < lv_from.
      lv_tok = tok( it_tok = it_tok i_index = lv_i ).
      lv_i = lv_i + 1.
      REPLACE ALL OCCURRENCES OF ',' IN lv_tok WITH ``.
      IF lv_tok IS INITIAL OR lv_tok = 'SINGLE' OR lv_tok = 'DISTINCT'.
        CONTINUE.
      ENDIF.
      IF lv_tok = '*' OR lv_tok CS '(' OR lv_tok CS '@' OR lv_tok = 'AS'
        OR lv_tok = 'UP' OR lv_tok = 'TO' OR lv_tok = 'ROWS'.
        rs_query-select_all = COND abap_bool( WHEN lv_tok = '*' AND lv_i = lv_from
                                      AND rs_query-sel IS INITIAL THEN abap_true ELSE abap_false ).
        CLEAR rs_query-sel.
        EXIT.
      ENDIF.
      DATA(lv_col) = lv_tok.
      IF lv_col CS '~'.
        READ TABLE rs_query-fields INTO ls_field WITH KEY sql = lv_col.
      ELSE.
        READ TABLE rs_query-fields INTO ls_field WITH KEY comp = lv_col.
        IF sy-subrc <> 0.
          READ TABLE rs_query-fields INTO ls_field
            WITH KEY sql = |{ rs_query-alias }~{ lv_col }|.
        ENDIF.
      ENDIF.
      IF sy-subrc <> 0.
        CLEAR rs_query-sel.
        EXIT.
      ENDIF.
      APPEND ls_field-comp TO rs_query-sel.
    ENDWHILE.

    "the WHERE. One column against one value becomes a line of the
    "selector; everything else - a bracket, an OR, a subquery, a column
    "against a column - is kept word for word and stays as it was
    IF lv_where <= lv_count
      AND tok( it_tok = it_tok i_index = lv_where ) = 'WHERE'.

      DATA lt_rest TYPE string_table.
      DATA ls_cond TYPE ts_cond.
      DATA(lv_plain) = abap_true.

      lv_i = lv_where + 1.
      WHILE lv_i <= lv_count.
        lv_tok = tok( it_tok = it_tok i_index = lv_i ).
        IF is_clause( lv_tok ) = abap_true.
          EXIT.
        ENDIF.
        IF lv_tok = 'OR' OR lv_tok = '(' OR lv_tok = ')' OR lv_tok = 'NOT'.
          lv_plain = abap_false.
        ENDIF.
        APPEND lv_tok TO lt_rest.
        lv_i = lv_i + 1.
      ENDWHILE.

      IF lv_plain = abap_false.
        "it is not a list of ANDs: the text itself is the condition, with
        "the recorded values put in where host variables stand
        DATA(lv_text) = ``.
        lv_j = 1.
        WHILE lv_j <= lines( lt_rest ).
          lv_host = host_of( EXPORTING it_tok  = lt_rest
                                       i_index = lv_j
                             IMPORTING ev_next = lv_skip ).
          IF lv_host IS NOT INITIAL.
            lv_value = val_of( EXPORTING it_val   = it_val
                                         i_name   = lv_host
                               IMPORTING ev_known = lv_known ).
            IF lv_known = abap_false.
              rs_query-err = |{ lv_host } is not in the recording, and the |
                          && |WHERE is not a list of ANDs - it cannot be replayed|.
              RETURN.
            ENDIF.
            lv_text = |{ lv_text } { quoted( lv_value ) }|.
            lv_j = lv_skip + 1.
            CONTINUE.
          ENDIF.
          lv_col = lt_rest[ lv_j ].
          READ TABLE rs_query-fields INTO ls_field WITH KEY sql = lv_col.
          IF sy-subrc <> 0 AND lv_col NS '~'.
            READ TABLE rs_query-fields INTO ls_field
              WITH KEY sql = |{ rs_query-alias }~{ lv_col }|.
          ENDIF.
          IF sy-subrc = 0.
            APPEND ls_field-comp TO rs_query-filter_cols.
          ENDIF.
          lv_text = |{ lv_text } { lv_col }|.
          lv_j = lv_j + 1.
        ENDWHILE.
        rs_query-extra = condense( lv_text ).
      ELSE.
        lv_j = 1.
        WHILE lv_j <= lines( lt_rest ).
          IF lt_rest[ lv_j ] = 'AND'.
            lv_j = lv_j + 1.
            CONTINUE.
          ENDIF.
          CLEAR ls_cond.
          lv_col = lt_rest[ lv_j ].
          DATA(lv_op) = COND string( WHEN lv_j + 1 <= lines( lt_rest )
                                     THEN lt_rest[ lv_j + 1 ] ).
          ls_cond-opt = opt_of( lv_op ).
          IF ls_cond-opt IS INITIAL OR lv_j + 2 > lines( lt_rest ).
            rs_query-err = |{ lv_col } { lv_op } is a condition this replay |
                        && |does not carry|.
            RETURN.
          ENDIF.
          lv_host = host_of( EXPORTING it_tok  = lt_rest
                                       i_index = lv_j + 2
                             IMPORTING ev_next = lv_skip ).
          DATA(lv_lit) = ``.
          DATA(lv_is_lit) = abap_false.
          IF lv_host IS INITIAL.
            "A literal needs no recording: its value stands in the
            "statement. The token is taken from IT_TOK and not from the
            "upper-cased LT_REST, so 'Clean' is not read again as 'CLEAN'.
            "What is left then is a column against a column, which the
            "selector cannot carry - and dropping the one condition would
            "read the table wider than the program read it.
            READ TABLE it_tok INTO DATA(lv_raw) INDEX lv_where + lv_j + 2.
            lv_lit = lit_of( EXPORTING i_tok  = lv_raw
                             IMPORTING ev_yes = lv_is_lit ).
            IF lv_is_lit = abap_false.
              rs_query-err = |{ lv_col } { lv_op } { lt_rest[ lv_j + 2 ] } does not |
                          && |compare a column with a value of the program|.
              RETURN.
            ENDIF.
          ENDIF.
          ls_cond-sign = 'I'.
          ls_cond-host = lv_host.
          IF lv_is_lit = abap_true.
            ls_cond-low   = lv_lit.
            ls_cond-known = abap_true.
          ELSE.
            ls_cond-low  = val_of( EXPORTING it_val   = it_val
                                             i_name   = lv_host
                                   IMPORTING ev_known = ls_cond-known
                                             ev_chain = ls_cond-chain ).
          ENDIF.
          ls_cond-sql  = lv_col.
          "the column of the condition carries the alias of its table in a
          "join, and nothing in front of it in a plain read
          CLEAR ls_field.
          READ TABLE rs_query-fields INTO ls_field WITH KEY sql = lv_col.
          IF sy-subrc <> 0 AND lv_col NS '~'.
            READ TABLE rs_query-fields INTO ls_field
              WITH KEY sql = |{ rs_query-alias }~{ lv_col }|.
            IF sy-subrc = 0.
              ls_cond-sql = ls_field-sql.
            ENDIF.
          ENDIF.
          IF ls_field IS INITIAL.
            rs_query-err = |{ lv_col } is no column of { rs_query-from }|.
            RETURN.
          ENDIF.
          ls_cond-comp = ls_field-comp.
          APPEND ls_cond TO rs_query-conds.
          APPEND ls_cond-comp TO rs_query-filter_cols.
          lv_j = lv_skip + 1.
        ENDWHILE.
      ENDIF.
    ENDIF.

    rs_query-ok = abap_true.

  ENDMETHOD.


  METHOD where_hosts.

    DATA lv_next TYPE i.
    DATA(lv_index) = 1.
    WHILE lv_index <= lines( it_tok ).
      IF tok( it_tok = it_tok i_index = lv_index ) = 'WHERE'.
        EXIT.
      ENDIF.
      ADD 1 TO lv_index.
    ENDWHILE.

    ADD 1 TO lv_index.
    WHILE lv_index <= lines( it_tok ).
      IF is_clause( tok( it_tok = it_tok i_index = lv_index ) ) = abap_true.
        EXIT.
      ENDIF.
      DATA(lv_host) = host_of( EXPORTING it_tok = it_tok i_index = lv_index
                              IMPORTING ev_next = lv_next ).
      lv_index = lv_next + 1.
      IF lv_host IS NOT INITIAL AND NOT line_exists( rt_names[ table_line = lv_host ] ).
        APPEND lv_host TO rt_names.
      ENDIF.
    ENDWHILE.

  ENDMETHOD.


  METHOD preview_columns.

    rt_columns = is_query-sel.
    IF rt_columns IS INITIAL.
      LOOP AT is_query-fields INTO DATA(ls_field) TO 8.
        APPEND ls_field-comp TO rt_columns.
      ENDLOOP.
    ENDIF.
    LOOP AT is_query-filter_cols INTO DATA(lv_column).
      IF NOT line_exists( rt_columns[ table_line = lv_column ] ).
        APPEND lv_column TO rt_columns.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD row_table.

    DATA lt_comp TYPE abap_component_tab.
    DATA lo_type TYPE REF TO cl_abap_datadescr.

    CLEAR rr_tab.
    LOOP AT cs_query-fields INTO DATA(ls_field).
      SPLIT ls_field-sql AT '~' INTO DATA(lv_alias) DATA(lv_name).
      IF lv_name IS INITIAL.
        lv_name = ls_field-sql.
      ENDIF.
      "the column keeps the type its own table gives it
      LOOP AT cs_query-tables INTO DATA(lv_tab).
        zcl_smd_rtti=>create_struc_handle( EXPORTING i_tname  = CONV tabname( lv_tab )
                                           IMPORTING e_handle = DATA(lo_struc) ).
        CHECK lo_struc IS BOUND.
        CLEAR lo_type.
        TRY.
            lo_type ?= lo_struc->get_component_type( CONV abap_compname( to_upper( lv_name ) ) ).
          CATCH cx_root.
            CONTINUE.
        ENDTRY.
        CHECK lo_type IS BOUND.
        APPEND VALUE #( name = ls_field-comp type = lo_type ) TO lt_comp.
        EXIT.
      ENDLOOP.
    ENDLOOP.

    IF lines( lt_comp ) <> lines( cs_query-fields ).
      CLEAR cs_query-ok.
      cs_query-err = `the columns of the read could not be typed`.
      RETURN.
    ENDIF.

    TRY.
        DATA(lo_row) = cl_abap_structdescr=>create( lt_comp ).
        DATA(lo_tab) = cl_abap_tabledescr=>create( p_line_type  = lo_row
                                                   p_table_kind = cl_abap_tabledescr=>tablekind_std
                                                   p_unique     = abap_false ).
        CREATE DATA rr_tab TYPE HANDLE lo_tab.
      CATCH cx_root INTO DATA(lx_err).
        CLEAR cs_query-ok.
        cs_query-err = lx_err->get_text( ).
    ENDTRY.

  ENDMETHOD.


  METHOD where_of.

    "a select-option reads as the included ranges of one column against
    "each other, and the excluded ones taken away from them - so the
    "lines of one column go together, and the columns are ANDed
    DATA lt_col TYPE string_table.
    LOOP AT it_cond INTO DATA(ls_cond).
      READ TABLE lt_col TRANSPORTING NO FIELDS WITH KEY table_line = ls_cond-sql.
      IF sy-subrc <> 0.
        APPEND ls_cond-sql TO lt_col.
      ENDIF.
    ENDLOOP.

    LOOP AT lt_col INTO DATA(lv_col).
      DATA(lv_in) = ``.
      DATA(lv_ex) = ``.
      LOOP AT it_cond INTO ls_cond WHERE sql = lv_col.
        DATA(lv_part) = part_of( ls_cond ).
        CHECK lv_part IS NOT INITIAL.
        IF ls_cond-sign = 'E'.
          lv_ex = COND string( WHEN lv_ex IS INITIAL THEN |NOT ( { lv_part } )|
                               ELSE |{ lv_ex } AND NOT ( { lv_part } )| ).
        ELSE.
          lv_in = COND string( WHEN lv_in IS INITIAL THEN lv_part
                               ELSE |{ lv_in } OR { lv_part }| ).
        ENDIF.
      ENDLOOP.
      DATA(lv_this) = ``.
      IF lv_in IS NOT INITIAL.
        lv_this = |( { lv_in } )|.
      ENDIF.
      IF lv_ex IS NOT INITIAL.
        lv_this = COND string( WHEN lv_this IS INITIAL THEN |( { lv_ex } )|
                               ELSE |{ lv_this } AND ( { lv_ex } )| ).
      ENDIF.
      CHECK lv_this IS NOT INITIAL.
      rv_where = COND string( WHEN rv_where IS INITIAL THEN lv_this
                              ELSE |{ rv_where } AND { lv_this }| ).
    ENDLOOP.

    IF i_extra IS NOT INITIAL.
      rv_where = COND string( WHEN rv_where IS INITIAL THEN i_extra
                              ELSE |{ rv_where } AND ( { i_extra } )| ).
    ENDIF.

  ENDMETHOD.


  METHOD part_of.

    CHECK is_cond-sql IS NOT INITIAL.
    "a condition without a value is not a condition: a read whose host
    "variable the recording never held is read without it, and the window
    "says so - it is not read against an empty value
    CHECK is_cond-low IS NOT INITIAL.

    rv_part = SWITCH string( is_cond-opt
      WHEN 'EQ' THEN |{ is_cond-sql } = { quoted( is_cond-low ) }|
      WHEN 'NE' THEN |{ is_cond-sql } <> { quoted( is_cond-low ) }|
      WHEN 'GT' THEN |{ is_cond-sql } > { quoted( is_cond-low ) }|
      WHEN 'GE' THEN |{ is_cond-sql } >= { quoted( is_cond-low ) }|
      WHEN 'LT' THEN |{ is_cond-sql } < { quoted( is_cond-low ) }|
      WHEN 'LE' THEN |{ is_cond-sql } <= { quoted( is_cond-low ) }|
      WHEN 'BT' THEN |{ is_cond-sql } BETWEEN { quoted( is_cond-low ) } |
                   && |AND { quoted( is_cond-high ) }|
      WHEN 'NB' THEN |NOT ( { is_cond-sql } BETWEEN { quoted( is_cond-low ) } |
                   && |AND { quoted( is_cond-high ) } )|
      WHEN 'LK' THEN |{ is_cond-sql } LIKE { quoted( is_cond-low ) }|
      WHEN 'CP' THEN |{ is_cond-sql } LIKE { quoted( like_of( is_cond-low ) ) }|
      WHEN 'NP' THEN |{ is_cond-sql } NOT LIKE { quoted( like_of( is_cond-low ) ) }| ).

  ENDMETHOD.


  METHOD like_of.

    "the selector is written the way ABAP writes a pattern, the database
    "reads the SQL one
    rv_text = i_value.
    REPLACE ALL OCCURRENCES OF '*' IN rv_text WITH '%'.
    REPLACE ALL OCCURRENCES OF '+' IN rv_text WITH '_'.

  ENDMETHOD.


  METHOD read.

    FIELD-SYMBOLS <lt_tab> TYPE STANDARD TABLE.

    CLEAR: ev_count, ev_error.
    IF cr_tab IS NOT BOUND.
      ev_error = `no result table`.
      RETURN.
    ENDIF.
    ASSIGN cr_tab->* TO <lt_tab>.
    IF sy-subrc <> 0.
      ev_error = `no result table`.
      RETURN.
    ENDIF.
    CLEAR <lt_tab>.

    DATA lt_sel TYPE string_table.
    LOOP AT is_query-fields INTO DATA(ls_field).
      APPEND ls_field-sql TO lt_sel.
    ENDLOOP.
    DATA(lv_from) = is_query-from.

    TRY.
        IF i_where IS INITIAL.
          SELECT (lt_sel) FROM (lv_from) INTO TABLE <lt_tab>
            UP TO i_rows ROWS.                        "#EC CI_NOWHERE
        ELSE.
          SELECT (lt_sel) FROM (lv_from) INTO TABLE <lt_tab>
            UP TO i_rows ROWS WHERE (i_where).
        ENDIF.
        ev_count = lines( <lt_tab> ).
      CATCH cx_sy_dynamic_osql_error INTO DATA(lx_sql).
        ev_error = lx_sql->get_text( ).
      CATCH cx_root INTO DATA(lx_err).
        ev_error = lx_err->get_text( ).
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
