CLASS zcl_smd_appl DEFINITION PUBLIC CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES:

           BEGIN OF var_table,
             step          TYPE i,
             stack         TYPE i,
             program(40)   TYPE c,
             eventtype(30) TYPE c,
             eventname(61) TYPE c,
             "which run of that routine the value belongs to - the same routine
             "called twice at the same stack level is two activations, and its
             "locals must not share a history
             activation    TYPE i,
             first         TYPE xfeld,
             is_appear     TYPE xfeld,
             del           TYPE xfeld,
             leaf          TYPE string,
             name(1000)               ,
             path          TYPE string,
             short         TYPE string,
             key           TYPE salv_de_node_key,
             parent        TYPE string,
             cl_leaf       TYPE int4,
             ref           TYPE REF TO data,
             type          TYPE string,
             instance      TYPE string,
             objname       TYPE string,
             done          TYPE xfeld,
             "delta storage for table history: ref holds only the changed block
             is_delta      TYPE xfeld, "'X' = ref contains replacement rows, not the full table
             delta_from    TYPE i,     "1-based row index where the old block is replaced
             delta_del     TYPE i,     "number of old rows removed at delta_from
           END OF var_table,

           variables TYPE STANDARD TABLE OF var_table WITH NON-UNIQUE DEFAULT KEY
                     WITH NON-UNIQUE SORTED KEY by_name COMPONENTS name,

           BEGIN OF var_table_temp,
             step          TYPE i,
             line          TYPE tpda_sc_line,
             stack         TYPE i,
             eventtype(30) TYPE c,
             eventname(61) TYPE c,
             name          TYPE string,
             value         TYPE string,
             first         TYPE xfeld,
             is_appear     TYPE xfeld,
             del           TYPE xfeld,
             program(40)   TYPE c,
             leaf          TYPE string,
             path          TYPE string,
             type          TYPE string,
             instance      TYPE string,
             objname       TYPE string,
             ref           TYPE REF TO data,
           END OF var_table_temp,

           BEGIN OF var_table_h,
             step          TYPE i,
             program(40)   TYPE c,
             eventtype(30) TYPE c,
             eventname(61) TYPE c,
             leaf          TYPE string,
             name          TYPE string,
             path          TYPE string,
             parent        TYPE string,
             short         TYPE string,
             cl_leaf       TYPE int4,  "?
             ref           TYPE REF TO data,
             tree          TYPE REF TO zcl_smd_rtti_tree,
             time          LIKE sy-uname,
           END OF var_table_h,

           BEGIN OF t_obj,
             name       TYPE string,
             alv_viewer TYPE REF TO zcl_smd_table_viewer,
           END OF t_obj,

           BEGIN OF t_popup,
             parent TYPE REF TO cl_gui_dialogbox_container,
             child  TYPE REF TO cl_gui_dialogbox_container,
           END OF t_popup,

           BEGIN OF t_classes_types,
             name TYPE string,
             full TYPE string,
             type TYPE char1,
             key  TYPE salv_de_node_key,
           END OF t_classes_types,

           BEGIN OF t_lang,
             spras(4),
             sptxt    TYPE sptxt,
           END OF t_lang,

           BEGIN OF t_stack,
             step       TYPE i,
             "stackpointer TYPE tpda_stack_pointer,
             stacklevel TYPE tpda_stack_level,
             line       TYPE tpda_sc_line,
             eventtype  TYPE tpda_event_type,
             eventname  TYPE tpda_event,
             program    TYPE tpda_program,
             include    TYPE tpda_include,
           END OF t_stack,
           tt_stack TYPE STANDARD TABLE OF t_stack WITH DEFAULT KEY,

           BEGIN OF t_step_counter,
             step       TYPE i,
             stacklevel TYPE tpda_stack_level,
             activation TYPE i,
             line       TYPE tpda_sc_line,
             eventtype  TYPE string,
             eventname  TYPE string,
             first      TYPE xfeld,
             last       TYPE xfeld,
             program    TYPE tpda_program,
             include    TYPE tpda_include,
             time       LIKE sy-uzeit,
             total_ms   TYPE i,
             advance_ms TYPE i,
             editor_ms  TYPE i,
             slider_ms  TYPE i,
             vars_ms    TYPE i,
             other_ms   TYPE i,
             timed      TYPE abap_bool,
             from_inc   TYPE tpda_include,
             from_line  TYPE tpda_sc_line,
             read_mode  TYPE c LENGTH 8,
             reads      TYPE i,
             hot_name   TYPE string,
             hot_ms     TYPE i,
             hot_struct TYPE abap_bool,
             fetch_ms   TYPE i,
             build_ms   TYPE i,
             walk_ms    TYPE i,
             history_ms TYPE i,
             compare_ms TYPE i,
             delta_ms   TYPE i,
           END OF t_step_counter,
           tt_steps TYPE STANDARD TABLE OF t_step_counter WITH EMPTY KEY.

    CLASS-DATA: "m_option_icons    TYPE TABLE OF sign_option_icon_s,
                mt_lang           TYPE TABLE OF t_lang,
                mt_obj            TYPE TABLE OF t_obj, "main object table
                mt_popups         TYPE TABLE OF t_popup, "dependents popups
                c_dragdropalv     TYPE REF TO cl_dragdrop,
                is_mermaid_active TYPE xfeld.

    "CLASS-DATA: mt_sel TYPE TABLE OF selection_display.


    CLASS-METHODS:
      init_icons_table,
      init_lang,
      check_mermaid,
      open_int_table IMPORTING it_tab    TYPE ANY TABLE OPTIONAL
                               it_ref    TYPE REF TO data OPTIONAL
                               i_name    TYPE string
                               io_window TYPE REF TO zcl_smd_window.

ENDCLASS.

CLASS zcl_smd_appl IMPLEMENTATION.

  METHOD init_icons_table.

    zcl_smd_sel_opt=>m_option_icons = VALUE #(
     ( sign = space option = space  icon_name = icon_led_inactive )
     ( sign = 'I'   option = 'EQ'   icon_name = icon_equal_green )
     ( sign = 'I'   option = 'NE'   icon_name = icon_not_equal_green )
     ( sign = 'I'   option = 'LT'   icon_name = icon_less_green )
     ( sign = 'I'   option = 'LE'   icon_name = icon_less_equal_green )
     ( sign = 'I'   option = 'GT'   icon_name = icon_greater_green )
     ( sign = 'I'   option = 'GE'   icon_name = icon_greater_equal_green )
     ( sign = 'I'   option = 'CP'   icon_name = icon_pattern_include_green )
     ( sign = 'I'   option = 'NP'   icon_name = icon_pattern_exclude_green )
     ( sign = 'I'   option = 'BT'   icon_name = icon_interval_include_green )
     ( sign = 'I'   option = 'NB'   icon_name = icon_interval_exclude_green )
     ( sign = 'E'   option = 'EQ'   icon_name = icon_equal_red )
     ( sign = 'E'   option = 'NE'   icon_name = icon_not_equal_red )
     ( sign = 'E'   option = 'LT'   icon_name = icon_less_red )
     ( sign = 'E'   option = 'LE'   icon_name = icon_less_equal_red )
     ( sign = 'E'   option = 'GT'   icon_name = icon_greater_red )
     ( sign = 'E'   option = 'GE'   icon_name = icon_greater_equal_red )
     ( sign = 'E'   option = 'CP'   icon_name = icon_pattern_include_red )
     ( sign = 'E'   option = 'NP'   icon_name = icon_pattern_exclude_red )
     ( sign = 'E'   option = 'BT'   icon_name = icon_interval_include_red )
     ( sign = 'E'   option = 'NB'   icon_name = icon_interval_exclude_red ) ).

  ENDMETHOD.

  METHOD init_lang.
    "ladatum/lauzeit are selected too: ORDER BY on columns missing from the
    "field list fails the strict-mode syntax check on newer releases
    SELECT c~spras t~sptxt c~ladatum c~lauzeit
      INTO CORRESPONDING FIELDS OF TABLE mt_lang
      FROM t002c AS c
      INNER JOIN t002t AS t
      ON c~spras = t~sprsl
      WHERE t~spras = sy-langu
      ORDER BY c~ladatum DESCENDING c~lauzeit DESCENDING.
  ENDMETHOD.

  METHOD check_mermaid.

    CALL FUNCTION 'SEO_CLASS_EXISTENCE_CHECK'
      EXPORTING
        clskey        = 'ZCL_WD_GUI_MERMAID_JS_DIAGRAM '
      EXCEPTIONS
        not_specified = 1
        not_existing  = 2
        is_interface  = 3
        no_text       = 4
        inconsistent  = 5
        OTHERS        = 6.

    IF sy-subrc = 0.
      is_mermaid_active = abap_true.
    ENDIF.

  ENDMETHOD.

  METHOD open_int_table.

    DATA r_tab TYPE REF TO data.
    IF it_ref IS BOUND.
      r_tab = it_ref.
    ELSE.
      GET REFERENCE OF it_tab INTO r_tab.
    ENDIF.
    APPEND INITIAL LINE TO zcl_smd_appl=>mt_obj ASSIGNING FIELD-SYMBOL(<obj>).
    <obj>-alv_viewer = NEW #(  i_additional_name = i_name ir_tab = r_tab io_window = io_window ).
    <obj>-alv_viewer->mo_sel->raise_selection_done( ).

  ENDMETHOD.

ENDCLASS.
