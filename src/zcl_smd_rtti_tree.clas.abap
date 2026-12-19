"! Variables tree of the debugger, on CL_GUI_ALV_TREE.
"!
"! It used to run on CL_SALV_TREE. SALV has no public way to push a single
"! changed row, and the code worked around every change by deleting the node
"! and adding it again - a structural change of the tree on every step, which
"! is what made the control blank out and rebuild itself while stepping.
"! CL_GUI_ALV_TREE exposes the control directly: CHANGE_NODE refreshes one
"! row, FRONTEND_UPDATE sends only what changed, and nothing is rebuilt
"! unless a node really appears or disappears.
"!
"! Two consequences of the control's API shaped this class:
"!   - the outtab must be flat: no REF TO data and no STRING columns. The
"!     value reference therefore lives in MT_VARS (where it was anyway) and
"!     the displayed columns are CHAR.
"!   - nodes are keys (LVC_NKEY), not objects. MT_VARS maps a variable name
"!     to its key and stays the single index; PURGE_NODE keeps it clean.
"! LVC_NKEY and SALV_DE_NODE_KEY are both CHAR 12, so the key kept in the
"! shared ZCL_SMD_APPL=>VAR_TABLE needs no change.
CLASS zcl_smd_rtti_tree DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.

    TYPES: BEGIN OF t_classes_leaf,
             name TYPE string,
             type TYPE char1,
             key  TYPE lvc_nkey,
           END OF t_classes_leaf.

    "the displayed row - flat on purpose, see the class comment
    TYPES: BEGIN OF ts_table,
             kind     TYPE c LENGTH 1,
             value    TYPE c LENGTH 128,
             typename TYPE c LENGTH 60,
             fullname TYPE c LENGTH 132,
             path     TYPE c LENGTH 132,
             instance TYPE c LENGTH 60,
           END OF ts_table.

    TYPES tt_table TYPE STANDARD TABLE OF ts_table WITH NON-UNIQUE DEFAULT KEY.

    DATA: main_node_key   TYPE lvc_nkey,
          "something was added, removed or changed since the last display( )
          m_dirty         TYPE xfeld,
          m_leaf          TYPE string,
          m_locals        TYPE x,
          m_globals       TYPE x,
          m_syst          TYPE x,
          m_class_data    TYPE x,
          m_ldb           TYPE x,
          m_locals_key    TYPE lvc_nkey,
          m_globals_key   TYPE lvc_nkey,
          m_class_key     TYPE lvc_nkey,
          m_syst_key      TYPE lvc_nkey,
          m_ldb_key       TYPE lvc_nkey,
          m_icon          TYPE tv_image,
          mt_vars         TYPE STANDARD TABLE OF zcl_smd_appl=>var_table,
          mt_classes_leaf TYPE TABLE OF t_classes_leaf,
          m_prg_info      TYPE tpda_scr_prg_info,
          mo_debugger     TYPE REF TO zcl_smd_debugger_base,
          m_tree          TYPE REF TO cl_gui_alv_tree.

    METHODS constructor IMPORTING i_header   TYPE clike DEFAULT 'View'
                                  i_type     TYPE xfeld OPTIONAL
                                  i_cont     TYPE REF TO cl_gui_container OPTIONAL
                                  i_debugger TYPE REF TO zcl_smd_debugger_base OPTIONAL.

    METHODS del_variable IMPORTING i_full_name TYPE string
                                   i_state     TYPE xfeld OPTIONAL.

    METHODS clear.

    METHODS add_buttons IMPORTING i_type TYPE xfeld.

    METHODS add_node IMPORTING i_name TYPE string
                               i_icon TYPE tv_image OPTIONAL.

    METHODS add_obj_nodes IMPORTING is_var            TYPE zcl_smd_appl=>var_table
                          RETURNING VALUE(e_root_key) TYPE lvc_nkey.

    METHODS delete_node IMPORTING i_key TYPE lvc_nkey.

    "i_force: send the tree even when nothing changed - for the Refresh button
    METHODS display IMPORTING io_debugger TYPE REF TO zcl_smd_debugger_base OPTIONAL
                              i_force     TYPE xfeld OPTIONAL.

    "paints one variable; replaces the SET_ROW_STYLE loops that the debugger
    "and the window used to run over the whole tree
    METHODS paint_var IMPORTING i_name  TYPE clike
                                i_style TYPE i.
    METHODS reset_styles.

    METHODS traverse
      IMPORTING io_type_descr       TYPE REF TO cl_abap_typedescr
                i_parent_key        TYPE lvc_nkey
                i_rel               TYPE salv_de_node_relation
                is_var              TYPE zcl_smd_appl=>var_table
                ir_up               TYPE REF TO data OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
                i_struc_name        TYPE string OPTIONAL
      RETURNING VALUE(e_root_key)   TYPE lvc_nkey.

    METHODS traverse_struct
      IMPORTING io_type_descr       TYPE REF TO cl_abap_typedescr
                i_parent_key        TYPE lvc_nkey
                i_rel               TYPE salv_de_node_relation
                is_var              TYPE zcl_smd_appl=>var_table
                ir_up               TYPE REF TO data OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
                i_struc_name        TYPE string OPTIONAL
      RETURNING VALUE(e_root_key)   TYPE lvc_nkey.

    METHODS traverse_elem
      IMPORTING io_type_descr       TYPE REF TO cl_abap_typedescr
                i_parent_key        TYPE lvc_nkey
                i_rel               TYPE salv_de_node_relation
                is_var              TYPE zcl_smd_appl=>var_table
                i_value             TYPE any OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
      RETURNING VALUE(e_root_key)   TYPE lvc_nkey.

    METHODS traverse_obj
      IMPORTING i_parent_key        TYPE lvc_nkey
                i_rel               TYPE salv_de_node_relation
                is_var              TYPE zcl_smd_appl=>var_table
                i_value             TYPE any OPTIONAL
                ir_up               TYPE REF TO data OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
      RETURNING VALUE(e_root_key)   TYPE lvc_nkey.

    METHODS traverse_table
      IMPORTING io_type_descr       TYPE REF TO cl_abap_typedescr
                i_parent_key        TYPE lvc_nkey
                i_rel               TYPE salv_de_node_relation
                is_var              TYPE zcl_smd_appl=>var_table
                ir_up               TYPE REF TO data OPTIONAL
                i_parent_calculated TYPE string OPTIONAL
      RETURNING VALUE(e_root_key)   TYPE lvc_nkey.

  PRIVATE SECTION.

    CONSTANTS: BEGIN OF c_kind,
                 struct LIKE cl_abap_typedescr=>kind_struct VALUE cl_abap_typedescr=>kind_struct,
                 table  LIKE cl_abap_typedescr=>kind_table VALUE cl_abap_typedescr=>kind_table,
                 elem   LIKE cl_abap_typedescr=>kind_elem VALUE cl_abap_typedescr=>kind_elem,
                 class  LIKE cl_abap_typedescr=>kind_class VALUE cl_abap_typedescr=>kind_class,
                 intf   LIKE cl_abap_typedescr=>kind_intf VALUE cl_abap_typedescr=>kind_intf,
                 ref    LIKE cl_abap_typedescr=>kind_ref VALUE cl_abap_typedescr=>kind_ref,
               END OF c_kind.

    "the control keeps a reference to it, so it has to be an attribute
    DATA mt_outtab TYPE tt_table.

    DATA ms_hdr TYPE treev_hhdr.
    "folders to open at the next display - filled when they are created
    DATA mt_expand TYPE lvc_t_nkey.
    "cl_gui_alv_tree has no toolbar object of its own, so the buttons get
    "their own control above the tree - the same way the main window does it
    DATA mo_splitter TYPE REF TO cl_gui_splitter_container.
    DATA mo_toolbar TYPE REF TO cl_gui_toolbar.

    "deletes a node with its whole subtree and drops all their keys from
    "mt_vars/mt_classes_leaf, so no stale key is left behind
    METHODS purge_node IMPORTING i_key TYPE lvc_nkey.

    "! Node key of a variable. mt_vars is the index - there is no tree walk
    "! any more; without an entry there is no node.
    METHODS find_var_node IMPORTING i_name       TYPE clike
                          RETURNING VALUE(r_key) TYPE lvc_nkey.

    METHODS map_rel IMPORTING i_rel        TYPE salv_de_node_relation
                    RETURNING VALUE(r_rel) TYPE i.

    METHODS insert_node IMPORTING i_parent     TYPE lvc_nkey
                                  i_rel        TYPE i
                                  is_row       TYPE ts_table
                                  i_text       TYPE lvc_value
                                  i_icon       TYPE tv_image OPTIONAL
                                  i_folder     TYPE abap_bool DEFAULT abap_false
                                  i_style      TYPE i DEFAULT 0
                        RETURNING VALUE(r_key) TYPE lvc_nkey.

    METHODS update_node IMPORTING i_key  TYPE lvc_nkey
                                  is_row TYPE ts_table
                                  i_text TYPE lvc_value.

    "! The part all three traversals share: resolve the parent, find the
    "! node of this variable and decide between keeping it, refreshing its
    "! row and replacing it; then record it in mt_vars.
    "! What "unchanged" means differs per kind, hence the two switches:
    "! a structure compares only its type (its components report
    "! themselves), a table only its content (every clone has a freshly
    "! generated type name), an element both.
    METHODS upsert_node
      IMPORTING is_var        TYPE zcl_smd_appl=>var_table
                i_parent_key  TYPE lvc_nkey
                i_rel         TYPE salv_de_node_relation
                is_row        TYPE ts_table
                i_text        TYPE lvc_value
                i_icon        TYPE tv_image OPTIONAL
                ir_ref        TYPE REF TO data OPTIONAL
                i_type        TYPE string OPTIONAL
                i_check_type  TYPE abap_bool DEFAULT abap_true
                i_check_value TYPE abap_bool DEFAULT abap_true
                i_folder      TYPE abap_bool DEFAULT abap_true
      RETURNING VALUE(r_key)  TYPE lvc_nkey.

    METHODS build_fcat RETURNING VALUE(rt_fcat) TYPE lvc_t_fcat.

    METHODS hndl_double_click FOR EVENT node_double_click OF cl_gui_alv_tree
      IMPORTING node_key.
    "The node is marked as a folder, the user opens it, but the frontend has
    "no children for it yet: the control asks the backend for them. Without
    "this handler the node simply opens empty - which is why a structure
    "showed nothing until the whole tree was expanded from the backend.
    METHODS hndl_expand_nc FOR EVENT expand_nc OF cl_gui_alv_tree
      IMPORTING node_key.

    METHODS hndl_item_double_click FOR EVENT item_double_click OF cl_gui_alv_tree
      IMPORTING node_key fieldname.

    "! Shows what a variable holds: a table in its own window, a string
    "! in the text viewer. Nothing else can be shown that way, and then
    "! nothing happens - picking the variable is the name column's job,
    "! and the two must not blur into one another again.
    METHODS open_value
      IMPORTING i_node_key TYPE lvc_nkey.

    METHODS hndl_user_command FOR EVENT function_selected OF cl_gui_toolbar
      IMPORTING fcode.

ENDCLASS.



CLASS zcl_smd_rtti_tree IMPLEMENTATION.


  METHOD constructor.

    mo_debugger = i_debugger.

    DATA(lo_tree_cont) = i_cont.
    IF mo_debugger IS BOUND AND i_type = 'L'.
      mo_splitter = NEW #( parent = i_cont rows = 2 columns = 1 ).
      mo_splitter->set_row_height( id = 1 height = 7 ).
      mo_toolbar = NEW #( parent = mo_splitter->get_container( row = 1 column = 1 ) ).
      lo_tree_cont = mo_splitter->get_container( row = 2 column = 1 ).
    ENDIF.

    CREATE OBJECT m_tree
      EXPORTING
        parent              = lo_tree_cont
        node_selection_mode = cl_gui_column_tree=>node_sel_mode_single
        item_selection      = abap_true
        no_html_header      = abap_true
        no_toolbar          = abap_false "standard toolbar for now
      EXCEPTIONS
        OTHERS              = 1.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ms_hdr = VALUE treev_hhdr( heading = i_header width = 30 ).
    DATA(ls_hdr)  = ms_hdr.
    DATA(lt_fcat) = build_fcat( ).

    CALL METHOD m_tree->set_table_for_first_display
      EXPORTING
        is_hierarchy_header = ls_hdr
      CHANGING
        it_outtab           = mt_outtab
        it_fieldcatalog     = lt_fcat.

    add_buttons( i_type ).

    m_tree->set_registered_events( events = VALUE #(
      ( eventid = cl_tree_control_base=>eventid_node_double_click appl_event = space )
      ( eventid = cl_item_tree_control=>eventid_item_double_click appl_event = space )
      ( eventid = cl_tree_control_base=>eventid_expand_no_children appl_event = space ) ) ).
    SET HANDLER hndl_double_click FOR m_tree.
    SET HANDLER hndl_item_double_click FOR m_tree.
    SET HANDLER hndl_expand_nc FOR m_tree.

    "Globals are opt-in, like CLASS-DATA and LDB.

  ENDMETHOD.


  METHOD build_fcat.

    "only what is worth showing - the rest of the row carries identity
    rt_fcat = VALUE #(
      ( fieldname = 'VALUE'    coltext = 'Value'    outputlen = 30
        inttype = 'C' intlen = 128 datatype = 'CHAR' )
      ( fieldname = 'TYPENAME' coltext = 'Type'     scrtext_m = 'Absolute Type' outputlen = 20
        inttype = 'C' intlen = 60  datatype = 'CHAR' )
      ( fieldname = 'INSTANCE' coltext = 'Instance' outputlen = 20
        inttype = 'C' intlen = 60  datatype = 'CHAR' )
      ( fieldname = 'KIND'     tech = abap_true
        inttype = 'C' intlen = 1   datatype = 'CHAR' )
      ( fieldname = 'FULLNAME' tech = abap_true
        inttype = 'C' intlen = 132 datatype = 'CHAR' )
      ( fieldname = 'PATH'     tech = abap_true
        inttype = 'C' intlen = 132 datatype = 'CHAR' ) ).

  ENDMETHOD.


  METHOD add_buttons.

    CHECK mo_toolbar IS BOUND AND i_type = 'L'.

    DATA(lt_buttons) = VALUE ttb_button(
      ( function = 'REFRESH' icon = CONV #( icon_refresh ) quickinfo = 'Load / refresh variables' )
      ( function = 'INITIALS' icon = CONV #( icon_start_viewer ) text = 'Initials' quickinfo = 'Show/hide initial values' )
      ( function = 'LOCALS' icon = CONV #( icon_foreign_trade ) text = 'Locals' quickinfo = 'Show/hide local variables' )
      ( function = 'GLOBALS' icon = CONV #( icon_foreign_trade ) text = 'Globals' quickinfo = 'Show/hide global variables' )
      ( function = 'SYST' icon = CONV #( icon_foreign_trade ) text = 'SYST' quickinfo = 'Show/hide system variables' )
      ( function = 'CLASS_DATA' icon = CONV #( icon_oo_class_attribute ) text = 'CLASS-DATA' quickinfo = 'Show/hide class data' )
      ( function = 'LDB' icon = CONV #( icon_biw_report_view ) text = 'LDB' quickinfo = 'Show/hide logical database variables' ) ).
    mo_toolbar->add_button_group( lt_buttons ).

    DATA: lt_events TYPE cntl_simple_events,
          ls_event  LIKE LINE OF lt_events.
    ls_event-eventid = cl_gui_toolbar=>m_id_function_selected.
    ls_event-appl_event = space.
    APPEND ls_event TO lt_events.
    mo_toolbar->set_registered_events( events = lt_events ).
    SET HANDLER hndl_user_command FOR mo_toolbar.

  ENDMETHOD.


  METHOD map_rel.

    CASE i_rel.
      WHEN if_salv_c_node_relation=>first_child.
        r_rel = cl_gui_column_tree=>relat_first_child.
      WHEN if_salv_c_node_relation=>next_sibling.
        r_rel = cl_gui_column_tree=>relat_next_sibling.
      WHEN if_salv_c_node_relation=>previous_sibling.
        r_rel = cl_gui_column_tree=>relat_prev_sibling.
      WHEN OTHERS.
        r_rel = cl_gui_column_tree=>relat_last_child.
    ENDCASE.

  ENDMETHOD.


  METHOD insert_node.

    DATA(ls_layout) = VALUE lvc_s_layn( n_image   = i_icon
                                        exp_image = i_icon
                                        isfolder  = i_folder
                                        style     = i_style ).

    CALL METHOD m_tree->add_node
      EXPORTING
        i_relat_node_key = i_parent
        i_relationship   = i_rel
        is_outtab_line   = is_row
        i_node_text      = i_text
        is_node_layout   = ls_layout
      IMPORTING
        e_new_node_key   = r_key
      EXCEPTIONS
        OTHERS           = 1.

    IF sy-subrc <> 0.
      CLEAR r_key.
      RETURN.
    ENDIF.

    m_dirty = abap_true. "a node appeared - the structure changed

  ENDMETHOD.


  METHOD update_node.

    "the cheap path: only this row is marked, FRONTEND_UPDATE sends it alone
    CALL METHOD m_tree->change_node
      EXPORTING
        i_node_key    = i_key
        i_outtab_line = is_row
        i_node_text   = i_text
      EXCEPTIONS
        OTHERS        = 1.

    IF sy-subrc = 0.
      m_dirty = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD upsert_node.

    DATA: lv_parent TYPE lvc_nkey,
          lv_rel    TYPE salv_de_node_relation.

    lv_rel = i_rel.

    "a class attribute hangs under its Public/Private/Protected node
    IF is_var-cl_leaf IS NOT INITIAL.
      add_obj_nodes( is_var = is_var ).
      READ TABLE mt_classes_leaf WITH KEY name = is_var-parent
                                          type = is_var-cl_leaf INTO DATA(leaf).
      IF sy-subrc = 0.
        lv_parent = leaf-key.
      ENDIF.
    ELSE.
      lv_parent = i_parent_key.
    ENDIF.

    IF lv_parent IS INITIAL.
      lv_parent = i_parent_key.
      lv_rel    = i_rel.
    ENDIF.

    DATA(lv_node) = find_var_node( is_var-name ).

    IF lv_node IS NOT INITIAL.
      READ TABLE mt_vars WITH KEY name = is_var-name INTO DATA(var).
      IF sy-subrc = 0.

        IF i_check_type IS INITIAL OR is_var-type = var-type.

          "same variable: refresh the row when the value moved, otherwise
          "leave the node alone. Either way the caller gets its key - the
          "components of a structure are attached to it.
          DATA(lv_changed) = abap_false.
          IF i_check_value = abap_true.
            TRY.
                ASSIGN var-ref->* TO FIELD-SYMBOL(<old>).
                DATA(lv_old_ok) = COND abap_bool( WHEN sy-subrc = 0 THEN abap_true ELSE abap_false ).
                ASSIGN ir_ref->* TO FIELD-SYMBOL(<new>).
                IF lv_old_ok = abap_true AND sy-subrc = 0 AND <old> NE <new>.
                  lv_changed = abap_true.
                ENDIF.
              CATCH cx_root.
                lv_changed = abap_true. "not comparable - treat as changed
            ENDTRY.
          ENDIF.

          IF lv_changed = abap_true.
            update_node( i_key = lv_node is_row = is_row i_text = i_text ).
            READ TABLE mt_vars ASSIGNING FIELD-SYMBOL(<upd>) WITH KEY name = is_var-name.
            IF sy-subrc = 0.
              <upd>-ref  = ir_ref.
              <upd>-step = mo_debugger->m_step.
              IF i_type IS NOT INITIAL.
                <upd>-type = i_type.
              ENDIF.
            ENDIF.
          ENDIF.

          r_key = lv_node.
          RETURN.
        ENDIF.

        "another type behind the same name: the node is really replaced
        lv_parent = var-key.
        lv_rel    = if_salv_c_node_relation=>next_sibling.
        DELETE mt_vars WHERE name = is_var-name.
      ENDIF.
    ENDIF.

    r_key = insert_node( i_parent = lv_parent
                         i_rel    = map_rel( lv_rel )
                         is_row   = is_row
                         i_text   = i_text
                         i_icon   = i_icon
                         i_folder = i_folder ).
    IF r_key IS INITIAL.
      "stale sibling or parent key - retry straight under the parent
      r_key = insert_node( i_parent = i_parent_key
                           i_rel    = map_rel( i_rel )
                           is_row   = is_row
                           i_text   = i_text
                           i_icon   = i_icon
                           i_folder = i_folder ).
      IF r_key IS INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    APPEND INITIAL LINE TO mt_vars ASSIGNING FIELD-SYMBOL(<vars>).
    <vars>-key       = r_key.
    <vars>-stack     = mo_debugger->ms_stack-stacklevel.
    <vars>-step      = mo_debugger->m_step.
    <vars>-program   = mo_debugger->mo_window->m_prg-program.
    <vars>-eventtype = mo_debugger->mo_window->m_prg-eventtype.
    <vars>-eventname = mo_debugger->mo_window->m_prg-eventname.
    <vars>-leaf      = m_leaf.
    <vars>-name      = is_var-name.
    <vars>-short     = is_var-short.
    <vars>-ref       = ir_ref.
    <vars>-cl_leaf   = is_var-cl_leaf.
    <vars>-path      = is_var-path.
    <vars>-type      = i_type.

    IF lv_rel = if_salv_c_node_relation=>next_sibling AND lv_node IS NOT INITIAL.
      purge_node( lv_node ).
    ENDIF.

  ENDMETHOD.


  METHOD find_var_node.

    READ TABLE mt_vars WITH KEY name = i_name INTO DATA(var).
    IF sy-subrc = 0.
      r_key = var-key.
    ENDIF.

  ENDMETHOD.


  METHOD purge_node.

    CHECK i_key IS NOT INITIAL.

    "the subtree goes with the node, so its keys must go from the tables too
    DATA(lt_children) = VALUE lvc_t_nkey( ).
    CALL METHOD m_tree->get_subtree
      EXPORTING
        i_node_key       = i_key
      IMPORTING
        et_subtree_nodes = lt_children
      EXCEPTIONS
        OTHERS           = 1.

    IF sy-subrc = 0.
      LOOP AT lt_children INTO DATA(lv_child).
        DELETE mt_vars WHERE key = lv_child.
        DELETE mt_classes_leaf WHERE key = lv_child.
      ENDLOOP.
    ENDIF.

    DELETE mt_vars WHERE key = i_key.
    DELETE mt_classes_leaf WHERE key = i_key.

    CALL METHOD m_tree->delete_subtree
      EXPORTING
        i_node_key = i_key
      EXCEPTIONS
        OTHERS     = 1.

    m_dirty = abap_true. "a node disappeared - the structure changed

  ENDMETHOD.


  METHOD delete_node.

    READ TABLE mt_vars WITH KEY key = i_key TRANSPORTING NO FIELDS.
    CHECK sy-subrc = 0.
    purge_node( i_key ).

  ENDMETHOD.


  METHOD clear.

    m_dirty = abap_true.
    m_tree->delete_all_nodes( EXCEPTIONS OTHERS = 1 ).

    CLEAR: main_node_key,
           m_globals_key,
           m_locals_key,
           m_syst_key,
           m_ldb_key,
           m_class_key,
           mt_vars,
           mt_classes_leaf,
           mt_expand.

  ENDMETHOD.


  METHOD paint_var.

    DATA ls_row TYPE ts_table.

    DATA(lv_key) = find_var_node( i_name ).
    CHECK lv_key IS NOT INITIAL.

    "i_outtab_line is mandatory even when only the style changes, so the row
    "is read back and handed over unchanged
    CALL METHOD m_tree->get_outtab_line
      EXPORTING
        i_node_key    = lv_key
      IMPORTING
        e_outtab_line = ls_row
      EXCEPTIONS
        OTHERS        = 1.
    CHECK sy-subrc = 0.

    "LVC_S_LACN, not LVC_S_LAYN: change_node needs the update flags that say
    "which attributes of the layout are to be applied
    CALL METHOD m_tree->change_node
      EXPORTING
        i_node_key     = lv_key
        i_outtab_line  = ls_row
        is_node_layout = VALUE lvc_s_lacn( style = i_style u_style = abap_true )
      EXCEPTIONS
        OTHERS         = 1.

    IF sy-subrc = 0.
      m_dirty = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD reset_styles.

    DATA ls_row TYPE ts_table.

    LOOP AT mt_vars INTO DATA(var) WHERE key IS NOT INITIAL.

      CALL METHOD m_tree->get_outtab_line
        EXPORTING
          i_node_key    = var-key
        IMPORTING
          e_outtab_line = ls_row
        EXCEPTIONS
          OTHERS        = 1.
      CHECK sy-subrc = 0.

      CALL METHOD m_tree->change_node
        EXPORTING
          i_node_key     = var-key
          i_outtab_line  = ls_row
          is_node_layout = VALUE lvc_s_lacn( style   = cl_gui_column_tree=>style_default
                                             u_style = abap_true )
        EXCEPTIONS
          OTHERS         = 1.
    ENDLOOP.

    m_dirty = abap_true.

  ENDMETHOD.


  METHOD display.

    "No skipping on m_dirty here. Gating the update on it was my own
    "optimization and it is what left the tree empty: the flag does not
    "cover every path that changes the control, and a missed update means
    "nodes that exist in the model are never shown. Send always; the saving
    "can come back once it is clear which paths really change something.

    LOOP AT mt_expand INTO DATA(lv_key).
      m_tree->expand_node( EXPORTING i_node_key = lv_key EXCEPTIONS OTHERS = 1 ).
    ENDLOOP.
    CLEAR mt_expand.

    m_tree->frontend_update( EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc = 0.
      CLEAR m_dirty.
    ENDIF.

  ENDMETHOD.


  METHOD traverse.

    ASSIGN ir_up->* TO FIELD-SYMBOL(<new>).
    IF <new> IS INITIAL AND mo_debugger->m_hide IS NOT INITIAL.
      purge_node( find_var_node( is_var-name ) ).
      RETURN.
    ENDIF.

    CASE io_type_descr->kind.
      WHEN c_kind-struct.
        IF i_struc_name IS SUPPLIED.
          e_root_key = traverse_struct( io_type_descr       = io_type_descr
                                        i_parent_key        = i_parent_key
                                        i_rel               = i_rel
                                        is_var              = is_var
                                        ir_up               = ir_up
                                        i_parent_calculated = i_parent_calculated
                                        i_struc_name        = i_struc_name ).
        ELSE.
          e_root_key = traverse_struct( io_type_descr       = io_type_descr
                                        i_parent_key        = i_parent_key
                                        i_rel               = i_rel
                                        is_var              = is_var
                                        ir_up               = ir_up
                                        i_parent_calculated = i_parent_calculated ).
        ENDIF.

      WHEN c_kind-table.
        e_root_key = traverse_table( io_type_descr       = io_type_descr
                                     i_parent_key        = i_parent_key
                                     i_rel               = i_rel
                                     is_var              = is_var
                                     ir_up               = ir_up
                                     i_parent_calculated = i_parent_calculated ).

      WHEN c_kind-elem.
        e_root_key = traverse_elem( io_type_descr       = io_type_descr
                                    i_parent_key        = i_parent_key
                                    i_rel               = i_rel
                                    is_var              = is_var
                                    i_parent_calculated = i_parent_calculated ).
    ENDCASE.

  ENDMETHOD.


  METHOD traverse_struct.

    DATA: o_struct_descr TYPE REF TO cl_abap_structdescr,
          tree           TYPE ts_table,
          text           TYPE lvc_value,
          key            TYPE lvc_nkey,
          rel            TYPE salv_de_node_relation,
          icon           TYPE tv_image,
          split          TYPE TABLE OF string.

    rel = i_rel.
    o_struct_descr ?= io_type_descr.

    IF is_var-instance NE '{A:initial}'.
      SPLIT o_struct_descr->absolute_name AT '\TYPE=' INTO TABLE split.
      tree-typename = split[ lines( split ) ].
      IF tree-typename+0(1) = '%'.
        tree-typename = |{ o_struct_descr->type_kind }({ o_struct_descr->length / 2 })|.
      ENDIF.
    ENDIF.

    tree-kind = o_struct_descr->type_kind.
    icon = COND #( WHEN m_icon IS INITIAL THEN CONV tv_image( icon_structure ) ELSE m_icon ).

    text          = is_var-short.
    tree-fullname = is_var-name.
    tree-path     = is_var-path.

    IF is_var-cl_leaf IS NOT INITIAL.
      add_obj_nodes( is_var = is_var ).
      READ TABLE mt_classes_leaf WITH KEY name = is_var-parent type = is_var-cl_leaf INTO DATA(leaf).
      IF sy-subrc = 0.
        key = leaf-key.
      ENDIF.
    ELSE.
      key = i_parent_key.
    ENDIF.

    IF key IS INITIAL.
      key = i_parent_key.
      rel = i_rel.
    ENDIF.

    IF ( i_struc_name IS SUPPLIED AND i_struc_name IS NOT INITIAL ) OR i_struc_name IS NOT SUPPLIED.

      DATA(lv_node) = find_var_node( is_var-name ).

      IF lv_node IS NOT INITIAL.
        READ TABLE mt_vars WITH KEY name = is_var-name INTO DATA(var).
        IF sy-subrc = 0.
          IF is_var-type = var-type.
            "the components hang under this node, so the caller needs its
            "key - returning blank attached them to no parent at all
            e_root_key = lv_node.
            RETURN.
          ENDIF.
        ENDIF.
      ENDIF.

      e_root_key = insert_node( i_parent = key
                                i_rel    = map_rel( rel )
                                is_row   = tree
                                i_text   = text
                                i_icon   = icon
                                i_folder = abap_true ).
      IF e_root_key IS INITIAL.
        "Retry without the optional class branch.
        e_root_key = insert_node( i_parent = i_parent_key
                                  i_rel    = map_rel( i_rel )
                                  is_row   = tree
                                  i_text   = text
                                  i_icon   = icon
                                  i_folder = abap_true ).
        IF e_root_key IS INITIAL.
          RETURN.
        ENDIF.
      ENDIF.

      APPEND INITIAL LINE TO mt_vars ASSIGNING FIELD-SYMBOL(<vars>).
      <vars>-key       = e_root_key.
      <vars>-stack     = mo_debugger->ms_stack-stacklevel.
      <vars>-step      = mo_debugger->m_step.
      <vars>-program   = mo_debugger->mo_window->m_prg-program.
      <vars>-eventtype = mo_debugger->mo_window->m_prg-eventtype.
      <vars>-eventname = mo_debugger->mo_window->m_prg-eventname.
      <vars>-leaf      = m_leaf.
      <vars>-name      = is_var-name.
      <vars>-short     = is_var-short.
      <vars>-ref       = ir_up.
      <vars>-cl_leaf   = is_var-cl_leaf.
      <vars>-path      = is_var-path.
      <vars>-type      = o_struct_descr->absolute_name.
    ENDIF.

    IF e_root_key IS NOT INITIAL AND lv_node IS NOT INITIAL.
      purge_node( lv_node ).
    ENDIF.

  ENDMETHOD.


  METHOD traverse_elem.

    DATA: o_elem_descr TYPE REF TO cl_abap_elemdescr,
          tree         TYPE ts_table,
          text         TYPE lvc_value,
          icon         TYPE tv_image.

    o_elem_descr ?= io_type_descr.

    IF is_var-instance NE '{A:initial}'.
      tree-typename = o_elem_descr->absolute_name.
      REPLACE FIRST OCCURRENCE OF '\TYPE=' IN tree-typename WITH ''.
      IF tree-typename+0(1) = '%'.
        tree-typename = |{ o_elem_descr->type_kind }({ o_elem_descr->length / 2 })|.
      ENDIF.
    ENDIF.

    tree-kind = o_elem_descr->type_kind.

    ASSIGN is_var-ref->* TO FIELD-SYMBOL(<new_value>).
    IF i_value IS SUPPLIED.
      tree-value = i_value.
    ELSEIF <new_value> IS NOT INITIAL.
      tree-value = <new_value>.
    ENDIF.

    CASE o_elem_descr->type_kind.
      WHEN 'D'.           icon = icon_date.
      WHEN 'T'.           icon = icon_bw_time_sap.
      WHEN 'C'.           icon = icon_wd_input_field.
      WHEN 'P'.           icon = icon_increase_decimal.
      WHEN 'g'.           icon = icon_text_act.
      WHEN 'N' OR 'I'.    icon = icon_pm_order.
      WHEN OTHERS.        icon = icon_element.
    ENDCASE.

    text          = is_var-short.
    tree-fullname = is_var-name.
    tree-path     = is_var-path.

    "an element is unchanged when neither its type nor its value moved
    e_root_key = upsert_node( is_var        = is_var
                              i_parent_key  = i_parent_key
                              i_rel         = i_rel
                              is_row        = tree
                              i_text        = text
                              i_icon        = icon
                              ir_ref        = is_var-ref
                              i_type        = CONV string( o_elem_descr->absolute_name )
                              i_check_type  = abap_true
                              i_check_value = abap_true ).

  ENDMETHOD.


  METHOD traverse_obj.

    DATA: tree  TYPE ts_table,
          text  TYPE lvc_value,
          icon  TYPE tv_image,
          key   TYPE lvc_nkey,
          rel   TYPE salv_de_node_relation,
          split TYPE TABLE OF string.

    READ TABLE mt_vars WITH KEY name = is_var-name INTO DATA(var).
    DATA(lv_node) = COND lvc_nkey( WHEN sy-subrc = 0 THEN var-key ).

    IF lv_node IS NOT INITIAL AND var-ref = ir_up AND var-instance = is_var-instance.
      RETURN. "same instance - nothing to do
    ENDIF.
    rel = i_rel.

    icon          = icon_oo_object.
    text          = is_var-short.
    tree-fullname = is_var-name.
    tree-path     = is_var-path.

    IF is_var-instance IS NOT INITIAL.
      DATA(string) = is_var-instance.
      REPLACE ALL OCCURRENCES OF REGEX '[*{}]' IN string WITH ''.
      REPLACE ALL OCCURRENCES OF '\CLASS' IN string WITH ''.
      REPLACE ALL OCCURRENCES OF '\PROGRAM' IN string WITH ''.
      SPLIT string AT '=' INTO TABLE split.
      tree-instance = |{ split[ lines( split ) ] }({ split[ 1 ] })|.
    ENDIF.

    IF is_var-cl_leaf IS NOT INITIAL.
      add_obj_nodes( is_var = is_var ).
      READ TABLE mt_classes_leaf WITH KEY name = is_var-parent type = is_var-cl_leaf INTO DATA(leaf).
      IF sy-subrc = 0.
        key = leaf-key.
      ENDIF.
    ENDIF.

    IF key IS INITIAL.
      key = i_parent_key.
      rel = i_rel.
    ENDIF.

    e_root_key = insert_node( i_parent = key
                              i_rel    = map_rel( rel )
                              is_row   = tree
                              i_text   = text
                              i_icon   = icon ).
    IF e_root_key IS INITIAL.
      e_root_key = insert_node( i_parent = i_parent_key
                                i_rel    = map_rel( i_rel )
                                is_row   = tree
                                i_text   = text
                                i_icon   = icon
                                i_folder = abap_true ).
      IF e_root_key IS INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    "the old row must go before the replacement is appended, otherwise
    "READ TABLE keeps finding the stale key of the node deleted below
    DELETE mt_vars WHERE name = is_var-name.

    APPEND INITIAL LINE TO mt_vars ASSIGNING FIELD-SYMBOL(<vars>).
    <vars>-stack     = mo_debugger->ms_stack-stacklevel.
    <vars>-step      = mo_debugger->m_step.
    <vars>-program   = mo_debugger->mo_window->m_prg-program.
    <vars>-eventtype = mo_debugger->mo_window->m_prg-eventtype.
    <vars>-eventname = mo_debugger->mo_window->m_prg-eventname.
    <vars>-leaf      = m_leaf.
    <vars>-name      = is_var-name.
    <vars>-short     = is_var-short.
    <vars>-key       = e_root_key.
    <vars>-ref       = ir_up.
    <vars>-instance  = is_var-instance.
    <vars>-cl_leaf   = is_var-cl_leaf.
    <vars>-path      = is_var-path.

    IF lv_node IS NOT INITIAL.
      purge_node( lv_node ).
    ENDIF.

  ENDMETHOD.


  METHOD traverse_table.

    DATA: o_table_descr TYPE REF TO cl_abap_tabledescr,
          tree          TYPE ts_table,
          text          TYPE lvc_value,
          icon          TYPE tv_image,
          key           TYPE lvc_nkey,
          rel           TYPE salv_de_node_relation,
          split         TYPE TABLE OF string.

    FIELD-SYMBOLS <tab> TYPE ANY TABLE.

    ASSIGN ir_up->* TO <tab>.
    DATA(lines) = lines( <tab> ).
    key = i_parent_key.
    rel = i_rel.

    o_table_descr ?= io_type_descr.

    DATA(lv_caption) = |{ is_var-short } ({ lines })|.
    tree-kind = o_table_descr->type_kind.

    IF is_var-instance NE '{A:initial}'.
      READ TABLE mo_debugger->mo_window->mt_source
        WITH KEY include = mo_debugger->ms_stack-include INTO DATA(source).
      READ TABLE source-tt_tabs WITH KEY name      = is_var-short
                                         eventtype = mo_debugger->ms_stack-eventtype
                                         eventname = mo_debugger->ms_stack-eventname INTO DATA(tab).
      IF sy-subrc <> 0.
        READ TABLE source-tt_tabs WITH KEY name = is_var-short
                                           eventtype = space eventname = space INTO tab.
      ENDIF.
      IF sy-subrc <> 0.
        SPLIT o_table_descr->absolute_name AT '\TYPE=' INTO TABLE split.
        tree-typename = split[ lines( split ) ].
      ELSE.
        tree-typename = tab-type.
      ENDIF.
    ENDIF.

    icon = icon_view_table.
    text = COND #( WHEN is_var-name IS NOT INITIAL THEN lv_caption ELSE tree-typename ).

    "the row carries the name, the node text carries "NAME (n)"
    tree-fullname = is_var-name.
    tree-path     = is_var-path.

    ASSIGN ir_up->* TO FIELD-SYMBOL(<new_value>).

    READ TABLE mt_vars WITH KEY name = is_var-name INTO DATA(var).
    DATA(lv_node) = find_var_node( is_var-name ).

    IF lv_node IS NOT INITIAL.
      TRY.
          FIELD-SYMBOLS <old_value> TYPE any table.
          ASSIGN var-ref->* TO <old_value>.
          IF sy-subrc = 0.
            "no type comparison: every elem_clone( ) builds its own anonymous
            "type (%_T...), so two snapshots of the same table never share an
            "absolute_name. Compare the contents instead.
            IF <old_value> NE <new_value>.
              update_node( i_key = lv_node is_row = tree i_text = text ).
              READ TABLE mt_vars ASSIGNING FIELD-SYMBOL(<upd>) WITH KEY name = is_var-name.
              IF sy-subrc = 0.
                <upd>-ref  = ir_up.
                <upd>-step = mo_debugger->m_step.
                <upd>-type = o_table_descr->absolute_name.
              ENDIF.
              e_root_key = lv_node.
              RETURN.
            ELSE.
              IF <new_value> IS INITIAL AND mo_debugger->m_hide IS NOT INITIAL.
                purge_node( lv_node ).
                RETURN.
              ELSE.
                e_root_key = lv_node.
                RETURN. "unchanged - the node is already there
              ENDIF.
            ENDIF.
          ENDIF.

          IF <new_value> IS INITIAL AND mo_debugger->m_hide IS NOT INITIAL.
            purge_node( lv_node ).
            RETURN.
          ENDIF.
        CATCH cx_root.
          "The previous value cannot be compared with this table type.
      ENDTRY.
    ELSE.
      IF <new_value> IS INITIAL AND mo_debugger->m_hide IS NOT INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    IF is_var-cl_leaf IS NOT INITIAL.
      add_obj_nodes( is_var = is_var ).
      READ TABLE mt_classes_leaf WITH KEY name = is_var-parent type = is_var-cl_leaf INTO DATA(leaf).
      IF sy-subrc = 0.
        key = leaf-key.
      ENDIF.
    ELSE.
      key = i_parent_key.
    ENDIF.

    "The parent is normally present: that is where this table belongs.
    "Only a missing parent prevents the caller from inserting this node.
    IF key IS NOT INITIAL.

      e_root_key = insert_node( i_parent = key
                                i_rel    = map_rel( i_rel )
                                is_row   = tree
                                i_text   = text
                                i_icon   = icon
                                i_folder = abap_true ).
      IF e_root_key IS INITIAL.
        e_root_key = insert_node( i_parent = i_parent_key
                                  i_rel    = map_rel( i_rel )
                                  is_row   = tree
                                  i_text   = text
                                  i_icon   = icon
                                  i_folder = abap_true ).
        IF e_root_key IS INITIAL.
          RETURN.
        ENDIF.
      ENDIF.

      APPEND INITIAL LINE TO mt_vars ASSIGNING FIELD-SYMBOL(<vars>).
      <vars>-stack     = mo_debugger->ms_stack-stacklevel.
      <vars>-leaf      = m_leaf.
      <vars>-name      = is_var-name.
      <vars>-program   = mo_debugger->mo_window->m_prg-program.
      <vars>-eventtype = mo_debugger->mo_window->m_prg-eventtype.
      <vars>-eventname = mo_debugger->mo_window->m_prg-eventname.
      <vars>-short     = is_var-short.
      <vars>-key       = e_root_key.
      <vars>-ref       = ir_up.
      <vars>-step      = mo_debugger->m_step.
      <vars>-cl_leaf   = is_var-cl_leaf.
      <vars>-path      = is_var-path.
      <vars>-type      = o_table_descr->absolute_name.

      IF lv_node IS NOT INITIAL.
        purge_node( lv_node ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD add_node.

    DATA(ls_row) = VALUE ts_table( fullname = i_name ).

    main_node_key = insert_node( i_parent = ''
                                 i_rel    = cl_gui_column_tree=>relat_last_child
                                 is_row   = ls_row
                                 i_text   = CONV lvc_value( i_name )
                                 i_icon   = i_icon
                                 i_folder = abap_true
                                 i_style  = cl_gui_column_tree=>style_intensified ).
    CHECK main_node_key IS NOT INITIAL.

    CASE i_name.
      WHEN 'Locals'.
        m_locals_key = main_node_key.
        APPEND main_node_key TO mt_expand.
      WHEN 'Globals'.
        m_globals_key = main_node_key.
        APPEND main_node_key TO mt_expand.
      WHEN 'LDB'.                           m_ldb_key     = main_node_key.
      WHEN 'Class-data global variables'.   m_class_key   = main_node_key.
      WHEN 'System variables'.              m_syst_key    = main_node_key.
    ENDCASE.

  ENDMETHOD.


  METHOD add_obj_nodes.

    DATA: match TYPE match_result_tab,
          text  TYPE lvc_value,
          icon  TYPE tv_image.

    FIND ALL OCCURRENCES OF '-' IN is_var-name RESULTS match. "only the first level
    IF lines( match ) > 1.
      RETURN.
    ENDIF.

    CASE is_var-cl_leaf.
      WHEN 1. icon = icon_led_green.  text = 'Public'.
      WHEN 2. icon = icon_led_red.    text = 'Private'.
      WHEN 3. icon = icon_led_yellow. text = 'Protected'.
    ENDCASE.

    READ TABLE mt_classes_leaf WITH KEY name = is_var-parent
                                        type = is_var-cl_leaf ASSIGNING FIELD-SYMBOL(<class>).
    IF sy-subrc = 0.
      e_root_key = <class>-key.
      RETURN.
    ENDIF.

    READ TABLE mt_vars WITH KEY path = is_var-parent INTO DATA(var).

    e_root_key = insert_node( i_parent = var-key
                              i_rel    = cl_gui_column_tree=>relat_last_child
                              is_row   = VALUE ts_table( fullname = is_var-parent )
                              i_text   = text
                              i_icon   = icon
                              i_folder = abap_true ).
    CHECK e_root_key IS NOT INITIAL.

    APPEND INITIAL LINE TO mt_classes_leaf ASSIGNING <class>.
    <class>-name = is_var-parent.
    <class>-key  = e_root_key.
    <class>-type = is_var-cl_leaf.

  ENDMETHOD.


  METHOD del_variable.

    IF mo_debugger->m_debug IS NOT INITIAL. BREAK-POINT. ENDIF.

    DATA(vars_hist) = mo_debugger->mt_vars_hist.
    SORT vars_hist BY step DESCENDING.
    LOOP AT vars_hist INTO DATA(hist) WHERE name = i_full_name.
      IF hist-del IS INITIAL.
        CLEAR: hist-ref, hist-first, hist-is_delta, hist-delta_from, hist-delta_del.
        hist-del  = abap_true.
        hist-step = mo_debugger->m_hist_step.
        APPEND hist TO mo_debugger->mt_vars_hist.
      ENDIF.
    ENDLOOP.

    READ TABLE mo_debugger->mt_state WITH KEY name = i_full_name TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.

      purge_node( find_var_node( i_full_name ) ).

      DELETE mt_vars WHERE name = i_full_name.
      DELETE mt_classes_leaf WHERE name = i_full_name.
      IF i_state = abap_true.
        DELETE mo_debugger->mt_state WHERE name = i_full_name.
      ENDIF.

      DATA(nam) = i_full_name && '-'.
      DELETE mt_vars WHERE name CS nam.
      DELETE mt_classes_leaf WHERE name CS nam.
      IF i_state = abap_true.
        DELETE mo_debugger->mt_state WHERE name CS nam.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD hndl_expand_nc.

    "send what the model already holds, then open the node
    m_tree->frontend_update( EXCEPTIONS OTHERS = 1 ).
    m_tree->expand_node( EXPORTING i_node_key = node_key EXCEPTIONS OTHERS = 1 ).

  ENDMETHOD.


  METHOD hndl_item_double_click.

    "which column the double-click landed in says what it means: the
    "value is about the value, the name is about the variable
    IF fieldname = 'VALUE'.
      open_value( node_key ).
    ELSE.
      hndl_double_click( node_key ).
    ENDIF.

  ENDMETHOD.

  METHOD hndl_double_click.

    CONSTANTS c_mask TYPE x VALUE '01'.

    READ TABLE mt_vars WITH KEY key = node_key INTO DATA(var).
    CHECK sy-subrc = 0 AND var-name IS NOT INITIAL.

    DATA(lv_name) = CONV string( var-name ).

    READ TABLE mo_debugger->mt_selected_var WITH KEY name = lv_name TRANSPORTING NO FIELDS.
    IF sy-subrc = 0.
      DELETE mo_debugger->mt_selected_var WHERE name = lv_name.
      paint_var( i_name = lv_name i_style = cl_gui_column_tree=>style_default ).
    ELSE.
      paint_var( i_name = lv_name i_style = cl_gui_column_tree=>style_emphasized_b ).
      APPEND INITIAL LINE TO mo_debugger->mt_selected_var ASSIGNING FIELD-SYMBOL(<sel>).
      <sel>-name   = lv_name.
      <sel>-is_sel = abap_true.

      "the picked variable becomes the criteria of the search strip, which is
      "also the watchpoint of the live run - open the strip if needed
      mo_debugger->mo_window->open_search( ).
      IF mo_debugger->mo_window->mo_hist_search IS BOUND.
        mo_debugger->mo_window->mo_hist_search->set_variable( lv_name ).
      ENDIF.
    ENDIF.

    "say that the picks moved, in both directions - one added to step
    "through, or one taken away. Who listens is not this tree's business
    mo_debugger->notify_selection( ).

  ENDMETHOD.


  METHOD open_value.

    READ TABLE mt_vars WITH KEY key = i_node_key INTO DATA(var).
    CHECK sy-subrc = 0 AND var-name IS NOT INITIAL AND var-ref IS BOUND.

    DATA(lv_name) = CONV string( var-name ).

    "a table opens in its own window, a string in the text viewer
    CASE var-type.
      WHEN OTHERS.
        DATA(lv_kind) = cl_abap_typedescr=>describe_by_data_ref( var-ref )->kind.
        CASE lv_kind.
          WHEN cl_abap_typedescr=>kind_table.
            zcl_smd_appl=>open_int_table( i_name    = lv_name
                                          it_ref    = var-ref
                                          io_window = mo_debugger->mo_window ).
          WHEN cl_abap_typedescr=>kind_elem.
            IF cl_abap_typedescr=>describe_by_data_ref( var-ref )->type_kind
                 = cl_abap_typedescr=>typekind_string.
              NEW zcl_smd_text_viewer( var-ref ).
            ENDIF.
        ENDCASE.
    ENDCASE.

  ENDMETHOD.


  METHOD hndl_user_command.

    CONSTANTS c_mask TYPE x VALUE '01'.

    CASE fcode.

      WHEN 'REFRESH'.
        IF mo_debugger->mo_window->m_varhist IS INITIAL OR mo_debugger->is_history IS INITIAL.
          mo_debugger->mo_window->hnd_toolbar( fcode = 'LOADVARS' ).
          RETURN.
        ENDIF.
        mo_debugger->run_script_hist( mo_debugger->m_hist_step ).
        mo_debugger->mo_tree_local->display( i_force = abap_true ).
        mo_debugger->mo_tree_imp->display( ).
        mo_debugger->mo_tree_exp->display( ).
        mo_debugger->mo_window->raise_navigated( ).
        RETURN.

      WHEN 'INITIALS'.
        mo_debugger->m_hide = mo_debugger->m_hide BIT-XOR c_mask.

      WHEN 'LOCALS'.
        m_locals = m_locals BIT-XOR c_mask.

      WHEN 'GLOBALS'.
        m_globals = m_globals BIT-XOR c_mask.

      WHEN 'SYST'.
        m_syst = m_syst BIT-XOR c_mask.

      WHEN 'CLASS_DATA'.
        m_class_data = m_class_data BIT-XOR c_mask.
        CLEAR mo_debugger->mv_class_read. "switched on later - read them now

      WHEN 'LDB'.
        m_ldb = m_ldb BIT-XOR c_mask.

      WHEN OTHERS.
        RETURN.
    ENDCASE.

    mo_debugger->mo_tree_local->clear( ).
    mo_debugger->mo_tree_exp->clear( ).
    mo_debugger->mo_tree_imp->clear( ).

    mo_debugger->m_update = abap_true.

    CLEAR mo_debugger->mo_window->m_debug_button.
    IF mo_debugger->m_hist_step = mo_debugger->m_step.
      CLEAR mo_debugger->is_history.
    ENDIF.

    "after the end of the program only the recording is there to show
    IF mo_debugger->is_history = abap_true OR mo_debugger->mv_ended = abap_true.
      mo_debugger->goto_hist_step( mo_debugger->m_hist_step ).
      RETURN.
    ENDIF.
    mo_debugger->run_script( ).
    mo_debugger->hndl_script_buttons( mo_debugger->mv_stack_changed ).
    mo_debugger->show_step( ).

  ENDMETHOD.

ENDCLASS.
