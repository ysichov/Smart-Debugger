// Run history collection, table replay and search without SAP GUI.
module.exports = function historyFixture({read, write, body}) {
  const base = read('zcl_smd_debugger_base.clas.abap');
  const mcp = read('z_smart_debugger_mcp.prog.abap');
  const types = mcp.slice(mcp.indexOf('    TYPES: BEGIN OF ty_variable'), mcp.indexOf('    CONSTANTS page_bytes'));
  const recorder = ['record_step','note_activation','save_hist','hist_value_changed','hist_same_var','build_tab_delta','restore_tab_hist','search_hist','normalize_crit','hist_text_matches','hist_leaf_matches','collect_hist_leaves','crit_cond_matches','leaf_matches_crit'].map(m => body(base,m)).join('\n');
  // The local runtime treats INSERT LINES OF ... INDEX as a single row.
  const replay = recorder.replace('INSERT LINES OF <ins> INTO <tab> INDEX delta-delta_from.',
    'DATA(insert_at) = delta-delta_from. LOOP AT <ins> ASSIGNING FIELD-SYMBOL(<one>). INSERT <one> INTO <tab> INDEX insert_at. ADD 1 TO insert_at. ENDLOOP.');
  const adapter = ['capture_stop','export_history'].map(m => body(mcp,m)).join('\n');
  write('zcl_history.clas.abap', `CLASS zcl_history DEFINITION PUBLIC.
PUBLIC SECTION.
TYPES tpda_include TYPE c LENGTH 40.
TYPES tpda_program TYPE c LENGTH 40.
TYPES tpda_sc_line TYPE i.
TYPES: ${base.slice(base.indexOf('BEGIN OF t_hist_hit,'),base.indexOf('BEGIN OF t_origin,')).trim().slice(0,-1)}.
${types}
DATA estimated_bytes TYPE int8.
TYPES: BEGIN OF t_step, step TYPE i, activation TYPE i, program TYPE string, include TYPE tpda_include,
line TYPE i, stacklevel TYPE i, eventtype TYPE string, eventname TYPE string, time TYPE t, first TYPE abap_bool, last TYPE abap_bool, END OF t_step,
BEGIN OF t_value, is_delta TYPE abap_bool, delta_from TYPE i, delta_del TYPE i, step TYPE i, stack TYPE i, program TYPE string, eventtype TYPE string, eventname TYPE string,
activation TYPE i, name TYPE c LENGTH 1000, short TYPE string, leaf TYPE string, parent TYPE string, path TYPE string,
instance TYPE string, ref TYPE REF TO data, type TYPE string, cl_leaf TYPE i, is_appear TYPE abap_bool, del TYPE abap_bool, first TYPE abap_bool, END OF t_value,
BEGIN OF t_act, level TYPE i, act TYPE i, END OF t_act.
DATA: ms_stack TYPE t_step, ms_stack_prev TYPE t_step, mt_steps TYPE STANDARD TABLE OF t_step,
mt_activation TYPE SORTED TABLE OF t_act WITH UNIQUE KEY level,
m_step TYPE i, m_hist_step TYPE i, m_act_now TYPE i, m_activation TYPE i,
mv_stack_changed TYPE abap_bool, is_step TYPE abap_bool, clipped TYPE abap_bool,
mt_state TYPE STANDARD TABLE OF t_value, mt_vars_hist TYPE STANDARD TABLE OF t_value,
mt_vars_hist_view TYPE STANDARD TABLE OF t_value, mt_selected_var TYPE STANDARD TABLE OF t_value,
mo_window TYPE REF TO zcl_history, m_direction TYPE abap_bool, m_live_srch_on TYPE abap_bool, m_is_find TYPE abap_bool.
${base.slice(base.indexOf('    CLASS-METHODS collect_hist_leaves'),base.indexOf('      "evaluates the armed')).trim().slice(0,-1)}.
METHODS: ${base.slice(base.indexOf('      crit_cond_matches IMPORTING'),base.indexOf('    DATA: mt_live_srch'))}
METHODS: search_hist IMPORTING it_crit TYPE tt_hist_crit RETURNING VALUE(rt_hits) TYPE tt_hist_hits,
restore_tab_hist IMPORTING is_hist TYPE t_value RETURNING VALUE(rr_tab) TYPE REF TO data,
hist_same_var IMPORTING is_a TYPE t_value is_b TYPE t_value RETURNING VALUE(r_same) TYPE abap_bool,
capture_stop IMPORTING frame TYPE ty_frame, export_history,
note_activation, record_step IMPORTING i_marker TYPE i OPTIONAL i_last TYPE abap_bool OPTIONAL,
build_tab_delta IMPORTING ir_old TYPE REF TO data CHANGING cs_hist TYPE t_value,
live_srch_matches IMPORTING state TYPE t_value RETURNING VALUE(hit) TYPE abap_bool,
hist_value_changed IMPORTING ir_old TYPE REF TO data ir_new TYPE REF TO data RETURNING VALUE(r_changed) TYPE abap_bool,
${base.match(/save_hist IMPORTING[\s\S]*?i_instance\s+TYPE string OPTIONAL/)[0]}.
ENDCLASS.
CLASS zcl_history IMPLEMENTATION.

METHOD live_srch_matches. ASSERT 1 = 0. ENDMETHOD.
${replay}
${adapter}
ENDCLASS.`.replaceAll('zcl_smd_appl=>var_table','t_value').replaceAll('zcl_smd_appl=>t_step_counter','t_step').replace(/\bxfeld\b/gi,'abap_bool').replace(/\babap_on\b/gi,'abap_true'));
  write('zcl_history.clas.testclasses.abap', `CLASS ltcl_history DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
PRIVATE SECTION.
METHODS nested FOR TESTING.
METHODS replay FOR TESTING.
METHODS find_cell FOR TESTING.
METHODS marker FOR TESTING.
ENDCLASS.
CLASS ltcl_history IMPLEMENTATION.
METHOD replay.
 DATA(h) = NEW zcl_history( ).
 DATA(pos) = VALUE zcl_history=>ty_frame( program = 'A' stacklevel = 1 line = 11 ).
 h->snapshot-variables = VALUE #( ( name = 'T' available = abap_true is_table = abap_true ) ).
 ASSIGN h->snapshot-variables[ 1 ]-rows_json TO FIELD-SYMBOL(<rows>).
 <rows> = VALUE #( ( |A| ) ( |B| ) ( |C| ) ).
 h->capture_stop( pos ).
 INSERT |X| INTO <rows> INDEX 2.
 h->capture_stop( pos ).
 DELETE <rows> INDEX 3.
 h->capture_stop( pos ).
 <rows>[ 1 ] = |Y|.
 h->capture_stop( pos ).
 DATA(restored) = h->restore_tab_hist( h->mt_vars_hist[ 1 ] ).
 ASSIGN restored->* TO FIELD-SYMBOL(<actual>).
 cl_abap_unit_assert=>assert_equals( exp = <rows> act = <actual> ).
 CLEAR <rows>.
 h->capture_stop( pos ).
 h->export_history( ).
 cl_abap_unit_assert=>assert_equals( exp = 5 act = lines( h->snapshot-tables ) ).
 cl_abap_unit_assert=>assert_equals( exp = 2 act = h->snapshot-tables[ 2 ]-delta_from ).
 cl_abap_unit_assert=>assert_equals( exp = 1 act = h->snapshot-tables[ 3 ]-delta_del ).
 cl_abap_unit_assert=>assert_initial( h->snapshot-tables[ 5 ]-rows_json ).
ENDMETHOD.
METHOD find_cell.
 TYPES: BEGIN OF ty_row, amount TYPE i, END OF ty_row, tt_rows TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.
 DATA(h) = NEW zcl_history( ).
 h->ms_stack-program = 'A'.
 h->ms_stack-stacklevel = 1.
 DO 2 TIMES.
   DATA(n) = sy-index.
   h->record_step( ).
   DATA tab TYPE REF TO tt_rows.
   CREATE DATA tab.
   APPEND VALUE #( amount = 1 ) TO tab->*.
   APPEND VALUE #( amount = n ) TO tab->*.
   APPEND VALUE #( amount = 3 ) TO tab->*.
   h->save_hist( i_name = 'T' i_fullname = 'T' i_type = 'LOCAL' i_cl_leaf = 0 i_parent_calculated = '' ir_up = tab ).
 ENDDO.
 DATA(hits) = h->search_hist( VALUE #( ( variable = 'T' field = '[2]-AMOUNT' op = 'EQ' value = '2' ) ) ).
 cl_abap_unit_assert=>assert_equals( exp = 1 act = lines( hits ) ).
 cl_abap_unit_assert=>assert_equals( exp = 2 act = hits[ 1 ]-step ).
ENDMETHOD.
METHOD marker.
 DATA(h) = NEW zcl_history( ).
 h->ms_stack-program = 'REPORT'.
 h->ms_stack-stacklevel = 1.
 h->ms_stack-line = 9.
 h->record_step( i_marker = 8 i_last = abap_true ).
 cl_abap_unit_assert=>assert_equals( exp = 8 act = h->mt_steps[ 1 ]-line ).
 cl_abap_unit_assert=>assert_equals( exp = 9 act = h->mt_steps[ 2 ]-line ).
 cl_abap_unit_assert=>assert_equals( exp = 2 act = h->m_hist_step ).
 cl_abap_unit_assert=>assert_equals( exp = abap_true act = h->mt_steps[ 2 ]-last ).
ENDMETHOD.
METHOD nested.
 DATA(h) = NEW zcl_history( ).
 DATA(parent) = VALUE zcl_history=>ty_frame( program = 'A' stacklevel = 1 line = 11 ).
 DATA(child) = VALUE zcl_history=>ty_frame( program = 'B' stacklevel = 2 line = 3 ).
 h->snapshot-variables = VALUE #( ( name = 'AMOUNT' available = abap_true value = '10' ) ).
 h->capture_stop( parent ).
 h->snapshot-variables[ 1 ]-value = '7'.
 h->capture_stop( child ).
 child-line = 4.
 h->capture_stop( child ).
 h->snapshot-variables[ 1 ]-value = ''.
 child-line = 5.
 h->capture_stop( child ).
 h->snapshot-variables[ 1 ]-value = '20'.
 parent-line = 12.
 h->capture_stop( parent ).
 child-line = 3.
 h->snapshot-variables[ 1 ]-value = '99'.
 h->capture_stop( child ).
 h->export_history( ).
 cl_abap_unit_assert=>assert_equals( exp = 5 act = lines( h->snapshot-mcp_trace ) ).
 cl_abap_unit_assert=>assert_equals( exp = 2 act = lines( h->snapshot-changes ) ).
 cl_abap_unit_assert=>assert_equals( exp = '7' act = h->snapshot-changes[ 1 ]-old_value ).
 cl_abap_unit_assert=>assert_initial( h->snapshot-changes[ 1 ]-new_value ).
 cl_abap_unit_assert=>assert_equals( exp = 4 act = h->snapshot-changes[ 1 ]-location-line ).
 cl_abap_unit_assert=>assert_equals( exp = 11 act = h->snapshot-changes[ 2 ]-location-line ).
 cl_abap_unit_assert=>assert_equals( exp = '10' act = h->snapshot-changes[ 2 ]-old_value ).
 cl_abap_unit_assert=>assert_equals( exp = '20' act = h->snapshot-changes[ 2 ]-new_value ).
 cl_abap_unit_assert=>assert_equals( exp = 3 act = h->snapshot-mcp_trace[ 5 ]-activation ).
ENDMETHOD.
ENDCLASS.`);
};
