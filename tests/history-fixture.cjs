// Isolated scalar history test. Only TPDA/GUI data types, search and table deltas are stubbed.
module.exports = function historyFixture({read, write, body}) {
  const base = read('zcl_smd_debugger_base.clas.abap');
  const mcp = read('z_smart_debugger_mcp.prog.abap');
  const types = mcp.slice(mcp.indexOf('    TYPES: BEGIN OF ty_variable'), mcp.indexOf('    DATA box TYPE'));
  const recorder = ['record_step','note_activation','save_hist','hist_value_changed'].map(m => body(base,m)).join('\n');
  const adapter = ['capture_stop','export_history'].map(m => body(mcp,m)).join('\n');
  write('zcl_history.clas.abap', `CLASS zcl_history DEFINITION PUBLIC.
PUBLIC SECTION.
TYPES tpda_include TYPE c LENGTH 40.
${types}
TYPES: BEGIN OF t_step, step TYPE i, activation TYPE i, program TYPE string, include TYPE tpda_include,
line TYPE i, stacklevel TYPE i, eventtype TYPE string, eventname TYPE string, time TYPE t, first TYPE abap_bool, last TYPE abap_bool, END OF t_step,
BEGIN OF t_value, step TYPE i, stack TYPE i, program TYPE string, eventtype TYPE string, eventname TYPE string,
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
METHODS: capture_stop IMPORTING frame TYPE ty_frame, export_history,
note_activation, record_step IMPORTING i_marker TYPE i OPTIONAL i_last TYPE abap_bool OPTIONAL,
build_tab_delta IMPORTING ir_old TYPE REF TO data CHANGING cs_hist TYPE t_value,
live_srch_matches IMPORTING state TYPE t_value RETURNING VALUE(hit) TYPE abap_bool,
hist_value_changed IMPORTING ir_old TYPE REF TO data ir_new TYPE REF TO data RETURNING VALUE(r_changed) TYPE abap_bool,
${base.match(/save_hist IMPORTING[\s\S]*?i_instance\s+TYPE string OPTIONAL/)[0]}.
ENDCLASS.
CLASS zcl_history IMPLEMENTATION.
METHOD build_tab_delta. ENDMETHOD.
METHOD live_srch_matches. ASSERT 1 = 0. ENDMETHOD.
${recorder}
${adapter}
ENDCLASS.`.replace('zcl_smd_appl=>var_table-name','c LENGTH 1000').replace(/\bxfeld\b/gi,'abap_bool').replace(/\babap_on\b/gi,'abap_true'));
  write('zcl_history.clas.testclasses.abap', `CLASS ltcl_history DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
PRIVATE SECTION.
METHODS nested FOR TESTING.
METHODS marker FOR TESTING.
ENDCLASS.
CLASS ltcl_history IMPLEMENTATION.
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
