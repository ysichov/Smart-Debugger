// Run history collection, table replay and search without SAP GUI.
module.exports = function historyFixture({read, write, body}) {
  const base = read('zcl_smd_debugger_base.clas.abap');
  const parser = read('zcl_smd_source_parser.clas.abap');
  const chains = parser.slice(parser.indexOf('      DATA lv_chain TYPE abap_bool.'), parser.indexOf('      "Resolve back edges once,'))
    .replace('source-source->lines','it_lines').replace('source-t_clear','rt_clear');
  const mcp = read('z_smart_debugger_mcp.prog.abap');
  const types = mcp.slice(mcp.indexOf('    TYPES: BEGIN OF ty_variable'), mcp.indexOf('    TYPES: BEGIN OF ty_segment'));
  // Exercise the production algorithms without SAP's runtime counters.
  const untimed = {hist_value_changed: 'compare_values', build_tab_delta: 'make_delta'};
  const recorder = ['record_step','note_activation','save_hist','hist_value_changed','hist_same_var','build_tab_delta','restore_tab_hist','search_hist','normalize_crit','hist_text_matches','hist_leaf_matches','collect_hist_leaves','crit_cond_matches','leaf_matches_crit'].map(m => untimed[m] ? body(base,untimed[m]).replace('METHOD '+untimed[m]+'.','METHOD '+m+'.') : body(base,m)).join('\n');
  // The local runtime treats INSERT LINES OF ... INDEX as a single row.
  const replay = recorder.replace('INSERT LINES OF <ins> INTO <tab> INDEX delta-delta_from.',
    'DATA(insert_at) = delta-delta_from. LOOP AT <ins> ASSIGNING FIELD-SYMBOL(<one>). INSERT <one> INTO <tab> INDEX insert_at. ADD 1 TO insert_at. ENDLOOP.');
  const adapter = ['capture_stop','export_history'].map(m => body(mcp,m)).join('\n');
  write('zcl_history.clas.abap', `CLASS zcl_history DEFINITION PUBLIC.
PUBLIC SECTION.
TYPES tpda_include TYPE c LENGTH 40.
${base.slice(base.indexOf('    TYPES: BEGIN OF ty_read_times,'),base.indexOf('          mv_reads TYPE i,')).trim().slice(0,-1)}.
DATA clock_us TYPE i.
METHODS read_phase IMPORTING i_next TYPE c.
TYPES tt_name_range TYPE RANGE OF string.
TYPES: BEGIN OF ty_clear, line TYPE i, name TYPE string, END OF ty_clear, tt_clear TYPE STANDARD TABLE OF ty_clear WITH EMPTY KEY.
CLASS-METHODS clear_targets IMPORTING it_lines TYPE string_table RETURNING VALUE(rt_clear) TYPE tt_clear.
CLASS-METHODS plan_reads IMPORTING it_words TYPE string_table EXPORTING et_names TYPE tt_name_range ev_mode TYPE string.
TYPES tpda_program TYPE c LENGTH 40.
TYPES tpda_sc_line TYPE i.
TYPES: ${base.slice(base.indexOf('BEGIN OF t_hist_hit,'),base.indexOf('BEGIN OF t_origin,')).trim().slice(0,-1)}.
${types}
DATA: estimated_bytes TYPE p LENGTH 16, offline TYPE abap_bool, steps_only TYPE abap_bool.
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
mt_state TYPE STANDARD TABLE OF t_value WITH NON-UNIQUE SORTED KEY by_name COMPONENTS name, mt_vars_hist TYPE STANDARD TABLE OF t_value,
mt_vars_hist_view TYPE HASHED TABLE OF t_value WITH UNIQUE KEY name program stack activation eventtype eventname, mt_selected_var TYPE STANDARD TABLE OF t_value,
mo_window TYPE REF TO zcl_history, m_direction TYPE abap_bool, m_live_srch_on TYPE abap_bool, m_is_find TYPE abap_bool.
${base.slice(base.indexOf('    CLASS-METHODS collect_hist_leaves'),base.indexOf('      "evaluates the armed')).trim().slice(0,-1)}.
METHODS: ${base.slice(base.indexOf('      crit_cond_matches IMPORTING'),base.indexOf('    DATA: mt_live_srch'))}
METHODS: search_hist IMPORTING it_crit TYPE tt_hist_crit RETURNING VALUE(rt_hits) TYPE tt_hist_hits,
restore_tab_hist IMPORTING is_hist TYPE t_value history_index TYPE i OPTIONAL RETURNING VALUE(rr_tab) TYPE REF TO data,
hist_same_var IMPORTING is_a TYPE t_value is_b TYPE t_value RETURNING VALUE(r_same) TYPE abap_bool,
capture_stop IMPORTING frame TYPE ty_frame, export_history,
note_activation, record_step IMPORTING i_marker TYPE i OPTIONAL i_last TYPE abap_bool OPTIONAL,
build_tab_delta IMPORTING ir_old TYPE REF TO data CHANGING cs_hist TYPE t_value,
live_srch_matches IMPORTING state TYPE t_value RETURNING VALUE(hit) TYPE abap_bool,
hist_value_changed IMPORTING ir_old TYPE REF TO data ir_new TYPE REF TO data RETURNING VALUE(r_changed) TYPE abap_bool,
${base.match(/save_hist IMPORTING[\s\S]*?i_instance\s+TYPE string OPTIONAL/)[0]}.
ENDCLASS.
CLASS zcl_history IMPLEMENTATION.

${body(base,'read_phase').replace('GET RUN TIME FIELD lv_now.', 'lv_now = clock_us.')}
METHOD live_srch_matches. ASSERT 1 = 0. ENDMETHOD.
METHOD clear_targets.
${chains}
ENDMETHOD.
${body(base,'plan_reads')}
${replay}
${adapter}
ENDCLASS.`.replaceAll('zcl_smd_appl=>var_table','t_value').replaceAll('zcl_smd_appl=>t_step_counter','t_step').replace(/\bxfeld\b/gi,'abap_bool').replace(/\babap_on\b/gi,'abap_true'));
  write('zcl_history.clas.testclasses.abap', `CLASS ltcl_history DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
PRIVATE SECTION.
METHODS nested FOR TESTING.
METHODS repeated_fields FOR TESTING.
METHODS targets FOR TESTING.
METHODS fast_reads FOR TESTING.
METHODS timings FOR TESTING.
METHODS replay FOR TESTING.
METHODS find_cell FOR TESTING.
METHODS marker FOR TESTING.
ENDCLASS.
CLASS ltcl_history IMPLEMENTATION.
METHOD timings.
 DATA(h) = NEW zcl_history( ).
 h->read_phase( 'F' ).
 h->clock_us = 100.
 h->read_phase( 'B' ).
 h->clock_us = 115.
 h->read_phase( 'F' ).
 h->clock_us = 150.
 h->read_phase( 'B' ).
 h->clock_us = 170.
 h->read_phase( 'T' ).
 h->clock_us = 175.
 h->read_phase( 'H' ).
 h->clock_us = 195.
 h->read_phase( 'T' ).
 h->clock_us = 200.
 h->read_phase( space ).
 ASSERT h->ms_read_times-fetch_us = 135 AND h->ms_read_times-build_us = 35.
 ASSERT h->ms_read_times-walk_us = 10 AND h->ms_read_times-history_us = 20.
ENDMETHOD.
METHOD fast_reads.
 DATA items TYPE zcl_history=>tt_name_range.
 DATA mode TYPE string.
 DATA(cleared) = zcl_history=>clear_targets( VALUE #( ( | CLEAR: ls_prelp, " note.| ) ( |* comment| )
   ( | lv_oper, lv_key.| ) ( |other = 1.| ) ) ).
 ASSERT lines( cleared ) = 3 AND cleared[ 1 ]-name = 'LS_PRELP' AND cleared[ 2 ]-line = 3 AND cleared[ 3 ]-name = 'LV_KEY'.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |DELETE| ) ( |LT_RETURN| ) ( |WHERE| ) ( |TYPE| ) ( |=| ) ( |LC_MSG_S| ) )
                          IMPORTING et_names = items ev_mode = mode ).
 ASSERT mode = 'Delete' AND lines( items ) = 1 AND items[ 1 ]-low = 'LT_RETURN'.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |UNKNOWN| ) ) IMPORTING et_names = items ev_mode = mode ).
 ASSERT items IS INITIAL AND mode IS INITIAL.
ENDMETHOD.
METHOD targets.
 DATA names TYPE zcl_history=>tt_name_range.
 DATA mode TYPE string.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |IF| ) ( |(| ) ( |X| ) ( |=| ) ( |Y| ) ( |)| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Reuse' AND names IS INITIAL.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |DATA(N)| ) ( |=| ) ( |LINES(| ) ( |T| ) ( |)| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Write' AND lines( names ) = 1 AND names[ 1 ]-low = 'N'.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |LOOP| ) ( |AT| ) ( |T| ) ( |ASSIGNING| ) ( |<ROW>| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Loop' AND names[ 1 ]-low = '<ROW>'.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |DO| ) ( |VARYING| ) ( |X| ) ( |FROM| ) ( |S-A| ) ( |NEXT| ) ( |S-B| )
                                                        ( |VARYING| ) ( |Y| ) ( |FROM| ) ( |S-C| ) ( |NEXT| ) ( |S-D| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Do' AND lines( names ) = 2 AND names[ 1 ]-low = 'X' AND names[ 2 ]-low = 'Y'.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |DO| ) ( |40| ) ( |TIMES| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Do' AND names IS INITIAL.
 zcl_history=>plan_reads( EXPORTING it_words = VALUE #( ( |CALL| ) ( |METHOD| ) ( |M| ) ( |EXPORTING| ) ( |I| ) ( |=| ) ( |A| )
                                                        ( |IMPORTING| ) ( |E| ) ( |=| ) ( |B-F| ) ( |CHANGING| ) ( |C| ) ( |=| ) ( |D| ) )
                          IMPORTING et_names = names ev_mode = mode ).
 ASSERT mode = 'Call' AND lines( names ) = 2 AND names[ 1 ]-low = 'B' AND names[ 2 ]-low = 'D'.
ENDMETHOD.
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
 DATA(restored) = h->restore_tab_hist( h->mt_vars_hist[ lines( h->mt_vars_hist ) ] ).
 ASSIGN restored->* TO FIELD-SYMBOL(<actual>).
 cl_abap_unit_assert=>assert_equals( exp = <rows> act = <actual> ).
 DATA(last_index) = lines( h->mt_vars_hist ).
 CLEAR <rows>.
 h->capture_stop( pos ).
 DATA(saved) = h->restore_tab_hist( is_hist = h->mt_vars_hist[ last_index ] history_index = last_index ).
 ASSIGN saved->* TO FIELD-SYMBOL(<saved>).
 cl_abap_unit_assert=>assert_equals( exp = <actual> act = <saved> ).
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
METHOD repeated_fields.
 DATA(h) = NEW zcl_history( ).
 h->ms_stack-program = 'A'.
 h->ms_stack-stacklevel = 1.
 DO 3 TIMES.
   DATA(pass) = sy-index.
   h->record_step( ).
   DO 40 TIMES.
     DATA(field_name) = |S-F{ sy-index }|.
     DATA value_ref TYPE REF TO i.
     CREATE DATA value_ref.
     value_ref->* = sy-index.
     IF pass = 3 AND sy-index = 17.
       value_ref->* = 99.
     ENDIF.
     h->save_hist( i_name = field_name i_fullname = field_name i_type = 'LOCAL' i_cl_leaf = 0
                   i_parent_calculated = 'S' ir_up = value_ref ).
   ENDDO.
 ENDDO.
 ASSERT lines( h->mt_state ) = 40 AND lines( h->mt_vars_hist_view ) = 40.
 ASSERT lines( h->mt_vars_hist ) = 41.
 ASSERT h->mt_vars_hist[ 17 ]-step = 1 AND h->mt_vars_hist[ 41 ]-step = 3.
 ASSIGN h->mt_vars_hist[ 17 ]-ref->* TO FIELD-SYMBOL(<first>).
 ASSIGN h->mt_vars_hist[ 41 ]-ref->* TO FIELD-SYMBOL(<last>).
 ASSERT <first> = 17 AND <last> = 99.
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
