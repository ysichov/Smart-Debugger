CLASS zcl_smd_stats DEFINITION PUBLIC INHERITING FROM zcl_smd_popup CREATE PUBLIC.
  PUBLIC SECTION.
    TYPES tt_steps TYPE STANDARD TABLE OF zcl_smd_appl=>t_step_counter WITH DEFAULT KEY.
    METHODS show IMPORTING it_steps TYPE tt_steps
                           io_parent TYPE REF TO cl_gui_dialogbox_container
                           step_offset TYPE i DEFAULT 0
                           io_window TYPE REF TO zcl_smd_window OPTIONAL.
  PRIVATE SECTION.
    DATA mo_stat_box TYPE REF TO cl_gui_dialogbox_container.
    DATA mo_stat_html TYPE REF TO cl_gui_html_viewer.
ENDCLASS.

CLASS zcl_smd_stats IMPLEMENTATION.
  METHOD show.
    DATA(lt_steps) = it_steps.
    DELETE lt_steps WHERE timed IS INITIAL.
    IF lt_steps IS INITIAL.
      MESSAGE 'No timed steps yet. Record steps first.' TYPE 'S'.
      RETURN.
    ENDIF.
    SORT lt_steps BY total_ms DESCENDING step ASCENDING.
    DATA: lv_skipped TYPE i, lv_full TYPE i,
          lv_total TYPE p LENGTH 12, lv_vars TYPE p LENGTH 12,
          lv_adv TYPE p LENGTH 12, lv_gui TYPE p LENGTH 12,
          lv_other TYPE p LENGTH 12, lv_pct TYPE i,
          lt_rows TYPE string_table, lv_code TYPE string.
    TYPES: BEGIN OF ty_report,
             prog TYPE syrepid,
             code TYPE string_table,
           END OF ty_report.
    DATA reports TYPE HASHED TABLE OF ty_report WITH UNIQUE KEY prog.
    LOOP AT lt_steps ASSIGNING FIELD-SYMBOL(<s>).
      CASE <s>-read_mode.
        WHEN 'Skip'. ADD 1 TO lv_skipped.
        WHEN 'Full'. ADD 1 TO lv_full.
      ENDCASE.
      ADD <s>-total_ms TO lv_total.
      ADD <s>-vars_ms TO lv_vars.
      ADD <s>-advance_ms TO lv_adv.
      lv_gui = lv_gui + <s>-editor_ms + <s>-slider_ms.
      ADD <s>-other_ms TO lv_other.
      CLEAR lv_code.
      IF io_window IS BOUND.
        READ TABLE io_window->mt_source WITH KEY include = <s>-from_inc ASSIGNING FIELD-SYMBOL(<src>).
        IF sy-subrc = 0 AND <src>-source IS BOUND AND <s>-from_line > 0.
          READ TABLE <src>-source->lines INDEX <s>-from_line INTO DATA(lv_line).
          IF sy-subrc = 0.
            lv_code = lv_line.
            SHIFT lv_code LEFT DELETING LEADING space.
            READ TABLE <src>-t_keytokens WITH KEY line = <s>-from_line INTO DATA(ls_op).
            IF sy-subrc = 0 AND <src>-scan IS BOUND AND ls_op-to > 0.
              READ TABLE <src>-scan->tokens INDEX ls_op-to INTO DATA(ls_end).
              IF sy-subrc = 0 AND ls_end-row > <s>-from_line.
                LOOP AT <src>-source->lines INTO lv_line FROM <s>-from_line + 1 TO ls_end-row.
                  SHIFT lv_line LEFT DELETING LEADING space.
                  lv_code = |{ lv_code } { lv_line }|.
                ENDLOOP.
              ENDIF.
            ENDIF.
          ENDIF.
        ENDIF.
      ELSEIF <s>-from_inc IS NOT INITIAL AND <s>-from_line > 0.
        "MCP has no editor cache. Load each include once, only on demand.
        READ TABLE reports WITH TABLE KEY prog = <s>-from_inc ASSIGNING FIELD-SYMBOL(<report>).
        IF sy-subrc <> 0.
          INSERT VALUE #( prog = <s>-from_inc ) INTO TABLE reports ASSIGNING <report>.
          READ REPORT <s>-from_inc INTO <report>-code.
        ENDIF.
        READ TABLE <report>-code INDEX <s>-from_line INTO lv_code.
        SHIFT lv_code LEFT DELETING LEADING space.
      ENDIF.
      IF lv_code IS INITIAL.
        lv_code = '(source unavailable)'.
      ENDIF.
      DATA(lv_loc) = |{ <s>-from_inc }:{ <s>-from_line } -> { <s>-include }:{ <s>-line }|.
      DATA(lv_phases) = COND string( WHEN <s>-hot_struct = abap_true
        THEN |<td>{ <s>-fetch_ms }</td><td>{ <s>-build_ms }</td><td>{ <s>-walk_ms }</td><td>{ <s>-history_ms }</td>|
        ELSE `<td></td><td></td><td></td><td></td>` ).
      APPEND |<tr><td>{ <s>-step + step_offset }</td><td class="tot">{ <s>-total_ms }</td>| &&
        |<td class="var">{ <s>-vars_ms }</td><td>{ <s>-read_mode }</td><td>{ <s>-reads }</td>| &&
        |<td class="txt">{ escape( val = <s>-hot_name format = cl_abap_format=>e_html_text ) }</td>| &&
        |<td>{ <s>-hot_ms }</td>{ lv_phases }<td>{ <s>-compare_ms }</td><td>{ <s>-delta_ms }</td>| &&
        |<td title="{ escape( val = lv_loc format = cl_abap_format=>e_html_attr ) }">| &&
        |{ <s>-from_line } &rarr; { <s>-line }</td>| &&
        |<td class="txt code">{ escape( val = lv_code format = cl_abap_format=>e_html_text ) }</td>| &&
        |<td>{ <s>-advance_ms }</td><td>{ <s>-editor_ms }</td><td>{ <s>-slider_ms }</td>| &&
        |<td>{ <s>-other_ms }</td></tr>| TO lt_rows.
    ENDLOOP.
    IF lv_total > 0.
      lv_pct = lv_vars * 100 / lv_total.
    ENDIF.
    DATA(lv_hint) = COND string( WHEN io_window IS BOUND
      THEN `Fetch / Build / Traverse / History split the slowest structure read only. `
      ELSE `MCP reads include nested fields. Vars includes history. Structure phases are unavailable. ` ).
    DATA(lv_html) =
      `<html><head><meta http-equiv="X-UA-Compatible" content="IE=edge"><meta charset="utf-8"><style>` &&
      `body{margin:4px;color:#18364c;font:11px Arial;background:white}p{margin:3px 0}` &&
      `table{width:100%;font:11px/14px Arial;border-spacing:0;font-variant-numeric:tabular-nums}td,th{padding:1px 3px;text-align:right;white-space:nowrap}` &&
      `th{background:#163a53;color:white;cursor:pointer;position:sticky;top:0}tr:nth-child(even){background:#edf4f8}` &&
      `.tot{font-weight:bold}.var,b{color:#a44112;font-weight:bold}.txt{text-align:left;max-width:155px;overflow:hidden;text-overflow:ellipsis}` &&
      `.code{font:11px/14px Consolas,monospace;max-width:30vw;width:100%}tr:hover{background:#fff0c9}tr.open .txt{white-space:normal;word-break:break-all}` &&
      `</style></head><body>` &&
      |<strong>{ lines( lt_steps ) } steps &nbsp; { lv_total } ms</strong> &nbsp; | &&
      |Full { lv_full } &nbsp; Skip { lv_skipped } &nbsp; | &&
      |<b>Variables { lv_vars } ms ({ lv_pct }%)</b> &nbsp; Advance { lv_adv } &nbsp; GUI { lv_gui } &nbsp; Other { lv_other }| &&
      `<p>ms. ` && lv_hint && `Cmp and Delta cover the whole step. ` &&
      `Click a heading to sort or a row to expand. Hover over line numbers for includes.</p>` &&
      `<table><thead><tr><th>Step</th><th>Total</th><th>Vars</th><th>Mode</th><th>Reads</th><th>Slowest read</th>` &&
      `<th>Read</th><th>Fetch</th><th>Build</th><th>Traverse</th><th>History</th><th title="Compare">Cmp</th><th>Delta</th><th>From &rarr; stop</th><th>Executed source</th>` &&
      `<th>Adv</th><th title="Editor">Ed</th><th title="Slider">Sl</th><th>Other</th></tr></thead><tbody>` &&
      concat_lines_of( table = lt_rows ) &&
      `</tbody></table><script>var t=document.getElementsByTagName("table")[0],b=t.tBodies[0],last=1,d=-1;` &&
      `t.tHead.onclick=function(e){var k=e.target.cellIndex;if(k==null)return;d=k===last?-d:(k===0?1:-1);last=k;` &&
      `var a=[];for(var i=0;i<b.rows.length;i++)a.push(b.rows[i]);a.sort(function(x,y){var u=x.cells[k].innerText,v=y.cells[k].innerText;` &&
      `if(!u||!v)return u?-1:v?1:0;return d*([3,5,14].indexOf(k)>=0?u.localeCompare(v):parseInt(u,10)-parseInt(v,10));});` &&
      `for(i=0;i<a.length;i++)b.appendChild(a[i]);};b.onclick=function(e){var r=e.target.parentNode;r.className=r.className?"":"open";};` &&
      `</script></body></html>`.
    "Refresh in place so the user's position and size survive a new run.
    READ TABLE zcl_smd_appl=>mt_popups WITH KEY parent = io_parent child = mo_stat_box TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0 OR mo_stat_box IS NOT BOUND.
      mo_stat_box = create( i_name = 'Stat - step timings' i_width = 1120 i_hight = 640 ).
      CHECK mo_stat_box IS BOUND.
      APPEND VALUE #( parent = io_parent child = mo_stat_box ) TO zcl_smd_appl=>mt_popups.
      SET HANDLER on_box_close FOR mo_stat_box.
      CREATE OBJECT mo_stat_html EXPORTING parent = mo_stat_box.
    ENDIF.
    DATA lt_html TYPE STANDARD TABLE OF w3html WITH EMPTY KEY.
    DATA lv_url TYPE cnht_url.
    DATA lv_offset TYPE i.
    WHILE lv_offset < strlen( lv_html ).
      DATA(lv_len) = nmin( val1 = 255 val2 = strlen( lv_html ) - lv_offset ).
      APPEND lv_html+lv_offset(lv_len) TO lt_html.
      ADD lv_len TO lv_offset.
    ENDWHILE.
    mo_stat_html->load_data( IMPORTING assigned_url = lv_url CHANGING data_table = lt_html ).
    mo_stat_html->show_data( url = lv_url ).
  ENDMETHOD.
ENDCLASS.
