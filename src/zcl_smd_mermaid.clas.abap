CLASS zcl_smd_mermaid DEFINITION PUBLIC INHERITING FROM zcl_smd_popup CREATE PUBLIC.

  PUBLIC SECTION.

    DATA: mo_debugger     TYPE REF TO zcl_smd_debugger_base,
          mo_mm_container TYPE REF TO cl_gui_container,
          mo_mm_toolbar   TYPE REF TO cl_gui_container,
          mo_toolbar      TYPE REF TO cl_gui_toolbar,
          mo_diagram      TYPE REF TO object,
          mv_type         TYPE string,
          mv_step         TYPE i,
          mv_live_source  TYPE string,
          mv_live_count   TYPE i,
          mv_detail       TYPE abap_bool,
          mv_detail_include TYPE program,
          mv_detail_title TYPE string,
          mv_detail_line TYPE i,
          mv_detail_depth TYPE i VALUE 2,
          mv_detail_direction TYPE ui_func VALUE 'LR',
          mv_detail_logic TYPE abap_bool,
          mv_detail_code TYPE abap_bool,
          mv_show_coverage TYPE abap_bool,
          mv_replay_started TYPE abap_bool,
          mt_live_names   TYPE string_table,
          mt_steps        TYPE zcl_smd_appl=>tt_steps.

    METHODS: constructor IMPORTING io_debugger TYPE REF TO zcl_smd_debugger_base
                                   i_type      TYPE string,

      steps_flow IMPORTING i_direction TYPE ui_func OPTIONAL,
      show_live_step,
      replay_live,
      refresh,
      hnd_live_close FOR EVENT close OF cl_gui_dialogbox_container,
      hnd_node_click FOR EVENT sapevent OF cl_gui_html_viewer
        IMPORTING action frame getdata postdata query_table,
      magic_search IMPORTING i_direction TYPE ui_func OPTIONAL,
      code_execution_scanner,
      parse_call IMPORTING i_program TYPE program i_index TYPE i i_stack TYPE i i_event TYPE string,
      add_toolbar_buttons,
      hnd_toolbar FOR EVENT function_selected OF cl_gui_toolbar IMPORTING fcode,
      open_mermaid IMPORTING i_mm_string TYPE string.

ENDCLASS.

CLASS zcl_smd_mermaid IMPLEMENTATION.

  METHOD constructor.

    DATA text TYPE text100.

    super->constructor( ).

    mo_debugger = io_debugger.
    mv_type = i_type.

    CHECK zcl_smd_appl=>is_mermaid_active = abap_true.

    DATA: lv_width TYPE i VALUE 1000,
          lv_hight TYPE i VALUE 300.

    CASE mv_type.
      WHEN 'DIAG'.
        text = 'Calls flow'.
      WHEN 'SMART'.
        text = 'Calculations sequence'.
      WHEN 'LIVE'.
        DATA lv_parts TYPE TABLE OF string.
        DATA(ls) = mo_debugger->ms_stack.
        DATA lv_loc TYPE string.
        IF ls-eventtype = 'METHOD'.
          SPLIT ls-program AT '=' INTO TABLE lv_parts.
          lv_loc = |{ lv_parts[ 1 ] }->{ ls-eventname }|.
        ELSEIF ls-eventtype = 'FUNCTION'.
          lv_loc = |FUNCTION { ls-eventname }|.
        ELSE.
          lv_loc = |{ ls-program }:{ ls-eventname }|.
        ENDIF.
        text = |Debug History - step { mo_debugger->m_step }, stack { ls-stacklevel }, { lv_loc }|.
        lv_width = 1200.
        lv_hight = 600.
    ENDCASE.

    IF mo_box IS INITIAL.
      mo_box = create( i_name = text i_width = lv_width i_hight = lv_hight ).
      "save new popup ref
      APPEND INITIAL LINE TO zcl_smd_appl=>mt_popups ASSIGNING FIELD-SYMBOL(<popup>).
      <popup>-parent = mo_debugger->mo_window->mo_box.
      <popup>-child = mo_box.

      SET HANDLER on_box_close FOR mo_box.

      CREATE OBJECT mo_splitter
        EXPORTING
          parent  = mo_box
          rows    = 2
          columns = 1
        EXCEPTIONS
          OTHERS  = 1.

      mo_splitter->get_container(
        EXPORTING
          row       = 2
          column    = 1
        RECEIVING
          container = mo_mm_container ).

      mo_splitter->get_container(
        EXPORTING
          row       = 1
          column    = 1
        RECEIVING
          container = mo_mm_toolbar ).

      mo_splitter->set_row_height( id = 1 height = '3' ).
      mo_splitter->set_row_height( id = 2 height = '70' ).

      mo_splitter->set_row_sash( id    = 1
                                 type  = 0
                                 value = 0 ).

      CREATE OBJECT mo_toolbar EXPORTING parent = mo_mm_toolbar.
      add_toolbar_buttons( ).
      mo_toolbar->set_visible( 'X' ).
    ENDIF.
    CASE mv_type.
      WHEN 'DIAG'.
        steps_flow( ).
      WHEN 'SMART'.
        magic_search( ).
      WHEN 'LIVE'.
        "own close handler so the debugger can drop its persistent reference
        SET HANDLER me->hnd_live_close FOR mo_box.
        "Show the first recorded custom-code frame immediately.
        mv_step = 0.
        LOOP AT mo_debugger->mt_steps INTO DATA(ls_initial_step).
          IF mo_debugger->is_z_or_custom_code( i_program = ls_initial_step-program i_include = ls_initial_step-include ) = abap_true.
            mv_step = sy-tabix.
            EXIT.
          ENDIF.
        ENDLOOP.
        steps_flow( ).
        replay_live( ).
    ENDCASE.

  ENDMETHOD.

  METHOD refresh.
    "re-render the live graph from the current step trace (frame changed)
    CHECK mo_box IS NOT INITIAL.
    IF mv_type = 'LIVE'.
      mv_step = lines( mo_debugger->mt_steps ).
    ENDIF.
    steps_flow( ).
  ENDMETHOD.

  METHOD hnd_live_close.
    "user closed the live-graph window: drop the debugger's reference so the
    "next long F6/F8 run recreates it instead of refreshing a freed control
    CLEAR mo_box.
    IF mo_debugger IS BOUND.
      CLEAR mo_debugger->mo_live_graph.
    ENDIF.
  ENDMETHOD.

  METHOD steps_flow.

    IF mv_type = 'LIVE' AND mv_live_source IS NOT INITIAL
      AND mv_live_count = lines( mo_debugger->mt_steps ).
      show_live_step( ).
      RETURN.
    ENDIF.

    TYPES: BEGIN OF lty_entity,
             event TYPE string,
             name  TYPE string,
           END OF lty_entity,
           BEGIN OF t_ind,
             from TYPE i,
             to   TYPE i,
           END OF t_ind  .

    DATA: mm_string TYPE string,
          name      TYPE string,
          entities  TYPE TABLE OF lty_entity,
          entity    TYPE lty_entity,
*          ind1      TYPE i,
*          ind2      TYPE i,
          parts     TYPE TABLE OF string,
          step      LIKE LINE OF mo_debugger->mt_steps,
          ind       TYPE t_ind,
          indexes   TYPE TABLE OF t_ind.


    DATA(copy) = mo_debugger->mt_steps.

    "LIVE graph: skip standard SAP classes / function modules - we step straight
    "out of them (F7), so they only clutter the call graph with transient nodes
    IF mv_type = 'LIVE'.
      DATA lt_keep LIKE copy.
      LOOP AT copy INTO DATA(cstep).
        IF mo_debugger->is_z_or_custom_code( i_program = cstep-program i_include = cstep-include ) = abap_true.
          READ TABLE lt_keep INDEX lines( lt_keep ) ASSIGNING FIELD-SYMBOL(<last_kept>).
          IF sy-subrc = 0
            AND <last_kept>-program = cstep-program
            AND <last_kept>-eventname = cstep-eventname
            AND <last_kept>-eventtype = cstep-eventtype
            AND <last_kept>-stacklevel = cstep-stacklevel.
            <last_kept> = cstep.
            CONTINUE.
          ENDIF.
          APPEND cstep TO lt_keep.
        ENDIF.
      ENDLOOP.
      copy = lt_keep.
      "Do not replace a valid diagram with an empty filtered frame.
      IF copy IS INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    LOOP AT copy ASSIGNING FIELD-SYMBOL(<copy>).
      CLEAR entity.
      IF <copy>-eventtype = 'METHOD'.
        SPLIT <copy>-program AT '=' INTO TABLE parts.
        <copy>-eventname = entity-name = |"{ parts[ 1 ] }->{ <copy>-eventname }"|.
        entity-event = <copy>-eventtype.

      ELSEIF <copy>-eventtype = 'FUNCTION'.
        <copy>-eventname = entity-name = |"{ <copy>-eventtype }:{ <copy>-eventname }"|.
      ELSE.
        <copy>-eventname = entity-name = |"{ <copy>-program }:{ <copy>-eventname }"|.
      ENDIF.

      COLLECT entity INTO entities.
    ENDLOOP.

    CLEAR step.

    IF i_direction IS INITIAL.
      mm_string = |graph TD\n |.
    ELSE.
      mm_string = |graph { i_direction }\n |.
    ENDIF.

    "Declare nodes explicitly: a trace with no call edge must still draw.
    LOOP AT entities INTO DATA(ls_entity).
      IF mv_type = 'LIVE'.
        DATA(lv_label) = ls_entity-name.
        REPLACE ALL OCCURRENCES OF '"' IN lv_label WITH ''.
        mm_string = |{ mm_string }{ sy-tabix }("{ lv_label }")\n|.
      ELSE.
        mm_string = |{ mm_string }{ sy-tabix }({ ls_entity-name })\n|.
      ENDIF.
    ENDLOOP.
    IF mv_type = 'LIVE'.
      CLEAR mt_live_names.
      LOOP AT entities INTO ls_entity.
        APPEND ls_entity-name TO mt_live_names.
      ENDLOOP.
    ENDIF.

    "build call edges via a real frame stack so an edge is only drawn from the
    "actual parent frame (one level up); this avoids the spurious "back" arrows
    "that appear when the textually-previous step is a sibling that already
    "returned (especially after standard-code frames were filtered out)
    TYPES: BEGIN OF lty_frame,
             level TYPE i,
             name  TYPE string,
           END OF lty_frame.
    DATA: lt_frame TYPE TABLE OF lty_frame,
          ls_frame TYPE lty_frame,
          ls_top   TYPE lty_frame.

    LOOP AT copy INTO DATA(step2).
      DATA(lv_lvl) = step2-stacklevel.

      "drop frames that have already returned (deeper than the current level)
      DELETE lt_frame WHERE level > lv_lvl.

      READ TABLE lt_frame INDEX lines( lt_frame ) INTO ls_top.
      IF sy-subrc = 0 AND ls_top-level = lv_lvl AND ls_top-name = step2-eventname.
        CONTINUE. "same frame, just another statement - no new edge
      ENDIF.

      "a different frame now occupies this level: drop the stale sibling first
      IF sy-subrc = 0 AND ls_top-level = lv_lvl.
        DELETE lt_frame INDEX lines( lt_frame ).
      ENDIF.

      "caller = whatever frame is now on top (the real parent, one level up)
      READ TABLE lt_frame INDEX lines( lt_frame ) INTO DATA(ls_caller).
      IF sy-subrc = 0.
        READ TABLE entities WITH KEY name = ls_caller-name TRANSPORTING NO FIELDS.
        ind-from = sy-tabix.
        READ TABLE entities WITH KEY name = step2-eventname TRANSPORTING NO FIELDS.
        ind-to = sy-tabix.
        READ TABLE indexes WITH KEY from = ind-from to = ind-to TRANSPORTING NO FIELDS.
        "skip self-loops (same node id on both ends - e.g. recursion or a name
        "collision) and already-drawn edges
        IF sy-subrc <> 0 AND ind-from <> ind-to.
          mm_string = |{ mm_string }{ ind-from } --> { ind-to }\n|.
          APPEND ind TO indexes.
        ENDIF.
      ENDIF.

      "push the newly entered frame
      ls_frame-level = lv_lvl.
      ls_frame-name  = step2-eventname.
      APPEND ls_frame TO lt_frame.
    ENDLOOP.
    mm_string = |{  mm_string }\n|.

    "LIVE mode: header with live counters + green "active" node. The window
    "caption is not redrawn mid-run (only the mermaid HTML refreshes), so the
    "step/stack are shown as a header node inside the graph.
    IF mv_type = 'LIVE'.
      mv_live_source = mm_string.
      mv_live_count = lines( mo_debugger->mt_steps ).
      open_mermaid( mv_live_source ).
    ELSE.
      open_mermaid( mm_string ).
    ENDIF.

  ENDMETHOD.

  METHOD show_live_step.

    CHECK mv_live_source IS NOT INITIAL.
    DATA(lv_source) = mv_live_source.
    DATA(lv_index) = mv_step.
    IF lv_index < 1 OR lv_index > lines( mo_debugger->mt_steps ).
      lv_index = lines( mo_debugger->mt_steps ).
    ENDIF.
    READ TABLE mo_debugger->mt_steps INDEX lv_index INTO DATA(ls_step).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    lv_source = |{ lv_source }hdr["Step { ls_step-step } &#124; stack { ls_step-stacklevel }"]\n|.
    lv_source = |{ lv_source }classDef hdrcls fill:#fff3cd,stroke:#856404,color:#000\nclass hdr hdrcls\n|.

    "Find the latest custom-code frame up to the playback cursor.
    WHILE lv_index > 0.
      READ TABLE mo_debugger->mt_steps INDEX lv_index INTO ls_step.
      IF mo_debugger->is_z_or_custom_code( i_program = ls_step-program i_include = ls_step-include ) = abap_true.
        EXIT.
      ENDIF.
      SUBTRACT 1 FROM lv_index.
    ENDWHILE.
    IF lv_index > 0.
      DATA(lv_name) = ||.
      IF ls_step-eventtype = 'METHOD'.
        DATA: lv_class TYPE string,
              lv_rest  TYPE string.
        SPLIT ls_step-program AT '=' INTO lv_class lv_rest.
        lv_name = |"{ lv_class }->{ ls_step-eventname }"|.
      ELSEIF ls_step-eventtype = 'FUNCTION'.
        lv_name = |"FUNCTION:{ ls_step-eventname }"|.
      ELSE.
        lv_name = |"{ ls_step-program }:{ ls_step-eventname }"|.
      ENDIF.
      READ TABLE mt_live_names WITH KEY table_line = lv_name TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        lv_source = |{ lv_source }classDef active fill:#4caf50,stroke:#2e7d32,color:#fff\nclass { sy-tabix } active\n|.
      ENDIF.
    ENDIF.
    open_mermaid( lv_source ).

  ENDMETHOD.

  METHOD replay_live.

    CHECK mv_live_source IS NOT INITIAL.
    "Mermaid renders the complete graph; JavaScript colours its existing SVG
    "nodes without calling DISPLAY for every recorded step.
    DATA lv_html TYPE string.
    CALL METHOD mo_diagram->('GET_CURRENT_HTML_STRING') RECEIVING result = lv_html.

    DATA: lv_sequence TYPE string,
          lv_numbers  TYPE string,
          lv_levels   TYPE string.
    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step).
      DATA lv_node_id TYPE i.
      CLEAR lv_node_id.
      IF mo_debugger->is_z_or_custom_code( i_program = ls_step-program i_include = ls_step-include ) = abap_true.
        DATA(lv_name) = ||.
        IF ls_step-eventtype = 'METHOD'.
          DATA: lv_class TYPE string,
                lv_rest  TYPE string.
          SPLIT ls_step-program AT '=' INTO lv_class lv_rest.
          lv_name = |"{ lv_class }->{ ls_step-eventname }"|.
        ELSEIF ls_step-eventtype = 'FUNCTION'.
          lv_name = |"FUNCTION:{ ls_step-eventname }"|.
        ELSE.
          lv_name = |"{ ls_step-program }:{ ls_step-eventname }"|.
        ENDIF.
        READ TABLE mt_live_names WITH KEY table_line = lv_name TRANSPORTING NO FIELDS.
        IF sy-subrc = 0.
          lv_node_id = sy-tabix.
        ENDIF.
      ENDIF.
      IF lv_sequence IS NOT INITIAL.
        lv_sequence = lv_sequence && ','.
        lv_numbers = lv_numbers && ','.
        lv_levels = lv_levels && ','.
      ENDIF.
      lv_sequence = lv_sequence && |{ lv_node_id }|.
      lv_numbers = lv_numbers && |{ ls_step-step }|.
      lv_levels = lv_levels && |{ ls_step-stacklevel }|.
    ENDLOOP.

    DATA(lv_source_json) = /ui2/cl_json=>serialize( data = mv_live_source ).
    DATA(lv_initial) = COND string( WHEN mv_replay_started = abap_true THEN '1' ELSE '0' ).
    mv_replay_started = abap_true.
    DATA(lv_script) = '<style>#smd-controls{position:sticky;top:0;z-index:9999;background:white;'
      && 'display:flex;align-items:center;gap:6px;flex-wrap:wrap;padding:4px;}'
      && '#smd-controls input[type=number]{width:70px}#smd-step{width:240px}'
      && '#smd-depth,#smd-zoom-live{width:100px}</style><div id="smd-controls">'
      && '<input id="smd-step" type="range" min="0" max="'
      && |{ lines( mo_debugger->mt_steps ) }| && '" value="'
      && |{ lines( mo_debugger->mt_steps ) }| && '"'
      && ' title="Recorded step">'
      && '<span id="smd-position">0 / '
      && |{ lines( mo_debugger->mt_steps ) }| && '</span>'
      && '<button id="smd-stop">Stop</button><button id="smd-run">Run</button>'
      && 'From <input id="smd-from" type="number" min="1" value="1" style="width:70px">'
      && ' To <input id="smd-to" type="number" min="1" style="width:70px">'
      && ' Stack ≤ <input id="smd-depth" type="range" style="width:120px">'
      && ' <span id="smd-depth-value"></span>'
      && 'Zoom <input id="smd-zoom-live" type="range" min="20" max="300" value="100">'
      && ' <span id="smd-zoom-value">100%</span> <button id="smd-fit-live">Fit</button></div>'
      && '<script>(function(){var restoreState=' && lv_initial && ';var graphSource=' && lv_source_json && ';var rawIds=[' && lv_sequence && '],rawSteps=[' && lv_numbers
      && '],rawLevels=[' && lv_levels && '],ids=[],steps=[],levels=[],totals=[],seen={},'
      && 'rawToGroup=[],groupEnd=[];'
      && 'document.body.insertBefore(document.getElementById("smd-controls"),document.body.firstChild);'
      && 'rawIds.forEach(function(id,i){if(id)seen[id]=(seen[id]||0)+1;'
      && 'var k=ids.length-1;if(k>=0&&ids[k]===id){'
      && 'steps[k]=rawSteps[i];levels[k]=rawLevels[i];totals[k]=seen[id];groupEnd[k]=i;'
      && '}else{ids.push(id);steps.push(rawSteps[i]);'
      && 'levels.push(rawLevels[i]);totals.push(seen[id]);groupEnd.push(i);}'
      && 'rawToGroup[i]=ids.length-1;});'
      && 'var pos=0,previous=null,timer=null,counts={};'
      && 'var slider=document.getElementById("smd-step");slider.max=rawIds.length;'
      && 'var position=document.getElementById("smd-position");'
      && 'var zoom=document.getElementById("smd-zoom-live"),zoomValue=document.getElementById("smd-zoom-value");'
      && 'function zoomGraph(){var svg=document.querySelector(".mermaid svg");if(!svg)return;'
      && 'var box=svg.viewBox.baseVal,z=Number(zoom.value)/100;svg.style.maxWidth="none";'
      && 'svg.style.width=(box.width*z)+"px";svg.style.height=(box.height*z)+"px";zoomValue.textContent=zoom.value+"%";}'
      && 'zoom.oninput=zoomGraph;document.getElementById("smd-fit-live").onclick=function(){'
      && 'var svg=document.querySelector(".mermaid svg");if(!svg)return;var box=svg.viewBox.baseVal;'
      && 'zoom.value=Math.max(20,Math.min(300,Math.floor(100*Math.min((innerWidth-32)/box.width,(innerHeight-130)/box.height))));zoomGraph();};'
      && 'function showPosition(){var n=Number(slider.value);'
      && 'position.textContent=(n?rawSteps[n-1]:0)+" / "+rawIds.length;}'
      && 'function node(id){var svg=document.querySelector("svg");'
      && 'return svg&&svg.querySelector("g.node[id^=flowchart-"+id+"-]");}'
      && 'function label(n){return n&&(n.querySelector(".nodeLabel")'
      && '||n.querySelector("foreignObject span")||n.querySelector("text"));}'
      && 'function color(n,on){if(!n)return;'
      && 'n.querySelectorAll("rect,polygon,ellipse,path").forEach(function(s){'
      && 's.style.fill=on?"#4caf50":"";s.style.stroke=on?"#2e7d32":"";});'
      && 'n.querySelectorAll("text,span").forEach(function(s){'
      && 's.style.color=on?"#fff":"";s.style.fill=on?"#fff":"";});}'
      && 'var from=document.getElementById("smd-from"),to=document.getElementById("smd-to");'
      && 'from.max=to.max=rawIds.length;to.value=rawIds.length;'
      && 'var depth=document.getElementById("smd-depth"),depthValue=document.getElementById("smd-depth-value");'
      && 'var saved=null;try{if(restoreState)saved=JSON.parse(sessionStorage.getItem("smd-live-state")||"null");}catch(e){}'
      && 'function saveState(){try{sessionStorage.setItem("smd-live-state",JSON.stringify({'
      && 'from:from.value,to:to.value,depth:depth.value,step:slider.value}));}catch(e){}}'
      && 'function depthBounds(){var min=Infinity,max=-Infinity;'
      && 'for(var i=Number(from.value)-1;i<Number(to.value);i++){'
      && 'min=Math.min(min,rawLevels[i]);max=Math.max(max,rawLevels[i]);}'
      && 'if(!isFinite(min)){min=0;max=0;}depth.min=min;depth.max=max;'
      && 'depth.value=max;depthValue.textContent=max;}'
      && 'function bounds(){var a=Math.max(1,Math.min(rawIds.length,Number(from.value)||1));'
      && 'var b=Math.max(a,Math.min(rawIds.length,Number(to.value)||rawIds.length));'
      && 'from.value=a;to.value=b;slider.min=a;slider.max=b;'
      && 'slider.value=Math.max(a,Math.min(b,Number(slider.value)||a));}'
      && 'var renderVersion=0;'
      && 'function redraw(){if(timer)clearTimeout(timer);timer=null;bounds();slider.value=to.value;'
      && 'var selected={},a=Number(from.value)-1,b=Number(to.value),limit=Number(depth.value);'
      && 'for(var i=a;i<b;i++)if(rawIds[i]&&rawLevels[i]<=limit)selected[rawIds[i]]=true;'
      && 'var lines=graphSource.split(/\\n|\n/),out=[lines[0]];'
      && 'lines.slice(1).forEach(function(line){var e=/^\s*(\d+)\s*-->\s*(\d+)/.exec(line);'
      && 'var n=/^\s*(\d+)\s*\(/.exec(line);'
      && 'if(e?selected[e[1]]&&selected[e[2]]:n&&selected[n[1]])out.push(line);});'
      && 'if(out.length===1)out.push("empty[No steps in range]");'
      && 'var version=++renderVersion;'
      && 'Promise.resolve(mermaid.render("smdgraph"+version,out.join("\n"))).then(function(result){'
      && 'if(version!==renderVersion)return;var old=document.querySelector("svg");if(!old)return;'
      && 'var host=old.parentNode;host.innerHTML=typeof result==="string"?result:result.svg;'
      && 'var svg=host.querySelector("svg");if(svg){svg.style.maxWidth="100%";svg.style.width="100%";'
      && 'svg.style.height="auto";svg.setAttribute("preserveAspectRatio","xMidYMid meet");}'
      && 'previous=null;update();}).catch(function(err){console.error(err);});}'
      && 'function update(){if(!document.querySelector("svg")){setTimeout(update,100);return;}'
      && 'color(previous,false);previous=null;counts={};var end=Number(slider.value)-1;'
      && 'depthValue.textContent=depth.value;'
      && 'for(var i=Number(from.value)-1;i<=end;i++)if(rawIds[i]&&rawLevels[i]<=Number(depth.value))'
      && 'counts[rawIds[i]]=(counts[rawIds[i]]||0)+1;'
      && 'document.querySelectorAll("svg g.node").forEach(function(n){'
      && 'var m=/flowchart-(\d+)-/.exec(n.id);if(!m)return;'
      && 'var count=counts[m[1]]||0;n.style.display=count?"":"none";'
      && 'var l=label(n);if(l)l.textContent=l.textContent.replace(/\s*\(\d+\)$/, "")'
      && '+(count?" ("+count+")":"");});'
      && 'document.querySelectorAll("svg .edgePath,svg .edgeLabel,svg path.flowchart-link").forEach(function(e){'
      && 'var id=e.id||(e.querySelector("[id]")||{}).id||"";'
      && 'var m=/(?:L|LS)[-_](\d+)[-_](?:LE[-_])?(\d+)(?:[-_]|$)/.exec(id);'
      && 'if(m)e.style.visibility=counts[m[1]]&&counts[m[2]]?"visible":"hidden";});'
      && 'previous=rawLevels[end]<=Number(depth.value)?node(rawIds[end]):null;color(previous,true);showPosition();saveState();}'
      && 'function paint(){if(!document.querySelector("svg")){timer=setTimeout(paint,100);return;}'
      && 'var end=Number(slider.value);if(end>=Number(to.value)){timer=null;return;}'
      && 'var group=rawToGroup[end];slider.value=Math.min(Number(to.value),groupEnd[group]+1);'
      && 'update();timer=setTimeout(paint,120);}'
      && 'slider.oninput=function(){if(timer)clearTimeout(timer);timer=null;update();};'
      && 'depth.oninput=function(){depthValue.textContent=depth.value;saveState();};depth.onchange=redraw;'
      && 'from.onchange=to.onchange=function(){bounds();depthBounds();redraw();};'
      && 'document.getElementById("smd-run").onclick=function(){'
      && 'if(timer)clearTimeout(timer);timer=null;paint();};'
      && 'document.getElementById("smd-stop").onclick=function(){'
      && 'if(timer)clearTimeout(timer);timer=null;};'
      && 'if(saved){from.value=saved.from;to.value=saved.to;}bounds();depthBounds();'
      && 'if(saved){depth.value=Math.max(Number(depth.min),Math.min(Number(depth.max),Number(saved.depth)));'
      && 'slider.value=Math.max(Number(slider.min),Math.min(Number(slider.max),Number(saved.step)));'
      && 'var restored=slider.value;redraw();slider.value=restored;}else{update();}'
      && 'document.addEventListener("click",function(e){'
      && 'var n=e.target.closest("g.node");if(!n)return;'
      && 'var m=/flowchart-(\d+)-/.exec(n.id);if(!m)return;'
      && 'var f=document.createElement("form");f.method="post";'
      && 'f.action="sapevent:SMDNODE_"+m[1];document.body.appendChild(f);f.submit();});'
      && '})();</script></body>'.
    REPLACE FIRST OCCURRENCE OF '</body>' IN lv_html WITH lv_script.

    DATA lt_html TYPE STANDARD TABLE OF w3html WITH EMPTY KEY.
    DATA lv_offset TYPE i VALUE 0.
    WHILE lv_offset < strlen( lv_html ).
      DATA(lv_length) = strlen( lv_html ) - lv_offset.
      IF lv_length > 255.
        lv_length = 255.
      ENDIF.
      APPEND lv_html+lv_offset(lv_length) TO lt_html.
      ADD lv_length TO lv_offset.
    ENDWHILE.
    DATA lo_viewer TYPE REF TO cl_gui_html_viewer.
    CALL METHOD mo_diagram->('GET_HTML_VIEWER') RECEIVING result = lo_viewer.
    SET HANDLER me->hnd_node_click FOR lo_viewer.
    DATA lv_url TYPE cnht_url.
    lo_viewer->load_data( IMPORTING assigned_url = lv_url CHANGING data_table = lt_html ).
    lo_viewer->show_data( url = lv_url ).

  ENDMETHOD.

  METHOD hnd_node_click.
    IF mv_detail = abap_true AND action CP 'SMDDEPTH_*'.
      DATA lv_depth_text TYPE string.
      DATA lv_view_text TYPE string.
      SPLIT action+9 AT '_' INTO lv_depth_text lv_view_text.
      mv_detail_depth = CONV i( lv_depth_text ).
      mv_detail_code = COND abap_bool( WHEN lv_view_text = 'CODE' THEN abap_true ELSE abap_false ).
      magic_search( ).
      RETURN.
    ENDIF.
    IF mv_detail = abap_true AND action = 'SMDLOGIC'.
      mv_detail_logic = COND abap_bool( WHEN mv_detail_logic IS INITIAL THEN abap_true ELSE abap_false ).
      magic_search( ).
      RETURN.
    ENDIF.
    IF mv_type = 'LIVE' AND action = 'SMDBACK'.
      CLEAR mv_detail.
      open_mermaid( mv_live_source ).
      replay_live( ).
      RETURN.
    ENDIF.
    CHECK mv_type = 'LIVE' AND action CP 'SMDNODE_*'.
    DATA(lv_id) = CONV i( action+8 ).
    READ TABLE mt_live_names INDEX lv_id INTO DATA(lv_name).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    LOOP AT mo_debugger->mt_steps INTO DATA(ls_step).
      DATA(lv_step_name) = ||.
      IF ls_step-eventtype = 'METHOD'.
        DATA: lv_class TYPE string,
              lv_rest  TYPE string.
        SPLIT ls_step-program AT '=' INTO lv_class lv_rest.
        lv_step_name = |"{ lv_class }->{ ls_step-eventname }"|.
      ELSEIF ls_step-eventtype = 'FUNCTION'.
        lv_step_name = |"FUNCTION:{ ls_step-eventname }"|.
      ELSE.
        lv_step_name = |"{ ls_step-program }:{ ls_step-eventname }"|.
      ENDIF.
      IF lv_step_name = lv_name.
        READ TABLE mo_debugger->mo_window->mt_source
          WITH KEY include = ls_step-include TRANSPORTING NO FIELDS.
        IF sy-subrc <> 0.
          zcl_smd_source_parser=>parse_tokens(
            i_program = ls_step-include io_debugger = mo_debugger ).
        ENDIF.
        DATA(ls_current) = mo_debugger->mo_window->m_prg.
        mo_debugger->mo_window->m_prg-include = ls_step-include.
        mo_debugger->mo_window->set_program( ls_step-include ).
        mo_debugger->mo_window->set_program_line( ls_step-line ).
        mo_debugger->mo_window->m_prg = ls_current.
        mv_detail_include = ls_step-include.
        mv_detail_title = lv_step_name.
        REPLACE ALL OCCURRENCES OF '"' IN mv_detail_title WITH ''.
        mv_detail_line = ls_step-line.
        mv_detail = abap_true.
        magic_search( ).
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD magic_search.

    IF i_direction IS NOT INITIAL.
      mv_detail_direction = i_direction.
    ENDIF.

    " Control-structure scheme of the include on display. The former
    " implementation paired IF/ENDIF and counted nesting by hand; the
    " scanner already carries that information, so it is read from there.
    DATA(lv_include) = mo_debugger->mo_window->m_prg-include.
    IF mv_detail = abap_true.
      lv_include = mv_detail_include.
    ENDIF.
    READ TABLE mo_debugger->mo_window->mt_source
      WITH KEY include = lv_include INTO DATA(ls_src).
    IF sy-subrc <> 0 AND mv_detail IS INITIAL.
      READ TABLE mo_debugger->mo_window->mt_source INDEX 1 INTO ls_src.
    ENDIF.
    CHECK ls_src-source IS BOUND.

    DATA(lv_max_depth) = zcl_smd_code_scheme=>max_depth(
      it_source = ls_src-source->lines it_kw = ls_src-t_keytokens
      io_scan = ls_src-scan i_line = mv_detail_line ).
    IF mv_detail_depth > lv_max_depth.
      mv_detail_depth = lv_max_depth.
    ENDIF.

    DATA(lv_mm) = zcl_smd_code_scheme=>build(
      it_source = ls_src-source->lines
      it_kw     = ls_src-t_keytokens
      io_scan   = ls_src-scan
      i_title   = COND string( WHEN mv_detail = abap_true THEN mv_detail_title
                              ELSE CONV string( ls_src-include ) )
      i_line    = mv_detail_line
      i_depth   = mv_detail_depth
      i_logic   = mv_detail_logic ).

    IF lv_mm IS INITIAL.
      MESSAGE 'No method or form found at this position' TYPE 'I'.
      mv_detail = abap_false.
      replay_live( ).
      RETURN.
    ENDIF.

    IF mv_detail_direction = 'TB' OR mv_detail_direction = 'TD'.
      REPLACE FIRST OCCURRENCE OF 'flowchart LR' IN lv_mm WITH 'flowchart TD'.
    ENDIF.

    open_mermaid( lv_mm ).
    IF mv_type = 'LIVE' AND mv_detail = abap_true.
      DATA lv_detail_html TYPE string.
      CALL METHOD mo_diagram->('GET_CURRENT_HTML_STRING') RECEIVING result = lv_detail_html.
      DATA(lv_code) = zcl_smd_code_scheme=>code_view(
        it_source = ls_src-source->lines it_kw = ls_src-t_keytokens io_scan = ls_src-scan
        i_line = mv_detail_line i_depth = mv_detail_depth ).
      DATA(lv_code_json) = /ui2/cl_json=>serialize( data = lv_code ).
      DATA lt_covered TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
      LOOP AT mo_debugger->mt_steps INTO DATA(ls_covered) WHERE include = lv_include.
        INSERT ls_covered-line INTO TABLE lt_covered.
      ENDLOOP.
      IF ls_src-scan IS BOUND.
        LOOP AT ls_src-scan->statements INTO DATA(ls_coverage_stmt).
          READ TABLE ls_src-scan->tokens INTO DATA(ls_token_first) INDEX ls_coverage_stmt-from.
          IF sy-subrc <> 0. CONTINUE. ENDIF.
          READ TABLE ls_src-scan->tokens INTO DATA(ls_token_last) INDEX ls_coverage_stmt-to.
          IF sy-subrc <> 0. CONTINUE. ENDIF.
          LOOP AT mo_debugger->mt_steps TRANSPORTING NO FIELDS
            WHERE include = lv_include AND line >= ls_token_first-row AND line <= ls_token_last-row.
            DATA(lv_coverage_line) = ls_token_first-row.
            WHILE lv_coverage_line <= ls_token_last-row.
              INSERT lv_coverage_line INTO TABLE lt_covered.
              ADD 1 TO lv_coverage_line.
            ENDWHILE.
            EXIT.
          ENDLOOP.
        ENDLOOP.
      ENDIF.
      DATA(lv_covered_json) = /ui2/cl_json=>serialize( data = lt_covered ).
      DATA(lv_coverage_on) = COND string( WHEN mv_show_coverage = abap_true THEN 'true' ELSE 'false' ).
      DATA(lv_back_html) = '<div style="position:fixed;top:8px;right:8px;z-index:9999;background:white">'
        && |<span style="{ COND string( WHEN lv_max_depth <= 1 THEN 'display:none' ELSE '' ) }">|
        && |Depth <input type="range" min="1" max="{ lv_max_depth }" value="{ mv_detail_depth }" |
        && 'oninput="document.getElementById(''smd-detail-depth'').textContent=this.value" '
        && 'onchange="location.href=''sapevent:SMDDEPTH_''+this.value+''_''+'
        && '(document.getElementById(''smd-code'').style.display===''block''?''CODE'':''DIAGRAM'')">'
        && |<span id="smd-detail-depth" style="display:inline-block;min-width:2em">{ mv_detail_depth }</span></span>|
        && '<a href="sapevent:SMDLOGIC">Logic only</a>'
        && '<button onclick="smdView(false)">Code</button><button onclick="smdView(true)">Diagram</button>'
        && '<button onclick="smdFit()">Fit</button><input id="smd-zoom" type="range" min="20" max="200" value="100">'
        && '<form action="sapevent:SMDBACK" method="post" style="display:inline">'
        && '<button type="submit">Back</button></form></div>'
        && '<style>#smd-code{font:14px Consolas,monospace;line-height:1.5;padding:12px;background:#f5f7fa;color:#172b4d;}'
        && '.mermaid{padding-top:52px;box-sizing:border-box;}'
        && '.smd-ln{color:#78909c;display:inline-block;min-width:5em;user-select:none;}'
        && '#smd-code.coverage .smd-covered{background:#def3df;border-left:3px solid #36863b;}'
        && '.smd-covered-node rect,.smd-covered-node polygon,.smd-covered-node path{fill:#def3df!important;stroke:#36863b!important;}'
        && '.smd-kw{color:#0000c0;font-weight:600}.smd-str{color:#a31515}.smd-comment{color:#638363;font-style:italic}</style>'
        && '<pre id="smd-code" style="display:none;margin-top:48px"></pre>'
        && '<script>var smdCovered=' && lv_covered_json && ';var smdSource=' && lv_code_json && ';'
        && 'var smdSavedView=null;try{smdSavedView=sessionStorage.getItem("smd-detail-view");}catch(e){}'
        && 'var code=document.getElementById("smd-code");'
        && 'if(' && lv_coverage_on && ')code.className="coverage";'
        && 'function smdCoverage(){document.querySelectorAll(".mermaid svg g.node").forEach(function(n){'
        && 'var m=/flowchart-(?:n|j)(\d+)-/.exec(n.id)||/flowchart-(?:o|x|y|lastops)\d*_(\d+)-/.exec(n.id);'
        && 'if(m&&smdCovered.indexOf(Number(m[1]))>=0&&' && lv_coverage_on && ')n.classList.add("smd-covered-node");});}'
        && 'var smdObserver=new MutationObserver(smdCoverage);'
        && 'document.querySelectorAll(".mermaid").forEach(function(n){smdObserver.observe(n,{childList:true,subtree:true});});smdCoverage();'
        && 'var keywords=("'
        && 'METHOD ENDMETHOD FORM ENDFORM IF ELSE ELSEIF ENDIF CASE WHEN ENDCASE LOOP ENDLOOP DO ENDDO WHILE ENDWHILE TRY CATCH CLEANUP ENDTRY DATA TYPES CONSTANTS '
        && 'FIELD-SYMBOLS CLASS-DATA STATICS TYPE LIKE VALUE REF TO NEW CALL FUNCTION METHOD EXPORTING IMPORTING CHANGING RECEIVING RETURNING RETURN CHECK EXIT CONTINUE '
        && 'RAISE EXCEPTION READ TABLE INTO ASSIGNING ASSIGN UNASSIGN APPEND INSERT DELETE MODIFY CLEAR FREE SORT BY WHERE WITH KEY TRANSPORTING NO FIELDS SELECT FROM '
        && 'UPDATE SET ENDSELECT AND OR NOT IS INITIAL BOUND SUPPLIED ABAP_TRUE ABAP_FALSE'
        && '").split(" ");'
        && 'function token(parent,text,kind){var n=document.createElement("span");if(kind)n.className=kind;n.textContent=text;parent.appendChild(n);}'
        && 'smdSource.split("\n").forEach(function(line){var row=document.createElement("div"),m=/^(\d+)  (.*)$/.exec(line);'
        && 'if(m){if(smdCovered.indexOf(Number(m[1]))>=0)row.className="smd-covered";token(row,m[1],"smd-ln");line=m[2];}'
        && 'var re=/(''(?:(?:'''')|[^''])*''|".*$|\*.*$|\b[A-Za-z_][A-Za-z_0-9-]*\b)/g,last=0,x;'
        && 'while((x=re.exec(line))){var t=x[0];if(t.charAt(0)==="*"&&x.index>0)continue;'
        && 'token(row,line.slice(last,x.index),"");var kind=t.charCodeAt(0)===39?"smd-str":'
        && '(t.charCodeAt(0)===34||t.charAt(0)==="*"?"smd-comment":keywords.indexOf(t.toUpperCase())>=0?"smd-kw":"");'
        && 'token(row,t,kind);last=x.index+t.length;}token(row,line.slice(last),"");code.appendChild(row);});'
        && 'function smdView(diagram){document.querySelectorAll(".mermaid").forEach(function(s){'
        && 's.style.display="block";s.style.visibility=diagram?"visible":"hidden";'
        && 's.style.position=diagram?"relative":"absolute";s.style.width="100%";'
        && 's.style.pointerEvents=diagram?"auto":"none";});'
        && 'document.getElementById("smd-code").style.display=diagram?"none":"block";'
        && 'try{sessionStorage.setItem("smd-detail-view",diagram?"diagram":"code");}catch(e){}}'
        && 'function smdScale(z){var s=document.querySelector("svg");if(!s)return;'
        && 'var b=s.viewBox.baseVal;s.style.maxWidth="none";s.style.width=(b.width*z)+"px";s.style.height=(b.height*z)+"px";}'
        && 'function smdFit(){var s=document.querySelector("svg");if(!s)return;var b=s.viewBox.baseVal;'
        && 'var z=Math.min(1,(innerWidth-32)/b.width,(innerHeight-64)/b.height);smdScale(z);}'
        && 'document.getElementById("smd-zoom").oninput=function(){smdScale(Number(this.value)/100);};'
        && 'if(smdSavedView!==null){smdView(smdSavedView!=="code");}else{'
        && COND string( WHEN mv_detail_code = abap_true THEN 'smdView(false);' ELSE 'smdView(true);' ) && '}'
        && '</script></body>'.
      REPLACE FIRST OCCURRENCE OF '</body>' IN lv_detail_html WITH lv_back_html.
      DATA lt_detail_html TYPE STANDARD TABLE OF w3html WITH EMPTY KEY.
      DATA lv_offset TYPE i.
      WHILE lv_offset < strlen( lv_detail_html ).
        DATA(lv_length) = strlen( lv_detail_html ) - lv_offset.
        IF lv_length > 255.
          lv_length = 255.
        ENDIF.
        APPEND lv_detail_html+lv_offset(lv_length) TO lt_detail_html.
        ADD lv_length TO lv_offset.
      ENDWHILE.
      DATA lo_viewer TYPE REF TO cl_gui_html_viewer.
      CALL METHOD mo_diagram->('GET_HTML_VIEWER') RECEIVING result = lo_viewer.
      SET HANDLER me->hnd_node_click FOR lo_viewer.
      DATA lv_url TYPE cnht_url.
      lo_viewer->load_data( IMPORTING assigned_url = lv_url CHANGING data_table = lt_detail_html ).
      lo_viewer->show_data( url = lv_url ).
    ENDIF.
  ENDMETHOD.

  METHOD parse_call.
    DATA: statement TYPE i,
          stack     TYPE i.

    stack = i_stack + 1.
    statement = i_index.
    READ TABLE mo_debugger->mo_window->mt_source WITH KEY include = i_program INTO DATA(source).
    DO.
      READ TABLE source-t_keytokens WITH KEY index =  statement INTO DATA(key).
      IF key-name = 'DATA'.
        ADD 1 TO statement.
        CONTINUE.
      ENDIF.
      ADD 1 TO mv_step.
      APPEND INITIAL LINE TO mt_steps ASSIGNING FIELD-SYMBOL(<step>).

      <step>-step = mv_step.
      <step>-line = key-line.
      <step>-eventname = i_event.
      <step>-eventtype = 'FORM'.
      <step>-stacklevel = stack.
      <step>-program = i_program.
      <step>-include = i_program.

      IF key-to_evname IS NOT INITIAL.
        READ TABLE source-tt_calls_line WITH KEY eventname = key-to_evname eventtype = key-to_evtype INTO DATA(call_line).

        parse_call( EXPORTING i_index = call_line-index
                                                 i_event = call_line-eventname
                                                 i_program = i_program
                                                 i_stack   = stack
                                                  ).

      ENDIF.

      IF key-name = 'ENDFORM' OR key-name = 'ENDMETHOD'.
        RETURN.
      ENDIF.

      ADD 1 TO statement.
    ENDDO.
  ENDMETHOD.


  METHOD code_execution_scanner.
    "code execution scanner
    DATA: max       TYPE i,
          step      TYPE i,
          call_line TYPE zcl_smd_window=>ts_calls_line.

    READ TABLE mo_debugger->mo_window->mt_source INDEX 1 INTO DATA(source).

    DATA: structure LIKE source-scan->structures.

    READ TABLE source-scan->structures WITH KEY type = 'E' TRANSPORTING  NO FIELDS.
    IF sy-subrc = 0.
      structure = source-scan->structures.
      DELETE structure WHERE type <> 'E'.
      SORT structure BY stmnt_type ASCENDING.
    ELSE.
      CLEAR max.
      LOOP AT source-scan->structures INTO DATA(str) WHERE type <> 'P' AND type <> 'C' .
        IF max < str-stmnt_to.
          max = str-stmnt_to.
          APPEND str TO structure.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DATA: event     TYPE string,
          stack     TYPE i VALUE 1,
          statement TYPE i.
    CLEAR mv_step.
    LOOP AT structure INTO str.

      READ TABLE source-t_keytokens WITH KEY index =  statement INTO DATA(key).

      IF str-type = 'E'.
        statement = str-stmnt_from + 1.
        event = key-name.
      ELSE.
        statement = str-stmnt_from.
      ENDIF.

      WHILE statement <= str-stmnt_to.
        READ TABLE source-t_keytokens WITH KEY index =  statement INTO key.

        IF key-name = 'DATA' OR key-name = 'CONSTANTS' OR sy-subrc <> 0.
          ADD 1 TO statement.
          CONTINUE.
        ENDIF.
        ADD 1 TO mv_step.
        APPEND INITIAL LINE TO mt_steps ASSIGNING FIELD-SYMBOL(<step>).

        <step>-step = mv_step.
        <step>-line = key-line.
        <step>-eventname = event.
        <step>-eventtype = 'EVENT'.
        <step>-stacklevel = stack.
        <step>-program = source-include.
        <step>-include = source-include.

        IF key-to_evname IS NOT INITIAL.
          READ TABLE source-tt_calls_line WITH KEY eventname = key-to_evname eventtype = key-to_evtype INTO call_line.

          parse_call( EXPORTING i_index = call_line-index
                                           i_event = call_line-eventname
                                           i_program = source-include
                                           i_stack   = stack
                                            ).
        ENDIF.

        ADD 1 TO statement.
      ENDWHILE.

    ENDLOOP.

  ENDMETHOD.


  METHOD add_toolbar_buttons.

    DATA: button TYPE ttb_button,
          events TYPE cntl_simple_events,
          event  LIKE LINE OF events.

    button  = VALUE #(
     ( function = 'TD' icon = CONV #( icon_view_expand_vertical ) quickinfo = 'Vertical' text = '' )
     ( function = 'LR' icon = CONV #( icon_view_expand_horizontal ) quickinfo = 'Horizontal' text = '' )
     ( COND #( WHEN mv_type = 'LIVE' THEN VALUE #( function = 'STEPS' icon = icon_next_step text = 'Steps' ) ) )
     ( COND #( WHEN mv_type = 'LIVE' THEN VALUE #( function = 'HISTORY' icon = icon_history text = 'History' ) ) )
     ( COND #( WHEN mv_type = 'LIVE' THEN VALUE #( function = 'COVERAGE' icon = icon_wizard text = 'Coverage' ) ) )
     ( butn_type = 3  )
     ( function = 'TEXT' icon = CONV #( icon_wd_caption ) quickinfo = 'Mermaid Diagram text' text = '' )
                    ).

    mo_toolbar->add_button_group( button ).

*   Register events
    event-eventid = cl_gui_toolbar=>m_id_function_selected.
    event-appl_event = space.
    APPEND event TO events.

    mo_toolbar->set_registered_events( events = events ).
    SET HANDLER me->hnd_toolbar FOR mo_toolbar.

  ENDMETHOD.

  METHOD hnd_toolbar.

    IF fcode = 'COVERAGE'.
      mv_show_coverage = COND abap_bool( WHEN mv_show_coverage IS INITIAL THEN abap_true ELSE abap_false ).
      IF mv_detail = abap_true.
        magic_search( ).
      ENDIF.
      RETURN.
    ENDIF.

    IF fcode = 'STEPS'.
      zcl_smd_appl=>open_int_table( i_name = 'Steps'
                                    it_tab = mo_debugger->mt_steps
                                    io_window = mo_debugger->mo_window ).
      RETURN.
    ENDIF.
    IF fcode = 'HISTORY'.
      DATA lt_hist TYPE TABLE OF zcl_smd_appl=>var_table_temp.
      FIELD-SYMBOLS <any> TYPE any.
      DATA(lv_history_idx) = lines( mo_debugger->mt_vars_hist ).
      WHILE lv_history_idx > 0.
        READ TABLE mo_debugger->mt_vars_hist INDEX lv_history_idx INTO DATA(ls_vars).
        SUBTRACT 1 FROM lv_history_idx.
        APPEND INITIAL LINE TO lt_hist ASSIGNING FIELD-SYMBOL(<hist>).
        MOVE-CORRESPONDING ls_vars TO <hist>.
        READ TABLE mo_debugger->mt_steps INTO DATA(ls_step) WITH KEY step = ls_vars-step.
        IF sy-subrc = 0.
          <hist>-line = ls_step-line.
        ENDIF.
        IF ls_vars-ref IS BOUND.
          DATA(lo_descr) = cl_abap_typedescr=>describe_by_data_ref( ls_vars-ref ).
          CASE lo_descr->kind.
            WHEN cl_abap_typedescr=>kind_table. <hist>-value = 'Table'.
            WHEN cl_abap_typedescr=>kind_struct. <hist>-value = 'Structure'.
            WHEN OTHERS.
              ASSIGN ls_vars-ref->* TO <any>.
              IF sy-subrc = 0. <hist>-value = <any>. ENDIF.
          ENDCASE.
        ENDIF.
      ENDWHILE.
      zcl_smd_appl=>open_int_table( i_name = |mt_vars_hist - History({ lines( lt_hist ) })|
                                    it_tab = lt_hist io_window = mo_debugger->mo_window ).
      RETURN.
    ENDIF.

    IF fcode = 'TEXT'.
      DATA: mm_string TYPE string,
            ref       TYPE REF TO data.
      CALL METHOD mo_diagram->('GET_SOURCE_CODE_STRING') RECEIVING result = mm_string.
      GET REFERENCE OF mm_string INTO ref.
      NEW zcl_smd_text_viewer( ref ).

      RETURN.
    ENDIF.

    CASE mv_type.
      WHEN 'DIAG'.
        steps_flow( fcode ).
      WHEN 'SMART'.
        magic_search( fcode ).
      WHEN 'LIVE'.
        IF fcode = 'TD' OR fcode = 'LR'.
          IF mv_detail = abap_true.
            magic_search( fcode ).
          ELSE.
            CLEAR mv_live_source.
            steps_flow( fcode ).
            replay_live( ).
          ENDIF.
        ENDIF.

    ENDCASE.

  ENDMETHOD.

  METHOD open_mermaid.

    CHECK zcl_smd_appl=>is_mermaid_active = abap_true.

    TRY.
        IF mo_diagram IS INITIAL.
          CREATE OBJECT mo_diagram TYPE ('ZCL_WD_GUI_MERMAID_JS_DIAGRAM') EXPORTING parent = mo_mm_container
                                                                                    hide_scrollbars = abap_false.
        ENDIF.
        CALL METHOD mo_diagram->('SET_SOURCE_CODE_STRING') EXPORTING source_code = i_mm_string.
        CALL METHOD mo_diagram->('DISPLAY').

      CATCH cx_root INTO DATA(error).
        MESSAGE error TYPE 'E'.
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
