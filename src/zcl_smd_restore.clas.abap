CLASS zcl_smd_restore DEFINITION PUBLIC INHERITING FROM zcl_smd_popup CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS show IMPORTING parent TYPE REF TO cl_gui_dialogbox_container.
  PRIVATE SECTION.
    DATA viewer TYPE REF TO cl_gui_html_viewer.
ENDCLASS.

CLASS zcl_smd_restore IMPLEMENTATION.
  METHOD show.
    DATA files TYPE filetable.
    DATA count TYPE i.
    DATA bytes TYPE solix_tab.
    DATA length TYPE i.
    DATA raw TYPE xstring.
    DATA parts TYPE string_table.
    DATA url TYPE cnht_url.
    DATA prefix TYPE string.
    DATA base TYPE string.
    cl_gui_frontend_services=>file_open_dialog(
      EXPORTING window_title = 'Restore ACE recording or Backup parts'
                file_filter = 'ACE JSON (*.json)|*.json|' multiselection = abap_true
      CHANGING file_table = files rc = count EXCEPTIONS OTHERS = 1 ).
    IF sy-subrc <> 0.
      MESSAGE 'Could not open the file chooser' TYPE 'I'.
      RETURN.
    ENDIF.
    CHECK count > 0.
    LOOP AT files INTO DATA(file).
      DATA(path) = CONV string( file-filename ).
      IF count > 1.
        FIND REGEX '^(.+)[.][0-9]+-[0-9]+[.]json$' IN path IGNORING CASE SUBMATCHES base.
        IF sy-subrc <> 0 OR ( prefix IS NOT INITIAL AND prefix <> base ).
          MESSAGE 'Select Backup parts of one recording or a single ACE JSON file' TYPE 'I'.
          RETURN.
        ENDIF.
        prefix = base.
      ENDIF.
      CLEAR: bytes, length, raw.
      cl_gui_frontend_services=>gui_upload(
        EXPORTING filename = path filetype = 'BIN'
        IMPORTING filelength = length
        CHANGING data_tab = bytes EXCEPTIONS OTHERS = 1 ).
      IF sy-subrc <> 0 OR length <= 0.
        MESSAGE |Cannot read { path }| TYPE 'I'.
        RETURN.
      ENDIF.
      CALL FUNCTION 'SCMS_BINARY_TO_XSTRING'
        EXPORTING input_length = length
        IMPORTING buffer = raw
        TABLES binary_tab = bytes
        EXCEPTIONS OTHERS = 1.
      IF sy-subrc <> 0.
        MESSAGE |Cannot decode { path }| TYPE 'I'.
        RETURN.
      ENDIF.
      DATA(json) = cl_abap_codepage=>convert_from( source = raw ).
      "Keep imported text inert even if a value contains a closing script tag.
      REPLACE ALL OCCURRENCES OF '<' IN json WITH '\u003c'.
      APPEND json TO parts.
    ENDLOOP.
    DATA(html) = `<!doctype html><html><head><meta http-equiv="X-UA-Compatible" content="IE=edge"><meta charset="utf-8"><style>` &&
      `body{margin:8px;font:12px Arial;color:#16364c}header{padding:8px;background:#e6eff7}button,input{font:inherit;margin:3px}` &&
      `table{border-collapse:collapse;width:100%;font:12px Consolas,monospace}th,td{text-align:left;padding:4px;vertical-align:top}` &&
      `th{background:#16364c;color:white}tr:nth-child(even){background:#edf4f8}tr.sel,tr:hover{background:#ffe9ae}td{word-break:break-all}` &&
      `#list{height:48vh;overflow:auto}#changes{white-space:pre-wrap;word-break:break-all;font:12px Consolas,monospace}#range{width:42%}` &&
      `</style></head><body><b id="info">Loading ACE...</b><div id="ui" style="display:none"><header>` &&
      `<button id="prev">&lt;</button><input id="range" type="range" min="1"><button id="next">&gt;</button> Step ` &&
      `<input id="num" type="number" min="1" style="width:80px"><input id="query" placeholder="Code, routine, variable or value" size="30">` &&
      `<button id="find">Find next</button><span id="result"></span></header><div id="list"><table><thead><tr>` &&
      `<th>Step</th><th>Depth</th><th>Routine</th><th>Line</th><th>Source</th><th>ms</th></tr></thead><tbody id="rows"></tbody></table></div>` &&
      `<h3 id="where"></h3><div id="changes"></div></div><script type="application/json" id="data">[` &&
      concat_lines_of( table = parts sep = ',' ) &&
      `]</script><script>` &&
      `function el(id){return document.getElementById(id)}` &&
      `function unpack(parts){var s=[],c=[],sys,client;parts.sort(function(a,b){return a.SESSION.STEPS[0].STEP-b.SESSION.STEPS[0].STEP});` &&
      `parts.forEach(function(p){var a=p.SESSION,first=s.length+1;if(!a||a.FORMAT!=="ace-session/1"||!Array.isArray(a.STEPS)||!a.STEPS.length||` &&
      `!Array.isArray(a.CHANGES))throw Error("Invalid ACE file");if(first===1){sys=a.SYSTEM;client=a.CLIENT}` &&
      `if(sys!==a.SYSTEM||client!==a.CLIENT)throw Error("Mixed systems or clients");` &&
      `a.STEPS.forEach(function(x){if(+x.STEP!==s.length+1)throw Error("Missing or duplicate step. Expected "+(s.length+1));s.push(x)});` &&
      `a.CHANGES.forEach(function(x){var n=+x.STEP;if(!(n>=first&&n<=s.length&&n%1===0))throw Error("Invalid change step");` &&
      `(c[n]||(c[n]=[])).push([x.SCOPE,x.INSTANCE,x.NAME,"=",x.REMOVED==="X"?"<removed>":x.VALUE].join(" "))})});` &&
      `return {steps:s,changes:c,title:sys+"/"+client+" | "+s.length+" steps | Read only"}}` &&
      `function start(model){var s=model.steps,c=model.changes,pos=1;el("info").textContent=model.title;el("ui").style.display="block";` &&
      `el("range").max=el("num").max=s.length;function go(n){pos=Math.max(1,Math.min(s.length,Math.floor(+n)||1));` &&
      `el("range").value=el("num").value=pos;var rows=el("rows"),sel;rows.textContent="";` &&
      `for(var i=Math.max(1,pos-25);i<=Math.min(s.length,pos+25);i++){var x=s[i-1],r=rows.insertRow(-1);` &&
      `r.setAttribute("data-n",i);r.onclick=function(){go(this.getAttribute("data-n"))};if(i===pos){sel=r;r.className="sel"}` &&
      `[i,x.STACKLEVEL,x.EVENTTYPE+" "+x.EVENTNAME,x.LINE,x.CODE,x.TIMED?x.TOTAL_MS:""].forEach(function(t){r.insertCell(-1).textContent=t})}` &&
      `var box=el("list");box.scrollTop+=sel.getBoundingClientRect().top-box.getBoundingClientRect().top-box.clientHeight/2;` &&
      `var at=s[pos-1];el("where").textContent="#"+pos+"  "+at.PROGRAM+"  "+at.INCLUDE+":"+at.LINE+" | Changes";` &&
      `el("changes").textContent=(c[pos]||[]).join("\n")||"No changes recorded"}` &&
      `el("prev").onclick=function(){go(pos-1)};el("next").onclick=function(){go(pos+1)};` &&
      `el("range").oninput=el("range").onchange=el("num").onchange=function(){go(this.value)};` &&
      `el("find").onclick=function(){var q=el("query").value.toUpperCase();el("result").textContent="";if(!q)return;` &&
      `for(var i=0;i<s.length;i++){var j=(pos+i)%s.length,x=s[j];if([x.PROGRAM,x.INCLUDE,x.EVENTNAME,x.CODE,(c[j+1]||[]).join(" ")].join(" ").toUpperCase().indexOf(q)>=0){go(j+1);return}}` &&
      `el("result").textContent="No match"};el("query").onkeydown=function(e){if(e.keyCode===13)el("find").click()};go(1)}` &&
      `try{start(unpack(JSON.parse(el("data").textContent)))}catch(e){el("info").textContent="Restore failed. "+e.message}` &&
      `</script></body></html>`.
    FREE: parts, bytes, raw, json.
    raw = cl_abap_codepage=>convert_to( source = html ).
    CALL FUNCTION 'SCMS_XSTRING_TO_BINARY'
      EXPORTING buffer = raw
      TABLES binary_tab = bytes.
    IF mo_box IS NOT BOUND OR NOT line_exists( zcl_smd_appl=>mt_popups[ parent = parent child = mo_box ] ).
      mo_box = create( i_name = 'Restore - ACE history' i_width = 1120 i_hight = 680 ).
      CHECK mo_box IS BOUND.
      APPEND VALUE #( parent = parent child = mo_box ) TO zcl_smd_appl=>mt_popups.
      SET HANDLER on_box_close FOR mo_box.
      CREATE OBJECT viewer EXPORTING parent = mo_box.
    ENDIF.
    viewer->load_data( EXPORTING size = xstrlen( raw ) IMPORTING assigned_url = url CHANGING data_table = bytes ).
    viewer->show_data( url = url ).
  ENDMETHOD.
ENDCLASS.
