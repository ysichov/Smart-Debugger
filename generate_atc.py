"""Build separate ABAP 7.40 ATC candidates from the current standalone files."""
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parent
INPUTS = ('z_smart_debugger_standalone', 'z_smd_mcp_standalone', 'z_smd_diag_standalone')
START = re.compile(r'^( *)(READ TABLE|REPLACE (?:ALL|FIRST))\s', re.I)
RESULT = re.compile(r'\s+(?:(INTO|ASSIGNING)\s+(\S+)|TRANSPORTING\s+NO\s+FIELDS)(?=\s|$)', re.I)


def read_table(stmt, n):
    match = RESULT.search(stmt)
    if not match or RESULT.search(stmt, match.end()):
        raise ValueError(stmt)
    mode, dest = match.groups()
    source = (stmt[:match.start()] + stmt[match.end():])[len('READ TABLE '):].strip()
    mode = (mode or '').upper()
    table, selector = re.fullmatch(r'(steps\( \)|\S+)\s+(.+)', source, re.I).groups()
    out = []
    if table.lower() == 'steps( )':
        out.append(f'DATA(atc_steps_{n}) = steps( ).')
        table = f'atc_steps_{n}'
    if selector.upper().startswith('INDEX '):
        key = selector[6:]
    elif selector.upper().startswith(('WITH KEY ', 'WITH TABLE KEY ')):
        key = re.sub(r'^WITH (?:TABLE )?KEY ', '', selector, flags=re.I)
        # READ TABLE permits additional filters outside the named key.
        # A table expression with KEY requires every field to belong to it.
        if table.lower() == 'mt_state' and re.match(r'^by_name COMPONENTS name = \S+ program = ', key, re.I):
            key = key.split(' ', 2)[2]
        elif re.match(r'^\w+ COMPONENTS ', key, re.I):
            key = 'KEY ' + key
    elif table == 'mt_vars_hist_view' and selector == 'FROM ls_key':
        key = ' '.join(f'{k} = ls_key-{k}' for k in 'name program stack activation eventtype eventname'.split())
    else:
        raise ValueError(stmt)
    if re.search(r'\b(BINARY SEARCH|COMPARING|CASTING|USING KEY)\b', key, re.I):
        raise ValueError(stmt)
    row = f'<atc_row_{n}>'
    target = dest if mode == 'ASSIGNING' else f'FIELD-SYMBOL({row})'
    out.extend([f'ASSIGN {table}[ {key} ]', f'  TO {target}.'])
    if mode == 'INTO':
        out.extend(['IF sy-subrc = 0.', f'  {dest} = {row}.', 'ENDIF.'])
    if mode != 'ASSIGNING':
        out.append(f'UNASSIGN {row}.')
    return out


def replacement(stmt):
    m = re.fullmatch(r'REPLACE (ALL OCCURRENCES|FIRST OCCURRENCE) OF (REGEX )?(.+?) IN +([^ ]+) WITH (.+?)( IGNORING CASE)?', stmt)
    if not m:
        raise ValueError(stmt)
    kind, regex, pattern, var, value, ignore = m.groups()
    args = 'regex' if regex else 'sub'
    opts = ' occ = 0' if kind.startswith('ALL') else ''
    if ignore:
        opts += ' case = abap_false'
    return [f'{var} = replace( val = {var}', f'  {args} = {pattern}', f'  with = {value}{opts} ).']


# A pair keeps the entire remainder. Table mode omits the empty final
# segment after a trailing delimiter, but preserves interior empty entries.
PARTS = """CLASS lcl_atc_text DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS source_lines IMPORTING inc TYPE program RETURNING VALUE(code) TYPE string_table.
    CLASS-METHODS parts
      IMPORTING source TYPE csequence sep TYPE csequence
                pair TYPE abap_bool DEFAULT abap_false
      RETURNING VALUE(items) TYPE string_table.
ENDCLASS.

CLASS lcl_atc_text IMPLEMENTATION.
  METHOD source_lines.
    TRY.
        DATA(src) = cl_ci_source_include=>create( p_name = inc ).
        IF src IS BOUND.
          LOOP AT src->lines INTO DATA(src_line).
            APPEND src_line TO code.
          ENDLOOP.
        ENDIF.
      CATCH cx_root.
        CLEAR code.
    ENDTRY.
  ENDMETHOD.
  METHOD parts.
    DATA(text) = CONV string( source ).
    DATA(width) = strlen( sep ).
    DATA(pos) = 0.
    WHILE pos < strlen( text ) AND width > 0.
      DATA(hit) = find( val = text sub = sep off = pos ).
      IF hit < 0.
        EXIT.
      ENDIF.
      APPEND substring( val = text off = pos len = hit - pos ) TO items.
      pos = hit + width.
      IF pair = abap_true.
        EXIT.
      ENDIF.
    ENDWHILE.
    IF pair = abap_true OR pos < strlen( text ).
      APPEND substring( val = text off = pos ) TO items.
    ENDIF.
    IF pair = abap_true AND lines( items ) = 1.
      APPEND INITIAL LINE TO items.
    ENDIF.
  ENDMETHOD.
ENDCLASS.

"""


def split_statement(line, n):
    indent, source, sep, targets = re.fullmatch(
        r'( *)SPLIT (.+?) +AT (.+?) INTO (.+)\.', line, re.I).groups()
    offset = re.fullmatch(r'(\w+)\+(\d+)', source)
    if offset:
        source = f'substring( val = {offset[1]} off = {offset[2]} )'
    if sep.lower() == 'space':
        sep = '` `'
    call = f'lcl_atc_text=>parts( source = {source} sep = {sep}'
    if targets.upper().startswith('TABLE '):
        return [f'{indent}{targets[6:]} = {call} ).']
    names = targets.split()
    if len(names) == 2:
        name = f'atc_pair_{n}'
        return [f'{indent}DATA({name}) = {call} pair = abap_true ).',
                f'{indent}{names[0]} = {name}[ 1 ].', f'{indent}{names[1]} = {name}[ 2 ].']
    # More targets: each takes the next part and the last one the rest, unsplit, as SPLIT does.
    out = []
    for i, target in enumerate(names[:-1], 1):
        name = f'atc_pair_{n}_{i}'
        out += [f'{indent}DATA({name}) = {call} pair = abap_true ).', f'{indent}{target} = {name}[ 1 ].']
        call = f'lcl_atc_text=>parts( source = {name}[ 2 ] sep = {sep}'
    return out + [f'{indent}{names[-1]} = {name}[ 2 ].']


def prepare_loops(text):
    return text.replace(
        '          DO.\n            mo_debugger->run_script_hist(',
        '          DATA(atc_history_limit) = lines( mo_debugger->mt_steps ) + 1.\n'
        '          DO atc_history_limit TIMES.\n            mo_debugger->run_script_hist(').replace(
        '          DO.\n            ASSIGN COMPONENT sy-index OF STRUCTURE <fs>',
        '          DESCRIBE FIELD <fs> TYPE DATA(atc_kind) COMPONENTS DATA(atc_count).\n'
        '          DO atc_count TIMES.\n            ASSIGN COMPONENT sy-index OF STRUCTURE <fs>').replace(
        '      DO.\n        CLEAR token-tt_calls.',
        '      DO max TIMES.\n        CLEAR token-tt_calls.').replace(
        '    DO.\n      READ TABLE source-t_keytokens WITH KEY index =  statement INTO DATA(key).',
        '    DATA(atc_token_limit) = lines( source-t_keytokens ).\n'
        '    DO atc_token_limit TIMES.\n      READ TABLE source-t_keytokens WITH KEY index =  statement INTO DATA(key).\n'
        '      IF sy-subrc <> 0.\n        EXIT.\n      ENDIF.')


def adapt_sources(text):
    text = text.replace('READ REPORT lv_include INTO lt_source.\n      IF sy-subrc <> 0.',
                        'READ REPORT lv_include INTO lt_source.\n      IF lt_source IS INITIAL.').replace(
        'READ REPORT <frame>-include INTO source_lines.\n      IF sy-subrc <> 0.',
        'READ REPORT <frame>-include INTO source_lines.\n      IF source_lines IS INITIAL.').replace(
        'READ REPORT frame-include INTO source_lines.\n          CHECK sy-subrc = 0.',
        'READ REPORT frame-include INTO source_lines.\n          CHECK source_lines IS NOT INITIAL.')
    return re.sub(r'(?m)^( *)READ REPORT (\S+) INTO (\S+)\.$',
                  r'\1\3 = lcl_atc_text=>source_lines( CONV program( \2 ) ).', text)


def without_sql(text):
    start = text.index('    DATA lt_sel TYPE string_table.', text.index('CLASS zcl_smd_sql IMPLEMENTATION.'))
    end = text.index('  ENDMETHOD.', start)
    if text[start:end].count('SELECT (lt_sel)') != 2:
        raise ValueError('Review SQL method before building restricted edition')
    text = text[:start] + "    ev_error = `SQL execution disabled in this ATC build.`.\n" + text[end:]
    # Retain SELECT provenance in both formula views, without replay links.
    text = text.replace('SELECT</span> |\n          && |<a class="k-db" href="sapevent:SMDFSQL_{ ls_draw-stop }">[rows]</a>|.',
                        'SELECT</span>|.')
    text = re.sub(r'(?m)^      IF ls_point-kind = zcl_smd_value_origin=>c_kind_select\.\n'
                  r'        rv_html = rv_html\n(?:          && .*\n){3}      ENDIF\.\n', '', text)
    text = text.replace("    IF lv_action CP 'SMDFSQL_*'.\n      run_read( CONV i( lv_action+8 ) ).\n      RETURN.\n    ENDIF.\n", "")
    if 'sapevent:SMDFSQL_' in text or 'SELECT (lt_sel)' in text:
        raise ValueError('Review SQL replay controls in ATC output')
    return text


def convert(text):
    text = adapt_sources(prepare_loops(text))
    text = text.replace("CONCATENATE 'L' lv_area 'U' lv_number INTO rv_include.",
                        "rv_include = 'L' && lv_area && 'U' && lv_number.").replace(
        'CONDENSE rv_include NO-GAPS.', 'rv_include = replace( val = rv_include sub = ` ` with = `` occ = 0 ).')
    text = re.sub(r'(?m)^( *)CONDENSE (\w+)\.$', r'\1\2 = condense( \2 ).', text)

    text = re.sub(r'(?im)^REPORT +z_smart_debugger_script\.$', 'REPORT z_smd_scr.', text)
    text = text.replace('    LOOP AT mt_mark INTO DATA(ls_mark).\n',
                        '    DATA(atc_versions) = mt_ver.\n    SORT atc_versions STABLE BY stop ASCENDING.\n'
                        '    LOOP AT mt_mark INTO DATA(ls_mark).\n').replace(
        '      DATA(lt_ver) = mt_ver.\n      DELETE lt_ver WHERE group <> ls_mark-group.\n      SORT lt_ver BY stop ASCENDING.',
        '      DATA(lt_ver) = atc_versions.\n      DELETE lt_ver WHERE group <> ls_mark-group.')
    lines = iter(enumerate(text.splitlines(), 1))
    result = []
    for n, line in lines:
        if re.match(r'^ *SPLIT .+ AT ', line, re.I):
            result.extend(split_statement(line, n))
            continue
        start = START.match(line)
        if not start:
            result.append(line)
            continue
        indent, op = start.groups()
        stmt = line.strip()
        while not stmt.endswith('.'):
            if re.search(r'\.\s+"', stmt):
                raise ValueError(f'Check trailing comment at line {n}')
            _, more = next(lines)
            if more.lstrip().startswith(('"', '*')) or len(stmt) > 1200:
                raise ValueError(stmt)
            stmt += ' ' + more.strip()
        if op.upper() == 'READ TABLE':
            stmt = re.sub(r'^READ TABLE +', 'READ TABLE ', stmt, flags=re.I)
        block = read_table(stmt[:-1], n) if op.upper() == 'READ TABLE' else replacement(stmt[:-1])
        for item in block:
            if len(indent + item) > 255:
                raise ValueError(item)
            result.append(indent + item)
    out = '\n'.join(result) + '\n'
    if 'lcl_atc_text=>parts(' in out:
        out = out.replace('INTERFACE zif_smd_formula_src DEFERRED.', PARTS + 'INTERFACE zif_smd_formula_src DEFERRED.', 1)
    out = out.replace('INTO CORRESPONDING FIELDS OF TABLE mt_lang', 'INTO TABLE @DATA(atc_languages)').replace(
        'WHERE t~spras = sy-langu\n      ORDER BY c~ladatum DESCENDING c~lauzeit DESCENDING.',
        'WHERE t~spras = @sy-langu\n      ORDER BY c~ladatum DESCENDING, c~lauzeit DESCENDING.\n    mt_lang = CORRESPONDING #( atc_languages ).').replace(
        'SELECT c~spras t~sptxt c~ladatum c~lauzeit', 'SELECT c~spras, t~sptxt, c~ladatum, c~lauzeit')
    if 'INTO TABLE @DATA(atc_languages)' in out and 'mt_lang = CORRESPONDING #( atc_languages ).' not in out:
        raise ValueError('Language query changed, review the ATC transformation')
    return out.replace('IF lv_total > 0.\n      lv_pct = lv_vars * 100 / lv_total.',
                       'IF lv_total <> 0.\n      lv_pct = lv_vars * 100 / lv_total.')


if __name__ == '__main__':
    for name in INPUTS:
        src = ROOT / 'src' / (name + '.prog.abap')
        dst = src.with_name(name + '_atc.prog.abap')
        data = without_sql(convert(src.read_text(encoding='utf-8')))
        dst.write_text(data, encoding='utf-8')
        print(dst)
