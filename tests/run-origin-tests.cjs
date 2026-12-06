// Execute the ABAP Unit fixtures with abaplint's transpiler and open-abap-core.
// Usage: node tests/run-origin-tests.cjs <node_modules> <open-abap-core>
// Only SAP source loading and recorded-history access are replaced. The static
// trace, call binding, formula rendering and folding run from production source.
const fs = require('node:fs');
const path = require('node:path');
const os = require('node:os');
const {spawnSync} = require('node:child_process');
const [modules, core] = process.argv.slice(2).map(p => path.resolve(p));
if (!modules || !core) throw new Error('Pass node_modules and open-abap-core paths');
const root = path.resolve(__dirname, '..');
const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'smd-origin-'));
const input = path.join(dir, 'src');
fs.mkdirSync(input);
const read = n => fs.readFileSync(path.join(root, 'src', n), 'utf8');
const write = (n, s) => fs.writeFileSync(path.join(input, n), s);
write('program.dtel.xml', fs.readFileSync(path.join(core, 'src/ddic/dtel/progname.dtel.xml'), 'utf8')
  .replace('<ROLLNAME>PROGNAME</ROLLNAME>', '<ROLLNAME>PROGRAM</ROLLNAME>'));
const body = (s, m) => s.match(new RegExp(`  METHOD ${m}\\.[\\s\\S]*?  ENDMETHOD\\.`))[0];
const replace = (s, m, content) => s.replace(new RegExp(`  METHOD ${m}\\.[\\s\\S]*?  ENDMETHOD\\.`), `  METHOD ${m}.\n${content}\n  ENDMETHOD.`);
let origin = read('zcl_smd_value_origin.clas.abap');
for (const method of ['trace_history', 'last_change', 'value_at']) {
  origin = replace(origin, method, '    ASSERT 1 = 0.');
}
origin = replace(origin, 'stmts', `
    READ TABLE mt_stmt INTO DATA(ls_cache) WITH KEY include = i_include.
    ASSERT sy-subrc = 0.
    rt_stmt = ls_cache-stmts.`);
write('zcl_smd_value_origin.clas.abap', origin);
for (const file of ['zcl_smd_value_origin.clas.testclasses.abap', 'zcl_smd_formula_fold.clas.abap', 'zif_smd_formula_src.intf.abap']) write(file, read(file));

let stmt = read('zcl_smd_stmt.clas.abap');
stmt = stmt.slice(0, stmt.indexOf('CLASS zcl_smd_stmt IMPLEMENTATION.'));
const stmtMethods = [...stmt.matchAll(/\bMETHODS\s+(\w+)/g)].map(m => m[1]);
write('zcl_smd_stmt.clas.abap', stmt + '\nCLASS zcl_smd_stmt IMPLEMENTATION.\n' + stmtMethods.map(m => `METHOD ${m}. ENDMETHOD.`).join('\n') + '\nENDCLASS.');

// the replay of a read is not part of the static trace - only its types
// are needed to compile the production source
let sql = read('zcl_smd_sql.clas.abap');
sql = sql.slice(0, sql.indexOf('CLASS zcl_smd_sql IMPLEMENTATION.'));
const sqlMethods = [...sql.matchAll(/CLASS-METHODS\s+(\w+)/g)].map(m => m[1]);
write('zcl_smd_sql.clas.abap', sql + '\nCLASS zcl_smd_sql IMPLEMENTATION.\n' + sqlMethods.map(m => `METHOD ${m}. ENDMETHOD.`).join('\n') + '\nENDCLASS.');

write('zcl_smd_test_source.clas.abap', `CLASS zcl_smd_test_source DEFINITION PUBLIC.
PUBLIC SECTION. DATA lines TYPE string_table. ENDCLASS.
CLASS zcl_smd_test_source IMPLEMENTATION. ENDCLASS.`);
write('zcl_smd_window.clas.abap', `CLASS zcl_smd_window DEFINITION PUBLIC.
PUBLIC SECTION.
TYPES: BEGIN OF ts_param, name TYPE string, param TYPE string, type TYPE c LENGTH 1, direction TYPE c LENGTH 1, END OF ts_param,
tt_param TYPE STANDARD TABLE OF ts_param WITH EMPTY KEY,
BEGIN OF ts_progs, source TYPE REF TO zcl_smd_test_source, t_params TYPE tt_param, END OF ts_progs.
ENDCLASS. CLASS zcl_smd_window IMPLEMENTATION. ENDCLASS.`);
write('zcl_smd_debugger_base.clas.abap', `CLASS zcl_smd_debugger_base DEFINITION PUBLIC.
PUBLIC SECTION. TYPES: BEGIN OF ts_step, step TYPE i, END OF ts_step.
DATA mt_steps TYPE STANDARD TABLE OF ts_step WITH EMPTY KEY.
ENDCLASS. CLASS zcl_smd_debugger_base IMPLEMENTATION. ENDCLASS.`);

const model = read('zcl_smd_flow_model.clas.abap');
const unit = model.match(/    TYPES: BEGIN OF ts_unit,[\s\S]*?tt_unit[^.]*\./)[0];
const call = model.match(/    TYPES: BEGIN OF ts_call,[\s\S]*?tt_call[^.]*\./)[0];
const params = model.match(/    TYPES: BEGIN OF ts_parameter,[\s\S]*?tt_parameter[^.]*\./)[0];
write('zcl_smd_flow_model.clas.abap', `CLASS zcl_smd_flow_model DEFINITION PUBLIC.
PUBLIC SECTION.
${unit}\n${call}\n${params}
DATA mv_root TYPE program.
METHODS constructor IMPORTING io_debugger TYPE REF TO zcl_smd_debugger_base.
METHODS source IMPORTING i_include TYPE program RETURNING VALUE(rs_src) TYPE zcl_smd_window=>ts_progs.
METHODS unit_at IMPORTING i_include TYPE program i_line TYPE i RETURNING VALUE(rs_unit) TYPE ts_unit.
METHODS units IMPORTING i_include TYPE program RETURNING VALUE(rt_unit) TYPE tt_unit.
METHODS calls_of IMPORTING is_unit TYPE ts_unit RETURNING VALUE(rt_call) TYPE tt_call.
METHODS parameters_of IMPORTING is_unit TYPE ts_unit RETURNING VALUE(rt_parameter) TYPE tt_parameter.
METHODS implementors IMPORTING i_intf TYPE string RETURNING VALUE(rt_class) TYPE string_table.
CLASS-METHODS method_include IMPORTING i_class TYPE string i_method TYPE string RETURNING VALUE(rv_include) TYPE program.
ENDCLASS.
CLASS zcl_smd_flow_model IMPLEMENTATION.
METHOD constructor. ENDMETHOD.
METHOD source. ENDMETHOD.
METHOD unit_at. ENDMETHOD.
METHOD units. ENDMETHOD.
METHOD calls_of. ENDMETHOD.
METHOD implementors. ENDMETHOD.
METHOD method_include. ENDMETHOD.
${body(model, 'parameters_of')}
ENDCLASS.`);

fs.writeFileSync(path.join(dir, 'abap_transpile.json'), JSON.stringify({
  input_folder: input,
  output_folder: path.join(dir, 'out'),
  libs: [{folder: path.relative(dir, core), name: 'open-abap-core', files: '/src/**/*.*'}],
  write_unit_tests: true,
  options: {addCommonJS: true, ignoreSyntaxCheck: false}
}, null, 2));
// The emitted ES modules resolve the runtime from this isolated temp directory.
fs.mkdirSync(path.join(dir, 'node_modules', '@abaplint'), {recursive: true});
fs.symlinkSync(path.join(modules, '@abaplint', 'runtime'), path.join(dir, 'node_modules', '@abaplint', 'runtime'), 'junction');
console.log(`Isolated test build: ${dir}`);
for (const args of [[path.join(modules, '@abaplint', 'transpiler-cli', 'abap_transpile')], [path.join(dir, 'out', 'index.mjs')]]) {
  const result = spawnSync(process.execPath, args, {cwd: dir, encoding: 'utf8', maxBuffer: 10 * 1024 * 1024});
  process.stdout.write(result.stdout || '');
  process.stderr.write(result.stderr || '');
  if (result.status !== 0) process.exit(result.status || 1);
}
