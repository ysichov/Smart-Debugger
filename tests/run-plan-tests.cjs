// node tests/run-plan-tests.cjs <node_modules> <open-abap-core>
const fs = require('node:fs');
const path = require('node:path');
const os = require('node:os');
const {spawnSync} = require('node:child_process');
const [modules, core] = process.argv.slice(2).map(p => path.resolve(p));
const dir = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'smd-plan-')));
const input = path.join(dir, 'src');
fs.mkdirSync(input);
for (const part of ['record_plan', 'rfc_stack'].flatMap(c => ['abap', 'testclasses.abap', 'xml'].map(e => c + '.clas.' + e))) {
  const name = 'zcl_smd_' + part;
  // The data element PROGRAM is not in open-abap-core.
  fs.writeFileSync(path.join(input, name), fs.readFileSync(path.join(__dirname, '..', 'src', name), 'utf8').replace('TYPE program.', 'TYPE c LENGTH 40.'));
}
fs.writeFileSync(path.join(dir, 'abap_transpile.json'), JSON.stringify({
  input_folder: input, output_folder: path.join(dir, 'out'),
  libs: [{folder: path.relative(dir, core), name: 'open-abap-core', files: '/src/**/*.*'}],
  write_unit_tests: true, options: {addCommonJS: true, ignoreSyntaxCheck: false}
}));
fs.mkdirSync(path.join(dir, 'node_modules', '@abaplint'), {recursive: true});
fs.cpSync(path.join(modules, '@abaplint', 'runtime'), path.join(dir, 'node_modules', '@abaplint', 'runtime'), {recursive: true});
for (const script of [path.join(modules, '@abaplint', 'transpiler-cli', 'abap_transpile'), path.join(dir, 'out', 'index.mjs')]) {
  const result = spawnSync(process.execPath, [script], {cwd: dir, env: {...process.env, NODE_PATH: modules}, stdio: 'inherit'});
  if (result.status !== 0) process.exit(result.status || 1);
}
fs.rmSync(dir, {recursive: true, force: true});
