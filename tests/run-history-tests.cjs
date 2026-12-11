// node tests/run-history-tests.cjs <node_modules> <open-abap-core>
const fs = require('node:fs');
const path = require('node:path');
const os = require('node:os');
const {spawnSync} = require('node:child_process');
const [modules, core] = process.argv.slice(2).map(p => path.resolve(p));
const root = path.resolve(__dirname, '..');
const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'smd-history-'));
const input = path.join(dir,'src');
fs.mkdirSync(input);
const read = n => fs.readFileSync(path.join(root,'src',n),'utf8');
const write = (n,s) => fs.writeFileSync(path.join(input,n),s);
const body = (s,m) => s.match(new RegExp('  METHOD '+m+'\\.[\\s\\S]*?  ENDMETHOD\\.'))[0];
require('./history-fixture.cjs')({read,write,body});
fs.writeFileSync(path.join(dir,'abap_transpile.json'),JSON.stringify({
  input_folder:input, output_folder:path.join(dir,'out'),
  libs:[{folder:path.relative(dir,core),name:'open-abap-core',files:'/src/**/*.*'}],
  write_unit_tests:true,options:{addCommonJS:true,ignoreSyntaxCheck:false}
}));
fs.mkdirSync(path.join(dir,'node_modules','@abaplint'),{recursive:true});
fs.cpSync(path.join(modules,'@abaplint','runtime'),path.join(dir,'node_modules','@abaplint','runtime'),{recursive:true});
for(const script of [path.join(modules,'@abaplint','transpiler-cli','abap_transpile'),path.join(dir,'out','index.mjs')]){
  const result=spawnSync(process.execPath,[script],{cwd:dir,env:{...process.env,NODE_PATH:modules},stdio:'inherit'});
  if(result.status!==0)process.exit(result.status||1);
}
