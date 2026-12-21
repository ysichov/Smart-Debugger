const assert = require('node:assert/strict');
const {test} = require('node:test');
const html = require('node:fs').readFileSync(require.resolve('../restore-ace.html'),'utf8');
const merge = require('node:vm').runInNewContext(html.split('<script>')[1].split('const pick=')[0]+';merge');
function part(n, prefix='ACE') {
  return { name: prefix+'.'+n+'-'+n+'.json', text: async()=>JSON.stringify({SESSION:{
    FORMAT:'ace-session/1', SYSTEM:'DEV', CLIENT:'001', STEPS:[{STEP:n}], CHANGES:[{STEP:n,VALUE:'Я'+n}]
  }}) };
}
test('reorders parts and preserves step and change values', async()=>{
  const {SESSION:s}=await merge([part(2),part(1)]);
  assert.equal(s.STEPS.length,2);
  assert.equal(s.CHANGES[1].VALUE,'Я2');
});
test('takes each source once and the stop of the last part', async()=>{
  const withSource=(n,more,stop)=>({...part(n),text:async()=>{const d=JSON.parse(await part(n).text());
    d.SESSION.SOURCES=[{INCLUDE:'ZA',LINE_FROM:1,LINE_TO:3,LINES:['1: FORM a.']},...more];d.SESSION.DEFINITIONS=[{OWNER:'ZCL',METHOD:'RUN',INCLUDE:'ZI'}];d.SESSION.STOP={REASON:stop};return JSON.stringify(d);}});
  const {SESSION:s}=await merge([withSource(1,[],'goes on'),withSource(2,[{INCLUDE:'ZB',LINE_FROM:1,LINE_TO:2,LINES:[]}],'break-point')]);
  assert.deepEqual(Array.from(s.SOURCES,x=>x.INCLUDE),['ZA','ZB']);
  assert.equal(s.DEFINITIONS.length,1);
  assert.equal(s.STOP.REASON,'break-point');
});
test('rejects missing, duplicate, unrelated and incomplete parts',async()=>{
  for(const files of [[part(2)],[part(1),part(1)],[part(1),part(2,'OTHER')],[{...part(1),text:async()=>'{'}]])
    await assert.rejects(merge(files));
});
const abap = require('node:fs').readFileSync(require.resolve('../src/zcl_smd_restore.clas.abap'),'utf8');
const js = Array.from(abap.matchAll(/\x60([^\x60]*)\x60/g), m=>m[1]).join('').split(']</script><script>')[1].split('</script>')[0];
new (require('node:vm').Script)(js);
const unpack = require('node:vm').runInNewContext(js.split('function start(')[0]+';unpack');
test('SAP Restore sorts files, indexes changes and rejects gaps or mixed clients', async()=>{
  const a=JSON.parse(await part(1).text()),b=JSON.parse(await part(2).text());
  assert.equal(unpack([b,a]).steps.length,2);
  assert.match(unpack([a]).changes[1][0], /Я1/);
  assert.throws(()=>unpack([b]));
  assert.throws(()=>unpack([a,a]));
  b.SESSION.CLIENT='002';
  assert.throws(()=>unpack([a,b]));
});
