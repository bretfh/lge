import {spawn} from 'node:child_process';
import {readFile, mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import assert from 'node:assert/strict';

const profile = await mkdtemp(join(tmpdir(), 'lge2-input-focus-'));
const chrome = spawn(process.env.CHROME || 'google-chrome', [
  '--headless=new', '--no-sandbox', '--disable-gpu', '--disable-software-rasterizer',
  '--disable-dev-shm-usage', '--remote-debugging-port=0',
  `--user-data-dir=${profile}`, 'about:blank'
], {detached:true, stdio:'ignore'});
const stop = () => { try { process.kill(-chrome.pid, 'SIGTERM'); } catch {} };
const deadline = setTimeout(() => { stop(); process.exitCode=1; }, 30000);
let ws;
try {
  let target;
  for(let i=0;i<60;i++) {
    try { const port=(await readFile(join(profile,'DevToolsActivePort'),'utf8')).split('\n')[0]; target=(await (await fetch(`http://localhost:${port}/json`)).json()).find(t=>t.type==='page'); } catch {}
    if(target) break;
    await new Promise(r=>setTimeout(r,100));
  }
  assert.ok(target, 'Chrome target available');
  ws = new WebSocket(target.webSocketDebuggerUrl);
  await new Promise((resolve,reject)=>{ws.onopen=resolve;ws.onerror=reject;});
  let next=0; const pending=new Map();
  ws.onmessage=e=>{const m=JSON.parse(e.data);if(pending.has(m.id)){const p=pending.get(m.id);pending.delete(m.id);clearTimeout(p.timer);m.error?p.reject(new Error(JSON.stringify(m.error))):p.resolve(m.result);}};
  const call=(method,params={})=>new Promise((resolve,reject)=>{const id=++next;pending.set(id,{resolve,reject,timer:setTimeout(()=>{pending.delete(id);reject(new Error(`Timeout: ${method}`));},5000)});ws.send(JSON.stringify({id,method,params}));});
  const js=async expression=>{const r=await call('Runtime.evaluate',{expression,returnByValue:true});if(r.exceptionDetails)throw new Error(JSON.stringify(r.exceptionDetails));return r.result.value;};
  await js("document.body.innerHTML='<div id=\"fault\"></div><canvas id=\"fixture\"></canvas>';window.framesSent=[];window.captureInput=f=>framesSent.push(f);");
  await js(await readFile(new URL('../static/jscl.js',import.meta.url),'utf8'));
  await js(await readFile(new URL('../static/client.js',import.meta.url),'utf8'));
  await js(`window.L=s=>jscl.evaluateString(s);L("(setf (symbol-function 'lge2/client/net:send) (lambda (f) (#j:window:captureInput f)))");window.inputCanvas=document.getElementById('fixture');L('(lge2/client/input:watch-input #j:window:inputCanvas)');window.inputMap={name:'fixture',keys:[{key:'KeyW',action:'forward'},{key:'KeyA',action:'left'},{key:'KeyC',action:'crouch'}]};L('(lge2/client/input:accept-keymap #j:window:inputMap)');window.key=(code,down,opts={})=>{const e=new KeyboardEvent(down?'keydown':'keyup',{code,bubbles:true,cancelable:true,...opts});window.dispatchEvent(e);return e.defaultPrevented;};`);
  const held=()=>js("L('(prin1-to-string (lge2/client/input:held))').join('')");
  await call('Input.dispatchKeyEvent',{type:'keyDown',code:'KeyW',key:'w',windowsVirtualKeyCode:87});
  assert.match(await held(),/KeyW/);
  await js("window.dispatchEvent(new Event('blur'))");
  assert.equal(await held(),'NIL');
  assert.equal(await js("framesSent.some(f=>f.action==='forward'&&f.down===false) && framesSent.at(-1).name==='unlock'"),true);
  await js("key('KeyA',true);Object.defineProperty(document,'hidden',{configurable:true,value:true});document.dispatchEvent(new Event('visibilitychange'));delete document.hidden;");
  assert.equal(await held(),'NIL');
  await js("key('KeyW',true);key('KeyW',true)");
  assert.equal(await js("L('(prin1-to-string (lge2/client/input::%count \"forward\"))').join('')"),'1');
  await js("key('KeyW',false)");
  assert.equal(await js("L('(prin1-to-string (lge2/client/input:held-p \"forward\"))').join('')"),'NIL');
  await js("framesSent=[];key('KeyC',true);key('KeyC',true,{repeat:true})");
  assert.equal(await js("framesSent.filter(f=>f.action==='crouch'&&f.down).length"),1);
  await js("key('KeyC',false);framesSent=[];key('KeyW',true)");
  assert.equal(await js("key('KeyS',true,{ctrlKey:true})"),false);
  assert.equal(await held(),'NIL');
  assert.equal(await js("framesSent.some(f=>f.name==='KeyS'&&f.down)"),false);
  await js("key('KeyW',true);key('KeyD',true,{metaKey:true})");
  assert.equal(await held(),'NIL');
  await js("key('KeyA',true);document.dispatchEvent(new Event('pointerlockchange'))");
  assert.equal(await held(),'NIL');
  console.log('PASS: rebuilt client; unlocked blur, hidden tab, fresh press resync, native repeat, Ctrl/Meta shortcuts and pointer unlock. No WebGL renderer or game session started.');
} finally {
  ws?.close(); stop(); clearTimeout(deadline);
  await new Promise(r=>setTimeout(r,300));
  try {process.kill(-chrome.pid,'SIGKILL');} catch {}
  await rm(profile,{recursive:true,force:true});
}
