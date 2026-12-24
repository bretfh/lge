;;; Call with an owned browser evaluator that supplies L(string) for JSCL eval.
;;; Uses real WebGL uniform reads; the test program is never added to the graph.
(defun check-client-performance (evaluate)
  (let ((answer
          (funcall evaluate
"const gl=L('(lisp-graphics/client/gl:context)'),name=L('\"perf-uniform-check\"');
const fn=s=>L(\"#'\"+s), add=fn('lisp-graphics/client/gl:add-program'), use=fn('lisp-graphics/client/gl:use');
const vertex='#version 300 es\\nprecision highp float;uniform mat4 u_matrix;uniform float u_motion;void main(){gl_Position=u_matrix*vec4(u_motion,0,0,1);}';
const fragment='#version 300 es\\nprecision highp float;uniform vec3 u_colour;uniform int u_count;uniform sampler2D u_sample;out vec4 frag;void main(){frag=vec4(u_colour*float(u_count),1)+texture(u_sample,vec2(.5));}';
const names=['u_matrix','u_motion','u_colour','u_count','u_sample','u_missing'];
const rows={type:'rows',passes:['perf-pass'],names:[
 {name:'u_colour',type:'vec3',count:1,offset:0},
 {name:'u_motion',type:'float',count:1,offset:3,rate:4},
 {name:'u_count',type:'int',count:1,offset:0},
 {name:'u_matrix',type:'mat4',count:1,offset:5},
 {name:'u_missing',type:'sampler2D',count:1,offset:1},
 {name:'u_sample',type:'sampler2D',count:1,offset:2}]};
let floats=new Float32Array(21);floats.set([.2,.4,.6,2,.5]);for(let i=0;i<4;i++)floats[5+i*5]=1;
const held={type:'uniforms',passes:['perf-pass'],floats,ints:new Uint32Array([3,0,0]),seq:1};
fn('lisp-graphics/client/uniforms:accept-rows')(rows);fn('lisp-graphics/client/uniforms:hold')(held,10);
let checks=0;function near(a,b){if(Math.abs(a-b)>1e-5)throw Error('uniform '+a+' != '+b);checks++;}
function verify(program,motion,colour){use(name);near(fn('lisp-graphics/client/uniforms:write-values')(name,'perf-pass',4,12),6);
const read=n=>gl.getUniform(program,gl.getUniformLocation(program,n));near(read('u_motion'),motion);near(read('u_count'),3);near(read('u_sample'),5);
const c=read('u_colour');for(let i=0;i<3;i++)near(c[i],colour[i]);near(read('u_matrix')[15],1);}
let program=add(name,vertex,fragment,names);verify(program,3,[.2,.4,.6]);
fn('lisp-graphics/client/uniforms:patch-held')({type:'patch',passes:['perf-pass'],base:1,at:new Uint32Array([0,1]),floats:new Float32Array([.8])},10);
verify(program,3,[.8,.4,.6]);
program=add(name,vertex,fragment,names);verify(program,3,[.8,.4,.6]);
// Cached state must preserve both false values and transitions. Clear the
// context identity to exercise a fresh cache against the same real GL context.
L('(setf lisp-graphics/client/state::*context* nil)');
L('(lisp-graphics/client/state:depth-test nil)');near(gl.isEnabled(gl.DEPTH_TEST)?1:0,0);
L('(lisp-graphics/client/state:depth-test t)');near(gl.isEnabled(gl.DEPTH_TEST)?1:0,1);
L('(lisp-graphics/client/state:depth-test nil)');near(gl.isEnabled(gl.DEPTH_TEST)?1:0,0);
L('(lisp-graphics/client/state:depth-mask nil)');near(gl.getParameter(gl.DEPTH_WRITEMASK)?1:0,0);
L('(lisp-graphics/client/state:depth-mask t)');near(gl.getParameter(gl.DEPTH_WRITEMASK)?1:0,1);
L('(lisp-graphics/client/state:cull :front)');near(gl.getParameter(gl.CULL_FACE_MODE),gl.FRONT);
L('(lisp-graphics/client/state:cull nil)');near(gl.isEnabled(gl.CULL_FACE)?1:0,0);
// Upload two float mips from a byte view with a nonzero backing offset.
// Read the texels back from the actual GPU, including signed and >1 values.
if(!gl.getExtension('EXT_color_buffer_float'))throw Error('float readback extension unavailable');
const oldFB=gl.getParameter(gl.FRAMEBUFFER_BINDING),oldTexture=gl.getParameter(gl.TEXTURE_BINDING_2D);
const tx=gl.createTexture(),fb=gl.createFramebuffer();
try{
 gl.bindTexture(gl.TEXTURE_2D,tx);
 const source=new Float32Array(24);for(let i=0;i<20;i++)source[i+4]=(i-7)*.125;
 fn('lisp-graphics/client/texture::%levels')(gl,gl.TEXTURE_2D,L('nil'),gl.RGBA32F,gl.RGBA,gl.FLOAT,2,2,1,[64,16],new Uint8Array(source.buffer,16,80));
 gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_MIN_FILTER,gl.NEAREST_MIPMAP_NEAREST);
 gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_MAG_FILTER,gl.NEAREST);
 gl.bindFramebuffer(gl.FRAMEBUFFER,fb);
 for(let level=0;level<2;level++){
  gl.framebufferTexture2D(gl.FRAMEBUFFER,gl.COLOR_ATTACHMENT0,gl.TEXTURE_2D,tx,level);
  near(gl.checkFramebufferStatus(gl.FRAMEBUFFER),gl.FRAMEBUFFER_COMPLETE);
  const size=level?1:2,out=new Float32Array(size*size*4);
  gl.readPixels(0,0,size,size,gl.RGBA,gl.FLOAT,out);
  for(let i=0;i<out.length;i++)near(out[i],source[4+(level?16:0)+i]);
 }
}finally{gl.bindFramebuffer(gl.FRAMEBUFFER,oldFB);gl.bindTexture(gl.TEXTURE_2D,oldTexture);gl.deleteFramebuffer(fb);gl.deleteTexture(tx);}
if(gl.getError()!==gl.NO_ERROR)throw Error('WebGL error in uniform plan test');
return {checks,passed:true};")))
    (assert (and (hash-table-p answer) (gethash "passed" answer)) () "Client performance regression: ~S" answer)
    answer))
