(defpackage #:lisp-graphics/scene/daylight
  (:use #:cl)
  (:local-nicknames (#:pass #:lisp-graphics/gl/pass) (#:program #:lisp-graphics/gl/program)
                    (#:target #:lisp-graphics/gl/target))
  (:documentation "One sun, sky and shadow for everything a scene draws.")
  (:export #:declare-daylight #:lit-program #:shade-name #:shaded-pass #:*sun* #:*light* #:*rounded* #:*shadow-size*))
(in-package #:lisp-graphics/scene/daylight)

(defparameter *shadow-size* 2048)

(defparameter *cameras* "uniform mat4 u_projection,u_camera;
")

(defparameter *sun* "const vec3 SUN=vec3(-.4398,.8307,.3421);
vec4 sunView(vec3 p){
  vec3 back=vec3(u_camera[0].z,u_camera[1].z,u_camera[2].z);
  vec3 eye=-(transpose(mat3(u_camera))*u_camera[3].xyz);
  bool flat_=u_projection[3].w>.5;
  float reach=flat_?1.5/u_projection[0].x:30.;
  vec3 focus=eye-back*(flat_?60.:18.);
  vec3 a=normalize(cross(vec3(0.,1.,0.),SUN)),b=cross(SUN,a);
  float cell=2.*reach/2048.;
  vec2 middle=floor(vec2(dot(a,focus),dot(b,focus))/cell)*cell;
  return vec4((vec2(dot(a,p),dot(b,p))-middle)/reach,-dot(SUN,p-focus)/(reach*2.),reach);
}
")

(defparameter *light* "float sunShadow(vec3 p,vec3 n){
  vec4 s=sunView(p);
  vec4 q=sunView(p+n*s.w*.0022);
  if(max(abs(q.x),abs(q.y))>.98||abs(q.z)>.98) return 1.;
#ifdef SUN_FROM_TOP
  q.y=-q.y;
#endif
  vec2 at=(q.xy*.5+.5)*2048.-.5;
  ivec2 base=ivec2(floor(at)); vec2 f=fract(at);
  float depth=q.z*.5+.5-.0006,sum=0.;
  for(int y=-1;y<=2;y++) for(int x=-1;x<=2;x++){
    vec2 t=texelFetch(u_sunlight,clamp(base+ivec2(x,y),ivec2(0),ivec2(2047)),0).rg;
    float wx=x<0?1.-f.x:x>1?f.x:1., wy=y<0?1.-f.y:y>1?f.y:1.;
    sum+=wx*wy*step(depth,t.x+t.y/255.);
  }
  return sum/9.;
}
vec3 daylight(vec3 rgb,vec3 n,vec3 p){
  vec3 back=vec3(u_camera[0].z,u_camera[1].z,u_camera[2].z);
  if(dot(n,back)<0.) n=-n;
  vec3 base=pow(max(rgb,vec3(0.)),vec3(2.2));
  float sun=max(dot(n,SUN),0.);
  if(sun>0.) sun*=sunShadow(p,n);
  vec3 sky=mix(vec3(.20,.17,.15),vec3(.36,.43,.56),n.y*.5+.5);
  vec3 c=base*(sky+vec3(1.02,.90,.72)*sun);
  float rim=pow(1.-abs(dot(n,back)),4.);
  c+=vec3(.05,.065,.09)*rim*(.4+.6*max(n.y,0.));
  return pow(c/(1.+.12*c),vec3(1./2.2));
}
vec3 facetNormal(vec3 p){ return normalize(cross(dFdx(p),dFdy(p))); }
")

(defparameter *rounded* "vec3 roundedNormal(vec3 p,vec3 local,vec3 size,float angle){
  float r=min(.045,.3*min(size.x,min(size.y,size.z)));
  vec3 q=local*size,inner=.5*size-r,d=q-clamp(q,-inner,inner);
  float c=cos(angle),s=sin(angle);
  d.xz=mat2(c,-s,s,c)*d.xz;
  return dot(d,d)<1e-10?facetNormal(p):normalize(d);
}
")
(setf (documentation '*sun* 'variable) "GLSL that finds a point in the sun's view. It reads u_camera and u_projection."
      (documentation '*light* 'variable) "GLSL for daylight(color,normal,point) and sunShadow(point,normal). It follows *SUN* and reads u_sunlight."
      (documentation '*rounded* 'variable) "GLSL for the normal of a box with worn edges. It follows *LIGHT*."
      (documentation '*shadow-size* 'variable) "How many pixels wide and high the sun's view is.")

(defparameter *depth* "in float v_depth;
out vec4 frag;
void main(){
  float d=clamp(v_depth*.5+.5,0.,1.)*255.;
  frag=vec4(floor(d)/255.,fract(d),0.,1.);
}")

(defun shade-name (name)
  "The name of the pass and program that draw what NAME draws into the sun's view."
  (concatenate 'string name "-shade"))

(defun lit-program (name &key uniforms inputs place vertex fragment (cut "") )
  "Declare NAME and the program that draws its shadow. PLACE is GLSL that defines vec3 place(), where
the vertex stands. VERTEX and FRAGMENT are the bodies of the two shaders. CUT may discard in the shadow."
  (let ((head (concatenate 'string *cameras* *sun* inputs place)))
    (program:program name :uniforms (list* "u_projection" "u_camera" "u_sunlight" uniforms)
      :vertex (concatenate 'string head vertex)
      :fragment (concatenate 'string *cameras* *sun* "uniform highp sampler2D u_sunlight;
" *light* *rounded* fragment))
    (program:program (shade-name name) :uniforms (list* "u_projection" "u_camera" uniforms)
      :vertex (concatenate 'string head "out float v_depth;
void main(){
  vec4 s=sunView(place());
" cut "
  v_depth=s.z;
  gl_Position=vec4(s.xyz,1.);
}")
      :fragment *depth*)))

(defun shaded-pass (name program &rest options)
  "Declare the pass NAME and the one that draws the same things into the sun's view."
  (apply #'pass:pass name :program program :target "screen" options)
  (pass:pass (shade-name name) :program (shade-name program) :target "sunlight" :priority -5
             :depth-test t :depth-write t :cull nil :textures (getf options :textures)))

(defun declare-daylight ()
  "Declare the sun's view and the pass that clears it. Call it before any SHADED-PASS."
  (target:target "sunlight" :width *shadow-size* :height *shadow-size* :colour :rgba8 :depth t)
  (program:program "sun-clear" :vertex "void main(){gl_Position=vec4(2.,2.,2.,1.);}"
                               :fragment "out vec4 frag; void main(){frag=vec4(1.);}")
  (pass:pass "sun-clear" :program "sun-clear" :target "sunlight" :priority -10 :kind :fullscreen
             :clear '(1 1 1 1) :clear-mask '(:colour :depth) :depth-test nil :depth-write nil :cull nil))
