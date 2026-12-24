(defpackage #:lisp-graphics/serve/tracing
  (:use #:cl)
  (:local-nicknames (#:trace #:lisp-graphics/run/trace) (#:sock #:lisp-graphics/serve/socket)
                    (#:wire #:lisp-graphics/wire/trace) (#:actors #:lisp-graphics/run/actors)
                    (#:jzon #:com.inuoe.jzon))
  (:documentation "A capture of server and page spans on one clock, and the page that draws it.")
  (:export #:record #:capture-json))
(in-package #:lisp-graphics/serve/tracing)

(defvar *window* nil)
(defvar *pages* '())

(defun %page-spans (from parsed)
  (let* ((names (wire:spans-names parsed))
         (data (wire:spans-data parsed))
         (rtt (float (or (wire:spans-rtt parsed) 0) 1d0))
         (offset (- (trace:now) (* 500 rtt) (* 1000 (float (wire:spans-now parsed) 1d0))))
         (lane (format nil "page ~a" from)))
    (setf *pages*
          (append *pages*
                  (loop :for name :across names
                        :for k :from 0 :by 3
                        :collect (list name lane
                                       (round (+ offset (* 1000 (float (aref data k) 1d0))))
                                       (round (+ offset (* 1000 (float (aref data (1+ k)) 1d0))))
                                       (round (aref data (+ k 2)))))))))

(sock:on "spans" #'%page-spans)

(defun record (seconds)
  (trace:clear)
  (setf *pages* '()
        *window* (list (trace:now) nil)
        trace:*on* t)
  (sock:broadcast (wire:tracing :on t) :key wire:+tracing-key+ :force t)
  (actors:after seconds
    (lambda ()
      (setf trace:*on* nil
            (second *window*) (trace:now))
      (sock:broadcast (wire:tracing :on nil) :key wire:+tracing-key+ :force t))
    :what "ending a trace")
  *window*)

(defun capture-json ()
  (let* ((t0 (or (first *window*) 0))
         (all (append (remove-if-not (lambda (s) (<= (third s) (or (second *window*) (trace:now))))
                                     (trace:spans-since t0))
                      *pages*))
         (t1 (reduce #'max all :key #'fourth :initial-value (or (second *window*) (trace:now)))))
    (jzon:stringify
     (let ((h (make-hash-table :test 'equal)))
       (setf (gethash "span" h) (- t1 t0)
             (gethash "spans" h)
             (coerce (loop :for (name lane start end depth) :in all
                           :when (<= t0 start)
                             :collect (vector (princ-to-string name) lane (- start t0) (- end t0) depth))
                     'vector))
       h))))

(defun %query (env key)
  (let ((q (getf env :query-string)))
    (when q
      (let ((at (search (concatenate 'string key "=") q)))
        (when at
          (let* ((from (+ at (length key) 1))
                 (to (or (position #\& q :start from) (length q))))
            (subseq q from to)))))))

(defun %text (body type)
  (sock:serve-bytes (sb-ext:string-to-octets body :external-format :utf-8) type))

(defparameter +page+
  "<!doctype html><html><head><meta charset=utf-8><title>lisp-graphics trace</title>
<style>
body{margin:0;background:#15171c;color:#cfd3dc;font:12px/1.4 monospace}
#bar{padding:8px 12px;display:flex;gap:12px;align-items:center;border-bottom:1px solid #2a2e37}
button{background:#2a2f3a;color:#e6e9ef;border:1px solid #3b4250;padding:4px 10px;font:inherit;cursor:pointer}
#chart{display:block;width:100%;cursor:grab}
#tip{position:fixed;pointer-events:none;background:#000c;padding:4px 8px;border:1px solid #444;display:none;white-space:pre}
table{border-collapse:collapse;margin:12px}td,th{padding:2px 10px;text-align:right}th{color:#8a93a6}td:first-child,th:first-child{text-align:left}
</style></head><body>
<div id=bar><button id=rec>record</button><input id=secs value=2 size=3> s <span id=note>wheel zooms, drag pans</span></div>
<canvas id=chart></canvas><div id=tip></div><table id=sum></table>
<script>
const cv=document.getElementById('chart'),cx=cv.getContext('2d'),tip=document.getElementById('tip');
let spans=[],lanes=[],span=1,view=[0,1],rowH=15,laneGap=10;
function hue(s){let h=0;for(const c of s)h=(h*31+c.charCodeAt(0))>>>0;return h%360}
function layout(){const by=new Map();for(const s of spans){if(!by.has(s[1]))by.set(s[1],0);by.set(s[1],Math.max(by.get(s[1]),s[4]+1))}
 lanes=[...by.keys()].sort((a,b)=>(a.startsWith('page')-b.startsWith('page'))||a.localeCompare(b));let y=0;const tops={};
 for(const l of lanes){tops[l]=y+16;y+=16+by.get(l)*rowH+laneGap}cv.height=Math.max(y,100);cv.width=cv.clientWidth;return tops}
let laneTop={};
function draw(){const w=cv.width,[a,b]=view,k=w/(b-a);cx.fillStyle='#15171c';cx.fillRect(0,0,w,cv.height);
 cx.font='11px monospace';for(const l of lanes){cx.fillStyle='#8a93a6';cx.fillText(l,4,laneTop[l]-4)}
 for(const s of spans){const x0=(s[2]-a)*k,x1=(s[3]-a)*k;if(x1<0||x0>w)continue;const y=laneTop[s[1]]+s[4]*rowH,ww=Math.max(1,x1-x0);
  cx.fillStyle='hsl('+hue(s[0])+',45%,'+(38+6*(s[4]%3))+'%)';cx.fillRect(x0,y,ww,rowH-1);
  if(ww>30){cx.fillStyle='#fff';cx.save();cx.beginPath();cx.rect(x0,y,ww,rowH);cx.clip();cx.fillText(s[0]+' '+((s[3]-s[2])/1000).toFixed(2),x0+2,y+11);cx.restore()}}
 cx.fillStyle='#555';for(let t=Math.ceil(a/1000)*1000;t<b;t+=Math.max(1000,Math.pow(10,Math.ceil(Math.log10((b-a)/10))))){const x=(t-a)*k;cx.fillRect(x,0,1,6)}}
function summary(){const m=new Map();for(const s of spans){const key=s[1].startsWith('page')?'page: '+s[0]:s[0];const d=s[3]-s[2];const r=m.get(key)||[0,0,0];r[0]+=d;r[1]++;r[2]=Math.max(r[2],d);m.set(key,r)}
 const rows=[...m.entries()].sort((x,y)=>y[1][0]-x[1][0]).slice(0,60);
 document.getElementById('sum').innerHTML='<tr><th>span</th><th>total ms</th><th>calls</th><th>mean ms</th><th>max ms</th><th>ms/s</th></tr>'+rows.map(([n,r])=>'<tr><td>'+n+'</td><td>'+(r[0]/1000).toFixed(1)+'</td><td>'+r[1]+'</td><td>'+(r[0]/r[1]/1000).toFixed(3)+'</td><td>'+(r[2]/1000).toFixed(2)+'</td><td>'+(r[0]/span*1000).toFixed(1)+'</td></tr>').join('')}
async function load(){const d=await (await fetch('/trace.json')).json();spans=d.spans;span=d.span||1;view=[0,span];laneTop=layout();draw();summary()}
document.getElementById('rec').onclick=async()=>{const s=parseFloat(document.getElementById('secs').value)||2;document.getElementById('note').textContent='recording...';
 await fetch('/trace/record?seconds='+s);setTimeout(async()=>{await load();document.getElementById('note').textContent=spans.length+' spans'},s*1000+1200)};
cv.onwheel=e=>{e.preventDefault();const [a,b]=view,t=a+(b-a)*e.offsetX/cv.width,f=e.deltaY<0?0.8:1.25;view=[t-(t-a)*f,t+(b-t)*f];draw()};
let drag=null;cv.onmousedown=e=>{drag=[e.clientX,view[0],view[1]]};window.onmouseup=()=>drag=null;
window.onmousemove=e=>{if(drag){const d=(e.clientX-drag[0])*(drag[2]-drag[1])/cv.width;view=[drag[1]-d,drag[2]-d];draw();return}
 const r=cv.getBoundingClientRect(),x=e.clientX-r.left,y=e.clientY-r.top,[a,b]=view,t=a+(b-a)*x/cv.width;
 const hit=spans.find(s=>s[2]<=t&&t<=s[3]&&y>=laneTop[s[1]]+s[4]*rowH&&y<laneTop[s[1]]+(s[4]+1)*rowH);
 if(hit){tip.style.display='block';tip.style.left=e.clientX+12+'px';tip.style.top=e.clientY+12+'px';tip.textContent=hit[0]+'\\n'+hit[1]+'\\n'+((hit[3]-hit[2])/1000).toFixed(3)+' ms at '+(hit[2]/1000).toFixed(1)}else tip.style.display='none'};
window.onresize=()=>{laneTop=layout();draw()};load();
</script></body></html>")

(defun %route (env path)
  (cond ((string= path "/trace") (%text +page+ "text/html; charset=utf-8"))
        ((string= path "/trace.json") (%text (capture-json) "application/json"))
        ((string= path "/trace/record")
         (record (let ((s (%query env "seconds")))
                   (or (and s (ignore-errors (let ((*read-eval* nil)) (float (read-from-string s) 1.0)))) 2.0)))
         (%text "{}" "application/json"))))

(sock:route :lisp-graphics-trace #'%route)
