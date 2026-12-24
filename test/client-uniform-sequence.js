// Evaluate in an owned JSCL browser. Does not declare a pass or touch game rows.
(() => {
  const L = source => jscl.evaluateString(source);
  const hold = L("#'lisp-graphics/client/uniforms:hold");
  const patch = L("#'lisp-graphics/client/uniforms:patch-held");
  const passes = ['__uniform_sequence_check'];
  const full = (value, seq) => ({type:'uniforms', passes,
    floats:new Float32Array([value]), ints:new Uint32Array(0), ...(seq === undefined ? {} : {seq})});
  const delta = (base, value, seq) => ({type:'patch', base,
    at:new Uint32Array([0,1]), floats:new Float32Array([value]),
    ...(seq === undefined ? {} : {seq})});
  const held = () => L('(lisp-graphics/client/uniforms::%at lisp-graphics/client/uniforms::*held-at* "__uniform_sequence_check")');
  let checks=0;
  const expect = value => {
    if(held()['$floats'][0] !== value) throw Error('Uniform sequence regression');
    checks++;
  };
  hold(full(2),10); expect(2);
  patch(delta(undefined,9),11); expect(2);
  hold(full(3,900000001),12); expect(3);
  patch(delta(900000001,4,900000002),13); expect(4);
  patch(delta(900000002,5),14); expect(5);
  hold(full(6,900000003),15);
  hold(full(7),16); expect(7);
  patch(delta(900000003,8,900000004),17); expect(7);
  return {passed:true,checks};
})()
