const coreImageVersion = 28;
var _=Object.defineProperty;var S=(w,t)=>_(w,"name",{value:t,configurable:!0});const U=[7,...new TextEncoder().encode("service")],Y=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,7,1,96,2,127,124,1,124,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),Q=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,10,1,96,4,127,111,111,111,2,111,127,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),X=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,8,1,96,3,111,111,111,1,111,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),Z=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,4,1,96,0,0,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0]));class ee{static{S(this,"GreenThreads")}constructor(t){this.owner=t,this.vm=t.vm,this.waiting=new Map,this.running=!1,this.initialized=!1;const e=S(()=>{this.scheduled=!1,this.closed||this.pump()},"dispatch");typeof globalThis.setImmediate=="function"?this.postTask=()=>globalThis.setImmediate(e):typeof MessageChannel=="function"?(this.channel=new MessageChannel,this.channel.port1.onmessage=e,this.postTask=()=>this.channel.port2.postMessage(null)):this.postTask=()=>setTimeout(e,0);const s=new WebAssembly.Instance(Z,{host:{service:new WebAssembly.Suspending(()=>this.suspend())}});this.vm["thread-services"].set(0,s.exports.service),this.run=WebAssembly.promising(this.vm["thread-run"]),this.evaluateSource=WebAssembly.promising(this.vm["evaluate-source"])}startSegment(){this.segment=(this.segment??0)+1,this.running=!0,this.owner.activeStart=performance.now(),this.owner.sleepTime=0}endSegment(){this.owner.activeStart!==null&&(this.owner.runTime+=performance.now()-this.owner.activeStart-this.owner.sleepTime),this.owner.activeStart=null,this.running=!1,this.vm["thread-active"].value=0}flushOutput(){if(!this.owner.onOutput||!this.owner.javascript)return;const t=this.owner.javascript.link(8);t!==null&&this.owner.onOutput(this.owner.javascript.text(t))}suspend(){const t=this.vm["thread-current-id"]();return this.endSegment(),this.flushOutput(),new Promise(e=>{this.waiting.set(t,e),this.schedule()})}close(){this.closed=!0,clearTimeout(this.timer),this.waiting.clear(),this.channel?.port1.close(),this.channel?.port2.close()}schedule(t=0){this.closed||(this.timer!==void 0&&clearTimeout(this.timer),t<=0?this.scheduled||(this.scheduled=!0,this.postTask()):this.timer=setTimeout(()=>{this.timer=void 0,this.closed||this.pump()},Math.min(t,2147483647)))}pump(){if(this.running)return;const t=this.vm["thread-next"]();if(t<0){const s=this.vm["thread-delay"]();s>=0&&this.schedule(s);return}this.vm["thread-enter"](t),this.vm["thread-active"].value=1,this.startSegment();const e=this.waiting.get(t);e?(this.waiting.delete(t),e()):this.run(t).then(()=>{this.endSegment(),this.flushOutput(),this.vm["thread-retire"](t),this.schedule()},s=>{this.endSegment(),this.vm["thread-active"].value=0;const r=this.owner.failure(s);this.vm["thread-failed"](t),this.flushOutput(),this.vm["thread-retire"](t),this.schedule(),this.owner.onThreadError?.(r)})}
  async evaluate(source, options = {}, restart = false) {
    if (this.closed) throw new Error("The interpreter has been closed.");
    if (this.main) throw new Error("An evaluation is already running.");
    if (this.owner.javascript?.depth > 0) throw new Error("Cannot start an evaluation inside a Lisp callback.");
    this.main = true;
    if (!this.initialized) { this.vm["thread-save"](); this.initialized = true; }
    this.vm["thread-enter"](0);
    this.vm["thread-main-state"](0);
    this.vm["thread-active"].value = 1;
    try {
      const length = this.owner.prepareInput(source, options);
      this.startSegment();
      try {
        return this.owner.evaluationResult(await this.evaluateSource(restart ? -1 : length));
      } catch (error) {
        this.vm["thread-active"].value = 0;
        throw error instanceof MiriclError ? error : this.owner.failure(error);
      } finally { this.endSegment(); }
    } finally {
      this.vm["thread-save"]();
      this.vm["thread-main-state"](1);
      this.vm["thread-active"].value = 0;
      this.main = false;
      this.schedule();
    }
  }
}class te{static{S(this,"WeakHashTables")}constructor(t){this.host=t,this.vm=t.vm,this.tables=new WeakMap,this.iterators=new WeakSet}bridge(t,e,s=null,r=null){return this.vm["weak-hash-bridge"](t,e,s,r)}mode(t){return this.bridge(0,t)}create(t,e){if(typeof WeakRef!="function"||typeof FinalizationRegistry!="function")throw new Error("This JavaScript host does not support weak references.");const s=this.host.text(this.host.link(7,e));if(!["KEY","VALUE"].includes(s))throw new Error("Unsupported weak hash table weakness.");return this.bridge(s==="KEY"?3:4,t),this.state(t),t}state(t){let e=this.tables.get(t);if(e)return e;const s=this.mode(t);if(s!==1&&s!==2)throw new TypeError("Expected a weak hash table.");return this.hasTables=!0,e={mode:s,buckets:new Map,ephemerons:new WeakMap,version:{}},e.registry=new FinalizationRegistry(r=>{r.active=!1,e.version={};const i=e.buckets.get(r.hash);if(!i)return;const n=i.filter(o=>o.active);n.length?e.buckets.set(r.hash,n):e.buckets.delete(r.hash)}),this.tables.set(t,e),e}target(t){return t.weak?t.weak.deref():t.target}pair(t,e){if(!e.active)return;if(!e.weak)return e.pair;const s=e.weak.deref();if(s!==void 0)return t.ephemerons.get(s)?.get(e)}remove(t,e){if(e.active)t.version={};const s=this.target(e);if(e.weak&&s!==void 0){const r=t.ephemerons.get(s);r?.delete(e),r?.size||t.ephemerons.delete(s),t.registry.unregister(e)}e.active=!1,e.pair=void 0,e.target=void 0}find(table, key) {
  const hash = this.bridge(1, table, key);
  //~ EQUALP can descend into an ordinary table and invoke its callbacks.
  //~ A comparison is usable only while the same weak backing is current.
  retry: for (;;) {
    const state = this.state(table);
    const bucket = state.buckets.get(hash);
    if (bucket) for (const record of bucket) {
      const pair = this.pair(state, record);
      if (!pair) {
        this.remove(state, record);
        continue;
      }
      const version = state.version;
      const same = pair[0] === key || this.bridge(2, table, key, pair[0]);
      if (state.version !== version || this.tables.get(table) !== state) continue retry;
      if (same) return {state, hash, record, pair};
    }
    return {state, hash};
  }
}set(t,e,s){const r=this.find(t,e),{state:i,hash:n}=r;let o=r.record;if(o)e=r.pair[0],this.remove(i,o);else{o={hash:n};const k=i.buckets.get(n)??[];k.push(o),i.buckets.set(n,k)}const a=i.mode===1?e:s,d=[e,s];if(i.version={},o.active=!0,a!==null&&(typeof a=="object"||typeof a=="function")){o.weak=new WeakRef(a);let k=i.ephemerons.get(a);k||i.ephemerons.set(a,k=new Map),k.set(o,d),i.registry.register(a,o,o)}else o.weak=void 0,o.target=a,o.pair=d;return s}delete(t,e){const{state:s,record:r,hash:i}=this.find(t,e);if(!r)return!1;this.remove(s,r);const n=s.buckets.get(i).filter(o=>o.active);return n.length?s.buckets.set(i,n):s.buckets.delete(i),!0}clear(t){const e=this.state(t);for(const s of e.buckets.values())for(const r of s)this.remove(e,r);return e.version={},e.buckets.clear(),t}*entries(t){const e=this.state(t);for(const s of e.buckets.values())for(const r of s){const i=this.pair(e,r);i&&(yield i)}}count(t){const e=this.state(t);let s=0;for(const[r,i]of e.buckets){const n=[];for(const o of i)this.pair(e,o)?(n.push(o),s++):this.remove(e,o);n.length?e.buckets.set(r,n):e.buckets.delete(r)}return s}list(t){let e=null;for(const[s,r]of this.entries(t))e=this.host.link(2,this.host.link(2,s,r),e);return e}iterator(t){const e=this.state(t),s={state:e,records:[...e.buckets.values()].flat(),index:0};return this.iterators.add(s),this.host.wrap(s)}next(t){const e=this.host.unwrap(t);if(!this.iterators.has(e))throw new TypeError("Expected a weak hash table iterator.");for(;e.index<e.records.length;){const s=this.pair(e.state,e.records[e.index++]);if(s)return this.host.link(2,s[0],s[1])}return null}restore(t,e){for(let s=e;s!==null;s=this.host.link(1,s)){const r=this.host.link(0,s);this.set(t,this.host.link(0,r),this.host.link(1,r))}this.bridge(5,t)}}class se{static{S(this,"JavaScriptHost")}get depth(){return this.vm["javascript-depth"].value}set depth(t){this.vm["javascript-depth"].value=t}constructor(t,e){this.owner=t,this.vm=t.vm,this.imports=e,this.callbacks=new WeakMap,this.bindings=new WeakMap,this.weakHashTables=new te(this),this.depth=0,this.void=Symbol("void"),this.null=this.link(4),this.undefined=this.link(5),this.true=this.link(6);const s=new WebAssembly.Instance(Q,{host:{service:S((...r)=>this.service(...r),"service")}});this.vm["javascript-services"].set(0,s.exports.service)}link(t,e=null,s=null){return this.vm["javascript-link"](t,e,s)}kind(t){return this.vm["javascript-info"](0,t)}wrap(t){return this.vm["javascript-wrap"](t)}unwrap(t){return this.vm["javascript-unwrap"](t)}bool(t){return this.vm["javascript-make"](0,t?1:0,0,0)}number(t){return this.vm["javascript-make"](1,0,0,t)}data(t){const[e,s]=this.vm["javascript-data"](t);return{view:new DataView(this.vm.memory.buffer,e,s*4),length:s}}text(t){const{view:e,length:s}=this.data(t),r=[];for(let i=0;i<s;i+=4096){const n=[];for(let o=i;o<Math.min(i+4096,s);o++)n.push(e.getUint32(o*4,!0));r.push(String.fromCodePoint(...n))}return r.join("")}makeData(t,e,s){if(s.length>1073741823)throw new RangeError("JavaScript conversion is too large.");const r=this.vm["javascript-buffer"](s.length*4),i=new DataView(this.vm.memory.buffer,r,s.length*4);return s.forEach((n,o)=>i.setUint32(o*4,n,!0)),this.vm["javascript-make"](t,e,s.length,0)}makeText(t){return this.makeData(2,0,Array.from(t,e=>e.codePointAt(0)))}makeInteger(t){const e=t<0n?-1:t>0n?1:0;let s=t<0n?-t:t;const r=[];do r.push(Number(s&32767n)),s>>=15n;while(s);return this.makeData(3,e,r)}integer(t){const{view:e,length:s}=this.data(t);let r=0n;for(let i=s;i>0;i--)r=r<<15n|BigInt(e.getUint32((i-1)*4,!0));return this.vm["javascript-info"](2,t)<0?-r:r}toJS(t){if(t===null)return!1;if(t===this.true)return!0;if(t===this.null)return null;if(t!==this.undefined)switch(this.kind(t)){case 47:return this.unwrap(t);case 1:{const e=this.integer(t);return e>=-9007199254740991n&&e<=9007199254740991n?Number(e):e}case 2:case 3:case 4:return this.vm["javascript-info"](1,t);case 10:case 35:{if(this.kind(t)===35&&!this.vm["javascript-info"](3,t))throw new TypeError("Convert arrays explicitly with js:array.");return this.text(t)}default:throw new TypeError("Expected a JavaScript value, string, real, boolean, or JS null/undefined sentinel.")}}fromJS(t,e){if(t===null)return this.null;switch(typeof t){case"undefined":return this.undefined;case"boolean":return this.bool(t);case"number":return this.number(t);case"bigint":return this.makeInteger(t);case"string":if(!/[\uD800-\uDFFF]/u.test(t))return this.makeText(t);default:return e??this.wrap(t)}}list(t,e=s=>this.toJS(s)){const s=[];for(let r=t;r!==null;r=this.link(1,r))s.push(e(this.link(0,r)));return s}callback(t){let e=this.callbacks.get(t);return e||(e=S((...s)=>{const r=this.depth,i=r>0,n=!i&&this.owner.threads?.initialized&&this.vm["thread-callback-enter"]?this.vm["thread-callback-enter"]():null;this.depth=r+1;let o,a;try{let d=null;for(let k=s.length-1;k>=0;k--)d=this.link(2,this.wrap(s[k]),d);if(o=this.toJS(this.link(3,t,d)),!i&&this.owner.onOutput){const k=this.link(8);k!==null&&(a=this.text(k))}}catch(d){throw i?d:this.owner.failure(d)}finally{this.depth=r,n!==null&&this.vm["thread-enter"](n)}return a&&this.owner.onOutput(a),o},"callback"),this.callbacks.set(t,e),e)}check(t,e){if(t==="VALUE"||t==="STRING"&&typeof e=="string"||t==="BOOLEAN"&&typeof e=="boolean")return e;if(["NUMBER","F32","F64"].includes(t)&&typeof e=="number"&&Number.isFinite(e)){const s=t==="F32"?Math.fround(e):e;if(Number.isFinite(s))return s}if(["BIGINT","I64","I32","U32"].includes(t)&&(typeof e=="bigint"||typeof e=="number"&&Number.isSafeInteger(e))){const s=BigInt(e);if(t==="BIGINT"||t==="I64"&&s>=-(1n<<63n)&&s<1n<<63n)return s;if(t==="I32"&&s>=-2147483648n&&s<=2147483647n||t==="U32"&&s>=0n&&s<=4294967295n)return Number(s)}throw new TypeError(`Value does not satisfy JavaScript binding type :${t.toLowerCase()}.`)}importCall(t,e){let s=this.bindings.get(t);if(!s){const[o,a,d,k]=this.list(t,E=>E),m=this.text(o),l=this.text(a),g=Object.hasOwn(this.imports,m)?this.imports[m]:m===""?globalThis:globalThis[m],x=g?.[l];if(typeof x!="function")throw new TypeError(`Missing JavaScript import ${m}.${l}.`);const A=S(E=>this.text(this.link(7,E)),"symbolName");s={receiver:g,function_:x,parameters:this.list(d,A),result:A(k)},this.bindings.set(t,s)}const r=this.list(e,o=>o);if(r.length!==s.parameters.length)throw new TypeError("Wrong JavaScript import arity.");for(let o=0;o<r.length;o++){const a=s.parameters[o],d=["NUMBER","F32","F64"].includes(a)&&[1,2,3,4].includes(this.kind(r[o]));r[o]=this.check(a,d?this.vm["javascript-info"](1,r[o]):this.toJS(r[o]))}const i=Reflect.apply(s.function_,s.receiver,r);if(s.result==="VOID")return this.void;const n=this.check(s.result,i);return s.result==="VALUE"?this.wrap(n):["I32","U32","I64","BIGINT"].includes(s.result)?this.makeInteger(BigInt(n)):s.result==="F32"?this.vm["javascript-make"](4,0,0,n):this.fromJS(n)}service(t,e,s,r){const i=this.depth;this.depth=i+1;try{const n=this.operation(t,e,s,r);return n===this.void?[null,2]:[n,0]}catch(n){if(n instanceof WebAssembly.Exception||n instanceof WebAssembly.RuntimeError)throw n;return[n,1]}finally{this.depth=i}}operation(t,e,s,r){switch(t){case 2:return this.wrap(e===null?globalThis:globalThis[this.toJS(e)]);case 3:return this.wrap(this.toJS(e)[this.toJS(s)]);case 4:{if(!Reflect.set(this.toJS(e),this.toJS(s),this.toJS(r)))throw new TypeError("JavaScript property is not writable.");return r}case 5:return this.wrap(Reflect.apply(this.toJS(e),this.toJS(s),this.list(r)));case 6:{const i=this.toJS(e);return this.wrap(Reflect.apply(i[this.toJS(s)],i,this.list(r)))}case 7:return this.wrap(Reflect.construct(this.toJS(e),this.list(r)));case 8:return this.kind(e)===47?e:this.wrap(this.toJS(e));case 9:return this.fromJS(this.unwrap(e),e);case 10:return this.makeText(typeof this.toJS(e));case 11:return this.bool(this.toJS(e)===this.toJS(s));case 12:return this.wrap(this.callback(e));case 13:return this.wrap(this.list(e));case 14:return this.importCall(e,s);case 15:return this.weakHashTables.create(e,s);case 16:{const i=this.weakHashTables.mode(e);return this.makeInteger(BigInt(i))}case 17:{const i=this.weakHashTables.find(e,s).pair;return i?this.link(2,i[0],i[1]):null}case 18:return this.weakHashTables.set(e,s,r);case 19:return this.bool(this.weakHashTables.delete(e,s));case 20:return this.makeInteger(BigInt(this.weakHashTables.count(e)));case 21:return this.weakHashTables.clear(e);case 22:return this.weakHashTables.list(e);case 23:return this.weakHashTables.iterator(e);case 24:return this.weakHashTables.next(e);default:throw new RangeError("Unknown JavaScript bridge operation.")}}}class MiriclError extends Error{constructor(t,e,s="",r="",i){super(t,{cause:i}),this.name="MiriclError",this.code=e,this.output=s,this.backtrace=r,r&&(this.stack+=`
${r}`)}}class re{static{S(this,"DebuggerStop")}#e;constructor(t,e){this.#e=t,Object.assign(this,e)}get snapshot(){return{...this}}locals(t){const e=this.frames.find(s=>s.id===t);return this.#e.assertDebugStop(this),e?.inspectable?Promise.resolve(e.locals):Promise.reject(new Error("This frame has no interpreter debugging information."))}evaluate(t,e){return this.#e.debugCommand(this,{op:"eval",frame:t,source:e})}invokeRestart(id, {argumentsSource = "", frameId} = {}) {
    return this.#e.debugCommand(this, {op: "restart", frame: id, source: argumentsSource, frameId});
  }step(t){return this.#e.debugCommand(this,{op:t})}resume(){return this.#e.debugCommand(this,{op:"resume"})}abort(){return this.#e.debugCommand(this,{op:"abort"})}}const N=new TextEncoder().encode("miricl.core");
class C {
  static { S(this, "CoreWriter"); }
  bytes = new Uint8Array(32);
  position = 0;
  //~ Keep writer field offsets stable across column predictors.
  trends; highLane; previousWord;
  immediate; delta; targets;
  planes; wideBytes; flags; patch; history; previousLength;
  opaqueBytes; modules;

  reserve(length) {
    const end = this.position + length;
    if (end <= this.bytes.length) return;
    //~ Wire lengths and the offsets used to revisit decoded records are u32.
    if (end > 0xffffffff) throw new Error('Miricl image buffer exceeds the 32-bit size limit.');
    const capacity = Math.min(0xffffffff, Math.max(end, this.bytes.length * 2));
    const grown = new Uint8Array(capacity);
    grown.set(this.bytes);
    this.bytes = grown;
  }

  append(bytes) {
    this.reserve(bytes.length);
    this.bytes.set(bytes, this.position);
    this.position += bytes.length;
  }

  byte(value) {
    this.reserve(1);
    this.bytes[this.position++] = value;
  }

  word(value) {
    this.reserve(5);
    while (value >= 128) {
      this.bytes[this.position++] = (value & 127) | 128;
      value >>>= 7;
    }
    this.bytes[this.position++] = value;
  }

  wide(value) {
    this.word(value === 0n ? 0 : 1);
    if (value !== 0n) {
      this.reserve(8);
      new DataView(this.bytes.buffer).setBigInt64(this.position, value, true);
      this.position += 8;
    }
  }

  result() { return this.bytes.subarray(0, this.position); }
}
class ${static{S(this,"CoreReader")}constructor(t){this.bytes=t,this.view=new DataView(t.buffer,t.byteOffset,t.byteLength),this.position=0}byte(){if(this.position===this.bytes.length)throw new Error("Truncated Miricl image.");return this.bytes[this.position++]}take(t){const e=this.position+t;if(e>this.bytes.length)throw new Error("Truncated Miricl image.");const s=this.bytes.subarray(this.position,e);return this.position=e,s}word(){const t=this.bytes[this.position++];if(t<128)return t;if(t===void 0)throw new Error("Truncated Miricl image.");let e=t&127;for(let s=7;s<=28;s+=7){const r=this.bytes[this.position++];if(r===void 0)throw new Error("Truncated Miricl image.");if(s===28&&r>15)throw new Error("Invalid integer in Miricl image.");if(e|=(r&127)<<s,r<128)return e>>>0}throw new Error("Invalid integer in Miricl image.")}wide(){const t=this.word();if(t===0)return 0n;if(t!==1)throw new Error("Invalid numeric field in Miricl image.");if(this.position+8>this.bytes.length)throw new Error("Truncated Miricl image.");const e=this.view.getBigInt64(this.position,!0);return this.position+=8,e}fieldMask(t){const e=this.word();if(e>=2**t)throw new Error("Invalid object field mask in Miricl image.");return e}field(t){return t==="l"||t==="L"?this.wide():this.word()}}function*q(w){const t=new $(w);for(t.take(8);t.position<w.length;){const e=t.position,s=t.word(),r=t.take(t.word());yield{kind:s,payload:r,start:e,end:t.position}}}S(q,"wasmSections");function ie(w){let t,e,s;for(const i of q(w)){if(i.kind!==0)continue;const n=new $(i.payload),o=n.take(n.word());if(!(o.length!==N.length||!o.every((a,d)=>a===N[d]))){if(t)throw new Error("Duplicate Miricl image sections.");t=i.payload.subarray(n.position),{start:e,end:s}=i}}if(!t)return{base:w};const r=new Uint8Array(w.length-(s-e));return r.set(w.subarray(0,e)),r.set(w.subarray(s),e),{base:r,payload:t}}S(ie,"coreImageParts");const D=S(w=>(w<<1^w>>31)>>>0,"coreSigned"),R=S(w=>w>>>1^-(w&1),"coreUnsigned"),O=S(w=>w==="r"||w==="R","coreReference"),F=S(w=>{const t=w?.name;if(!/^\d+$/.test(t)||Number(t)>4294967295)throw new Error("Missing Wasm function index in Miricl image.");return Number(t)},"coreEntryIndex");function P(w){const t=[];let e;for(const[s,r]of Object.entries(w)){const[i,n,o]=s.split(":");i==="core-roots"&&(e={signature:n,read:r}),o&&(i==="core-array"||i==="core-read")&&(t[Number(n)]={type:Number(n),signature:o,array:i==="core-array",read:w[`core-read:${n}`]??r,length:i==="core-array"?r:null,create:w[`core-new:${n}`],set:w[`core-set:${n}`],entry:o.indexOf("e")})}if(!e)throw new Error("This runtime does not support Miricl images.");return{roots:e,types:t}}S(P,"coreLayout");function oe(w,{roots:t,types:e},s){const r=new Map;if(!s?.hasTables)return r;const i=new Set,n=[],o=[];function a(l){l===null||typeof l=="number"||i.has(l)||(i.add(l),n.push(l))}S(a,"enqueue"),t.read().forEach((l,g)=>{O(t.signature[g])&&a(l)});let d=0;function k(){for(;d<n.length;){const l=n[d++],type=w["core-object-type"](l),g=e[type];if(!g)throw new Error("The image contains a thread or a host object that cannot be restored.");if(g.array){if(O(g.signature))for(let x=0;x<g.length(l);x++)a(g.read(l,x))}else{const x=g.read(l),A=type===w["core-hash-table-type"].value&&(x[0]&63)===29&&x[1]<0;A&&o.push({object:l,mode:-x[1],pairs:[...s.entries(l)],kept:new Set});for(let E=0;E<g.signature.length;E++)O(g.signature[E])&&!(A&&(E===5||E===6))&&a(x[E])}}}S(k,"trace"),k();let m;do{m=!1;for(const l of o)for(const g of l.pairs){if(l.kept.has(g))continue;const x=g[l.mode===1?0:1];x!==null&&typeof x!="number"&&!i.has(x)||(l.kept.add(g),a(g[0]),a(g[1]),m=!0)}k()}while(m);for(const l of o){let g=null;for(const[x,A]of l.kept)g=s.host.link(2,s.host.link(2,x,A),g);r.set(l.object,g)}return r}S(oe,"weakImageEntries");
//~ Roots and the restore scratch buffer use absolute even words for object IDs.
const maxCoreId = 0x7ffffffe;
//~ Ranked columns use 236 inline ranks and 16 tags for pages of 256 ranks.
const coreReferenceCacheSize = 252;
const coreInlineRanks = coreReferenceCacheSize - 16, coreRankLimit = 4096;

//~ Misra-Gries keeps a bounded set of frequent targets. Each full sweep
//~ cancels distinct occurrences, bounding total work by the column length.
function coreRankedTargets(targets) {
  const counts = new Map(), reader = new $(targets);
  while (reader.position < targets.length) {
    const id = reader.word(), count = counts.get(id);
    if (count !== undefined || counts.size < 4 * coreRankLimit)
      counts.set(id, (count ?? 0) + 1);
    else for (const [key, remaining] of counts) {
      if (remaining === 1) counts.delete(key);
      else counts.set(key, remaining - 1);
    }
  }
  const ranked = [...counts].filter(entry => entry[1] >= 3)
    .sort((a, b) => b[1] - a[1] || a[0] - b[0])
    .slice(0, coreRankLimit).map(entry => entry[0]);
  const ascending = (a, b) => a - b;
  return ranked.slice(0, coreInlineRanks).sort(ascending)
    .concat(ranked.slice(coreInlineRanks).sort(ascending));
}

function finishCoreReferences(column) {
  const targets = new $(column.targets.result()), tags = column.result();
  const ids = coreRankedTargets(targets.bytes), ranks = new Map();
  const delta = column.delta;
  delta.word(ids.length);
  for (let rank = 0; rank < ids.length; rank++) {
    const previous = rank && rank !== coreInlineRanks ? ids[rank - 1] : 0;
    delta.word(ids[rank] - previous);
    ranks.set(ids[rank], rank);
  }

  const side = ids.length ? new C() : null, misses = side ? new C() : delta;
  const recent = [];
  let previousMiss = 0;
  for (let index = 0; index < tags.length; index++) {
    if (tags[index] !== 3) continue;
    const id = targets.word(), rank = ranks.get(id);
    if (rank !== undefined) {
      if (rank < coreInlineRanks) tags[index] = 4 + rank;
      else {
        const offset = rank - coreInlineRanks;
        tags[index] = 4 + coreInlineRanks + (offset >>> 8);
        side.byte(offset & 255);
      }
      continue;
    }
    if (!side) {
      const slot = id % coreReferenceCacheSize;
      if (recent[slot] === id) {
        tags[index] = 4 + slot;
        continue;
      }
      recent[slot] = id;
    }
    misses.word(coreIdDelta(id, previousMiss));
    previousMiss = id;
  }
  if (side) {
    //~ Keep the delta column entirely varints for byte-position packing.
    delta.word(side.position);
    column.append(side.result());
    delta.append(misses.result());
  }
  column.targets = null;
}

function coreRankContains(ids, id, start, end) {
  while (start < end) {
    const mid = (start + end) >>> 1;
    if (ids[mid] === id) return true;
    if (ids[mid] < id) start = mid + 1;
    else end = mid;
  }
  return false;
}

//~ Give traversal columns one layout even when they use different predictors.
class RestoreColumn extends $ {
  trends; highLane; previousWord;
  immediate; delta; ranked; side; previousMiss; recent;
  planes; flags; patch; history; previousLength;
}

function readCoreRanks(column, delta, objectCount, streams) {
  const count = delta.word();
  if (count > coreRankLimit || count > objectCount || count > delta.bytes.length - delta.position)
    throw new Error('Invalid reference dictionary length in Miricl image.');
  const ids = column.ranked = new Uint32Array(count);
  let previous = 0;
  for (let rank = 0; rank < count; rank++) {
    if (rank === coreInlineRanks) previous = 0;
    const gap = delta.word(), id = previous + gap;
    if (!gap || id > objectCount || (rank >= coreInlineRanks && coreRankContains(ids, id, 0, coreInlineRanks)))
      throw new Error('Invalid reference dictionary entry in Miricl image.');
    ids[rank] = previous = id;
  }
  if (count) {
    const end = column.bytes.length - delta.word();
    if (end < column.position) throw new Error('Invalid reference rank payload length in Miricl image.');
    column.side = new $(column.bytes.subarray(end));
    column.bytes = column.bytes.subarray(0, end);
    streams.push(column.side);
  }
  column.delta = delta;
}

function coreIdDelta(id, previous) {
  let delta = id - previous;
  if (delta >= maxCoreId / 2) delta -= maxCoreId;
  if (delta < -maxCoreId / 2) delta += maxCoreId;
  return D(delta);
}

//~ Logical column ordinals follow graph traversal, independent of physical order.
function coreColumn(columns, slot, open) {
  return columns[slot] ??= open();
}

function corePackedDimension(value) {
  if (value < 0 || value > 536870910) throw new Error('Invalid packed vector dimension in Miricl image.');
  return value;
}

//~ A packed vector's only edge discovers its private blocks next. Four
//~ characters fill a v128, exposed as two i64 words. Other kinds keep
//~ an explicit length (-1). No expected child is represented by undefined.
function coreBlockWords(dimension, kind) {
  if (kind < 1 || kind > 38 || (kind === 3 && dimension))
    throw new Error('Invalid packed vector layout in Miricl image.');
  return kind === 1 ? 2 * Math.ceil(dimension / 4) : -1;
}

function invalidPackedStorage(index) {
  throw new Error(`Invalid packed vector storage ownership at object ${index} in Miricl image.`);
}

//~ Descriptors differing only in which fields discover new objects
//~ share every field column and its predictor in traversal order.
function coreFieldColumns(types) {
  const dictionaries = types.map(() => new Map());
  return ({type}, mask = 0, prefix = 0) => {
    const key = mask * 128 + prefix, entries = dictionaries[type];
    let columns = entries.get(key);
    if (!columns) entries.set(key, columns = []);
    return columns;
  };
}

//~ Each split scalar uses the previous high word in graph traversal order.
//~ The field column retains small changes, grouped by the preceding column.
function coreHighWords() {
  let previous = 0, previousLane = 0, nextLane = 0;
  return (column, high) => {
    if (!column.trends) {
      column.trends = new Int16Array(16);
      column.highLane = nextLane++ & 15;
    }
    const lane = previousLane;
    const prediction = previous + column.trends[lane];
    if (high === undefined) {
      high = prediction + R(column.word());
      if (high < 0 || high > 33554431) throw new Error("Invalid scalar field in Miricl image.");
    } else column.word(D(high - prediction));
    const delta = high - previous;
    if (Math.abs(delta) < 256) column.trends[lane] = delta;
    previous = high;
    previousLane = column.highLane;
    return high;
  };
}

//~ Only reference-array payloads use the first discovering struct field as a
//~ predictor. Roots and array elements use the shared group zero.
const coreOriginCount = 16;
function coreFieldOrigin(type, slot) {
  return (type * 13 + slot + 1) % coreOriginCount;
}

function coreArrayColumns(columns, origin, signature, length) {
  if (!origin || !length || !O(signature)) return columns;
  return (columns.origins ??= [])[origin] ??= [];
}

const coreShortReferenceLength = 7, coreLongNarrowLength = 24;
const coreMatchLimit = 4096, coreOperandLanes = 9;
function coreMatchMinimum(filtered) { return filtered ? 12 : 16; }

//~ Each collision replaces the predictor. Only the same payload column and
//~ exact length can reuse an earlier row's already discovered references.
const coreRowLimit = 512;
function coreReferenceRow(rows, column, kind, length, origin) {
  if (!O(kind) || length <= coreShortReferenceLength || length > coreRowLimit) return;
  const slot = (length + origin * 13) % 32;
  const row = rows[slot] ??= {values: []};
  row.aligned = row.column === column && row.values.length === length;
  row.column = column;
  row.values.length = length;
  return row;
}

function writeCoreFrame(output, bytes) {
  output.word(bytes.length);
  output.append(bytes);
}

//~ Byte frame lengths are minimal. The embedded Wasm retains its own LEBs.
function coreFrameWord(reader) {
  return coreImageWord(reader, 'byte frame');
}

function readCoreFrame(reader) {
  return reader.take(coreFrameWord(reader));
}

const coreColumnGroup = 1024;

function coreColumnBytes(stream) {
  const bytes = stream.result();
  if (!stream.opaqueBytes) return bytes;
  if (useCoreOperandLanes(bytes)) {
    const native = stream.modules && splitCoreModules(bytes, stream.modules);
    const filtered = packCoreBytes(native || splitCoreOperands(bytes), native ? 2 : 1);
    if (filtered && filtered.length < bytes.length) return filtered;
  }
  const coded = packCoreBytes(bytes);
  if (coded) return coded;
  const raw = new Uint8Array(1 + bytes.length);
  raw.set(bytes, 1);
  return raw;
}

//~ Only native storage supplies module lengths. Group short wrappers by
//~ exact byte length and keep encounter order within each group. The
//~ original body sizes select the groups without a separate permutation.
const coreShortBodyLimit = 64;
const coreBodyGroup = size => Math.min(size - 1, coreShortBodyLimit);

function splitCoreModules(bytes, modules) {
  const gaps = new C(), metadata = new C();
  const groups = Array.from({length: coreShortBodyLimit + 1}, () => new C());
  let base = 0, start = 0;
  try {
    for (const length of modules) {
      for (const {kind, payload, end} of q(bytes.subarray(base, base + length))) {
        if (kind !== 10) continue;
        const offset = base + end - payload.length;
        const section = new $(payload);
        const count = section.word();
        if (!count) continue;
        gaps.word(offset - start);
        for (let i = 0; i < count; i++) {
          const size = section.word();
          if (!size) return;
          metadata.append(bytes.subarray(start, offset + section.position));
          groups[coreBodyGroup(size)].append(section.take(size));
          start = offset + section.position;
        }
        if (section.position !== payload.length) return;
      }
      base += length;
    }
  } catch {
    //~ Unsupported section framing can still use the ordinary byte filter.
    return;
  }
  if (base !== bytes.length || !gaps.position ||
      bytes.length + gaps.position + 5 * (2 + coreShortBodyLimit + coreOperandLanes) > 0xffffffff) return;
  metadata.append(bytes.subarray(start));
  const output = new C();
  writeCoreFrame(output, gaps.result());
  writeCoreFrame(output, metadata.result());
  const bodies = new C();
  bodies.reserve(bytes.length - metadata.position);
  for (const [i, group] of groups.entries()) {
    if (i < coreShortBodyLimit) output.word(group.position);
    bodies.append(group.result());
  }
  output.append(splitCoreOperands(bodies.result()));
  return output.result();
}

function joinCoreModules(frame, fail) {
  const gaps = new $(readCoreFrame(frame)), metadata = new $(readCoreFrame(frame));
  const extents = Array.from({length: coreShortBodyLimit}, () => coreImageWord(frame, 'native body extent'));
  const long = new $(joinCoreOperands(frame.bytes.subarray(frame.position)));
  const groups = extents.map(size => new $(long.take(size)));
  groups.push(long);
  const output = new Uint8Array(metadata.bytes.length + long.bytes.length);
  let at = 0;
  function copy(bytes) {
    output.set(bytes, at);
    at += bytes.length;
  }
  //~ Preserve the original count and length bytes, including padded LEBs.
  function copyWord() {
    const start = metadata.position, n = metadata.word();
    if (!n) fail();
    copy(metadata.bytes.subarray(start, metadata.position));
    return n;
  }
  do {
    copy(metadata.take(coreFrameWord(gaps)));
    for (let i = copyWord(); i; i--) {
      const length = copyWord();
      copy(groups[coreBodyGroup(length)].take(length));
    }
  } while (gaps.position < gaps.bytes.length);
  if (groups.some(group => group.position !== group.bytes.length)) fail();
  copy(metadata.bytes.subarray(metadata.position));
  return output;
}

//~ Wasm call and return_call, i32.const, local access and ref.func
//~ predict different following bytes. These contexts operate on arbitrary
//~ bytes, including incomplete operands and data outside instructions.
function coreOperandLane(byte) {
  if (byte === 0x10 || byte === 0x12) return 1;
  if (byte === 0x41) return 2;
  if (byte === 0xd2) return 4;
  return byte >= 0x20 && byte <= 0x22 ? 3 : 0;
}

function useCoreOperandLanes(bytes) {
  if (bytes.length < 262144 || bytes.length > 0xffffffff - 5 * coreOperandLanes) return false;
  const stride = Math.ceil(bytes.length / 4096);
  let hits = 0;
  for (let i = 0; i + 1 < bytes.length; i += stride) {
    if (coreOperandLane(bytes[i]) && bytes[i + 1] < 32) hits++;
  }
  return hits >= 128;
}

function splitCoreOperands(bytes) {
  const lanes = Array.from({length: coreOperandLanes}, () => new C());
  const previous = new Uint8Array(4 * 256);
  for (let index = 0; index < bytes.length;) {
    const byte = bytes[index++];
    lanes[0].byte(byte);
    const lane = coreOperandLane(byte);
    if (!lane) continue;
    for (let digit = 0; digit < 3 && index < bytes.length; digit++) {
      let next = bytes[index++];
      //~ Nearby indices often share a second byte. Keep the continuation
      //~ bit so the reader can identify deltas before peeking at that byte.
      if (!digit && next >= 128 && index < bytes.length) {
        const key = (lane - 1) * 256 + bytes[index];
        const first = next;
        next = 128 | ((first - previous[key]) & 127);
        previous[key] = first;
      }
      lanes[digit ? lane + 4 : lane].byte(next);
      if (next < 128) break;
    }
  }
  const output = new C();
  for (const lane of lanes) writeCoreFrame(output, lane.result());
  return output.result();
}

function joinCoreOperands(bytes) {
  const frame = new $(bytes);
  const lanes = Array.from({length: coreOperandLanes}, () => readCoreFrame(frame));
  if (frame.position !== bytes.length) throw new Error('Invalid byte filter extent in Miricl image.');
  const size = lanes.reduce((total, lane) => total + lane.length, 0);
  const main = lanes[0], positions = new Uint32Array(coreOperandLanes);
  const previous = new Uint8Array(4 * 256);
  const output = new Uint8Array(size);
  //~ Every output byte consumes one bounded lane byte. Filling the output
  //~ therefore exhausts all lanes, including a partial operand at EOF.
  for (let index = 0, cursor = 0; index < size;) {
    if (cursor === main.length) throw new Error('Truncated Miricl image.');
    const byte = output[index++] = main[cursor++];
    const lane = coreOperandLane(byte);
    if (!lane) continue;
    for (let digit = 0; digit < 3 && index < size; digit++) {
      const source = digit ? lane + 4 : lane;
      let next = lanes[source][positions[source]++];
      if (next === undefined) throw new Error('Truncated Miricl image.');
      if (!digit && next >= 128 && index + 1 < size) {
        const second = lanes[lane + 4][positions[lane + 4]];
        if (second === undefined) throw new Error('Truncated Miricl image.');
        const key = (lane - 1) * 256 + second;
        next = previous[key] = 128 | ((next + previous[key]) & 127);
      }
      output[index++] = next;
      if (next < 128) break;
    }
  }
  return output;
}

//~ Keep similar byte distributions near each other in the outer compressor's
//~ window. Bound both the histogram sample and the nearest-neighbor search.
function orderCoreColumns(rows) {
  if (rows.reduce((total, row) => total + row.bytes.length, 0) < rows.length * 16) return;
  const extent = 8192;
  function histogram(row, start) {
    const bytes = row.bytes, bins = new Float64Array(14);
    const end = Math.min(start + extent, bytes.length);
    const step = Math.max(1, Math.ceil((end - start) / 4096));
    for (let k = start; k < end; k += step) {
      const byte = bytes[k];
      bins[byte < 8 ? byte : 36 - Math.clz32(byte)]++;
    }
    const samples = Math.ceil((end - start) / step) || 1;
    for (let k = 0; k < 13; k++) bins[k] /= samples;
    bins[13] = Math.min(15, Math.log2(bytes.length + 1)) * 0.1;
    return bins;
  }
  for (const row of rows) row.bins = histogram(row, 0);
  rows.sort((a, b) => b.bytes.length - a.bytes.length);
  for (let i = 1; i < rows.length; i++) {
    const prior = rows[i - 1], start = prior.bytes.length - extent;
    const previous = start > 0 ? histogram(prior, start) : prior.bins;
    let nearest = i, best = Infinity;
    for (let j = i; j < Math.min(rows.length, i + 256); j++) {
      let distance = 0;
      for (let k = 0; k < previous.length; k++) distance += Math.abs(previous[k] - rows[j].bins[k]);
      if (distance < best) {
        nearest = j;
        best = distance;
      }
    }
    [rows[i], rows[nearest]] = [rows[nearest], rows[i]];
  }
}

function packCoreColumn(bytes) {
  const size = bytes.length;
  if (size < 32) return null;
  const limit = Math.floor(size / 16);
  //~ An eligible default is a strict majority of the first 2*limit+1 bytes.
  let candidate, votes = 0;
  for (let i = 0; i <= 2 * limit; i++) {
    if (!votes) candidate = bytes[i];
    votes += bytes[i] === candidate ? 1 : -1;
  }
  const frame = new C();
  frame.word(size);
  frame.byte(candidate);
  let previous = -1, exceptions = 0;
  for (let i = 0; i < size; i++) {
    if (bytes[i] === candidate) continue;
    if (++exceptions > limit) return null;
    frame.word(i - previous);
    frame.byte(bytes[i]);
    previous = i;
  }
  return frame.result();
}

//~ Split canonical unsigned LEB32 words by digit position. The last lane
//~ holds both fourth and fifth digits, in their original order.
function validCoreDigit(depth, byte) {
  return (depth !== 4 || byte <= 15) && (depth === 0 || byte !== 0);
}

function packCoreDigits(bytes) {
  const size = bytes.length;
  if (size < 1024 || size > 0xffffffff - 12) return null;
  const counts = [0, 0, 0, 0];
  let depth = 0;
  for (let i = 0; i < size; i++) {
    const byte = bytes[i];
    if (!validCoreDigit(depth, byte)) return null;
    counts[Math.min(depth, 3)]++;
    depth = byte < 128 ? 0 : depth + 1;
    if (i === 1023 && (counts[1] < 40 || counts[3] > 160)) return null;
  }
  if (depth || counts[1] < size / 8 || counts[3] > size / 6) return null;
  const output = new Uint8Array(12 + size), header = new DataView(output.buffer);
  const positions = [12];
  for (let i = 0; i < 3; i++) {
    header.setUint32(4 * i, counts[i], true);
    positions.push(positions[i] + counts[i]);
  }
  for (const byte of bytes) {
    output[positions[Math.min(depth, 3)]++] = byte;
    depth = byte < 128 ? 0 : depth + 1;
  }
  return output;
}

function unpackCoreDigits(bytes) {
  const invalid = () => { throw new Error('Invalid digit lanes in Miricl image.'); };
  if (bytes.length < 12) invalid();
  const header = new DataView(bytes.buffer, bytes.byteOffset, 12), positions = [12];
  for (let i = 0; i < 3; i++) positions.push(positions[i] + header.getUint32(4 * i, true));
  if (positions[3] > bytes.length) invalid();
  const ends = [...positions.slice(1), bytes.length];
  const output = new Uint8Array(bytes.length - 12);
  let depth = 0;
  for (let i = 0; i < output.length; i++) {
    const lane = Math.min(depth, 3);
    if (positions[lane] === ends[lane]) invalid();
    const byte = bytes[positions[lane]++];
    if (!validCoreDigit(depth, byte)) invalid();
    output[i] = byte;
    depth = byte < 128 ? 0 : depth + 1;
  }
  if (depth) invalid();
  return output;
}

function packCoreBitmap(bytes, budget) {
  const size = bytes.length;
  if (size < 256) return null;
  let fill, votes = 0;
  for (let i = 0; i < 256; i++) {
    if (!votes) fill = bytes[i];
    votes += bytes[i] === fill ? 1 : -1;
  }
  if (votes < 32) return null;
  let exceptions = 0;
  for (const byte of bytes) if (byte !== fill) exceptions++;
  const start = 5 + Math.ceil(size / 8), length = start + exceptions;
  if (exceptions > size / 2 || size - length > budget) return null;
  const output = new Uint8Array(length);
  new DataView(output.buffer).setUint32(0, size, true);
  output[4] = fill;
  let next = start;
  for (let i = 0; i < size; i++) {
    if (bytes[i] === fill) continue;
    output[5 + (i >>> 3)] |= 1 << (i & 7);
    output[next++] = bytes[i];
  }
  return output;
}

function unpackCoreBitmap(group, bytes) {
  const invalid = () => { throw new Error('Invalid column bitmap in Miricl image.'); };
  if (bytes.length < 5) invalid();
  const size = new DataView(bytes.buffer, bytes.byteOffset, 4).getUint32(0, true);
  //~ An empty bitmap cannot save space. Zero introduces a long-match frame.
  if (!size) return unpackCoreBytes(new $(bytes.subarray(4)), group);
  const start = 5 + Math.ceil(size / 8), expansion = size - bytes.length;
  if (expansion <= 0 || expansion > group.budget || start > bytes.length) invalid();
  if ((size & 7) && (bytes[start - 1] >>> (size & 7))) invalid();
  const fill = bytes[4];
  function walk(output) {
    let next = start;
    for (let i = 0; i < size; i++) {
      if (!(bytes[5 + (i >>> 3)] & (1 << (i & 7)))) continue;
      if (next === bytes.length || bytes[next] === fill) invalid();
      if (output) output[i] = bytes[next];
      next++;
    }
    if (next !== bytes.length) invalid();
  }
  walk();
  group.budget -= expansion;
  const output = new Uint8Array(size).fill(fill);
  walk(output);
  return output;
}

function writeCoreColumns(output, streams) {
  for (let start = 0; start < streams.length; start += coreColumnGroup) {
    const rows = streams.slice(start, start + coreColumnGroup).map((stream, index) =>
      ({bytes: coreColumnBytes(stream), index, encoding: 0, opaque: stream.opaqueBytes}));
    orderCoreColumns(rows);
    output.word(rows.length);
    //~ The total unencoded size must fit twice the group's physical payload.
    let budget = rows.reduce((sum, row) => sum + row.bytes.length, 0) / 2;
    for (const row of rows) {
      const packed = packCoreColumn(row.bytes);
      const saving = packed ? row.bytes.length - packed.length : 0;
      if (saving > 0 && saving <= budget) {
        row.bytes = packed;
        row.encoding = 1;
        budget -= saving;
      }
    }
    //~ Reserve the existing sparse columns' expansion credit before bitmaps.
    for (const row of rows) {
      if (!row.encoding) {
        if (!row.opaque && row.bytes.length >= 16384) row.source = row.bytes;
        const digits = packCoreDigits(row.bytes);
        if (digits) {
          row.bytes = digits;
          row.encoding = 2;
        } else {
          const bitmap = packCoreBitmap(row.bytes, budget);
          if (bitmap) {
            budget -= row.bytes.length - bitmap.length;
            row.bytes = bitmap;
            row.encoding = 3;
          }
        }
      }
    }
    //~ Reserve all bitmap savings first. Charge only the additional saving
    //~ when a long-match frame (including its marker) beats a bitmap.
    for (const row of rows) {
      if (row.source && budget) {
        const size = row.source.length;
        const credit = row.encoding === 3 ? size - row.bytes.length : 0;
        const packed = packCoreBytes(row.source, false, budget + credit);
        if (packed && size - packed.length - 4 >= size / 4) {
          const saving = size - packed.length - 4 - credit;
          if (saving > 0 && saving <= budget) {
            budget -= saving;
            row.bytes = new Uint8Array(4 + packed.length);
            row.bytes.set(packed, 4);
            row.encoding = 3;
          }
        }
      }
      output.word(4 * row.index + row.encoding);
      output.word(row.bytes.length);
    }
    for (const {bytes} of rows) output.append(bytes);
  }
}

function readCoreColumnGroup(wire) {
  const count = wire.word();
  if (!count || count > coreColumnGroup || 2 * count > wire.bytes.length - wire.position)
    throw new Error('Invalid column count in Miricl image.');
  const bounds = new Uint32Array(2 * count), encodings = new Uint8Array(count);
  let end = 0;
  for (let i = 0; i < count; i++) {
    const tag = wire.word(), index = tag >>> 2;
    if (index >= count || bounds[2 * index]) throw new Error('Invalid column index in Miricl image.');
    encodings[index] = tag & 3;
    //~ Offsets are relative to the group's payload. One-based starts
    //~ distinguish empty columns from missing directory entries.
    bounds[2 * index] = end + 1;
    end += wire.word();
    if (end > wire.bytes.length - wire.position) throw new Error('Truncated Miricl image columns.');
    bounds[2 * index + 1] = end;
  }
  return {bounds, encodings, bytes: wire.take(end), budget: end, next: 0};
}

function unpackCoreColumn(group, bytes) {
  const frame = new $(bytes);
  const size = coreImageWord(frame, 'column'), fill = frame.byte(), start = frame.position;
  const expansion = size - bytes.length;
  if (expansion <= 0 || expansion > group.budget)
    throw new Error('Invalid sparse column size in Miricl image.');
  group.budget -= expansion;
  function walk(output) {
    frame.position = start;
    let index = -1;
    while (frame.position < bytes.length) {
      const gap = coreImageWord(frame, 'column'), value = frame.byte();
      index += gap;
      if (!gap || index >= size || value === fill)
        throw new Error('Invalid sparse column exception in Miricl image.');
      if (output) output[index] = value;
    }
  }
  walk();
  const output = new Uint8Array(size).fill(fill);
  walk(output);
  return output;
}

//~ Separate literals, length tokens, overflow values and backward distances
//~ for the outer image compressor. Hashes only select candidates for comparison.
function packCoreBytes(bytes, filtered = false, columnBudget = 0) {
  const size = bytes.length;
  if (size < 4096) return null;
  const bits = Math.ceil(Math.log2(size));
  const cap = filtered ? 20 : 18, probes = filtered ? 128 : 16;
  const minimum = coreMatchMinimum(filtered);
  //~ On large columns, reserve the expansion budget for longer copies.
  const threshold = columnBudget && size > 1048576 ? 48 : minimum;
  const heads = new Uint32Array(2 ** Math.min(bits, cap));
  const windowSize = 2 ** Math.min(bits - 1, cap);
  const links = new Uint32Array(windowSize);
  const literals = new C(), tokens = new C(), extras = new C();
  const distances = Array.from({length: 5}, () => new C());
  const view = new DataView(bytes.buffer, bytes.byteOffset, size);
  const shift = 32 - Math.min(bits, cap);
  function hash(index) {
    const key = view.getInt32(index, true) ^ Math.imul(view.getInt32(index + minimum - 4, true), 0x9e3779b1);
    return Math.imul(key, 0x85ebca77) >>> shift;
  }
  function insert(index) {
    if (index + minimum > size) return;
    const bucket = hash(index);
    links[index & (links.length - 1)] = heads[bucket];
    heads[bucket] = index + 1;
  }
  let best, distance;
  function find(index) {
    best = 0;
    const limit = Math.min(coreMatchLimit, size - index);
    let candidate = heads[hash(index)] - 1;
    for (let probe = 0; probe < probes && candidate >= 0; probe++) {
      if (bytes[candidate + best] === bytes[index + best]) {
        let count = 0;
        while (count < limit && bytes[candidate + count] === bytes[index + count]) count++;
        if (count > best && index - candidate <= 0xffffffdf) {
          best = count;
          distance = index - candidate;
          if (best === limit) break;
        }
      }
      //~ The bucket still identifies these bytes beyond the ring, but its
      //~ predecessor slot can already have been reused.
      if (index - candidate >= windowSize) break;
      candidate = links[candidate & (links.length - 1)] - 1;
    }
  }
  let index = 0, start = 0, distanceBytes = 0, previous = 0, pending = false;
  while (index + minimum <= size) {
    if (!pending) find(index);
    pending = false;
    if (best < threshold) {
      insert(index++);
      continue;
    }
    //~ Keep a longer one-byte lookahead match for the next iteration.
    const count = best, back = distance;
    if (index + count < size && count < coreMatchLimit) {
      find(index + 1);
      if (best > count) {
        insert(index++);
        pending = true;
        continue;
      }
    }
    const end = index + count;
    let left = index;
    while (left > start && left > back && end - left < coreMatchLimit &&
           bytes[left - 1] === bytes[left - back - 1]) left--;
    //~ Leave a literal suffix if the next copy could exceed the expansion
    //~ budget. Ignore the next token and frame overhead for an upper bound.
    const run = left - start, length = end - left - minimum;
    const saving = end - run - literals.position - tokens.position - extras.position - distanceBytes;
    if (columnBudget ? saving > columnBudget : filtered && saving > 3 * size / 4) break;
    literals.append(bytes.subarray(start, left));
    tokens.byte(Math.min(run, 7) | Math.min(length, 31) << 3);
    if (run >= 7) extras.word(run - 7);
    if (length >= 31) extras.word(length - 31);
    //~ Codes 0..32 encode signed changes of up to 16. Larger changes
    //~ carry the absolute distance above that range.
    const delta = back - previous;
    let code = Math.abs(delta) <= 16 ? D(delta) : back + 32;
    previous = back;
    let plane = 0;
    while (code >= 128) {
      distances[plane++].byte(128 | (code & 127));
      code >>>= 7;
    }
    distances[plane].byte(code);
    distanceBytes += plane + 1;
    while (index < end) insert(index++);
    start = index;
  }
  literals.append(bytes.subarray(start));
  extras.word(size - start);
  const columns = [literals, tokens, extras, ...distances];
  const coded = columns.reduce((total, column) => total + column.position, 0);
  if ((!columnBudget && size > 4 * coded) || coded + 5 * (1 + columns.length) >= size) return null;
  const frame = new C();
  if (filtered) frame.word(filtered);
  frame.word(size);
  for (const column of columns) writeCoreFrame(frame, column.result());
  return frame.result();
}

function unpackCoreBytes(frame, group) {
  let size = coreFrameWord(frame);
  const fail = () => { throw new Error('Invalid byte array compression in Miricl image.'); };
  if (group) {
    const expansion = size - frame.bytes.length - 4;
    if (expansion <= 0 || expansion > group.budget) fail();
    group.budget -= expansion;
  }
  if (!size) return frame.take(frame.bytes.length - frame.position);
  const filtered = size <= 2 ? size : 0;
  if (filtered) {
    size = coreFrameWord(frame);
    if (size < coreOperandLanes) fail();
  }
  const columns = Array.from({length: 8}, () => readCoreFrame(frame));
  if (frame.position !== frame.bytes.length || (!group && size > 4 * columns.reduce((n, c) => n + c.length, 0))) fail();
  //~ Validate exact coverage and each backward reference before allocating the output.
  const minimum = coreMatchMinimum(filtered);
  const [literals, tokens, extraData, ...distances] = columns;
  function walk(bytes) {
    const extras = new $(extraData);
    const positions = [0, 0, 0, 0, 0];
    let out = 0, pos = 0, previous = 0;
    for (let index = 0; ; index++) {
      const last = index === tokens.length;
      const token = last ? 0 : tokens[index];
      let run = token & 7;
      if (last || run === 7) run += coreFrameWord(extras);
      if (run > size - out || run > literals.length - pos) fail();
      if (bytes) {
        if (run >= 64) bytes.set(literals.subarray(pos, pos + run), out);
        else for (let j = 0; j < run; j++) bytes[out + j] = literals[pos + j];
      }
      pos += run;
      out += run;
      if (last) break;
      const length = token >> 3;
      const count = minimum + length + (length === 31 ? coreFrameWord(extras) : 0);
      let code = 0;
      for (let i = 0; ; i++) {
        const b = distances[i][positions[i]++];
        if (b === undefined || (i === 4 && b > 15) || (i && !b)) fail();
        code |= (b & 127) << (7 * i);
        if (b < 128) break;
      }
      code >>>= 0;
      const distance = code <= 32 ? previous + R(code) : code - 32;
      if (distance <= 0 || distance > out || count > coreMatchLimit || count > size - out) fail();
      previous = distance;
      if (bytes) {
        if (count >= 32 && count <= distance) bytes.copyWithin(out, out - distance, out - distance + count);
        else for (let j = 0; j < count; j++) bytes[out + j] = bytes[out + j - distance];
      }
      out += count;
    }
    if (out !== size || pos !== literals.length || extras.position !== extraData.length ||
        distances.some((d, i) => positions[i] !== d.length)) fail();
  }
  walk();
  const bytes = new Uint8Array(size);
  walk(bytes);
  if (filtered === 2) return joinCoreModules(new $(bytes), fail);
  return filtered ? joinCoreOperands(bytes) : bytes;
}

function writeCoreIntegerArray(layout, object, length, columns, open, native) {
  const flags = coreColumn(columns, 2, open), data = coreColumn(columns, 3, open);
  data.opaqueBytes = true;
  const start = data.position;
  data.reserve(length);
  let j = 0;
  for (; j < length; j++) {
    const value = layout.read(object, j);
    if (value >>> 8) break;
    data.bytes[data.position++] = value;
  }
  if (j === length) {
    if (native) (data.modules ??= []).push(length);
    flags.byte(1);
    return true;
  }
  data.position = start;
  //~ Compare exact delta-stream ULEB bytes against four little-endian bytes per word.
  let size = 0, previous = columns[4]?.previousWord ?? 0;
  for (let index = 0; index < length; index++) {
    const value = D(layout.read(object, index));
    const delta = D(value - previous);
    size += 1 + Math.floor((31 - Math.clz32(delta | 1)) / 7);
    previous = value;
  }
  if (size >= 4 * length) {
    flags.byte(2);
    data.reserve(4 * length);
    const view = new DataView(data.bytes.buffer);
    for (let j = 0; j < length; j++) view.setInt32(start + j * 4, layout.read(object, j), true);
    data.position += 4 * length;
    return true;
  }
  flags.byte(0);
  return false;
}

//~ Bootstrap initialization consumes and drops the original passive segments.
//~ Only snapshot-capable instances need an owned copy of their name records.
function collectCoreNameRecords(vm) {
  const sources = [];
  let extent = 0;
  for (let slot = 0; slot < 3; slot++) {
    const read = vm['core-preset:' + slot];
    if (read === undefined) continue;
    const length = read(0);
    if (!Number.isInteger(length) || length < 0 || length > vm.memory.buffer.byteLength)
      throw new Error('Invalid bootstrap name table extent.');
    if (length) sources.push({read, length});
    extent = Math.max(extent, length);
  }
  if (!extent) return;
  const saved = new Uint8Array(vm.memory.buffer, 0, extent).slice();
  try {
    return sources.map(({read, length}) => {
      if (read(1) !== length) throw new Error('Invalid bootstrap name table extent.');
      return new Uint8Array(vm.memory.buffer, 0, length).slice();
    });
  } finally {
    new Uint8Array(vm.memory.buffer, 0, extent).set(saved);
  }
}

//~ IDs follow first occurrence in base-table order. Keep the expanded names
//~ and their reverse index local to one capture or restore.
function coreNameLookup(tables) {
  if (!tables) return;
  let dictionary;
  return () => {
    if (dictionary) return dictionary;
    const names = [], indices = new Map(), markers = [];
    for (const table of tables) {
      let previous = '', slot = 0;
      for (let offset = 0; offset < table.length;) {
        const kind = table[offset], prefix = table[offset + 1], size = table[offset + 2];
        offset += 3;
        if (size === undefined || prefix > previous.length || prefix + size > 255 ||
            offset + size > table.length) throw new Error('Invalid bootstrap name record.');
        const suffix = table.subarray(offset, offset + size);
        if (suffix.some(byte => byte >= 128)) throw new Error('Invalid bootstrap name character.');
        previous = previous.slice(0, prefix) + String.fromCharCode(...suffix);
        //~ Keep bank positions, since unrelated symbols can share these names.
        if (table === tables[0] && !(kind & 3) && previous.startsWith('&')) markers.push([0, slot, previous]);
        if (table === tables[2] && kind === 1 && previous === 'UNKNOWN') markers.push([1, slot, previous]);
        slot++;
        if (!indices.has(previous)) {
          indices.set(previous, names.length);
          names.push(previous);
        }
        offset += size;
      }
    }
    return dictionary = {names, indices, markers};
  };
}

function coreImageWord(reader, field) {
  const start = reader.position, value = reader.word();
  if (reader.position > start + 1 && reader.bytes[reader.position - 1] === 0)
    throw new Error('Noncanonical ' + field + ' word.');
  return value;
}

function shortNarrowHistory(column) {
  return column.history ??= new Uint8Array(2 * (coreLongNarrowLength - 1));
}

function writeNarrowCoreArray(layout, object, length, columns, open, preset) {
  const flags = coreColumn(columns, 5, open);
  let occupied = 0;
  for (let index = 0; index < length; index++) {
    const value = layout.read(object, index);
    if (value & ~0xff000000ffn) {
      flags.byte(0);
      return false;
    }
    if (value) occupied = 2 * index + (value > 255n ? 2 : 1);
  }
  const padding = Math.min(3, 2 * length - occupied);
  //~ Short suffixes and long literals share a byte column. Only short
  //~ arrays update the prefix history or use the separate name ID column.
  const data = coreColumn(columns, 6, open), count = 2 * length - padding;
  data.opaqueBytes = true;
  data.reserve(count);
  const start = data.position;
  for (let j = 0; j < count; j += 2) {
    const value = Number(layout.read(object, j / 2));
    data.bytes[data.position++] = value;
    if (j + 1 < count) data.bytes[data.position++] = value / 0x100000000;
  }
  let prefix = 0;
  if (length < coreLongNarrowLength) {
    const previous = shortNarrowHistory(data), limit = Math.min(count, data.previousLength ?? 0);
    while (prefix < limit && previous[prefix] === data.bytes[start + prefix]) prefix++;
    previous.set(data.bytes.subarray(start, data.position));
    data.previousLength = count;
    if (count - prefix >= 3 && preset) {
      const id = preset().indices.get(String.fromCharCode(...previous.subarray(0, count)));
      if (id !== undefined) {
        data.position = start;
        coreColumn(columns, 7, open).word(id);
        flags.byte(245 + padding);
        return true;
      }
    }
    if (prefix) {
      data.bytes.copyWithin(start, start + prefix, data.position);
      data.position -= prefix;
    }
  }
  flags.byte(1 + padding + 4 * prefix);
  return true;
}

function readNarrowCoreArray(mode, columns, length, open, openBytes, preset) {
  const named = mode >= 245 && mode <= 248;
  const prefix = named ? 0 : (mode - 1) >>> 2, count = 2 * length - ((mode - 1) & 3);
  const short = length < coreLongNarrowLength;
  if ((named && !short) || prefix > count || prefix > (short ? columns[6]?.previousLength ?? 0 : 0))
    throw new Error('Invalid wide array encoding in Miricl image.');
  const data = coreColumn(columns, 6, openBytes);
  if (!short) return data.take(count);
  const previous = shortNarrowHistory(data);
  if (named) {
    const id = coreImageWord(coreColumn(columns, 7, open), 'bootstrap name'), name = preset?.().names[id];
    if (name === undefined || name.length !== count) throw new Error('Invalid bootstrap name reference.');
    for (let j = 0; j < count; j++) previous[j] = name.charCodeAt(j);
  } else previous.set(data.take(count - prefix), prefix);
  data.previousLength = count;
  return previous.subarray(0, count);
}

//~ Visit fresh children in element order. Queue long arrays' children
//~ behind earlier batches and keep short arrays on the depth-first stack.
function scheduleCoreChildren(pending, start, deferred) {
  if (deferred) {
    for (let j = start; j < pending.length; j++) deferred.push(pending[j]);
    pending.length = start;
    return;
  }
  for (let left = start, right = pending.length - 1; left < right; left++, right--) {
    const child = pending[left];
    pending[left] = pending[right];
    pending[right] = child;
  }
}

function writeCoreWide(column, value, open) {
  if (!value) {
    column.byte(0);
    return;
  }
  const bytes = column.wideBytes ??= new DataView(new ArrayBuffer(8));
  bytes.setBigInt64(0, value, true);
  const planes = column.planes ??= [];
  let mask = 0;
  for (let j = 0; j < 8; j++) {
    const byte = bytes.getUint8(j);
    if (byte) {
      mask |= 1 << j;
      coreColumn(planes, j, open).byte(byte);
    }
  }
  column.byte(mask);
}

function savedCoreBase(base, coldSize) {
  if (!(coldSize > 0)) return base;
  const record = new C();
  record.word(1); // Passive data segment
  record.word(coldSize);
  for (const {kind, start, end, payload} of q(base)) {
    if (kind !== 11) continue;
    //~ The emitter places the cold segment last. Its extent comes from the
    //~ live VM, and all earlier data records and unrelated sections stay opaque.
    const prefix = payload.length - record.position - coldSize;
    if (prefix < 1 || !record.result().every((byte, i) => payload[prefix + i] === byte) ||
        payload[prefix + record.position] !== 1) break;
    const header = new C();
    header.byte(11);
    header.word(prefix + 3);
    const length = start + header.position + prefix + 3;
    const slim = new Uint8Array(length + base.length - end);
    slim.set(base.subarray(0, start));
    slim.set(header.result(), start);
    slim.set(payload.subarray(0, prefix), start + header.position);
    slim.set([1, 1, 0], length - 3);
    slim.set(base.subarray(end), length);
    return slim;
  }
  throw new Error('Invalid cold library segment in Miricl image.');
}

function ae(vm, base, weakTables, tables, coldSize) {
  const preset = coreNameLookup(tables);
  const layouts = P(vm), weak = oe(vm, layouts, weakTables);
  const packedType = vm['core-packed-type'].value, blocksType = vm['core-blocks-type'].value;
  const roots = new C(), headers = new C(), streams = [headers], pending = [], deferred = [], ids = new Map();
  const columns = coreFieldColumns(layouts.types);
  const rows = [], changed = new Uint8Array(coreRowLimit / 8);
  const highWord = coreHighWords();
  let descriptors = 0;
  function open() {
    const column = new C();
    streams.push(column);
    return column;
  }
  function writeReference(column, value, layout, slot) {
    if (value === null) return column.byte(0);
    if (typeof value === 'number') {
      if (column === roots) return column.word(D(value) * 2 + 1);
      column.byte(2);
      return (column.immediate ??= open()).word(D(value));
    }
    let id = ids.get(value);
    if (id === undefined) {
      id = ids.size + 1;
      if (id > maxCoreId) throw new Error('Too many objects in Miricl image.');
      const origin = layout ? coreFieldOrigin(layout.type, slot) : 0;
      //~ The largest packed ID is below 2^35, exactly representable in JS.
      ids.set(value, id * coreOriginCount + origin);
      pending.push(value);
      if (layout) return true;
      if (column !== roots) return column.byte(1);
    } else id = Math.floor(id / coreOriginCount);
    if (column === roots) return column.word(2 * id);
    //~ Reserve the logical lane on first use, before ranks are known.
    if (!column.targets) {
      column.delta = open();
      column.targets = new C();
    }
    column.byte(3);
    column.targets.word(id);
  }
  function scalar(column, word) {
    column.word(D(word - (column.previousWord ?? 0)));
    column.previousWord = word;
  }
  function field(column, kind, value, layout, slot) {
    if (O(kind)) return writeReference(column, value, layout, slot);
    else if (kind.toLowerCase() === 'l') writeCoreWide(column, value, open);
    else if (slot === 1 && layout.type === packedType) column.word(corePackedDimension(value));
    else scalar(column, kind === 'e' ? F(value) : D(value));
  }
  function header(layout, cols, mask, fresh = 0, prefix) {
    const variants = cols.variants ??= new Map(), id = variants.get(fresh);
    if (id) return headers.word(id);
    variants.set(fresh, ++descriptors);
    headers.word(0);
    headers.word(layout.type);
    if (!layout.array) {
      headers.word(mask);
      headers.word(fresh);
      if (prefix !== undefined) headers.word(prefix);
    }
  }
  roots.word(coreImageVersion);
  layouts.roots.read().forEach((value, slot) => {
    const kind = layouts.roots.signature[slot];
    if (O(kind)) writeReference(roots, value);
    else if (kind.toLowerCase() === 'l') roots.wide(value);
    else roots.word(D(value));
  });
  let head = 0, blockWords;
  while (pending.length || head < deferred.length) {
    const object = pending.length ? pending.pop() : deferred[head++];
    const layout = layouts.types[vm['core-object-type'](object)];
    if (!layout) throw new Error('The image contains a thread or a host object that cannot be restored.');
    if (blockWords !== undefined && layout.type !== blocksType)
      invalidPackedStorage(Math.floor(ids.get(object) / coreOriginCount));
    const signature = layout.signature;
    if (layout.array) {
      const cols = columns(layout), length = layout.length(object);
      header(layout, cols);
      const lengths = coreColumn(cols, 0, open);
      if (blockWords >= 0) {
        if (length !== blockWords) invalidPackedStorage(Math.floor(ids.get(object) / coreOriginCount));
      } else lengths.word(length);
      blockWords = undefined;
      if (layout.type === vm['core-vector-type'].value)
        coreColumn(cols, 1, open).word(vm['core-vector-word'](object));
      if (signature === 'i' && writeCoreIntegerArray(layout, object, length, cols, open,
          layout.type === vm['core-native-bytes-type'].value)) continue;
      if (signature === 'l' && writeNarrowCoreArray(layout, object, length, cols, open, preset)) continue;
      const positional = O(signature) && length <= coreShortReferenceLength;
      const origin = ids.get(object) % coreOriginCount;
      const payload = coreArrayColumns(cols, origin, signature, length);
      const data = positional ? null : coreColumn(payload, 4, open);
      const row = coreReferenceRow(rows, data, signature, length, origin);
      let patch = false;
      if (row?.aligned) {
        const flags = data.flags ??= open(), size = Math.ceil(length / 8);
        changed.fill(0, 0, size);
        let differences = 0;
        for (let j = 0; j < length; j++) {
          const value = layout.read(object, j);
          if (value !== row.values[j]) {
            row.values[j] = value;
            changed[j >>> 3] |= 1 << (j & 7);
            differences++;
          }
        }
        patch = differences * 10 <= length;
        flags.byte(Number(patch));
        if (patch) flags.append(changed.subarray(0, size));
      }
      const start = pending.length;
      for (let j = 0; j < length; j++) {
        if (patch && !(changed[j >>> 3] & 1 << (j & 7))) continue;
        const value = row?.aligned ? row.values[j] : layout.read(object, j);
        if (row && !row.aligned) row.values[j] = value;
        const column = patch ? (data.patch ??= open()) : data ?? coreColumn(payload, 5 + j, open);
        field(column, signature, value);
      }
      scheduleCoreChildren(pending, start, positional ? null : deferred);
    } else {
      const values = layout.read(object);
      if (weak.has(object)) { values[5] = weak.get(object); values[6] = null; }
      let mask = 0;
      for (let slot = 0; slot < signature.length; slot++) {
        const value = values[slot], kind = signature[slot];
        if (O(kind) ? value !== null : kind === 'e' || (value !== 0 && value !== 0n))
          mask |= 1 << slot;
      }
      //~ Slot 31 sets the sign bit. The header needs an unsigned word.
      mask >>>= 0;
      const split = (mask & 1) && signature[0].toLowerCase() === 'i';
      const first = split ? D(values[0]) : 0, prefix = split ? first & 127 : undefined;
      const cols = columns(layout, mask, prefix);
      if (split) highWord(coreColumn(cols, 0, open), first >>> 7);
      //~ Record discovery as IDs are assigned. Two fields can name the
      //~ same new child, and only the first omits its reference tag.
      let fresh = 0;
      for (let slot = split ? 1 : 0; slot < signature.length; slot++) {
        if (!(mask & 1 << slot)) continue;
        const column = coreColumn(cols, slot, open);
        if (field(column, signature[slot], values[slot], layout, slot)) fresh |= 1 << slot;
      }
      header(layout, cols, mask, fresh >>> 0, prefix);
      if (layout.type === packedType && (fresh & 8)) blockWords = coreBlockWords(values[1], values[2]);
    }
  }
  for (const column of streams) if (column.targets) finishCoreReferences(column);
  roots.word(ids.size);
  writeCoreColumns(roots, streams);
  const framing = new C();
  framing.word(0);
  if (roots.position > 0xffffffff - 1 - N.length) throw new Error('Miricl image section exceeds the 32-bit size limit.');
  framing.word(1 + N.length + roots.position);
  framing.word(N.length);
  framing.append(N);
  base = savedCoreBase(base, coldSize);
  const image = new Uint8Array(base.length + framing.position + roots.position);
  image.set(base);
  image.set(framing.result(), base.length);
  image.set(roots.result(), base.length + framing.position);
  return image;
}
S(ae,"captureCore");
function compactNativeEntries(module, bytes, imports, exports) {
  const sections = WebAssembly.Module.customSections(module, 'miricl.entries');
  const fail = reason => { throw new Error(`Invalid native entry metadata: ${reason}.`); };
  const exported = exports.some(entry => entry.name === 'entries' && entry.kind === 'table');
  if (!sections.length) {
    if (exported) fail('missing section for entries table');
    for (const {kind} of q(bytes)) if (kind === 8) fail('start function is not permitted');
    return null;
  }
  if (sections.length !== 1) fail('duplicate section');
  const reader = new $(new Uint8Array(sections[0]));
  function word() {
    const start = reader.position, value = reader.word();
    if (reader.position > start + 1 && reader.bytes[reader.position - 1] === 0) fail('noncanonical integer');
    return value;
  }
  if (word() !== 2) fail('unsupported version');
  const count = word(), mode = reader.byte();
  if (!count || count > bytes.length) fail('entry count exceeds module bounds');
  if (mode > 1) fail('unknown descriptor mode');
  const descriptors = mode ? Array.from({length: count}, word) : new Uint8Array(count);
  if (reader.position !== reader.bytes.length) fail('descriptor extent');
  let size = count;
  for (const descriptor of descriptors) {
    const width = descriptor & 31, usage = descriptor >>> 5;
    if (!width) {
      if (usage) fail('usage without direct entry');
      continue;
    }
    if (width > 17) fail('direct arity exceeds sixteen arguments');
    if (usage && usage - 1 >= 2 ** (width - 1)) fail('argument usage exceeds arity');
    size++;
  }
  if (size > bytes.length) fail('table size exceeds module bounds');
  let table = false;
  for (const {kind, payload} of q(bytes)) {
    if (kind === 8) fail('start function is not permitted');
    if (kind !== 4) continue;
    if (table) fail('duplicate table section');
    const section = new $(payload);
    if (section.word() !== 1 || section.byte() !== 112 || section.word() !== 1 ||
        section.word() !== size || section.word() !== size || section.position !== payload.length)
      fail('expected one fixed funcref table matching the entries');
    table = true;
  }
  if (!table || imports.some(entry => entry.kind === 'table')) fail('entry table must be defined by the module');
  if (!exported) fail('missing entries table export');
  return {count, size, descriptors};
}

//~ Check executable sites once per module, even when the image contains
//~ only a factory. A private worker can hold every site of its otherwise
//~ empty packet. Equal packets can have different attached workers.
function nativeLocationBounds(module, bytes) {
  const imports = WebAssembly.Module.imports(module), exports = WebAssembly.Module.exports(module);
  if (!exports.length) throw new Error('A native module has no export section with entries.');
  const names = imports.filter(row => row.kind === 'function').map(row => row.module === 'm' && row.name);
  const compact = compactNativeEntries(module, bytes, imports, exports);
  const first = names.length, named = new Map(), children = [], roots = [], sites = [], boxed = new Map();
  const fail = () => { throw new Error('Invalid native source instruction or owner.'); };
  const closures = names.includes('debug-close');
  let table;
  function scan(reader, index) {
    //~ The Wasm engine has already validated types, stacks and instruction
    //~ encodings. Consume immediates of the emitter's subset only. A byte
    //~ inside a constant, branch table or SIMD shuffle is never an opcode.
    for (let groups = reader.word(); groups--; ) {
      reader.word();
      if ([99,100].includes(reader.byte())) reader.word();
    }
    const refs = [];
    let max = 0, prefix = 0, n = 0, previous, owner, immediate, child, after, reset;
    while (reader.position < reader.bytes.length) {
      const op = reader.byte();
      let arg;
      if ([2,3,4,8,12,13,16,18,32,33,34,35,208,210].includes(op)) arg = reader.word();
      else if (op === 65 || op === 66) {
        let b, shift = 0;
        arg = 0;
        do {
          b = reader.byte();
          arg += (b & 127) * 2 ** shift;
          shift += 7;
        } while (b >= 128);
        if (b & 64) arg -= 2 ** shift;
      } else if (op === 14) {
        for (let k = reader.word() + 1; k--; ) reader.word();
      } else if (op === 31) {
        reader.word();
        for (let k = reader.word(); k--; ) {
          if (reader.byte() < 2) reader.word();
          reader.word();
        }
      } else if (op === 251) {
        const gc = reader.word();
        if (gc === 2 || gc === 5) reader.word();
        if ([2,5,11,14,20,21,22,23].includes(gc)) reader.word();
        else if (![15,26,27,28,29].includes(gc)) fail();
      } else if (op === 253) {
        const sub = reader.word();
        if (sub === 13) reader.take(16);
        else if (sub === 27 || sub === 28) reader.byte();
        else if (![14,17,80,81,171,173,174].includes(sub)) fail();
      } else if (!(op >= 69 && op <= 196 || [0,1,5,11,15,26,209,211].includes(op))) fail();

      if (op === 32 && arg === n) prefix++;
      //~ NATIVE-ELIDE-LOOP-VALUE-CLEARS can invalidate its clean flag
      //~ after a closure constructor or worker attachment. Only this
      //~ adjacent pair consumes its own i32 and leaves both the closure
      //~ and its externref owner untouched (Wasm checks the local type).
      if (child && !reset && n === after + 2 && previous === 65 && immediate === 0 && op === 33) {
        after = n;
        reset = true;
      }
      if (op === 210) {
        if (arg < first || refs.length === 2) fail();
        if (closures) refs.push(arg);
      }
      if (op === 16 || op === 18) {
        const name = names[arg];
        if (name === 'site' || name === 'debug-close') {
          if (op !== 16 || !owner || previous !== 65 || immediate < 0) fail();
          if (name === 'site') max = Math.max(max, immediate);
          else {
            if (!child || n !== after + 3) fail();
            children.push([immediate, child]);
            child = null;
          }
        } else if (closures && name === 'same-entry') {
          if (refs.length !== 1 || previous !== 210) fail();
          refs.pop();
        } else if (closures && ['close','close-fixed','close-cached','close-scalar'].includes(name)) {
          if (child || refs.length !== (name === 'close-scalar' ? 2 : 1)) fail();
          child = refs.splice(0);
          after = n;
          reset = false;
        } else if (closures && (name === 'attach-direct' || name === 'attach-direct-usage')) {
          if (!child || child.length !== 1 || refs.length !== 1 || previous !== (name === 'attach-direct' ? 210 : 65) ||
              n !== after + (name === 'attach-direct' ? 2 : 3)) fail();
          child.push(refs.pop());
          after = n;
          reset = false;
        } else if (op === 16 && arg >= first && n === prefix && (n === 5 || n === 17)) {
          //~ A multiple-value adapter forwards all padded parameters to
          //~ the private worker before boxing its results.
          boxed.set(index, arg);
        }
      }
      owner = previous === 32 && immediate === 0;
      previous = op;
      immediate = arg;
      n++;
    }
    if (child || (closures && refs.length)) fail();
    sites[index] = max;
  }
  for (const {kind, payload} of q(bytes)) {
    const reader = new $(payload);
    if (kind === 7) {
      for (let j = 0, n = reader.word(); j < n; j++) {
        reader.take(reader.word());
        const tag = reader.byte(), index = reader.word();
        if (!tag) named.set(exports[j].name, index);
      }
    } else if (kind === 8) fail();
    else if (kind === 9 && compact) {
      for (let n = reader.word(); n--; ) {
        const flags = reader.word();
        if (!flags && !table) {
          if (reader.byte() !== 65 || reader.byte() || reader.byte() !== 11 ||
              reader.word() !== compact.size) fail();
          table = Array.from({length: compact.size}, () => reader.word());
        } else if (flags === 3 && !reader.byte()) {
          for (let k = reader.word(); k--; ) reader.word();
        } else fail();
      }
    } else if (kind === 10) {
      for (let j = first, end = first + reader.word(); j < end; j++) scan(new $(reader.take(reader.word())), j);
    }
  }
  const single = named.has('entry');
  if (compact && !table) fail();
  let direct = compact?.count;
  for (let j = 0; ; j++) {
    const name = single ? 'entry' : 'entry' + j;
    const packet = compact ? j < compact.count ? table[j] : undefined : named.get(name);
    if (packet === undefined) break;
    let worker = named.get('scalar-' + name);
    if (compact) {
      if (compact.descriptors[j]) worker = table[direct++];
    } else {
      for (let k = 0; k <= 16; k++) {
        const target = named.get('direct-' + name + '-' + k);
        if (target !== undefined) {worker = target; break;}
      }
    }
    roots.push([packet, worker]);
    if (single) break;
  }
  if (!roots.length) fail();
  const unclaimed = new Set();
  for (let i = first; i < sites.length; i++) if (sites[i]) unclaimed.add(i);
  const role = ([packet, worker]) => {
    if (sites[packet] === undefined || worker !== undefined && sites[worker] === undefined) fail();
    const target = boxed.get(worker);
    for (const body of [packet, worker, target]) unclaimed.delete(body);
    return [packet, worker, Math.max(sites[packet], sites[worker] || 0, sites[target] || 0)];
  };
  for (const item of children) item[1] = role(item[1]);
  const entries = roots.map(role);
  if (unclaimed.size) fail();
  return [first, sites.length, bytes.length, (indices, maps, ids, vectors, saved) => {
    if (indices === null) {
      if (sites.some(Boolean)) throw new Error('Missing native source descriptor.');
      return;
    }
    const at = vectors.read, count = vectors.length(indices);
    const length = ids === null ? 0 : vectors.length(ids);
    if (!saved && length !== (single ? 0 : entries.length)) fail();
    const owners = new Map(), unlisted = new Set();
    function check(id, [packet, worker, max]) {
      if (!Number.isInteger(id) || id < 0 || id >= count) fail();
      const index = at(indices, id), map = maps === null ? null : at(maps, id);
      const old = owners.get(id);
      if (old && (old[0] !== packet || old[1] !== worker) ||
          index !== null && index !== packet || map !== null && at(map, 0) !== packet) fail();
      if ((map === null ? 0 : at(map, 3)) !== max)
        throw new Error('Invalid native source marker range at ordinal ' + id + '.');
      owners.set(id, [packet, worker]);
    }
    for (const [id, child] of children) check(id, child);
    let next = 0;
    for (let i = 0; i < entries.length; i++) {
      if (single) check(0, entries[i]);
      else if (!saved) check(at(ids, i), entries[i]);
      else if (next < length && at(ids, next) === i) {
        if (next + 1 >= length) fail();
        check(at(ids, next + 1), entries[i]);
        next += 2;
      } else if (entries[i][2]) fail();
      else unlisted.add(entries[i][0]);
    }
    if (saved && next !== length) fail();
    for (let id = 0; id < count; id++)
      if (!owners.has(id) && (at(indices, id) !== null || maps !== null && at(maps, id) !== null)) fail();
    return (id, packet, worker) => {
      const expected = owners.get(id);
      if (expected ? expected[0] !== packet || worker !== undefined && worker !== expected[1]
                   : !unlisted.has(packet)) fail();
    };
  }, children.length + entries.length];
}

//~ Preflighting a bundle without a descriptor must inspect the module
//~ that will actually supply its entries. A mutable Lisp byte string is
//~ the cache key, not the authority for an existing instance.
function cachedNativeModule(owner, imports, code, unmarked) {
  const vm = owner.vm, key = vm['native-code-storage'](code);
  let loaded = owner.nativeModules.get(key);
  if (!loaded) {
    const [address, size] = vm['native-code-bytes'](key);
    const bytes = new Uint8Array(vm.memory.buffer, address, size).slice();
    const module = new WebAssembly.Module(bytes);
    const check = WebAssembly.Module.imports(module).some(row => row.module === 'm' && row.name === 'site')
      ? () => nativeLocationBounds(module, bytes)[3](null) : null;
    if (unmarked && check) check();
    const storage = vm['core-native-code']?.(null, address, size) ?? null;
    loaded = loadNativeInstance(module, bytes, vm, imports);
    loaded.length = size;
    loaded.code = storage;
    if (!unmarked) loaded.checkUnmarked = check;
    owner.nativeModules.set(key, loaded);
  } else if (unmarked && loaded.checkUnmarked) {
    loaded.checkUnmarked();
    loaded.checkUnmarked = null;
  }
  return loaded;
}

function bindNativeLocations(owner, imports) {
  const vm = owner.vm, table = vm['native-services'];
  if (!table) return;
  const type = vm['core-vector-type'].value;
  const vectors = {read: vm['core-read:' + type], length: vm['core-array:' + type + ':r']};
  table.set(1, new WebAssembly.Instance(X, {host:{service(code, ids, info) {
    try {
      if (info === null) {
        cachedNativeModule(owner, imports, code, true);
        return null;
      }
      //~ This private snapshot must match the installed module byte
      //~ for byte before the runtime can attach any of its maps.
      const [address, size] = vm['native-code-bytes'](code);
      const bytes = new Uint8Array(vm.memory.buffer, address, size);
      const bounds = nativeLocationBounds(new WebAssembly.Module(bytes), bytes);
      bounds[3](vectors.read(info, 0), vectors.read(info, 1), ids, vectors, false);
      return null;
    } catch (error) {
      if (error instanceof WebAssembly.Exception) throw error;
      return owner.javascript.makeText(String(error.message).slice(0, 256));
    }
  }}}).exports.service);
}

function nativeDirectProofs(bytes, compact, imports, exports, saved) {
  try {
    if (bytes.length > 1048576) return null;
    let budget = 16384;
    function spend(n = 1) {
      if ((budget -= n) < 0) throw 0;
    }
    function count(reader) {
      const n = reader.word();
      spend(n);
      return n;
    }
    function skipName(reader) {
      const n = count(reader);
      reader.position += n;
      if (reader.position > reader.bytes.length) throw 0;
    }
    //~ Only (externref ...) -> externref can certify a worker. Consume both
    //~ vectors and reject encodings outside the supported one-byte types.
    function externCount(reader) {
      let extern = true;
      const n = count(reader);
      for (let j = 0; j < n; j++) {
        const type = reader.byte();
        if (type !== 111) {
          extern = false;
          if (![127,126,125,124,123,112,109].includes(type)) throw 0;
        }
      }
      return extern ? n : -1;
    }
    const arities = [], functions = [], types = [], bodies = [], functionExports = new Map();
    let entries = null;
    for (const {kind, payload} of q(bytes)) {
      spend();
      const section = new $(payload);
      if (kind === 1) {
        for (let n = count(section); n--; ) {
          const form = section.byte();
          if (form === 96) {
            const parameters = externCount(section);
            arities.push(externCount(section) === 1 ? parameters : -1);
            continue;
          }
          //~ Recognize only the fixed GC prefix, preserving type indices.
          const prefix = form === 94 && arities.length === 0 ? [127,1] :
            form === 80 && arities.length === 2 ? [0,95,3,127,1,109,1,109,1] :
            form === 80 && arities.length === 3 ? [0,94,109,1] :
            form === 79 && arities.length === 4 ? [1,3,94,109,1] :
            form === 78 && arities.length === 1 ? [1,80,0,95,7,127,0,127,1,124,0,99,0,0,109,1,109,1,109,1] : null;
          if (!prefix || !section.take(prefix.length).every((v, j) => v === prefix[j])) throw 0;
          arities.push(-1);
        }
      } else if (kind === 2) {
        for (let n = count(section), j = 0; n--; ) {
          const {module, name} = imports[j++];
          skipName(section);
          skipName(section);
          const tag = section.byte();
          if (tag === 3 && module === 'p') section.take(2);
          else if (tag === 4 && module === 'm') {
            section.byte();
            section.word();
          } else if (tag === 0) functions.push({module, name, type: section.word()});
          else throw 0;
        }
      } else if (kind === 3) {
        for (let n = count(section); n--; ) types.push(section.word());
      } else if (kind === 7) {
        for (let n = count(section), j = 0; n--; ) {
          const name = exports[j++].name;
          skipName(section);
          const tag = section.byte(), index = section.word();
          if (tag === 0) functionExports.set(name, index);
        }
      } else if (kind === 8) throw 0;
      else if (kind === 9 && compact) {
        for (let n = count(section); n--; ) {
          const flags = section.word();
          if (flags === 0 && !entries) {
            if (section.take(3).some((b, j) => b !== [65,0,11][j])) throw 0;
            entries = [];
            for (let j = count(section); j--; ) entries.push(section.word());
          } else if (flags === 3) {
            if (section.byte() !== 0) throw 0;
            for (let j = count(section); j--; ) section.word();
          } else throw 0;
        }
      } else if (kind === 10) {
        for (let n = count(section); n--; ) bodies.push(section.take(section.word()));
      } else continue;
      if (section.position !== payload.length) throw 0;
    }
    if (types.length !== bodies.length || compact && entries?.length !== compact.size) return null;
    function projection(index, arity) {
      //~ 0 is unknown, 1 is NIL, and 2+n is Lisp argument n. The closure
      //~ and padding arguments cannot authorize a returned value.
      try {
        const body = bodies[index - functions.length], width = arity <= 4 ? 4 : 16;
        if (!body || body.length > 1024 || arities[types[index - functions.length]] !== width + 1) return 0;
        const reader = new $(body), locals = [0], stack = [];
        for (let arg = 0; arg < width; arg++) locals.push(arg < arity ? arg + 2 : 0);
        for (let groups = count(reader); groups--; ) {
          const n = count(reader);
          if (locals.length + n > 64 || reader.byte() !== 111) return 0;
          locals.push(...Array(n).fill(1)); // externref locals initialize to NIL
        }
        for (let steps = 0; steps < 256; steps++) {
          spend();
          const opcode = reader.byte();
          if (opcode === 32) {
            const origin = locals[reader.word()];
            if (!origin) return 0;
            stack.push(origin);
          } else if (opcode === 33 || opcode === 34) {
            const local = reader.word();
            if (!local || local >= locals.length || !stack.length) return 0;
            locals[local] = stack.pop();
            if (opcode === 34) stack.push(locals[local]);
          } else if (opcode === 26) {
            if (!stack.length) return 0;
            stack.pop();
          } else if (opcode === 208) {
            if (reader.byte() !== 111) return 0;
            stack.push(1);
          } else if (opcode === 16 || opcode === 18) {
            const target = functions[reader.word()];
            if (stack.length !== 1 || target?.module !== 'm' || target.name !== 'return1' ||
                arities[target.type] !== 1) return 0;
            let end = reader.byte();
            if (end === 15) end = reader.byte();
            return end === 11 && reader.position === body.length ? stack[0] : 0;
          } else return 0;
        }
      } catch {}
      return 0;
    }
    const named = new Set(), certified = new Set();
    //~ Saved bindings never consume direct certifications. Recheck the
    //~ independent projection and packet authorities on every install.
    if (!saved) {
      if (compact) {
        let index = compact.count;
        for (const descriptor of compact.descriptors) {
          if (!descriptor) continue;
          if (projection(entries[index], (descriptor & 31) - 1)) certified.add(index);
          index++;
        }
      } else for (const [name, index] of functionExports) {
        const match = /^direct-entry(?:[0-9]+)?-([0-9]|1[0-6])$/.exec(name);
        if (match && projection(index, Number(match[1]))) named.add(name);
      }
    }
    const projections = new Map();
    const scalarPackets = new Map();
    for (let worker = 0; worker < bodies.length && budget > 0; worker++) {
      const signature = arities[types[worker]];
      if (signature === 2) {
        //~ The packet entry must forward its actual owner and packet to this
        //~ particular worker, with the sentinel count and all padding intact.
        const body = new $(bodies[worker]), prefix = [0,32,0,65,127,32,1,208,111,208,111,208,111,208,111,18];
        if (bodies[worker].length > prefix.length && prefix.every((b, j) => bodies[worker][j] === b)) {
          body.take(prefix.length);
          const target = body.word();
          if (body.byte() === 11 && body.position === body.bytes.length && bodies[target - functions.length]) {
            const mask = scalarDiscardCounts(new $(bodies[target - functions.length]), functions);
            if (mask) scalarPackets.set(functions.length + worker, {target, mask});
          }
        }
      }
      const width = signature === 5 ? 4 : signature === 17 ? 16 : 0;
      if (!width) continue;
      const index = functions.length + worker, origin = projection(index, width);
      if (origin) projections.set(index, {width, origin});
    }
    return {named, compact: certified, projections, scalarPackets, functionExports};
  } catch {
    return null;
  }
}
function V(w,t,e,s){if(!w)return null;const r=t.exports.entries;if(!(r instanceof WebAssembly.Table)||r.length!==w.size)throw new Error("Invalid native entry metadata: exported table does not match its layout.");const i=[],n=[],signatures=w.descriptors.filter(a=>a).map(a=>(a&31)<=5?1:2);for(let a=0;a<r.length;a++){const d=r.get(a);if(typeof d!="function"||!e["native-entry-valid"](d,a<w.count?0:signatures[a-w.count]))throw new Error(`Invalid native entry metadata: entry ${a} has the wrong function signature.`);i.push(d)}let o=w.count;for(const a of w.descriptors)n.push(a?{certified:s?.compact.has(o)??!1,entry:i[o++],arity:(a&31)-1,usage:a>>>5?(a>>>5)-1:void 0}:null);return{functions:i.slice(0,w.count),direct:n}}S(V,"bindCompactNativeEntries");
const projectionAuthorities = new WeakMap();
const scalarPacketAuthorities = new WeakMap();
function scalarDiscardCounts(reader, imports) {
  for (let groups = reader.word(); groups--; ) {
    if (groups > 31) return 0;
    reader.word();
    if (![127,126,125,124,111,109].includes(reader.byte())) return 0;
  }
  //~ No instruction may use or copy any operand before checked ingress.
  //~ After the store, arbitrary subsequent code can see only its result.
  for (let slot = 1; slot <= 6; slot++)
    if (reader.byte() !== 32 || reader.word() !== slot) return 0;
  if (reader.byte() !== 65) return 0;
  const mode = reader.word();
  if (mode < 8 || mode > 509 || reader.byte() !== 16) return 0;
  const check = imports[reader.word()];
  if (check?.module !== 'm' || check.name !== 'scalar-ingress' ||
      ![33,34].includes(reader.byte()) || reader.word() !== 2) return 0;
  const start = mode & 7;
  return ((2 ** (start + 1) - 1) | (1 << (start + 2))) & (mode >>> 3) & 62;
}
const projectionBridge = new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,7,1,96,2,112,127,1,127,2,16,1,4,104,111,115,116,7,115,101,114,118,105,99,101,0,0,7,11,1,7,115,101,114,118,105,99,101,0,0]));
const arityBridge = new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,10,1,96,5,112,112,111,127,127,1,111,2,16,1,4,104,111,115,116,7,115,101,114,118,105,99,101,0,0,7,11,1,7,115,101,114,118,105,99,101,0,0]));
function attachRoot(vm, fn, entry, arity, usage, certified) {
  if (typeof usage === "number") {
    if (!Number.isInteger(usage) || usage < 0 || usage >= 2 ** arity)
      throw new Error("Invalid native argument usage mask.");
    if (!certified) return vm["core-attach-direct-root-usage"](fn, entry, arity, usage);
  }
  const attached = vm[certified ? "core-native-attach-certified-root" : "native-attach-direct-root"](fn, entry, arity);
  return certified && typeof usage === "number" ? vm["native-set-argument-usage"](attached, usage) : attached;
}
const scalarOwnerBridge = new WebAssembly.Module(new Uint8Array([
  0,97,115,109,1,0,0,0,1,7,1,96,2,111,127,1,127,
  2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0,
]));
function bindScalarOwners(vm) {
  const table = vm['core-scalar-services'];
  if (!table) return;
  const owners = new WeakSet();
  table.set(0, new WebAssembly.Instance(scalarOwnerBridge, {host:{service(fn, install) {
    if (install) owners.add(fn);
    return owners.has(fn) ? 1 : 0;
  }}}).exports.service);
  const packets = new WeakMap();
  scalarPacketAuthorities.set(vm, packets);
  const bridge = new WebAssembly.Module(new Uint8Array([
    0,97,115,109,1,0,0,0,1,7,1,96,2,112,112,1,127,
    2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0,
  ]));
  table.set(1, new WebAssembly.Instance(bridge, {host:{service(packet, worker) {
    const proof = packets.get(packet);
    return proof?.worker === worker ? proof.mask : 0;
  }}}).exports.service);
}
function attachScalarRoot(vm, fn, loaded, entryName) {
  const worker = loaded.instance.exports[`scalar-${entryName}`];
  if (worker === undefined) return fn;
  if (typeof worker !== 'function' || !vm['native-entry-valid'](worker, 4))
    throw new Error(`Invalid scalar signature for ${entryName}.`);
  return vm['core-native-attach-scalar-root'](fn, worker);
}
function bindArityDescriptors(vm) {
  const table = vm['core-arity-services'];
  if (!table) return;
  const workers = new WeakMap();
  function entries(map, key, Factory) {
    let value = map.get(key);
    if (!value) map.set(key, value = new Factory());
    return value;
  }
  table.set(0, new WebAssembly.Instance(arityBridge, {host:{service(worker, packet, module, arity, usage) {
    const packets = entries(workers, worker, WeakMap);
    const modules = entries(packets, packet, WeakMap);
    const codes = entries(modules, module ?? vm, Map);
    const key = usage * 8 + arity;
    let code = codes.get(key);
    if (!code) {
      code = vm['core-make-arity-code'](worker, module, arity, usage);
      codes.set(key, code);
    }
    return code;
  }}}).exports.service);
}
function bindProjectionAuthority(vm) {
  const table = vm['projection-services'];
  if (!table) return;
  const entries = new WeakMap();
  projectionAuthorities.set(vm, entries);
  table.set(0, new WebAssembly.Instance(projectionBridge, {host:{service(entry, arity) {
    const p = entries.get(entry);
    return p && p.width === (arity <= 4 ? 4 : 16) && p.origin <= arity + 1 ? p.origin : 0;
  }}}).exports.service);
}
function instantiateNative(module, bytes, vm, imports, descriptors) {
  //~ WebAssembly ref.eq accepts eqref operands. Compare the actual exported
  //~ Wasm functions here, preserving identity across every module instance.
  if (descriptors.some(entry => entry.module === "m" && entry.name === "same-entry"))
    imports = {__proto__: null, ...imports, m: {__proto__: null, ...imports.m,
      "same-entry": (actual, expected) => actual === expected}};
  if (!descriptors.some(entry => entry.module === "p" ||
      entry.module === "m" && entry.name === "poll-token")) {
    return new WebAssembly.Instance(module, imports);
  }

  const fail = reason => { throw new Error(`Invalid native poll imports: ${reason}.`); };
  const offsets = [];
  let tokenIndex = -1, sectionCount = 0;
  for (const {kind, payload} of q(bytes)) {
    if (++sectionCount > 256) fail("too many Wasm sections");
    if (kind === 8) fail("start function");
    if (kind !== 2 && kind !== 7) continue;
    if (payload.length > 1 << 20) fail("oversized import or export section");
    const section = new $(payload);
    const skipName = () => section.take(section.word());
    const count = section.word();
    if (kind === 2) {
      let functionIndex = 0;
      for (let index = 0; index < count; index++) {
        const {module: scope, name} = descriptors[index];
        skipName();
        skipName();
        const type = section.take(1)[0];
        if (scope === "p") {
          const slot = offsets.length;
          if (type !== 3 || name !== ["epoch", "active", "debug"][slot] ||
              section.take(1)[0] !== [0x7e, 0x7f, 0x7f][slot]) fail("unexpected poll global");
          offsets.push(payload.byteOffset - bytes.byteOffset + section.position);
          if (section.take(1)[0] !== 0) fail("poll global must be immutable");
        } else if (scope !== "m") {
          fail("unexpected import namespace");
        } else if (type === 0) {
          if (name === "poll-token") {
            if (tokenIndex !== -1) fail("duplicate poll token");
            tokenIndex = functionIndex;
          }
          functionIndex++;
          section.word();
        } else if (type === 4 && name !== "poll-token") {
          section.take(1);
          section.word();
        } else {
          fail("unexpected import kind");
        }
      }
    } else {
      for (let index = 0; index < count; index++) {
        skipName();
        const type = section.take(1)[0], target = section.word();
        if ((type === 3 && target < offsets.length) || (type === 0 && target === tokenIndex)) {
          fail("re-export of poll state or token");
        }
      }
    }
    if (section.position !== payload.length) fail("unexpected section data");
  }
  if (offsets.length < 2 || tokenIndex === -1) fail("incomplete poll imports");

  const epoch = vm["poll-epoch-base"], active = vm["thread-active"];
  const token = vm["poll-epoch-token"], debug = vm["debug-evaluating"];
  if (!epoch || !active || !token || (offsets.length === 3 && !debug)) {
    return new WebAssembly.Instance(module, {...imports, p: {epoch: 0n, active: 1, debug: 1}});
  }

  //~ The Wasm validator proved the original globals are never written. Keep
  //~ those bytes for saved images and bind live state only to this instance.
  const promoted = bytes.slice();
  for (const offset of offsets) promoted[offset] = 1;
  return new WebAssembly.Instance(new WebAssembly.Module(promoted), {
    ...imports, p: {epoch, active, debug},
    m: {__proto__: null, ...imports.m, "poll-token": token},
  });
}

function exposeNativeEntries(bytes, indices, aliases) {
  for (const {kind, payload, start, end} of q(bytes)) {
    if (kind !== 7) continue;
    const reader = new $(payload), count = reader.word(), section = new C();
    section.word(count + indices.size);
    section.append(payload.subarray(reader.position));
    for (const index of indices) {
      const name = new TextEncoder().encode(aliases?.get(index) ?? `core-entry-${index}`);
      section.word(name.length);
      section.append(name);
      section.word(0);
      section.word(index);
    }
    const result = new C();
    result.append(bytes.subarray(0, start));
    result.word(7);
    result.word(section.position);
    result.append(section.result());
    result.append(bytes.subarray(end));
    return result.result();
  }
  throw new Error("A saved native module has no export section.");
}

function loadNativeInstance(module, bytes, vm, imports, requested) {
  //~ Read exact names from the validated module once. The proof reader
  //~ still accounts for every name byte against its existing work limit.
  const descriptors = WebAssembly.Module.imports(module), exports = WebAssembly.Module.exports(module);
  const compact = compactNativeEntries(module, bytes, descriptors, exports);
  const proofs = nativeDirectProofs(bytes, compact, descriptors, exports, requested);
  const known = projectionAuthorities.get(vm);
  const candidates = known && imports.m.return1 === vm['native-return1'] && proofs?.projections;
  const packets = scalarPacketAuthorities.get(vm);
  const scalars = packets && imports.m['scalar-ingress'] === vm['native-scalar-ingress'] && proofs?.scalarPackets;
  const targets = new Set(requested);
  if (candidates) for (const index of candidates.keys()) targets.add(index);
  if (scalars) for (const [packet, {target}] of scalars) { targets.add(packet); targets.add(target); }
  const names = new Map(), missing = new Set();
  if (targets.size) {
    for (const [name, index] of proofs?.functionExports ?? []) {
      if (targets.has(index)) names.set(index, name);
    }
    const used = new Set(exports.map(entry => entry.name));
    for (const index of targets) {
      if (names.has(index)) continue;
      let alias = 'core-entry-' + index;
      while (used.has(alias)) alias += '_';
      names.set(index, alias);
      missing.add(index);
    }
  }
  if (missing.size) {
    bytes = exposeNativeEntries(bytes, missing, names);
    module = new WebAssembly.Module(bytes);
  }
  const instance = instantiateNative(module, bytes, vm, imports, descriptors);
  const entry = index => instance.exports[names.get(index)];
  if (candidates) for (const [index, proof] of candidates) known.set(entry(index), proof);
  if (scalars) for (const [packet, {target, mask}] of scalars)
    packets.set(entry(packet), {worker:entry(target), mask});
  const entries = V(compact, instance, vm, requested ? null : proofs);
  const bindings = requested && new Map([...requested].map(index => [index, entry(index)]));
  return {instance, entries, proofs, bindings};
}

function he(vm, bytes, requested, imports) {
  return loadNativeInstance(new WebAssembly.Module(bytes), bytes, vm, imports, requested).bindings;
}
function le(w,t,e,tables){
  const preset = coreNameLookup(tables);
  const hashTableType = w["core-hash-table-type"]?.value;
  const scanType = w["core-strong-hash-scan-type"]?.value;
  const {roots:s, types:r} = P(w), wire = new $(t);
  const [functionIndexType, functionSlotsType, functionPagesType, ...functionRoots] =
    w["core-function-binding-layout"]();
  const type = w["core-object-type"];
  const functionIndex = r[functionIndexType];
  const liveIndex = s.read()[functionRoots[0]];
  const [liveSlots, livePages] = functionIndex.read(liveIndex);
  //~ The writer uses the first matching WasmGC type, which can have a
  //~ different layout ID from the declaration used by the typed setters.
  const indexType = type(liveIndex), slotsType = type(liveSlots), pagesType = type(livePages);
  const isSlots = id => id === slotsType || id === functionSlotsType;
  const isPages = id => id === pagesType || id === functionPagesType;
  //~ Packed storage is checked during discovery. Binding indices and
  //~ page directories need a later pass over their target layouts.
  const typedObjects = [];
  const wide = kind => kind === 'l' || kind === 'L';
  const columns = coreFieldColumns(r);
  function descriptor(layout, mask, fresh, prefix) {
    const {signature, entry} = layout;
    if (entry >= 0 && !(mask & 1 << entry)) throw new Error("Missing native entry in Miricl image.");
    const slots = [], immutable = [], mutable = [], references = [];
    let width = 0;
    for (let slot = 0; slot < signature.length; slot++) {
      const field = signature[slot];
      if (fresh & 1 << slot && (!(mask & 1 << slot) || !O(field)))
        throw new Error('Invalid discovery mask in Miricl image.');
      if (mask & 1 << slot) {
        slots.push(slot);
        width += wide(field) ? 2 : 1;
      }
      if (field === field.toLowerCase()) immutable.push(slot);
      else mutable.push(slot);
      if (field === "r") references.push(slot);
    }
    return {...layout, prefix, fresh, columns: columns(layout, mask, prefix),
      slots, width, immutable, mutable, references,
      typedStorage: layout.type === indexType || layout.type === functionIndexType || isPages(layout.type),
      rowWidth: !layout.array && /^IR+$/.test(signature) ? signature.length : 0,
      values: Array.from(signature, field => wide(field) ? 0n : 0),
      mutableData: mutable.some(slot => mask & 1 << slot), needsSet: mutable.length > 0};
  }
  //~ Each visit overwrites every serialized slot. The others retain their
  //~ wire defaults. A suspended immutable visit rereads its record on return.
  function fields({signature, values, slots, rowWidth}, pos) {
    if (rowWidth) {
      for (let slot = 0; slot < rowWidth; slot++) values[slot] = words[pos + slot];
      return values;
    }
    for (const slot of slots) {
      if (wide(signature[slot])) {
        values[slot] = view.getBigInt64(pos * 4, true);
        pos += 2;
      } else values[slot] = words[pos++];
    }
    return values;
  }
  if (wire.word() !== coreImageVersion) throw new Error("Unsupported Miricl image format.");
  const d = [...s.signature].map(kind => wire.field(kind));
  const m = wire.word();
  let group;
  function open() {
    if (!group || group.next === group.bounds.length) group = readCoreColumnGroup(wire);
    const encoding = group.encodings[group.next / 2];
    const start = group.bounds[group.next++] - 1, end = group.bounds[group.next++];
    let bytes = group.bytes.subarray(start, end);
    switch (encoding) {
      case 1: bytes = unpackCoreColumn(group, bytes); break;
      case 2: bytes = unpackCoreDigits(bytes); break;
      case 3: bytes = unpackCoreBitmap(group, bytes); break;
    }
    const column = new RestoreColumn(bytes);
    streams.push(column);
    return column;
  }
  const streams = [], headers = open();
  function openBytes() {
    const data = new RestoreColumn(unpackCoreBytes(open()));
    streams.push(data);
    return data;
  }
  if (m > maxCoreId || m > headers.bytes.length) throw new Error("Invalid object count in Miricl image.");
  const rows = [];
  const highWord = coreHighWords();
  let discovered = 0, head = 0;
  const pending = [], deferred = [];
  d.forEach((value, slot) => {
    if (!O(s.signature[slot]) || !value || value & 1) return;
    const id = value / 2;
    if (id > discovered + 1 || id > m) throw new Error('Invalid object reference in Miricl image roots.');
    if (id > discovered) {
      discovered = id;
      pending.push(id);
    }
  });
  const incoming = new Uint8Array(m + 1), overflow = new Map();
  const l = new Uint32Array(m + 1), g = new Uint32Array(m + 1), x = [null], A = new Array(m + 1), E = new Map();
  //~ Later validation revisits individual records in dependency order. Materialize
  //~ only their field values, with absolute references, in an indexed scratch buffer.
  //~ Dense mutable rows keep slot offsets. Other records pack only present
  //~ fields, storing wide values in two words in wire byte order.
  let words = new Uint32Array(0), wordCount = 0, byteView;
  function reserveWords(count) {
    const start = wordCount, end = start + count;
    if (end > 0xffffffff) throw new Error('Miricl image buffer exceeds the 32-bit size limit.');
    if (end > words.length) {
      //~ Budget a common three-word row plus one extra word per object.
      //~ Bound the initial estimate even for very large header streams.
      const estimate = words.length ? Math.ceil(words.length * 1.5) : Math.min(m * 4, 1 << 24);
      const capacity = Math.min(0xffffffff, Math.max(end, estimate));
      const grown = new Uint32Array(capacity);
      grown.set(words);
      words = grown;
      byteView = new Uint8Array(words.buffer);
    }
    wordCount = end;
    return start;
  }
  function decodeMutableRow(id, layout) {
    const start = l[id] = reserveWords(layout.rowWidth);
    for (const slot of layout.slots) {
      const column = coreColumn(layout.columns, slot, open);
      words[start + slot] = slot === 0 && layout.prefix !== undefined ?
        highWord(column) * 128 + layout.prefix :
        unpack(column, layout.signature[slot], layout, slot);
    }
    A[id] = layout.create();
  }
  const nativeBytes = new Map(), nativeBytesType = w['core-native-bytes-type'].value;
  const listingBounds = new Map(), locationOwners = [];
  let packedBytes = 0, blockWords;
  const digitsType = w['core-digits-type'].value;
  const scratch = w['javascript-buffer'];
  const packedType = w['core-packed-type'].value, blocksType = w['core-blocks-type'].value;
  const maxScratchBytes = 1024 * 1024;
  let scratchView;
  function stageBytes(bytes) {
    const address = scratch(bytes.length) >>> 0;
    if (scratchView?.buffer !== w.memory.buffer) scratchView = new Uint8Array(w.memory.buffer);
    scratchView.set(bytes, address);
    return address;
  }
  function wideBytes(column, mask, target, start) {
    const planes = column.planes ??= [];
    for (let j = 0; j < 8; j++)
      if (mask & (1 << j)) target[start + j] = coreColumn(planes, j, open).byte();
  }
  function scalar(column) {
    return column.previousWord = ((column.previousWord ?? 0) + R(column.word())) >>> 0;
  }
  function unpack(column, kind, layout, slot) {
    if (O(kind)) {
      const fresh = layout && (layout.fresh & 1 << slot);
      const tag = fresh ? 1 : column.byte();
      if (tag === 0) return 0;
      if (tag === 1) {
        if (layout && !fresh) throw new Error('Invalid discovery mask in Miricl image.');
        const id = ++discovered;
        if (id > m) throw new Error('Invalid object reference in Miricl image.');
        g[id] = layout ? coreFieldOrigin(layout.type, slot) : 0;
        pending.push(id);
        return 2 * id;
      }
      if (tag === 2) {
        const immediate = (column.immediate ??= open()).word();
        if (immediate > 0x7fffffff) throw new Error('Invalid immediate in Miricl image.');
        return 2 * immediate + 1;
      }
      if (!column.delta) readCoreRanks(column, open(), m, streams);
      const ids = column.ranked;
      let id;
      if (tag === 3) {
        const delta = column.delta.word();
        if (delta >= maxCoreId) throw new Error('Invalid object reference delta in Miricl image.');
        id = (column.previousMiss ?? 0) + R(delta);
        if (id <= 0) id += maxCoreId;
        if (id > maxCoreId) id -= maxCoreId;
        if (ids.length) {
          if (coreRankContains(ids, id, 0, Math.min(coreInlineRanks, ids.length)) ||
              coreRankContains(ids, id, coreInlineRanks, ids.length))
            throw new Error('Duplicate reference dictionary miss in Miricl image.');
        } else {
          const recent = column.recent ??= [], slot = id % coreReferenceCacheSize;
          if (recent[slot] === id) throw new Error('Duplicate reference cache miss in Miricl image.');
          recent[slot] = id;
        }
        column.previousMiss = id;
      } else if (ids.length) {
        let rank = tag - 4;
        if (rank >= coreInlineRanks)
          rank = coreInlineRanks + (rank - coreInlineRanks) * 256 + column.side.byte();
        if (rank >= ids.length) throw new Error('Invalid reference rank in Miricl image.');
        id = ids[rank];
      } else id = column.recent?.[tag - 4];
      if (!(id >= 1 && id <= discovered)) throw new Error('Missing or undiscovered object reference in Miricl image.');
      return 2 * id;
    }
    if (slot === 1 && layout.type === packedType) return D(corePackedDimension(column.word()));
    return scalar(column);
  }
  function numericArray(id, layout, length) {
    const cols = layout.columns, integer = layout.signature === 'i';
    if (integer) {
      const mode = coreColumn(cols, 2, open).byte();
      const native = layout.type === nativeBytesType;
      if (native && mode !== 1) throw new Error('Native code must use packed byte storage in Miricl image.');
      if (mode > 2) throw new Error('Invalid array encoding in Miricl image.');
      const data = coreColumn(cols, 3, openBytes);
      if (mode === 1) {
        const packed = data.take(length);
        if (native) {
          nativeBytes.set(id, packed);
          incoming[id] = 255;
        }
        //~ Bound transient linear memory independently of the module length.
        if ((native || layout.type === digitsType) && scratch) {
          const make = native ? w['core-native-code'] : w['core-digits-from-bytes'];
          if (length <= maxScratchBytes) return make(null, stageBytes(packed), length);
          const array = layout.create(length);
          for (let offset = 0; offset < length; offset += maxScratchBytes) {
            const chunk = packed.subarray(offset, offset + maxScratchBytes);
            //~ With a destination, make reads from the current scratch cursor.
            stageBytes(chunk);
            make(array, offset, chunk.length);
          }
          return array;
        }
        const array = layout.create(length);
        for (let j = 0; j < length; j++) layout.set(array, j, packed[j]);
        return array;
      }
      if (mode === 2) {
        const start = data.position;
        data.take(4 * length);
        const array = layout.create(length);
        for (let j = 0; j < length; j++) layout.set(array, j, data.view.getInt32(start + j * 4, true));
        return array;
      }
    } else {
      const mode = coreColumn(cols, 5, open).byte();
      if (mode) {
        const data = readNarrowCoreArray(mode, cols, length, open, openBytes, preset);
        if (layout.type === blocksType && scratch && data.length >= 8 && data.length <= maxScratchBytes)
          return w['core-blocks-from-narrow'](stageBytes(data), data.length);
        const array = layout.create(length);
        for (let j = 0; j < data.length; j += 2) {
          const word = data[j] + (data[j + 1] ?? 0) * 0x100000000;
          if (word) layout.set(array, j / 2, BigInt(word));
        }
        return array;
      }
    }
    const column = coreColumn(cols, 4, open);
    if (length > column.bytes.length - column.position) throw new Error('Invalid array length in Miricl image.');
    const array = layout.create(length);
    if (integer) {
      for (let j = 0; j < length; j++) layout.set(array, j, R(scalar(column)));
    } else {
      const word = new Uint8Array(8), view = new DataView(word.buffer);
      for (let j = 0; j < length; j++) {
        const mask = column.byte();
        if (mask) {
          word.fill(0);
          wideBytes(column, mask, word, 0);
          layout.set(array, j, view.getBigInt64(0, true));
        }
      }
    }
    return array;
  }
  for (let index = 0; index < m; index++) {
    const id = pending.length ? pending.pop() : deferred[head++];
    if (id === undefined) throw new Error('Unreachable object in Miricl image.');
    let header = headers.word();
    if (!header) {
      const layout = r[headers.word()];
      if (!layout) throw new Error("Invalid object type in Miricl image.");
      const mask = layout.array ? 0 : headers.fieldMask(layout.signature.length);
      const fresh = layout.array ? 0 : headers.fieldMask(layout.signature.length);
      const prefix = mask & 1 && layout.signature[0].toLowerCase() === "i" ? headers.word() : undefined;
      if (prefix > 127) throw new Error("Invalid scalar prefix in Miricl image.");
      header = x.push(descriptor(layout, mask, fresh, prefix)) - 1;
    }
    const layout = x[header];
    if (!layout) throw new Error("Invalid object header in Miricl image.");
    if ((blockWords !== undefined && layout.type !== blocksType) ||
        (layout.type === packedType && !(layout.fresh & 8))) invalidPackedStorage(id);
    const cols = layout.columns;
    //~ Undecoded entries hold the first-discovery group (zero for roots).
    const origin = g[id];
    g[id] = header;
    if (layout.typedStorage) typedObjects.push(id);
    if (layout.array) {
      const lengths = coreColumn(cols, 0, open);
      const length = blockWords >= 0 ? blockWords : lengths.word();
      blockWords = undefined;
      if (length > 0x7fffffff || (layout.type === blocksType && (length & 1)))
        throw new Error('Invalid array length in Miricl image.');
      if (layout.type === blocksType) packedBytes += 8 * length;
      const vector = layout.type === w['core-vector-type'].value;
      const meta = vector ? coreColumn(cols, 1, open).word() : 0;
      if (!O(layout.signature)) A[id] = numericArray(id, layout, length);
      else {
        const positional = length <= coreShortReferenceLength;
        const payload = coreArrayColumns(cols, origin, layout.signature, length);
        let column = positional ? null : coreColumn(payload, 4, open);
        const row = coreReferenceRow(rows, column, layout.signature, length, origin);
        let changed, count = length;
        if (row?.aligned) {
          const flags = column.flags ??= open(), mode = flags.byte();
          if (mode > 1) throw new Error('Invalid reference row mode in Miricl image.');
          if (mode) {
            changed = flags.take(Math.ceil(length / 8));
            if ((length & 7) && (changed[changed.length - 1] >>> (length & 7)))
              throw new Error('Invalid reference row padding in Miricl image.');
            count = 0;
            for (let bits of changed) while (bits) { bits &= bits - 1; count++; }
            if (count * 10 > length) throw new Error('Invalid reference row change count in Miricl image.');
            if (count) column = column.patch ??= open();
          }
        }
        if (column && count > column.bytes.length - column.position) throw new Error('Invalid array length in Miricl image.');
        const offset = l[id] = reserveWords(length + 1);
        words[offset] = length;
        const start = pending.length;
        for (let j = 0; j < length; j++) {
          let value;
          if (changed && !(changed[j >>> 3] & 1 << (j & 7))) value = row.values[j];
          else {
            value = unpack(column ?? coreColumn(payload, 5 + j, open), layout.signature);
            if (row) row.values[j] = value;
          }
          words[offset + 1 + j] = value;
        }
        scheduleCoreChildren(pending, start, positional ? null : deferred);
        A[id] = layout.create(length);
      }
      if (meta) w['core-set-vector-word'](A[id], meta);
    } else if (layout.rowWidth) {
      decodeMutableRow(id, layout);
    } else {
      let pos = l[id] = reserveWords(layout.width);
      for (const slot of layout.slots) {
        const column = coreColumn(cols, slot, open), kind = layout.signature[slot];
        if (wide(kind)) {
          const mask = column.byte();
          //~ Fresh words already contain zero for all omitted bytes.
          if (mask) wideBytes(column, mask, byteView, pos * 4);
          pos += 2;
        } else {
          words[pos++] = layout.values[slot] = slot === 0 && layout.prefix !== undefined ?
            highWord(column) * 128 + layout.prefix :
            unpack(column, kind, layout, slot);
        }
      }
      if (layout.type === packedType) {
        blockWords = coreBlockWords(R(layout.values[1]), R(layout.values[2]));
      } else if (layout.entry >= 0) {
        const entry = layout.entry, code = layout.values[entry - 1];
        if (layout.values[3] || (code & 1)) throw new Error('Invalid native code reference in Miricl image.');
        let module = E.get(code);
        if (!module) E.set(code, module = {entries: new Set()});
        module.entries.add(layout.values[entry]);
        if (layout.signature.endsWith('ri')) module.debug = true;
        //~ Native functions and debug wrappers have a size and direct-code field.
        //~ Direct-code records share the module but carry no size.
        if (layout.signature[entry + 2] === 'R') {
          const size = R(layout.values[entry + 1]);
          if (size < 0 || (!code && size) || (module.size !== undefined && module.size !== size))
            throw new Error('Invalid native code size in Miricl image.');
          module.size = size;
        }
      } else if (!layout.immutable.length) A[id] = layout.create();
    }
  }
  if (wire.position !== t.length || group.next !== group.bounds.length ||
      streams.some(column => column.position !== column.bytes.length))
    throw new Error("Unexpected data after Miricl image.");
  const view = new DataView(words.buffer);
  function readArrayReferences(offset, visit) {
    const length = words[offset];
    for (let slot = 0; slot < length; slot++) visit(slot, words[offset + 1 + slot]);
  }
  const storageType = reference => reference && !(reference & 1) ? x[g[reference >>> 1]]?.type : -1;
  //~ Check typed storage edges before invoking the generated GC constructors and setters.
  typedObjects.sort((a, b) => a - b);
  for (const index of typedObjects) {
    const layout = x[g[index]];
    if (layout.type === indexType || layout.type === functionIndexType) {
      const [dense, pages] = fields(layout, l[index]);
      if (!isSlots(storageType(dense)) || !isPages(storageType(pages)))
        throw new Error(`Invalid symbol index storage at object ${index} in Miricl image.`);
    } else if (isPages(layout.type)) {
      readArrayReferences(l[index], (slot, reference) => {
        if (reference && !isSlots(storageType(reference)))
          throw new Error(`Invalid symbol index page ${slot} at object ${index} in Miricl image.`);
      });
    }
  }
  for (const [code, module] of E) {
    if (code) {
      const bytes = nativeBytes.get(code >>> 1);
      if (!bytes) throw new Error('Invalid native code reference in Miricl image.');
      if (module.size !== undefined && bytes.length !== module.size)
        throw new Error('Invalid native code size in Miricl image.');
      if (module.debug) {
        const executable = new WebAssembly.Module(bytes);
        listingBounds.set(A[code >>> 1], nativeLocationBounds(executable, bytes));
        E.set(code, loadNativeInstance(executable, bytes, w, e, module.entries).bindings);
      } else E.set(code, he(w, bytes, module.entries, e));
    } else {
      const entries = new Map();
      for (const name of ['core-compiler-functions', 'core-frontend-functions']) {
        const table = w[name];
        for (let j = 0; table && j < table.length; j++) {
          const entry = table.get(j);
          entries.set(F(entry), entry);
        }
      }
      E.set(code, entries);
    }
  }
  function T(kind, word, layout, slot) {
    if (O(kind)) {
      if (!word) return null;
      if (word & 1) return R(word >>> 1);
      const index = word >>> 1, value = A[index];
      if (value === undefined) throw new Error('Invalid object reference in Miricl image.');
      if (incoming[index] === 255) {
        if (slot !== layout?.entry - 1) throw new Error('Invalid native code reference in Miricl image.');
      } else if (layout?.type !== scanType || (slot !== 1 && slot !== 2)) {
        if (incoming[index] < 254) incoming[index]++;
        else if (isSlots(x[g[index]].type)) overflow.set(index, (overflow.get(index) ?? 254) + 1);
      }
      return value;
    }
    if (kind === 'i' || kind === 'I') return R(word);
    if (kind === 'e') {
      const entry = E.get(layout.values[slot - 1])?.get(word);
      if (!entry) throw new Error('Invalid native entry in Miricl image.');
      return entry;
    }
    return word;
  }
  const y = new Uint8Array(m + 1), stack = [], args = [];
  for (let id = 1; id <= m; id++) {
    if (A[id] !== undefined) continue;
    stack.push(id);
    while (stack.length) {
      const owner = stack[stack.length - 1], layout = x[g[owner]];
      y[owner] = 1;
      const values = fields(layout, l[owner]);
      let dependency = 0;
      for (const slot of layout.references) {
        const word = values[slot];
        if (word && !(word & 1) && A[word >>> 1] === undefined) {
          dependency = word >>> 1;
          if (dependency > m || y[dependency]) throw new Error("Invalid immutable reference in Miricl image.");
          break;
        }
      }
      if (dependency) {
        stack.push(dependency);
        continue;
      }
      args.length = layout.immutable.length;
      for (let j = 0; j < args.length; j++) {
        const slot = layout.immutable[j];
        args[j] = T(layout.signature[slot], values[slot], layout, slot);
      }
      A[owner] = layout.create(...args);
      y[owner] = 0;
      stack.pop();
    }
  }
  for (let h = 1; h <= m; h++) {
    const c = x[g[h]], p = A[h];
    if (c.array) {
      if (O(c.signature)) {
        const start = l[h], length = words[start];
        for (let slot = 0; slot < length; slot++)
          c.set(p, slot, T(c.signature, words[start + 1 + slot]));
      }
    } else if (c.needsSet) {
      if (c.rowWidth) {
        const pos = l[h];
        const scalar = R(words[pos]);
        if (c.rowWidth === 3) c.set(p, scalar, T("R", words[pos + 1]), T("R", words[pos + 2]));
        else {
          args.length = c.rowWidth;
          args[0] = scalar;
          for (let j = 1; j < c.rowWidth; j++) args[j] = T("R", words[pos + j]);
          c.set(p, ...args);
        }
        c.needsSet = c.mutableData;
        continue;
      }
      const values = fields(c, l[h]);
      args.length = c.mutable.length;
      for (let j = 0; j < args.length; j++) {
        const slot = c.mutable[j];
        args[j] = T(c.signature[slot], values[slot]);
      }
      c.set(p, ...args);
      //~ The generated setter checks each mutable field's Wasm type. If it
      //~ accepts an all-default payload, every fresh object of this layout
      //~ already has those numeric zero or nullable-reference defaults.
      //~ A nonnullable array field rejects null on the first such record.
      c.needsSet = c.mutableData;
    }
  }
  const roots = d.map((value, index) => T(s.signature[index], value));
  const slotSymbols = w["core-slot-symbol-roots"]().map(index => roots[index]);
  const instanceStorage = new Map();
  const owners = new Set();
  const backing = new Set();
  const targets = new Map();
  const arrayType = w["core-array-type"].value;
  const weakTables = [];
  const privateStorage = new Map();
  const validateHashTable = w["hash-validate-restored"];
  const hashStorage = w["hash-restored-storage"];
  for (let index = 1; index <= m; index++) {
    const layout = x[g[index]];
    if (layout.entry >= 0 && layout.signature[layout.entry + 2] === "R")
      w["core-intern-restored-arity"](A[index]);
    if (layout.entry >= 0 && layout.signature.endsWith('ri')) locationOwners.push(index);
    else if (layout.signature === 'iIlrRRR') {
      const kind = R(layout.prefix ?? 0) & 63;
      if ((kind === 8 && layout.read(A[index])[1] === 2147483641) ||
          (kind === 9 && layout.read(A[index])[1] === -1)) locationOwners.push(index);
    }
    if (layout.type === arrayType || ((R(layout.prefix ?? 0) & 63) === 35 &&
      layout.signature.startsWith("iIlrRRR"))) {
      try {
        const role = w["core-check-array"](A[index]);
        if (role) {
          const storage = layout.read(A[index])[4];
          if (role === 2) targets.set(A[index], storage);
          else backing.add(storage);
        }
      } catch (cause) {
        throw new Error(`Invalid array header at object ${index} in Miricl image.`, {cause});
      }
    }
    if ((R(layout.prefix ?? 0) & 63) === 23 && layout.signature.startsWith("iIlrRRR")) {
      try {
        const values = w["core-instance-values"](A[index]);
        if (values !== null) {
          const [, , , , owner, descriptor] = layout.read(A[index]);
          const claim = instanceStorage.get(descriptor);
          if (claim) {
            if (claim.owner !== owner) throw new Error("Descriptor shared across classes.");
            claim.edges += 2;
          } else {
            if (!w["core-check-slot-layout"](descriptor, owner, ...slotSymbols))
              throw new Error("Invalid historical layout or slot names.");
            instanceStorage.set(descriptor, {owner, edges: 2});
          }
          if (instanceStorage.has(values)) throw new Error("Shared slot values.");
          instanceStorage.set(values, {edges: 1});
        }
      } catch (cause) {
        throw new Error(`Invalid instance storage at object ${index} in Miricl image.`, {cause});
      }
    }
    if (layout.type === packedType) {
      try {
        if (!w["core-check-packed"](A[index])) throw new Error("Invalid vector layout.");
        const blocks = layout.read(A[index])[3];
        if (owners.has(blocks)) throw new Error("Shared packed vector blocks.");
        owners.add(blocks);
      } catch (cause) {
        throw new Error(`Invalid packed vector at object ${index} in Miricl image.`, {cause});
      }
    }
    //~ The scalar prefix contains the serialized tag. The layout ID also
    //~ selects physical hash tables with corrupted or absent tags.
    const hasHashTag = (R(layout.prefix ?? 0) & 63) === 29 &&
      layout.signature.startsWith("iIlrRRR");
    if (layout.type !== hashTableType && !hasHashTag) continue;
    const table = A[index];
    let refs;
    try {
      if (validateHashTable(table) === 1) {
        const fields = layout.read(table);
        if (fields[1] < 0) weakTables.push({table, entries: fields[5]});
        refs = fields[6] === null ? [] : hashStorage(table);
        if (fields[6] !== null && (refs[0] !== fields[6] || refs[6] !== fields[17])) refs = undefined;
      }
    } catch (cause) {
      throw new Error(`Invalid hash table at object ${index} in Miricl image.`, {cause});
    }
    if (!refs) throw new Error(`Invalid hash table at object ${index} in Miricl image.`);
    for (const [position, ref] of refs.entries()) {
      if (ref === null) continue;
      const claim = privateStorage.get(ref);
      if (!claim) privateStorage.set(ref, {table, index, descriptor: position % 6 === 0});
      else throw new Error(`Invalid hash table at object ${index} in Miricl image: shared private storage.`);
    }
  }
  //~ Validate diagnostic data before publishing roots. Only generated WasmGC
  //~ accessors are used here; even malformed tables cannot run a Lisp reader,
  //~ printer, condition handler, or source lookup. Never follow names as paths.
  if (locationOwners.length) {
    const vectors = r[w['core-vector-type'].value], at = vectors.read;
    const visited = new Map(), number = new DataView(new ArrayBuffer(8));
    let work = wordCount + t.length + packedBytes;
    const require = (ok, why) => {if (!ok) throw new Error(why);};
    const natural = n => Number.isInteger(n) && n >= 0;
    function length(vector, min, max = min) {
      require(type(vector) === vectors.type, 'Expected a location vector.');
      const count = vectors.length(vector);
      require(count >= min && count <= max && (work -= count) >= 0, 'Invalid location table length.');
      return count;
    }
    function text(value, limit) {
      require(type(value) === packedType, 'Expected location text.');
      const [, size, kind] = r[packedType].read(value);
      require(size <= limit && (kind === 1 || (kind === 3 && !size)), 'Invalid location text bounds.');
      return size;
    }
    function operators(names) {
      for (let j = length(names, 1, 12); j; ) text(at(names, --j), 128);
    }
    //~ The packed site stream is shared by HIR, native code and detached
    //~ definition anchors. Check complete runs before publishing any roots.
    function validateLocationData(data, descriptions, count, level, anchor = false) {
      require(natural(count) && count > 0 && count <= 4096 && descriptions.length <= count,
        'Invalid source location count.');
      const size = text(data, count * 23);
      require(size >= count && (work -= size) >= 0, 'Invalid source location data size.');
      const records = descriptions.map(description => {
        const width = length(description, 3, 9);
        require(width === 3 || width === 9, 'Invalid source description.');
        const [flags, source, revision, excerpt = null, base = null, name = null,
          arity = null, parents = null, inline = null] =
          Array.from({length: width}, (_, field) => at(description, field));
        const quality = flags & 3;
        require(natural(flags) && flags < 96 && quality && quality <= level && (!anchor || (flags & 8)),
          'Invalid source location kind.');
        if (source !== null) {
          text(source, 1024);
          if (revision !== null && !natural(revision)) text(revision, 128);
        } else require(name !== null && revision === null && excerpt === null,
          'Missing source location identity.');
        if (name !== null) text(name, 256);
        if (arity !== null) text(arity, 32);
        require(excerpt === null ? base === null : quality === 3 && natural(base),
          'Invalid source excerpt.');
        if (parents !== null) operators(parents);
        if (inline !== null) {
          require(!(flags & 4), 'Unexpected source request token.');
          operators(inline);
        }
        return {source, base, span: excerpt === null ? 0 : text(excerpt, 240)};
      });
      const [address, lengthInWords] = w['javascript-data'](data);
      require(size === lengthInWords, 'Invalid source storage.');
      const stream = new DataView(w.memory.buffer, address, size * 4);
      const octet = i => {
        const b = i < size ? stream.getUint32(i * 4, true) : 256;
        require(b < 256, 'Invalid or truncated source data.');
        return b;
      };
      let pc = 3 * ((count - 1) >> 5), start = 0, line = 0, column = 0;
      const word = () => {
        let n = 0;
        for (let shift = 0; ; shift += 7) {
          const b = octet(pc++);
          require((shift < 28 || b < 8) && (!shift || b), 'Invalid source data integer.');
          n |= (b & 127) << shift;
          if (b < 128) return n;
        }
      };
      for (let i = 0; i < count; i++) {
        if (i && !(i & 31)) {
          const at = 3 * ((i >> 5) - 1);
          require(pc === (octet(at) | octet(at + 1) << 8 | octet(at + 2) << 16),
            'Invalid source data run.');
          start = line = column = 0;
        }
        const tag = word(), id = tag >> 2, mode = tag & 3;
        require(id <= records.length && (!anchor || tag === 4), 'Invalid source description ID.');
        require(!mode || line, 'Missing previous source position.');
        if (!id || records[id - 1].source === null) {
          require(!mode, 'Missing source coordinates.');
          continue;
        }
        const {base, span} = records[id - 1];
        const residual = mode === 1 ? 0 : R(word()), lines = mode ? mode - 1 : R(word());
        const width = word(), next = word();
        //~ The estimate can exceed 32 bits. Only explicit residuals permit
        //~ fallback to the previous start when the estimate is out of range.
        const estimate = start + 40 * lines + next - column;
        start = mode === 1 ? estimate : residual + (estimate >= 0 && estimate < 1073741824 ? estimate : start);
        line += lines;
        const end = start + width;
        column = next;
        require(start >= 0 && end < 1073741824 && line > 0 && line < 1073741824 &&
          column && column < 1073741824 && (base === null || (base <= start && start <= base + span)),
          'Invalid source location extent.');
      }
      require(pc === size, 'Trailing source data.');
    }
    function locationMap(table, expected, level, bounds) {
      if (table === null) return 0;
      length(table, 4);
      const owner = at(table, 0), data = at(table, 1), pool = at(table, 2), count = at(table, 3);
      require(natural(owner) && (expected === null || expected === owner) &&
        (!bounds || (owner >= bounds[0] && owner < bounds[1])), 'Invalid source location owner.');
      validateLocationData(data, Array.from({length: length(pool, 0, 4096)}, (_, i) => at(pool, i)), count, level);
      return count;
    }
    let markers, keyword;
    function definition(attributes) {
      const pairs = r[w['core-cons-type'].value];
      function pair(item) {
        require(type(item) === pairs.type, 'Invalid definition metadata.');
        return pairs.read(item);
      }
      const [, parameters, anchor] = pair(attributes);
      if (anchor !== null) {
        const [, data, description] = pair(anchor);
        validateLocationData(data, [description], 1, 1, true);
      }
      const invalid = 'Invalid function signature.';
      if (!markers) {
        markers = new Map();
        for (const [bank, slot, name] of preset().markers) {
          const symbols = slotSymbols[bank], array = r[slotsType];
          require(isSlots(type(symbols)) && slot < array.length(symbols), invalid);
          const symbol = array.read(symbols, slot), header = r[type(symbol)];
          require(header?.signature === 'iIlrRRR' && (header.read(symbol)[0] & 63) === 6, invalid);
          if (name === 'UNKNOWN') keyword = header.read(symbol)[5];
          markers.set(symbol, name);
        }
        require(keyword, invalid);
      }
      if (markers.get(parameters) === 'UNKNOWN') return;
      //~ Bound the entire tree as in %COPY-SIGNATURE, including dotted tails.
      //~ Keep symbol identities and list structure. Other literals are opaque.
      let remaining = 4096, characters = 4096;
      function signature(value, depth) {
        require(depth <= 32 && --remaining >= 0, 'Invalid function signature depth or size.');
        if (value === null) return null;
        if (Number.isInteger(value)) return false;
        const header = r[type(value)];
        if (header === pairs) {
          const items = [];
          do {
            require(--remaining >= 0 && --work >= 0, 'Circular or oversized function signature.');
            const [, head, rest] = pairs.read(value);
            items.push(signature(head, depth + 1));
            value = rest;
          } while (value !== null && type(value) === pairs.type);
          if (value !== null) items.tail = signature(value, depth + 1);
          return items;
        }
        if (header?.type === packedType) characters -= text(value, characters);
        else {
          require(header?.signature === 'iIlrRRR' || header?.signature === 'iIlrRRRl', invalid);
          const [tag, n, , digits, , , , scalar] = header.read(value), kind = tag & 63;
          if (scalar !== undefined)
            require(kind === 1 && digits === null && n === Math.sign(Number(scalar)), invalid);
          else if (kind === 1) {
            //~ At most 256 bits, including the negative endpoint -2^256.
            const limbs = r[type(digits)];
            require(limbs?.array && limbs.signature === 'i' && Math.abs(n) === 1, invalid);
            let size = limbs.length(digits), magnitude = 0n;
            require(size > 0 && size <= 18 && limbs.read(digits, size - 1), invalid);
            while (size) {
              const digit = limbs.read(digits, --size);
              require(natural(digit) && digit < 32768, invalid);
              magnitude = (magnitude << 15n) + BigInt(digit);
            }
            require(magnitude < (1n << 256n) + BigInt(n < 0), invalid);
          } else if (kind === 6) return value;
          else require(kind === 3 || kind === 4 || (kind === 16 && natural(n) && n < 1114112), invalid);
        }
        return false;
      }
      //~ Follow COMPILER-MACRO-PARAMETERS without entering Lisp before root
      //~ publication. Defaults and keyword names introduce no bindings.
      const seen = new Set(), list = Array.isArray;
      const parts = ['', '&OPTIONAL', '&REST', '&KEY', '&ALLOW-OTHER-KEYS', '&AUX'];
      function bindings(items, outer) {
        let mode = '';
        function bind(name, pattern) {
          if (pattern && (name === null || list(name))) return bindings(name);
          require(name && !list(name) && !markers.has(name), invalid);
          const [, id, , , , home] = r[type(name)].read(name);
          require(id > 1 && home !== keyword, invalid);
          if (mode !== '&AUX') {
            require(!seen.has(name), 'Duplicate function parameter.');
            seen.add(name);
          }
        }
        if (items === null) return;
        if (!list(items)) return bind(items);
        for (let i = 0; i < items.length; i++) {
          const item = items[i], marker = markers.get(item);
          if (marker === '&WHOLE' || marker === '&ENVIRONMENT') {
            if (marker === '&WHOLE') require(!i, invalid);
            else {require(outer, invalid); outer = false;}
            bind(items[++i], marker === '&WHOLE');
          } else if (marker) {
            const next = marker === '&BODY' ? '&REST' : marker;
            require(parts.indexOf(next) > parts.indexOf(mode) &&
              (next !== '&ALLOW-OTHER-KEYS' || mode === '&KEY'), invalid);
            mode = next;
            if (mode === '&REST') bind(items[++i], true);
          } else {
            require(mode !== '&REST' && mode !== '&ALLOW-OTHER-KEYS', invalid);
            if (!mode || !list(item)) bind(item, !mode);
            else {
              require(item.tail === undefined && item.length <= (mode === '&AUX' ? 2 : 3), invalid);
              const name = item[0];
              if (mode === '&KEY' && list(name)) {
                require(name.tail === undefined && name.length === 2 && !list(name[0]) && name[0] !== false, invalid);
                bind(name[1], true);
              } else bind(name, mode !== '&KEY');
              if (item.length === 3) bind(item[2]);
            }
          }
        }
        if (items.tail !== undefined) {
          require(!mode || mode === '&OPTIONAL', invalid);
          bind(items.tail);
        }
      }
      bindings(signature(parameters, 0), true);
    }
    for (const index of locationOwners) {
      const layout = x[g[index]], fields = layout.read(A[index]), slot = layout.entry;
      try {
        if (slot < 0 && fields[1] === -1) {
          if (fields[5] !== null) definition(fields[5]);
        } else if (slot >= 0) {
          const module = fields[slot - 1], code = fields[slot + 3], id = fields[slot + 4];
          const bounds = listingBounds.get(module), header = r[type(code)];
          require(bounds && header?.signature === 'iIlrRRR', 'Invalid native listing descriptor.');
          const [tag, size, , , indices, maps, extra] = header.read(code);
          require((tag & 63) === 9 && size === bounds[2], 'Invalid native listing storage.');
          if (!visited.has(code)) {
            const count = length(indices, 1, 1048576);
            if (maps !== null) length(maps, count);
            if (extra !== null) length(extra, 2, count * 2);
            for (let i = 0; i < count; i++) {
              const body = at(indices, i);
              require(body === null || (size && natural(body) && body >= bounds[0] && body < bounds[1]),
                'Invalid native listing index.');
              if (maps !== null) locationMap(at(maps, i), body, body === null ? 1 : 3, bounds);
            }
            require((work -= bounds[4]) >= 0, 'Excessive native source references.');
            visited.set(code, {module, check: bounds[3](indices, maps, extra, vectors, true)});
          }
          const record = visited.get(code);
          require(record?.module === module && natural(id) && id < vectors.length(indices),
            'Invalid native listing generation.');
          const direct = fields[slot + 2];
          const worker = direct === null ? null : r[type(direct)].read(direct);
          require(!worker || worker[slot - 1] === module, 'Invalid native source worker.');
          record.check(id, F(fields[slot]), worker ? F(worker[slot]) : undefined);
        } else {
          const payload = fields[4];
          length(payload, 2);
          const functions = at(payload, 1);
          number.setBigInt64(0, fields[2]);
          const id = number.getFloat64(0);
          require(natural(id) && type(functions) === vectors.type && id < vectors.length(functions),
            'Invalid HIR function ordinal.');
          if (visited.has(payload)) continue;
          visited.set(payload, null);
          const count = length(functions, 1, 1048576);
          for (let i = 0; i < count; i++) {
            const fn = at(functions, i);
            length(fn, 14);
            const info = at(fn, 6), level = at(fn, 12);
            require(natural(level) && level <= 3, 'Invalid HIR debug level.');
            //~ Plain HIR may omit the map. Any marker still requires one.
            const limit = info === null || length(info, 3, 4) === 3 ? 0 : locationMap(at(info, 3), i, level);
            const blocks = at(fn, 5);
            for (let n = length(blocks, 1, wordCount); n; ) {
              const block = at(blocks, --n);
              length(block, 3);
              const code = at(block, 2);
              require((work -= text(code, work)) >= 0 && w['core-check-hir-locations'](code, limit),
                'Invalid HIR location instruction.');
            }
          }
        }
      } catch (cause) {
        throw new Error(`Invalid source locations at object ${index} in Miricl image: ${cause.message}`, {cause});
      }
    }
  }
  //~ Resolve each displacement edge once, including chains sharing a suffix.
  //~ A target can have shrunk since the view was made. Access checks its live extent.
  for (let header of targets.keys()) {
    const seen = new Set();
    while (targets.has(header)) {
      if (seen.has(header)) throw new Error("Cyclic array displacement in Miricl image.");
      seen.add(header);
      header = targets.get(header);
    }
    for (const view of seen) targets.delete(view);
  }
  const functionNames = ["function", "SETF function", "standard function", "standard SETF function"];
  const bindingStorage = new Map();
  for (const [position, index] of functionRoots.entries()) {
    const name = functionNames[position];
    const root = roots[index];
    if (type(root) !== indexType) throw new Error(`Invalid ${name} bindings in Miricl image.`);
    const [dense, pages] = functionIndex.read(root);
    const claim = object => {
      if (bindingStorage.has(object)) throw new Error(`Aliased ${name} binding storage in Miricl image.`);
      bindingStorage.set(object, name);
    };
    claim(root);
    claim(dense);
    claim(pages);
    const directory = r[type(pages)];
    const length = directory.length(pages);
    for (let slot = 0; slot < length; slot++) {
      const page = directory.read(pages, slot);
      if (page !== null) claim(page);
    }
  }
  for (let index = 1; index <= m; index++) {
    if ((x[g[index]].type === blocksType && (!owners.has(A[index]) || incoming[index] !== 1)) ||
        (incoming[index] !== 1 && backing.has(A[index]))) {
      invalidPackedStorage(index);
    }
    const instance = instanceStorage.get(A[index]);
    if (instance && (overflow.get(index) ?? incoming[index]) !== instance.edges)
      throw new Error(`Aliased instance storage at object ${index} in Miricl image.`);
    //~ Hash storage and bindings always claim one edge. Instance descriptors
    //~ can claim several and must be checked even when only one edge arrived.
    const claim = incoming[index] !== 1 && privateStorage.get(A[index]);
    if (claim) {
      throw new Error(`Invalid hash table at object ${claim.index} in Miricl image: aliased private storage.`);
    }
    const binding = incoming[index] !== 1 && bindingStorage.get(A[index]);
    if (binding) {
      throw new Error(`Aliased ${binding} binding storage at object ${index} in Miricl image.`);
    }
    const layout = x[g[index]];
    if (layout.type === scanType) {
      //~ This immutable edge was skipped above. A live cursor may share its
      //~ owner's descriptor. A stale cursor holds an unclaimed descriptor.
      const [owner, storage, source] = layout.read(A[index]);
      for (const root of [storage, source]) {
        const claim = privateStorage.get(root);
        if (owners.has(root) || backing.has(root) || bindingStorage.has(root) || instanceStorage.has(root) ||
            (claim && (!claim.descriptor || claim.table !== owner))) {
          throw new Error(`Invalid hash table cursor at object ${index} in Miricl image: foreign private storage.`);
        }
      }
    }
  }
  const invalidRoot = w["core-set-roots"](...roots);
  if (invalidRoot) {
    const name = functionNames[functionRoots.indexOf(invalidRoot - 1)];
    const location = name ? `${name} bindings` : `core root ${invalidRoot - 1}`;
    throw new Error(`Invalid ${location} in Miricl image.`);
  }
  return weakTables;
}
S(le,"restoreCore");
class Miricl{#nameRecords;#coldSize;constructor(t,{imports:e={},onOutput:s,onThreadError:r,onDebugger:i}={},n,imageBase){this.vm=t.exports;const o=Object.create(null);o.m=Object.create(null);for(const[m,l]of Object.entries(this.vm))m.startsWith("native-")&&(o.m[m.slice(7)]=l);this.onOutput=s,this.onThreadError=r,this.onDebugger=i,this.debugSessions=new Map,this.encoder=new TextEncoder,this.decoder=new TextDecoder("utf-8",{fatal:!0}),this.realOrigin=performance.now(),this.runTime=0,this.activeStart=null,this.sleepTime=0;const a=globalThis.process?.cpuUsage;if(this.cpuUsage=a&&(()=>{const{user:m,system:l}=a();return(m+l)/1e3}),this.cpuOrigin=this.cpuUsage?.()??0,this.vm["host-services"]){const m=new WebAssembly.Instance(Y,{host:{service:S((l,g)=>this.hostService(l,g),"service")}});this.vm["host-services"].set(0,m.exports.service)}
this.#coldSize = this.vm["core-cold-size"]?.();
if (!n && this.#coldSize === 0) throw new Error("Missing miricl.core graph in saved Miricl image.");
const nameRecords = (n || imageBase) && this.vm["core-object-type"] ? collectCoreNameRecords(this.vm) : undefined;
if (imageBase && this.vm["core-object-type"]) {
  this.imageBase = imageBase;
  this.#nameRecords = nameRecords;
}
this.vm.initialize(n ? 1 : 0);bindProjectionAuthority(this.vm);bindScalarOwners(this.vm);bindArityDescriptors(this.vm);bindNativeLocations(this,o);const d=n?le(this.vm,new Uint8Array(n),o,nameRecords):[];if(this.vm["native-services"]){this.nativeModules=new WeakMap;const m=new WebAssembly.Instance(X,{host:{service:S((l,g,x)=>{const A=this.vm["javascript-depth"].value;this.vm["javascript-depth"].value=A+1;try{const T=cachedNativeModule(this,o,l);const y=this.vm["native-code-entry"](l),I=y<0?"entry":`entry${y}`;if(T.entries&&(!Number.isInteger(y)||y<0||y>=T.entries.functions.length))throw new Error(`Invalid native entry metadata: requested entry ${y} is outside the table.`);const f=T.entries?T.entries.functions[y]:T.instance.exports[I];if(typeof f!="function")throw new Error(`Missing native entry ${I}.`);let h=this.vm["core-native-function"](f,g,x,T.length,T.code);if(T.entries){const c=T.entries.direct[y];if(c)h=attachRoot(this.vm,h,c.entry,c.arity,c.usage,c.certified);return attachScalarRoot(this.vm,h,T,I)}for(let c=0;c<=16;c++){const p=`direct-${I}-${c}`,u=T.instance.exports[p];if(u){h=attachRoot(this.vm,h,u,c,T.instance.exports[`argument-usage-${I}`]?.value,T.proofs?.named.has(p));break}}return attachScalarRoot(this.vm,h,T,I)}catch(E){if(E instanceof WebAssembly.Exception)throw E;if(this.javascript)return this.vm["native-module-error"](this.javascript.makeText(String(E.message).slice(0,1024)));throw E}finally{this.vm["javascript-depth"].value=A}},"service")}});this.vm["native-services"].set(0,m.exports.service)}if(i!==void 0&&typeof i!="function")throw new TypeError("onDebugger must be a function.");const k=i?{miriclDebugger:{stop:S((m,l)=>this.debugStopped(m,l),"stop"),close:S(m=>this.debugClosed(m),"close")}}:{};this.vm["javascript-services"]&&(this.javascript=new se(this,{...e,...k,miriclCore:{saveImage:S(m=>{try{return (this.writeImage??this.mountFile).call(this,m,this.saveImage()),""}catch(l){return l.message}},"saveImage")}}));for(const{table:m,entries:l}of d)this.javascript.weakHashTables.restore(m,l);if(this.vm["thread-services"]&&typeof WebAssembly.Suspending=="function"&&(this.threads=new ee(this)),i&&this.threads&&this.vm["debugger-connected"]&&(this.vm["debugger-connected"].value=1),this.vm["seed-random"]){const m=globalThis.crypto.getRandomValues(new Uint32Array(4));this.vm["seed-random"](...m)}}static async decompress(t){const e=ArrayBuffer.isView(t)?new Uint8Array(t.buffer,t.byteOffset,t.byteLength):new Uint8Array(t);return e[0]!==31||e[1]!==139?e:new Uint8Array(await new Response(new Blob([e]).stream().pipeThrough(new DecompressionStream("gzip"))).arrayBuffer())}static async instantiate(t,e){const s=Object.prototype.toString.call(t)==="[object WebAssembly.Module]",r=s?WebAssembly.Module.customSections(t,"miricl.core"):[];if(r.length>1)throw new Error("Duplicate Miricl image sections.");const{base:i,payload:n}=s?{base:t,payload:r[0]}:ie(await Miricl.decompress(t)),o=await WebAssembly.instantiate(i),a=new Miricl(o.instance??o,e,n,s?undefined:i);
if (a.vm['filesystem-services'] && a.threads) a.downloads = await a.openFilesystem(true, 1);
if(e?.dev)try{await a.connectDevelopment(e.dev)}catch(error){a.close();throw error}
if(n)try{const{output:d}=a.vm["core-restart"]?a.threads?await a.threads.evaluate("",{},!0):a.evaluate("",{},!0):await a.evaluateAsync("(miricl-core::%restart-image)",{eof:!0});d&&a.onOutput?.(d)}catch(d){throw a.close(),d}return a}
async openFilesystem(url, slot) {
  const {DevFilesystem} = await import('./dev-filesystem.mjs');
  return new DevFilesystem(this, url, slot);
}
async connectDevelopment(options = true) {
  if (this.dev && !this.dev.closed) throw new Error("Development REPL already connected.");
  const {DevRepl} = await import('./dev-repl.mjs');
  let filesystem;
  try {
    if (options === true || options.filesystem !== false) {
      filesystem = await this.openFilesystem(options.filesystem ?? true);
    }
    this.dev = new DevRepl(this, options);
    this.dev.filesystem = filesystem;
  } catch (error) { filesystem?.close(); throw error; }
}
saveImage(){if(!this.imageBase)throw new Error("Saving a Miricl image requires the original Wasm bytes.");if(!this.vm["core-checkpoint-safe"]())throw new Error("Saving a Miricl image requires a single Lisp thread and no live sockets.");return ae(this.vm,this.imageBase,this.javascript?.weakHashTables,this.#nameRecords,this.#coldSize)}
  prepareInput(source, {source: name, revision, line = 1, column = 1, start = 0, eof = false}) {
    const bridge = this.javascript;
    const valid = (value, min) => Number.isSafeInteger(value) && value >= min && value <= 0x3fffffff;
    if (!valid(line, 1) || !valid(column, 1) || !valid(start, 0) ||
        (name != null && typeof name !== "string") ||
        (revision != null && (typeof revision === "string"
          ? revision.length > 256 || [...revision].length > 128 : !valid(revision, 0))))
      throw new TypeError("Invalid source name, revision or starting position.");
    this.vm["diagnostic-request"](name == null ? null : bridge.makeText(name),
      revision == null ? null : typeof revision === "string" ? bridge.makeText(revision) : bridge.makeInteger(BigInt(revision)),
      start, line, column, eof ? 1 : 0);
    const bytes = this.encoder.encode(source), extra = bytes.length - this.vm.memory.buffer.byteLength;
    if (extra > 0) this.vm.memory.grow(Math.ceil(extra / 65536));
    new Uint8Array(this.vm.memory.buffer).set(bytes);
    this.vm.error.value = 0;
    return bytes.length;
  }

  diagnostic(warnings = false) {
    const root = this.vm["diagnostic-event"](warnings ? 1 : 0);
    if (!root) return warnings ? [] : undefined;
    //~ The bridge already exposes CAR, CDR, SYMBOL-NAME and scalar conversion.
    //~ A plist starts with a keyword. Sequences contain records or strings.
    const bridge = this.javascript;
    let budget = 65536;
    const read = (object, depth) => {
      if (depth > 16 || --budget <= 0) throw new Error("Diagnostic nesting or size exceeds limit.");
      if (object === null || object === bridge.true) return object !== null;
      const kind = bridge.kind(object);
      if (kind === 6) return bridge.text(bridge.link(7, object)).toLowerCase();
      if (kind !== 7) return bridge.toJS(object);
      const fields = [];
      const record = bridge.kind(bridge.link(0, object)) === 6;
      for (; object !== null; object = bridge.link(1, object))
        fields.push(read(bridge.link(0, object), depth + 1));
      if (!record) return fields;
      const result = {};
      for (let i = 0; i < fields.length; i += 2) {
        const name = fields[i].replace(/-([a-z])/g, (_, letter) => letter.toUpperCase());
        if (name !== "__proto__") result[name] = fields[i + 1];
      }
      return result;
    };
    try {
      const record = read(root, 0);
      return warnings ? record.reverse() : record;
    } catch { return warnings ? [] : undefined; }
  }

  evaluationResult(length) {
    const output = this.text(length), status = this.vm["text-status"].value;
    const warnings = this.diagnostic(true), incomplete = status === 1;
    return {output, incomplete, quit: status === 2, warnings,
      ...(incomplete ? {pending: this.diagnostic()} : {})};
  }

  failure(cause) {
    const code = this.vm.error.value, output = this.text(this.vm["text-output-length"].value);
    if (!code && this.vm["capture-backtrace"]) this.vm["capture-backtrace"]();
    this.vm.unwind();
    const diagnostic = code ? this.diagnostic() : undefined;
    let message = diagnostic?.message ?? cause.message, backtrace = "";
    if (code && !diagnostic) {
      try { message = this.text(this.vm["format-error"]()); }
      catch { this.vm.unwind(); }
    }
    if (this.vm["format-backtrace"]) {
      try { backtrace = this.text(this.vm["format-backtrace"]()); }
      catch { this.vm.unwind(); }
    }
    const error = new MiriclError(message, code, output, backtrace, cause);
    error.diagnostic = diagnostic;
    error.warnings = this.diagnostic(true);
    return error;
  }
  hostService(t,e){switch(t){case 0:return Date.now()/1e3+2208988800;case 1:return performance.now()-this.realOrigin;case 2:return this.cpuUsage?this.cpuUsage()-this.cpuOrigin:this.runTime+(this.activeStart===null?0:performance.now()-this.activeStart-this.sleepTime);case 3:{this.sleepBuffer??=new Int32Array(typeof SharedArrayBuffer=="function"?new SharedArrayBuffer(4):new WebAssembly.Memory({initial:1,maximum:1,shared:!0}).buffer);const s=performance.now();try{Atomics.wait(this.sleepBuffer,0,0,e)}catch{return-1}return this.sleepTime+=performance.now()-s,0}default:return-1}}text(t){return this.decoder.decode(new Uint8Array(this.vm.memory.buffer,0,t))}mountFile(t,e){if(typeof t!="string")throw new TypeError("mountFile expects a string path.");const s=S(r=>`"${r.replace(/["\\]/g,"\\$&")}"`,"string");if(e instanceof ArrayBuffer||ArrayBuffer.isView(e)){const r=e instanceof ArrayBuffer?new Uint8Array(e):new Uint8Array(e.buffer,e.byteOffset,e.byteLength),i=this.vm["filesystem-services"]?.get(0);this.vm["filesystem-services"]?.set(0,null);try{if(this.vm["filesystem-mount"]&&this.javascript){const n=this.javascript.makeText(t),o=this.vm["javascript-buffer"](r.length);return new Uint8Array(this.vm.memory.buffer,o,r.length).set(r),this.vm["filesystem-mount"](n,r.length),{output:"",incomplete:!1,quit:!1}}return this.evaluate(`(cl:progn
\x20         (cl:with-open-file (stream ${s(t)} :direction :output
\x20             :element-type '(cl:unsigned-byte 8) :if-exists :supersede)
\x20           (cl:write-sequence '#(${r.join(" ")}) stream)) (cl:values))`,{eof:!0})}catch(n){throw n instanceof MiriclError?n:this.failure(n)}finally{this.vm["filesystem-services"]?.set(0,i??null)}}if(typeof e!="string")throw new TypeError("mountFile expects UTF-8 text or a byte buffer.");return this.evaluate(`(cl::register-source-file ${s(t)} ${s(e)})`,{eof:!0})}async readFile(t){if(typeof t!="string")throw new TypeError("readFile expects a string path.");if(this.vm["filesystem-local-data"]&&this.javascript)try{const[r,i]=this.vm["filesystem-local-data"](this.javascript.makeText(t));if(r>=0)return new Uint8Array(this.vm.memory.buffer,r,i).slice()}catch(r){throw this.failure(r)}const e=`"${t.replace(/["\\]/g,"\\$&")}"`,{output:s}=await this.evaluateAsync(`(cl:with-open-file
\x20       (stream ${e} :element-type '(cl:unsigned-byte 8))
\x20     (cl:let ((bytes (cl:make-array (cl:file-length stream)
\x20                                   :element-type '(cl:unsigned-byte 8))))
\x20       (cl:read-sequence bytes stream)
\x20       (cl:write-string (cl:map 'cl:string (cl:function cl:code-char) bytes))
\x20       (cl:values)))`,{eof:!0});return Uint8Array.from(s,r=>r.charCodeAt(0))}
  debugStopped(fields, reply) {
    const [sessionId, stopId, threadId, threadName, level, parentSessionId, type, message, backtrace,
      descriptions, restartDescriptions, canStep, hasResult, values, output, error] = fields;
    const indices = new Map(descriptions.map(([id], index) => [id, index]));
    const frames = [];
    const diagnostic = this.diagnostic();
    function addFrame(id, stackName, site, role) {
      const description = descriptions[indices.get(id)];
      const context = {...(site ? {site, expansion: site.expansion} : {}), ...(role ? {role} : {})};
      if (!description) {
        frames.push({id, name: stackName, inspectable: false, form: null, locals: [], ...context});
        return;
      }
      const [, name, form, bindings, language] = description;
      frames.push({id, name: language ? name : stackName ?? name, inspectable: true, form,
        locals: bindings.map(([name, value]) => ({name, value})), ...(language ? {language} : {}), ...context});
    }
    for (const frame of diagnostic?.frames ?? []) {
      if (Number.isInteger(frame.id)) addFrame(frame.id, frame.name, frame.site, frame.role);
    }
    for (const [id] of descriptions) {
      if (!frames.some(frame => frame.id === id)) addFrame(id);
    }
    const result = hasResult ? {values, output, ...(error ? {error} : {})} : null;
    const restarts = restartDescriptions.map(([name, description], id) => ({id, name, description}));
    const stop = new re(this, {sessionId, stopId, threadId, threadName, level, parentSessionId: parentSessionId || null,
      condition: {type, message}, diagnostic, backtrace, frames, restarts, canStep, result});
    const previous = this.debugSessions.get(sessionId);
    this.debugSessions.set(sessionId, {stop, reply, indices});
    if (previous?.pending && hasResult) {
      if (error) previous.pending.reject(new Error(error));
      else previous.pending.resolve({values, output});
    }
    queueMicrotask(() => this.onDebugger?.({type: "stopped", stop}));
  }
  debugClosed(t){const e=this.debugSessions.get(t);if(!e)return;this.debugSessions.delete(t),e.pending?.op==="eval"?e.pending.reject(new Error("Debugger evaluation was interrupted.")):e.pending?.resolve();const{threadId:s,level:r,parentSessionId:i}=e.stop;queueMicrotask(()=>this.onDebugger?.({type:"closed",sessionId:t,threadId:s,level:r,parentSessionId:i}))}debuggerSessions(){return[...this.debugSessions.values()].map(t=>t.stop)}assertDebugStop(t){const e=this.debugSessions.get(t.sessionId);if(!e||e.stop.stopId!==t.stopId||e.stop.threadId!==t.threadId)throw new Error("This debugger stop is no longer active.");if(!e.reply||[...this.debugSessions.values()].some(s=>s.stop.parentSessionId===t.sessionId))throw new Error("This debugger session is busy or suspended by a nested debugger.");return e}async debugCommand(t,{op:e,frame:s=0,source:r="",frameId}){const i=this.assertDebugStop(t);if(!["eval","restart","abort","into","over","out","resume"].includes(e))throw new TypeError("Unknown debugger command.");if(!Number.isSafeInteger(s)||s<0||typeof r!="string")throw new TypeError("Debugger commands require a nonnegative frame index and a source string.");if(["into","over","out","resume"].includes(e)&&!t.canStep)throw new Error("This stop cannot resume without invoking an available restart.");if(e==="eval"){if(!i.indices.has(s))throw new Error("This frame has no interpreter debugging information.");s=i.indices.get(s)}if(e==="restart"&&!t.restarts.some(d=>d.id===s))throw new Error("This restart does not exist at this stop.");let selected = "";
    if (e === "restart" && frameId !== undefined) {
      if (!i.indices.has(frameId)) throw new Error("Choose an inspectable frame for restart arguments.");
      selected = " " + i.indices.get(frameId);
    }
    const n=i.reply,o=`"${r.replace(/["\\]/g,"\\$&")}"`,a=new Promise((d,k)=>{i.pending={resolve:d,reject:k,op:e}});i.reply=null;try{n(`(:${e} ${s} ${o}${selected})`),this.threads.schedule()}catch(d){i.pending.reject(d)}return a}close(){for(const t of this.debugSessions.values())t.pending?.reject(new Error("The interpreter was closed."));this.debugSessions.clear(),this.dev?.close(),this.downloads?.close(),this.threads?.close()}evaluateAsync(t,e){return this.threads?this.threads.evaluate(t,e):Promise.resolve(this.evaluate(t,e))}
  evaluate(source, options = {}, restart = false) {
    if (this.javascript?.depth > 0) throw new Error("Use a Lisp callback to reenter an active interpreter.");
    if (this.threads?.main) throw new Error("An asynchronous evaluation is already running.");
    if (this.threads?.initialized) this.vm["thread-enter"](0);
    if (this.vm["thread-active"]) this.vm["thread-active"].value = 0;
    const length = this.prepareInput(source, options);
    this.activeStart = performance.now();
    this.sleepTime = 0;
    try {
      return this.evaluationResult(this.vm["evaluate-source"](restart ? -1 : length));
    } catch (cause) {
      throw this.failure(cause);
    } finally {
      this.runTime += performance.now() - this.activeStart - this.sleepTime;
      this.activeStart = null;
      if (this.threads?.initialized) this.vm["thread-save"]();
    }
  }
}
export {Miricl,MiriclError};
