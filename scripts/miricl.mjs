const coreImageVersion = 0;
var _=Object.defineProperty;var S=(w,t)=>_(w,"name",{value:t,configurable:!0});const U=[7,...new TextEncoder().encode("service")],Y=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,7,1,96,2,127,124,1,124,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),Q=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,10,1,96,4,127,111,111,111,2,111,127,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),X=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,8,1,96,3,111,111,111,1,111,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0])),Z=new WebAssembly.Module(new Uint8Array([0,97,115,109,1,0,0,0,1,4,1,96,0,0,2,16,1,4,104,111,115,116,...U,0,0,7,11,1,...U,0,0]));class ee{static{S(this,"GreenThreads")}constructor(t){this.owner=t,this.vm=t.vm,this.waiting=new Map,this.running=!1,this.initialized=!1;const e=S(()=>{this.scheduled=!1,this.closed||this.pump()},"dispatch");typeof globalThis.setImmediate=="function"?this.postTask=()=>globalThis.setImmediate(e):typeof MessageChannel=="function"?(this.channel=new MessageChannel,this.channel.port1.onmessage=e,this.postTask=()=>this.channel.port2.postMessage(null)):this.postTask=()=>setTimeout(e,0);const s=new WebAssembly.Instance(Z,{host:{service:new WebAssembly.Suspending(()=>this.suspend())}});this.vm["thread-services"].set(0,s.exports.service),this.run=WebAssembly.promising(this.vm["thread-run"]),this.evaluateSource=WebAssembly.promising(this.vm["evaluate-source"])}startSegment(){this.segment=(this.segment??0)+1,this.running=!0,this.owner.activeStart=performance.now(),this.owner.sleepTime=0}endSegment(){this.owner.activeStart!==null&&(this.owner.runTime+=performance.now()-this.owner.activeStart-this.owner.sleepTime),this.owner.activeStart=null,this.running=!1,this.vm["thread-active"].value=0}flushOutput(){if(!this.owner.onOutput||!this.owner.javascript)return;const t=this.owner.javascript.link(8);t!==null&&this.owner.onOutput(this.owner.javascript.text(t))}suspend(){const t=this.vm["thread-current-id"]();return this.endSegment(),this.flushOutput(),new Promise(e=>{this.waiting.set(t,e),this.schedule()})}close(){this.closed=!0,clearTimeout(this.timer),this.waiting.clear(),this.channel?.port1.close(),this.channel?.port2.close()}schedule(t=0){this.closed||(this.timer!==void 0&&clearTimeout(this.timer),t<=0?this.scheduled||(this.scheduled=!0,this.postTask()):this.timer=setTimeout(()=>{this.timer=void 0,this.closed||this.pump()},Math.min(t,2147483647)))}pump(){if(this.running)return;const t=this.vm["thread-next"]();if(t<0){const s=this.vm["thread-delay"]();s>=0&&this.schedule(s);return}this.vm["thread-enter"](t),this.vm["thread-active"].value=1,this.startSegment();const e=this.waiting.get(t);e?(this.waiting.delete(t),e()):this.run(t).then(()=>{this.endSegment(),this.flushOutput(),this.vm["thread-retire"](t),this.schedule()},s=>{this.endSegment(),this.vm["thread-active"].value=0;const r=this.owner.failure(s);this.vm["thread-failed"](t),this.flushOutput(),this.vm["thread-retire"](t),this.schedule(),this.owner.onThreadError?.(r)})}async evaluate(t,{eof:e=!1}={},s=!1){if(this.closed)throw new Error("The interpreter has been closed.");if(this.main)throw new Error("An evaluation is already running.");if(this.owner.javascript?.depth>0)throw new Error("Cannot start an evaluation inside a Lisp callback.");this.main=!0,this.initialized||(this.vm["thread-save"](),this.initialized=!0),this.vm["thread-enter"](0),this.vm["thread-main-state"](0),this.vm["thread-active"].value=1;const r=this.owner.encoder.encode(t),i=r.length-this.vm.memory.buffer.byteLength;i>0&&this.vm.memory.grow(Math.ceil(i/65536)),new Uint8Array(this.vm.memory.buffer).set(r),this.vm.error.value=0,this.startSegment();try{const n=await this.evaluateSource(s?-1:r.length),o=this.vm["text-status"].value;if(e&&o===1)throw new MiriclError("Incomplete input.",16);return{output:this.owner.text(n),incomplete:o===1,quit:o===2}}catch(n){throw n instanceof MiriclError?n:(this.vm["thread-active"].value=0,this.owner.failure(n))}finally{this.endSegment(),this.vm["thread-save"](),this.vm["thread-main-state"](1),this.vm["thread-active"].value=0,this.main=!1,this.schedule()}}}class te{static{S(this,"WeakHashTables")}constructor(t){this.host=t,this.vm=t.vm,this.tables=new WeakMap,this.iterators=new WeakSet}bridge(t,e,s=null,r=null){return this.vm["weak-hash-bridge"](t,e,s,r)}mode(t){return this.bridge(0,t)}create(t,e){if(typeof WeakRef!="function"||typeof FinalizationRegistry!="function")throw new Error("This JavaScript host does not support weak references.");const s=this.host.text(this.host.link(7,e));if(!["KEY","VALUE"].includes(s))throw new Error("Unsupported weak hash table weakness.");return this.bridge(s==="KEY"?3:4,t),this.state(t),t}state(t){let e=this.tables.get(t);if(e)return e;const s=this.mode(t);if(s!==1&&s!==2)throw new TypeError("Expected a weak hash table.");return this.hasTables=!0,e={mode:s,buckets:new Map,ephemerons:new WeakMap,version:{}},e.registry=new FinalizationRegistry(r=>{r.active=!1,e.version={};const i=e.buckets.get(r.hash);if(!i)return;const n=i.filter(o=>o.active);n.length?e.buckets.set(r.hash,n):e.buckets.delete(r.hash)}),this.tables.set(t,e),e}target(t){return t.weak?t.weak.deref():t.target}pair(t,e){if(!e.active)return;if(!e.weak)return e.pair;const s=e.weak.deref();if(s!==void 0)return t.ephemerons.get(s)?.get(e)}remove(t,e){if(e.active)t.version={};const s=this.target(e);if(e.weak&&s!==void 0){const r=t.ephemerons.get(s);r?.delete(e),r?.size||t.ephemerons.delete(s),t.registry.unregister(e)}e.active=!1,e.pair=void 0,e.target=void 0}find(table, key) {
  const hash = this.bridge(1, table, key);
  // EQUALP can descend into an ordinary table and invoke its callbacks.
  // A comparison is usable only while the same weak backing is current.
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
${r}`)}}class re{static{S(this,"DebuggerStop")}#e;constructor(t,e){this.#e=t,Object.assign(this,e)}get snapshot(){return{...this}}locals(t){const e=this.frames.find(s=>s.id===t);return this.#e.assertDebugStop(this),e?.inspectable?Promise.resolve(e.locals):Promise.reject(new Error("This frame has no interpreter debugging information."))}evaluate(t,e){return this.#e.debugCommand(this,{op:"eval",frame:t,source:e})}invokeRestart(t,{argumentsSource:e=""}={}){return this.#e.debugCommand(this,{op:"restart",frame:t,source:e})}step(t){return this.#e.debugCommand(this,{op:t})}resume(){return this.#e.debugCommand(this,{op:"resume"})}abort(){return this.#e.debugCommand(this,{op:"abort"})}}const N=new TextEncoder().encode("miricl.core");class C{static{S(this,"CoreWriter")}bytes=new Uint8Array(1024);position=0;reserve(t){const e=this.position+t;if(e<=this.bytes.length)return;const s=new Uint8Array(Math.max(e,this.bytes.length*2));s.set(this.bytes),this.bytes=s}append(t){this.reserve(t.length),this.bytes.set(t,this.position),this.position+=t.length}word(t){for(this.reserve(5);t>=128;)this.bytes[this.position++]=t&127|128,t>>>=7;this.bytes[this.position++]=t}wide(t){this.word(t===0n?0:1),t!==0n&&(this.reserve(8),new DataView(this.bytes.buffer).setBigInt64(this.position,t,!0),this.position+=8)}result(){return this.bytes.subarray(0,this.position)}}class ${static{S(this,"CoreReader")}constructor(t){this.bytes=t,this.view=new DataView(t.buffer,t.byteOffset,t.byteLength),this.position=0}take(t){const e=this.position+t;if(e>this.bytes.length)throw new Error("Truncated Miricl image.");const s=this.bytes.subarray(this.position,e);return this.position=e,s}word(){const t=this.bytes[this.position++];if(t<128)return t;if(t===void 0)throw new Error("Truncated Miricl image.");let e=t&127;for(let s=7;s<=28;s+=7){const r=this.bytes[this.position++];if(r===void 0)throw new Error("Truncated Miricl image.");if(s===28&&r>15)throw new Error("Invalid integer in Miricl image.");if(e|=(r&127)<<s,r<128)return e>>>0}throw new Error("Invalid integer in Miricl image.")}wide(){const t=this.word();if(t===0)return 0n;if(t!==1)throw new Error("Invalid numeric field in Miricl image.");if(this.position+8>this.bytes.length)throw new Error("Truncated Miricl image.");const e=this.view.getBigInt64(this.position,!0);return this.position+=8,e}array(t){const e=this.word(),s=t==="i"?this.word():0;if(s>1)throw new Error("Invalid array encoding in Miricl image.");if(e>this.bytes.length-this.position)throw new Error("Invalid array length in Miricl image.");return{length:e,bytes:s?this.take(e):null}}fieldMask(t){const e=this.word();if(e>=2**t)throw new Error("Invalid object field mask in Miricl image.");return e}field(t){return t==="l"||t==="L"?this.wide():this.word()}}function*q(w){const t=new $(w);for(t.take(8);t.position<w.length;){const e=t.position,s=t.word(),r=t.take(t.word());yield{kind:s,payload:r,start:e,end:t.position}}}S(q,"wasmSections");function ie(w){let t,e,s;for(const i of q(w)){if(i.kind!==0)continue;const n=new $(i.payload),o=n.take(n.word());if(!(o.length!==N.length||!o.every((a,d)=>a===N[d]))){if(t)throw new Error("Duplicate Miricl image sections.");t=i.payload.subarray(n.position),{start:e,end:s}=i}}if(!t)return{base:w};const r=new Uint8Array(w.length-(s-e));return r.set(w.subarray(0,e)),r.set(w.subarray(s),e),{base:r,payload:t}}S(ie,"coreImageParts");const D=S(w=>(w<<1^w>>31)>>>0,"coreSigned"),R=S(w=>w>>>1^-(w&1),"coreUnsigned"),O=S(w=>w==="r"||w==="R","coreReference"),ne=S((w,t)=>{if(!t)return w;let e=w-t;return e>1073741823?e-=2147483647:e<-1073741823&&(e+=2147483647),D(e)+1},"coreRelativeId"),z=S((w,t)=>{if(!t)return w;let e=t+R(w-1);return e<=0?e+=2147483647:e>2147483647&&(e-=2147483647),e},"coreAbsoluteId"),F=S(w=>{const t=w?.name;if(!/^\d+$/.test(t)||Number(t)>4294967295)throw new Error("Missing Wasm function index in Miricl image.");return Number(t)},"coreEntryIndex");function P(w){const t=[];let e;for(const[s,r]of Object.entries(w)){const[i,n,o]=s.split(":");i==="core-roots"&&(e={signature:n,read:r}),o&&(i==="core-array"||i==="core-read")&&(t[Number(n)]={type:Number(n),signature:o,array:i==="core-array",read:w[`core-read:${n}`]??r,length:i==="core-array"?r:null,create:w[`core-new:${n}`],set:w[`core-set:${n}`],entry:o.indexOf("e")})}if(!e)throw new Error("This runtime does not support Miricl images.");return{roots:e,types:t}}S(P,"coreLayout");function oe(w,{roots:t,types:e},s){const r=new Map;if(!s?.hasTables)return r;const i=new Set,n=[],o=[];function a(l){l===null||typeof l=="number"||i.has(l)||(i.add(l),n.push(l))}S(a,"enqueue"),t.read().forEach((l,g)=>{O(t.signature[g])&&a(l)});let d=0;function k(){for(;d<n.length;){const l=n[d++],type=w["core-object-type"](l),g=e[type];if(!g)throw new Error("The image contains a thread or a host object that cannot be restored.");if(g.array){if(O(g.signature))for(let x=0;x<g.length(l);x++)a(g.read(l,x))}else{const x=g.read(l),A=type===w["core-hash-table-type"].value&&(x[0]&63)===29&&x[1]<0;A&&o.push({object:l,mode:-x[1],pairs:[...s.entries(l)],kept:new Set});for(let E=0;E<g.signature.length;E++)O(g.signature[E])&&!(A&&(E===5||E===6))&&a(x[E])}}}S(k,"trace"),k();let m;do{m=!1;for(const l of o)for(const g of l.pairs){if(l.kept.has(g))continue;const x=g[l.mode===1?0:1];x!==null&&typeof x!="number"&&!i.has(x)||(l.kept.add(g),a(g[0]),a(g[1]),m=!0)}k()}while(m);for(const l of o){let g=null;for(const[x,A]of l.kept)g=s.host.link(2,s.host.link(2,x,A),g);r.set(l.object,g)}return r}S(oe,"weakImageEntries");function ae(w,t,e){const{roots:s,types:r}=P(w),i=oe(w,{roots:s,types:r},e),n=new C,o=[],a=new Map,d=r.map(()=>new Map);let k=0;function m(E,T,y=0){const I=T*128+y,f=d[E].get(I);if(f!==void 0){n.word(f);return}d[E].set(I,++k),n.word(0),n.word(E),r[E].array||n.word(T),!r[E].array&&T&1&&r[E].signature[0].toLowerCase()==="i"&&n.word(y)}S(m,"writeHeader");function l(E,T,y=0){switch(E.toLowerCase()){case"r":{if(T===null){n.word(0);return}if(typeof T=="number"){n.word(D(T)*2+1);return}let I=a.get(T);I===void 0&&(o.push(T),I=o.length,a.set(T,I)),n.word(ne(I,y)*2);return}case"i":n.word(D(T));return;case"l":n.wide(T);return;case"e":n.word(F(T));return}}S(l,"field"),n.word(coreImageVersion),s.read().forEach((E,T)=>l(s.signature[T],E));const g=n.position;n.append(new Uint8Array(4));for(let E=0;E<o.length;E++){const T=o[E],y=w["core-object-type"](T),I=r[y];if(!I)throw new Error("The image contains a thread or a host object that cannot be restored.");if(I.array){m(y,0);const f=I.length(T);n.word(f);if(y===w["core-vector-type"].value)n.word(w["core-vector-word"](T));if(I.signature==="i"){const h=n.position;n.word(1),n.reserve(f);let c=0;for(;c<f;c++){const p=I.read(T,c);if(p>>>8)break;n.bytes[n.position++]=p}if(c===f)continue;n.position=h,n.word(0)}for(let h=0;h<f;h++)l(I.signature,I.read(T,h),E+1)}else{const f=I.read(T);i.has(T)&&(f[5]=i.get(T),f[6]=null);let h=0;for(let u=0;u<I.signature.length;u++){const v=I.signature[u],b=f[u];(O(v)?b!==null:v==="e"||b!==0&&b!==0n)&&(h+=2**u)}if(I.signature.length>32)throw new Error("Too many object fields in Miricl image layout.");const c=h&1&&I.signature[0].toLowerCase()==="i",p=c?D(f[0]):0;m(y,h,p&127),c&&n.word(p>>>7);for(let u=c?1:0;u<I.signature.length;u++)h&1<<u&&l(I.signature[u],f[u],E+1)}}new DataView(n.bytes.buffer).setUint32(g,o.length,!0);const x=new C;x.word(0),x.word(1+N.length+n.position),x.word(N.length),x.append(N);const A=new Uint8Array(t.length+x.position+n.position);return A.set(t),A.set(x.result(),t.length),A.set(n.result(),t.length+x.position),A}S(ae,"captureCore");function H(w,t){const e=WebAssembly.Module.customSections(w,"miricl.entries"),s=S(l=>{throw new Error(`Invalid native entry metadata: ${l}.`)},"fail");if(!e.length)return WebAssembly.Module.exports(w).some(l=>l.name==="entries"&&l.kind==="table")&&s("missing section for entries table"),null;e.length!==1&&s("duplicate section");const r=new $(new Uint8Array(e[0])),i=S(()=>{const l=r.position,g=r.word();return r.position>l+1&&r.bytes[r.position-1]===0&&s("noncanonical integer"),g},"word");i()!==2&&s("unsupported version");const n=i(),o=r.take(1)[0];(!n||n>t.length)&&s("entry count exceeds module bounds"),o>1&&s("unknown descriptor mode");const a=o?Array.from({length:n},i):new Uint8Array(n);r.position!==r.bytes.length&&s("descriptor extent");let d=0;for(const l of a){const g=l&31,x=l>>>5;if(!g){l&&s("usage without direct entry");continue}g>17&&s("direct arity exceeds sixteen arguments"),x&&x-1>=2**(g-1)&&s("argument usage exceeds arity"),d++}const k=n+d;k>t.length&&s("table size exceeds module bounds");let m;for(const l of q(t)){if(l.kind===8&&s("start function is not permitted"),l.kind!==4)continue;m&&s("duplicate table section");const g=new $(l.payload);(g.word()!==1||g.take(1)[0]!==112||g.word()!==1||g.word()!==k||g.word()!==k||g.position!==g.bytes.length)&&s("expected one fixed funcref table matching the entries"),m=!0}return(!m||WebAssembly.Module.imports(w).some(l=>l.kind==="table"))&&s("entry table must be defined by the module"),WebAssembly.Module.exports(w).some(l=>l.name==="entries"&&l.kind==="table")||s("missing entries table export"),{count:n,size:k,descriptors:a}}S(H,"compactNativeEntries");function ce(w,t,claims){try{if(w.length>1048576)return null;let e=16384;const s=S((y=1)=>{if((e-=y)<0)throw 0},"spend"),r=S(y=>new $(y),"read"),i=S(y=>{const I=y.word();return s(I),I},"count"),n=S(y=>new TextDecoder("utf-8",{fatal:!0}).decode(y.take(i(y))),"text"),o=S(y=>{if(y.position!==y.bytes.length)throw 0},"complete"),a=[],d=[],k=[],m=[],l=new Map;let g=null;for(const{kind:y,payload:I}of q(w)){s();const f=r(I);if(y===1){for(let h=i(f);h--;){const form=f.take(1)[0];if(form!==96){const prefix=form===94&&a.length===0?[127,1]:form===80&&a.length===2?[0,95,3,127,1,109,1,109,1]:form===80&&a.length===3?[0,94,109,1]:form===79&&a.length===4?[1,3,94,109,1]:form===78&&a.length===1?[1,80,0,95,7,127,0,127,1,124,0,99,0,0,109,1,109,1,109,1]:null;if(!prefix||!f.take(prefix.length).every((v,j)=>v===prefix[j]))throw 0;a.push(null);continue}const c=[...f.take(i(f))],p=[...f.take(i(f))];if(![...c,...p].every(u=>[127,126,125,124,112,111,109].includes(u)))throw 0;a.push({parameters:c,results:p})}o(f)}else if(y===2){for(let h=i(f);h--;){const c=n(f),p=n(f),u=f.take(1)[0];if(u===3&&c==="p"){f.take(2);continue}if(u===4&&c==="m"){f.take(1);f.word();continue}if(u!==0)throw 0;d.push({module:c,name:p,type:f.word()})}o(f)}else if(y===3){for(let h=i(f);h--;)k.push(f.word());o(f)}else if(y===7){for(let h=i(f);h--;){const c=n(f),p=f.take(1)[0],u=f.word();p===0&&l.set(c,u)}o(f)}else{if(y===8)throw 0;if(y===9&&t){for(let h=i(f);h--;){const c=f.word();if(c===0&&g===null){if(f.take(3).some((p,u)=>p!==[65,0,11][u]))throw 0;g=[];for(let p=i(f);p--;)g.push(f.word())}else if(c===3){if(f.take(1)[0]!==0)throw 0;for(let p=i(f);p--;)f.word()}else throw 0}o(f)}else if(y===10){for(let h=i(f);h--;)m.push(f.take(f.word()));o(f)}}}if(k.length!==m.length||t&&g?.length!==t.size)return null;const x=S((y,I)=>y&&y.parameters.length===I&&y.parameters.every(f=>f===111)&&y.results.length===1&&y.results[0]===111,"signature"),A=S((y,I)=>{try{if(!Number.isInteger(y)||y<0||y>=d.length+m.length||y<d.length||!x(a[k[y-d.length]],I<=4?5:17))return!1;const f=r(m[y-d.length]);if(f.bytes.length>1024)return!1;const h=[!1,...Array.from({length:I<=4?4:16},(u,v)=>v<I)];for(let u=i(f);u--;){const v=i(f);if(h.length+v>64||f.take(1)[0]!==111)return!1;h.push(...Array(v).fill(!0))}const c=[];let p=!1;for(let u=0;u<256&&f.position<f.bytes.length;u++){s();const v=f.take(1)[0];if(p){if(v===15){if(f.take(1)[0]!==11)return!1}else if(v!==11)return!1;return f.position===f.bytes.length}if(v===32){const b=f.word();if(h[b]!==!0)return!1;c.push(!0)}else if(v===33||v===34){const b=f.word();if(b===0||b>=h.length||!c.length)return!1;h[b]=c.pop(),v===34&&c.push(h[b])}else if(v===26){if(!c.length)return!1;c.pop()}else if(v===208){if(f.take(1)[0]!==111)return!1;c.push(!0)}else if(v===16||v===18){const b=d[f.word()];if(c.length!==1||!c[0]||!b||b.module!=="m"||b.name!=="return1"||!x(a[b.type],1))return!1;p=!0}else return!1}return!1}catch{return!1}},"prove"),E=new Set,T=new Set;if(t){let y=t.count;for(const I of t.descriptors)I&&(A(g[y],(I&31)-1)&&T.add(y),y++)}else for(const[y,I]of l){const f=/^direct-entry(?:[0-9]+)?-([0-9]|1[0-6])$/.exec(y);f&&A(I,Number(f[1]))&&E.add(y)}return{named:E,compact:T,reusableScalar:claims?.filter(claim=>proveReusableScalar(claim,d,a,k,m))}}catch{return null}}S(ce,"nativeDirectProofs");function V(w,t,e,s){if(!w)return null;const r=t.exports.entries;if(!(r instanceof WebAssembly.Table)||r.length!==w.size)throw new Error("Invalid native entry metadata: exported table does not match its layout.");const i=[],n=[],signatures=w.descriptors.filter(a=>a).map(a=>(a&31)<=5?1:2);for(let a=0;a<r.length;a++){const d=r.get(a);if(typeof d!="function"||!e["native-entry-valid"](d,a<w.count?0:signatures[a-w.count]))throw new Error(`Invalid native entry metadata: entry ${a} has the wrong function signature.`);i.push(d)}let o=w.count;for(const a of w.descriptors)n.push(a?{certified:s?.compact.has(o)??!1,entry:i[o++],arity:(a&31)-1,usage:a>>>5?(a>>>5)-1:void 0}:null);return{functions:i.slice(0,w.count),direct:n}}S(V,"bindCompactNativeEntries");
// A scalar entry can share the boxed definition only when both final wrappers
// invoke that very entry with the same closure and checked transport.
function proveReusableScalar(claim, imports, types, functionTypes, bodies) {
  const {packet, boxed, raw, arity, arguments: argumentsCode, result} = claim;
  const signature = (type, parameters, result) => type?.parameters.length === parameters.length &&
    parameters.every((value, i) => value === type.parameters[i]) &&
    type.results.join() === result.join();
  const direct = [111, 111, 111, 111, 111];
  const tuple = [126, 127, 111], object = [111];
  const unpacked = [126, 126, 126, 126, 127];
  for (let argument = argumentsCode; argument; argument >>>= 3)
    if ((argument & 7) === 7) return null;
  const defined = (index, parameters, result) => Number.isInteger(index) && index >= imports.length &&
    signature(types[functionTypes[index - imports.length]], parameters, result);
  if (arity > 4 || result < 1 || result > 4 || argumentsCode >= 2 ** (arity * 3) ||
      !defined(packet, [111, 111], object) ||
      !defined(boxed, direct, object) || !defined(raw, [...direct, ...unpacked], tuple))
    return null;
  const body = index => new $(bodies[index - imports.length]);
  const bytes = (reader, ...expected) => expected.every(value => reader.take(1)[0] === value);
  const call = (reader, name, parameters, result) => {
    if (!bytes(reader, 16)) return false;
    const imported = imports[reader.word()];
    return imported?.module === "m" && imported.name === name &&
      signature(types[imported.type], parameters, result);
  };
  try {
    const wrapper = body(boxed);
    if (!bytes(wrapper, 0, 32, 0, 32, 1, 32, 2, 32, 3, 32, 4, 32, 1, 32, 2, 32, 3, 32, 4, 65) ||
        wrapper.word() !== argumentsCode || (wrapper.bytes[wrapper.position - 1] & 64) ||
        !call(wrapper, "scalar-unpack", [111, 111, 111, 111, 127], unpacked) ||
        !bytes(wrapper, 16) || wrapper.word() !== raw || !bytes(wrapper, 65, result) ||
        !call(wrapper, "scalar-box", [...tuple, 127], object) || !call(wrapper, "return1", object, object) ||
        !bytes(wrapper, 11) || wrapper.position !== wrapper.bytes.length) return null;
    const entry = body(packet);
    if (!bytes(entry, 0, 32, 1, 65, arity, 65, arity, 16)) return null;
    const check = imports[entry.word()], checkType = check && types[check.type];
    if (check?.module !== "m" || check.name !== "check-arguments" ||
        !signature(checkType, [111, 127, 127], []) || !bytes(entry, 32, 0)) return false;
    for (let index = 0; index < 4; ++index) {
      if (index < arity) {
        if (!bytes(entry, 32, 1, 65, index) || !call(entry, "argument", [111, 127], object))
          return false;
      } else if (!bytes(entry, 208, 111)) return false;
    }
    if (!bytes(entry, 18) || entry.word() !== boxed || !bytes(entry, 11) ||
        entry.position !== entry.bytes.length) return false;
    claim.omittable = 0;
    const kindOf = parameter => argumentsCode >>> (3 * (parameter - 1)) & 7;
    const packedKinds = (reader, left, right) => bytes(reader, 65) &&
      reader.word() === ((left << 2) | (right << 5)) &&
      !(reader.bytes[reader.position - 1] & 64) && bytes(reader, 106);
    const floatTransport = reader =>
      call(reader, "float-transport", [127, 127, 127, 126, 111, 111, 126, 127], tuple);
    const numericKind = parameter => [1, 3, 4, 5, 6].includes(kindOf(parameter));
    const permit = (checked, used) => {
      // Only these complete bodies also prove the method context is unused.
      for (let parameter = 2; parameter <= arity; ++parameter)
        if (!used.includes(parameter) && kindOf(parameter) === 0)
          checked |= 1 << (parameter - 1);
      claim.omittable = checked & ~1;
    };
    const worker = body(raw);
    const identity = worker.bytes[2];
    // The identity body forwards exactly one argument and its checked bits.
    // Its boxed operand is used only as the miss result.
    if (identity >= 2 && identity <= arity) {
      const kind = kindOf(identity);
      if (kind && (kind >= 5 ? 1 : kind) === result &&
          worker.bytes.length === (result === 1 ? 18 : 21) &&
          bytes(worker, 0, 32, identity, 33, 0, 32, identity + 4, 32, 9,
            65, 1 << (identity - 1), 113, 65, 0, 71) &&
          (result === 1 || bytes(worker, 65, result, 108)) &&
          bytes(worker, 32, 0, 11) && worker.position === worker.bytes.length) {
        permit(1 << (identity - 1), [identity]);
        return true;
      }
    }
    if (result >= 3 && worker.bytes[0] === 3) {
      // Verify the entire ordered two-operation body. The only consumers of
      // boxed arguments are the matching checked transports, which can
      // reconstruct all omitted operands even on an arithmetic miss.
      const chain = body(raw);
      const small = opcode => bytes(chain, opcode) ? chain.take(1)[0] : -1;
      const header = kind => {
        const op = small(65), precision = small(65);
        return op >= 0 && op <= 2 && (precision === 3 || precision === 4) &&
          (!kind || precision === kind) && bytes(chain, 65, 0) ? precision : 0;
      };
      const argument = () => {
        const parameter = small(32);
        return parameter >= 1 && parameter <= arity ? parameter : 0;
      };
      const status = parameter => bytes(chain, 32, 9, 65, 1 << (parameter - 1), 113, 65, 0, 71);
      const transport = (leftKind, rightKind) =>
        bytes(chain, 65, 2, 108, 106) && packedKinds(chain, leftKind, rightKind) && floatTransport(chain);
      if (!bytes(chain, 3, 1, 126, 1, 127, 1, 111)) return true;
      const precision = header(), leftBits = small(32), left = argument(), middle = argument();
      if (!precision || !left || !middle || leftBits !== left + 4 ||
          !bytes(chain, 32, middle + 4) || !status(left) || !status(middle) ||
          !transport(kindOf(left), kindOf(middle)) ||
          !bytes(chain, 33, 12, 33, 11, 33, 10) || !header(result) ||
          !bytes(chain, 32, 10, 32, 12)) return true;
      const right = argument(), used = [left, middle, right];
      if (!right || !used.every(numericKind) ||
          !bytes(chain, 32, right + 4, 32, 11) || !status(right) ||
          !transport(precision, kindOf(right)) || !bytes(chain, 33, 12, 65, result, 108, 32, 12, 11) ||
          chain.position !== chain.bytes.length) return true;
      permit(used.reduce((mask, parameter) => mask | 1 << (parameter - 1), 0), used);
      return true;
    }
    if (result >= 3 && worker.bytes.length >= 36) {
      // A complete arithmetic body may observe its operands solely through
      // the checked transport. Parameter 1 (the method context) is unused.
      const arithmetic = body(raw);
      if (!bytes(arithmetic, 0, 65) || arithmetic.take(1)[0] > 2 ||
          !bytes(arithmetic, 65, result, 65, 0, 32)) return true;
      const leftBits = arithmetic.take(1)[0];
      if (!bytes(arithmetic, 32)) return true;
      const left = arithmetic.take(1)[0];
      if (!bytes(arithmetic, 32)) return true;
      const right = arithmetic.take(1)[0];
      if (left < 2 || left > arity || right < 2 || right > arity ||
          !numericKind(left) || !numericKind(right) ||
          leftBits !== left + 4 || !bytes(arithmetic, 32, right + 4, 32, 9, 65, 1 << (left - 1), 113, 65, 0, 71,
            32, 9, 65, 1 << (right - 1), 113, 65, 0, 71, 65, 2, 108, 106) ||
          !packedKinds(arithmetic, kindOf(left), kindOf(right)) || !floatTransport(arithmetic) ||
          !bytes(arithmetic, 33, 0, 65, result, 108, 32, 0, 11) || arithmetic.position !== arithmetic.bytes.length)
        return true;
      const used = [left, right];
      permit((1 << (left - 1)) | (1 << (right - 1)), used);
    }
    return true;
  } catch {
    return null;
  }
}

function reusableScalarClaims(module) {
  const sections = WebAssembly.Module.customSections(module, "miricl.scalars");
  if (sections.length !== 1) return null;
  try {
    const reader = new $(new Uint8Array(sections[0]));
    const count = reader.word();
    if (count > 4096 || count > (reader.bytes.length - reader.position) / 6) return null;
    const claims = Array.from({length: count}, () => ({
      packet: reader.word(), boxed: reader.word(), raw: reader.word(),
      arity: reader.word(), arguments: reader.word(), result: reader.word(),
    }));
    return reader.position === reader.bytes.length ? claims : null;
  } catch {
    return null;
  }
}

function scalarEntryBindings(vm, proofs, entries) {
  const packets = new Map();
  for (const {packet, boxed, raw, arity, arguments: argumentsCode, result, omittable} of proofs ?? [])
    packets.set(entries.get(packet), {boxed: entries.get(boxed), raw: entries.get(raw), arity,
      argumentsCode: argumentsCode | omittable << 12, result});
  if (!packets.size || !vm["core-native-register-scalar"]) return null;
  const types = P(vm).types;
  return object => {
    const layout = types[vm["core-object-type"](object)];
    if (layout?.entry >= 0) {
      const proof = packets.get(layout.read(object)[layout.entry]);
      if (proof) restoreReusableScalar(vm, types, object, layout, proof);
    }
  };
}

function restoreReusableScalar(vm, types, object, layout, proof) {
  const values = layout.read(object);
  const direct = values[layout.entry + 2];
  if (direct === null || direct === undefined) return;
  const code = types[vm["core-object-type"](direct)];
  if (code?.entry >= 0 && code.read(direct)[code.entry] === proof.boxed)
    vm["core-native-register-scalar"](object, proof.raw, proof.arity, proof.argumentsCode, proof.result);
}

function instantiateNative(module, bytes, vm, imports) {
  const descriptors = WebAssembly.Module.imports(module);
  // WebAssembly ref.eq accepts eqref operands. Compare the actual exported
  // Wasm functions here, preserving identity across every module instance.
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
          if (type !== 3 || name !== ["epoch", "active"][slot] ||
              section.take(1)[0] !== [0x7e, 0x7f][slot]) fail("unexpected poll global");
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
        if ((type === 3 && target < 2) || (type === 0 && target === tokenIndex)) {
          fail("re-export of poll state or token");
        }
      }
    }
    if (section.position !== payload.length) fail("unexpected section data");
  }
  if (offsets.length !== 2 || tokenIndex === -1) fail("incomplete poll imports");

  const epoch = vm["poll-epoch-base"], active = vm["thread-active"];
  const token = vm["poll-epoch-token"];
  if (!epoch || !active || !token) {
    return new WebAssembly.Instance(module, {...imports, p: {epoch: 0n, active: 1}});
  }

  // The Wasm validator proved the original globals are never written. Keep
  // those bytes for saved images and bind live state only to this instance.
  const promoted = bytes.slice();
  for (const offset of offsets) promoted[offset] = 1;
  return new WebAssembly.Instance(new WebAssembly.Module(promoted), {
    ...imports, p: {epoch, active},
    m: {__proto__: null, ...imports.m, "poll-token": token},
  });
}

function exposeNativeEntries(bytes, indices) {
  for (const {kind, payload, start, end} of q(bytes)) {
    if (kind !== 7) continue;
    const reader = new $(payload), count = reader.word(), section = new C();
    section.word(count + indices.size);
    section.append(payload.subarray(reader.position));
    for (const index of indices) {
      const name = new TextEncoder().encode(`core-entry-${index}`);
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
  const compact = H(module, bytes);
  const claims = reusableScalarClaims(module);
  // Restore needs structural entry checks and any scalar grants. Ordinary
  // direct-entry certificates remain transient and need no restore pass.
  const proofs = requested && !claims ? null : ce(bytes, compact, claims);
  let scalars = proofs?.reusableScalar;
  if (!requested?.size && !scalars?.length) {
    const instance = instantiateNative(module, bytes, vm, imports);
    return {instance, entries: V(compact, instance, vm, proofs), proofs};
  }
  let grant;
  const indices = new Set(requested);
  for (const {packet, boxed, raw} of scalars ?? []) {
    indices.add(packet);
    indices.add(boxed);
    indices.add(raw);
  }
  if (indices.size) {
    const exposed = exposeNativeEntries(bytes, indices);
    try {
      module = new WebAssembly.Module(exposed);
      bytes = exposed;
    } catch (error) {
      // A collision with an optional proof's temporary export supplies no grant.
      scalars = null;
      indices.clear();
      if (requested?.size) {
        bytes = exposeNativeEntries(bytes, requested);
        module = new WebAssembly.Module(bytes);
        for (const index of requested) indices.add(index);
      }
    }
  }
  if (scalars?.length && imports.m["attach-scalar"]) {
    const attach = imports.m["attach-scalar"];
    imports = {...imports, m: {...imports.m, "attach-scalar": (owner, boxed) => {
      const result = attach(owner, boxed);
      grant?.(result);
      return result;
    }}};
  }
  const instance = instantiateNative(module, bytes, vm, imports);
  const bindings = new Map([...indices].map(index => [index, instance.exports[`core-entry-${index}`]]));
  grant = scalarEntryBindings(vm, scalars, bindings);
  return {instance, entries: V(compact, instance, vm, proofs), proofs, grant, bindings};
}

function he(vm, bytes, requested, imports) {
  const {bindings, grant} = loadNativeInstance(new WebAssembly.Module(bytes), bytes, vm, imports, requested);
  bindings.grant = grant;
  return bindings;
}
function le(w,t,e){
  const hashTableType = w["core-hash-table-type"]?.value;
  const scanType = w["core-strong-hash-scan-type"]?.value;
  const{roots:s,types:r}=P(w),i=new $(t),n=S((h,c,p)=>{const{signature:u,entry:v}=h;if(v>=0&&!(c&1<<v))throw new Error("Missing native entry in Miricl image.");return{...h,prefix:p,defaults:Array.from(u,b=>b==="l"||b==="L"?0n:0),slots:Array.from(u,(b,M)=>M).filter(b=>c&1<<b),immutable:Array.from(u,(b,M)=>M).filter(M=>u[M]===u[M].toLowerCase()),mutable:Array.from(u,(b,M)=>M).filter(M=>u[M]!==u[M].toLowerCase()),references:Array.from(u,(b,M)=>M).filter(M=>u[M]==="r")}},"descriptor"),o=S((h,c)=>{if(h>33554431)throw new Error("Invalid scalar field in Miricl image.");return h*128+c},"scalar"),a=S(({signature:h,defaults:c,slots:p,prefix:u},v=0)=>{const b=c.slice();for(const M of p){let j=i.field(h[M]);O(h[M])&&j&&!(j&1)&&(j=z(j>>>1,v)*2),b[M]=j}return u!==void 0&&(b[0]=o(b[0],u)),b},"fields");if(i.word()!==coreImageVersion)throw new Error("Unsupported Miricl image format.");const d=a(n(s,4294967295)),k=i.take(4),m=new DataView(k.buffer,k.byteOffset,4).getUint32(0,!0);if(m>t.length-i.position)throw new Error("Invalid object count in Miricl image.");const incoming = new Uint8Array(m + 1);
  const l=new Uint32Array(m+1),g=new Uint32Array(m+1),x=[null],A=new Array(m+1),E=new Map;for(let h=1;h<=m;h++){let c=i.word();if(!c){const u=r[i.word()];if(!u)throw new Error("Invalid object type in Miricl image.");const v=u.array?0:i.fieldMask(u.signature.length),b=!u.array&&v&1&&u.signature[0].toLowerCase()==="i"?i.word():void 0;if(b>127)throw new Error("Invalid scalar prefix in Miricl image.");c=x.length,x.push(n(u,v,b))}const p=x[c];if(!p)throw new Error("Invalid object header in Miricl image.");if(g[h]=c,l[h]=i.position,p.array){const{length:u,bytes:v}=i.array(p.signature);const word=p.type===w["core-vector-type"].value?i.word():0;if(!v)for(let b=0;b<u;b++)i.field(p.signature);A[h]=p.create(u);if(word)w["core-set-vector-word"](A[h],word)}else if(p.entry>=0){const u=a(p,h),v=u[3];E.has(v)||E.set(v,new Set),E.get(v).add(u[p.entry])}else for(const u of p.slots){const v=i.field(p.signature[u]);u===0&&p.prefix!==void 0&&o(v,p.prefix)}}if(i.position!==t.length)throw new Error("Unexpected data after Miricl image.");
  const [functionIndexType, functionSlotsType, functionPagesType, ...functionRoots] =
    w["core-function-binding-layout"]();
  const type = w["core-object-type"];
  const functionIndex = r[functionIndexType];
  const liveIndex = s.read()[functionRoots[0]];
  const [liveSlots, livePages] = functionIndex.read(liveIndex);
  // The writer uses the first matching WasmGC type, which can have a
  // different layout ID from the declaration used by the typed setters.
  const indexType = type(liveIndex), slotsType = type(liveSlots), pagesType = type(livePages);
  const storageType = reference => reference && !(reference & 1) ? x[g[reference >>> 1]]?.type : -1;
  const isSlots = id => id === slotsType || id === functionSlotsType;
  const isPages = id => id === pagesType || id === functionPagesType;
  // Check typed storage edges before invoking the generated GC constructors
  // and setters. Struct fields are absolute here, and array edges are relative.
  for (let index = 1; index <= m; index++) {
    const layout = x[g[index]];
    if (layout.type === indexType || layout.type === functionIndexType) {
      i.position = l[index];
      const [dense, pages] = a(layout, index);
      if (!isSlots(storageType(dense)) || !isPages(storageType(pages)))
        throw new Error(`Invalid symbol index storage at object ${index} in Miricl image.`);
    } else if (isPages(layout.type)) {
      i.position = l[index];
      const {length} = i.array(layout.signature);
      for (let slot = 0; slot < length; slot++) {
        const reference = i.field(layout.signature);
        if (reference && ((reference & 1) ||
            !isSlots(storageType(z(reference >>> 1, index) * 2))))
          throw new Error(`Invalid symbol index page ${slot} at object ${index} in Miricl image.`);
      }
    }
  }
  for(const[h,c]of E)if(h===0){const p=new Map;for(const u of["core-compiler-functions","core-frontend-functions"]){const v=w[u];for(let b=0;v&&b<v.length;b++){const M=v.get(b);p.set(F(M),M)}}E.set(h,p)}else{const p=h>>>1;if(h&1||p>m||!x[g[p]].array||x[g[p]].signature!=="i")throw new Error("Invalid native code reference in Miricl image.");i.position=l[p];const u=i.array("i");if(!u.bytes)throw new Error("Native code must use packed byte storage in Miricl image.");E.set(h,he(w,u.bytes,c,e))}function T(h,c,p,u=0,count=true){
  if(O(h)){
    if(c===0)return null;
    if(c&1)return R(c>>>1);
    const index = z(c >>> 1, u), v = A[index];
    if(v===void 0)throw new Error("Invalid object reference in Miricl image.");
    if (count && incoming[index] < 3) incoming[index]++;
    return v;
  }if(h==="i"||h==="I")return R(c);if(h==="e"){const v=E.get(p[3])?.get(c);if(!v)throw new Error("Invalid native entry in Miricl image.");return v}return c}S(T,"field");const y=new Uint8Array(m+1),I=[];for(let h=1;h<=m;h++)if(A[h]===void 0)for(I.push(h);I.length;){const c=I.at(-1),p=x[g[c]];y[c]=1,i.position=l[c];const u=a(p,c);let v=0;for(const M of p.references){const j=u[M];if(j!==0&&!(j&1)&&A[j>>>1]===void 0){if(v=j>>>1,v>m||y[v])throw new Error("Invalid immutable reference in Miricl image.");break}}if(v){I.push(v);continue}const b=[];for(const M of p.immutable)b.push(T(p.signature[M],u[M],u,0,p.type!==scanType||(M!==1&&M!==2)));A[c]=p.create(...b),y[c]=0,I.pop()}for(let h=1;h<=m;h++){const c=x[g[h]],p=A[h];if(i.position=l[h],c.array){const{length:u,bytes:v}=i.array(c.signature);if(c.type===w["core-vector-type"].value)i.word();if(v)for(let b=0;b<u;b++)c.set(p,b,v[b]);else for(let b=0;b<u;b++)c.set(p,b,T(c.signature,i.field(c.signature),void 0,h))}else{const u=a(c,h),v=[];for(const b of c.mutable)v.push(T(c.signature[b],u[b]));c.set(p,...v)}}
  const packedType = w["core-packed-type"].value;
  const blocksType = w["core-blocks-type"].value;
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
    // The scalar prefix contains the serialized tag. The layout ID also
    // selects physical hash tables with corrupted or absent tags.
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
      if (!claim) privateStorage.set(ref, {table, index, descriptor: position % 6 === 0, edges: 1});
      else throw new Error(`Invalid hash table at object ${index} in Miricl image: shared private storage.`);
    }
  }
  // Resolve each displacement edge once, including chains sharing a suffix.
  // A target can have shrunk since the view was made. Access checks its live extent.
  for (let header of targets.keys()) {
    const seen = new Set();
    while (targets.has(header)) {
      if (seen.has(header)) throw new Error("Cyclic array displacement in Miricl image.");
      seen.add(header);
      header = targets.get(header);
    }
    for (const view of seen) targets.delete(view);
  }
  const roots = d.map((value, index) => T(s.signature[index], value));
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
        (backing.has(A[index]) && incoming[index] !== 1)) {
      throw new Error(`Invalid packed vector storage ownership at object ${index} in Miricl image.`);
    }
    const claim = privateStorage.get(A[index]);
    if (claim && incoming[index] !== claim.edges) {
      throw new Error(`Invalid hash table at object ${claim.index} in Miricl image: aliased private storage.`);
    }
    const binding = bindingStorage.get(A[index]);
    if (binding && incoming[index] !== 1) {
      throw new Error(`Aliased ${binding} binding storage at object ${index} in Miricl image.`);
    }
    const layout = x[g[index]];
    if (layout.type === scanType) {
      // This immutable edge was skipped above. A live cursor may share its
      // owner's descriptor. A stale cursor holds an unclaimed descriptor.
      const [owner, storage, source] = layout.read(A[index]);
      for (const root of [storage, source]) {
        const claim = privateStorage.get(root);
        if (owners.has(root) || backing.has(root) || bindingStorage.has(root) ||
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
  if ([...E.values()].some(entries => entries.grant)) {
    for (let index = 1; index <= m; index++) {
      const layout = x[g[index]];
      if (layout.entry < 0) continue;
      i.position = l[index];
      E.get(a(layout, index)[3])?.grant?.(A[index]);
    }
  }
  return weakTables;
}
S(le,"restoreCore");
class Miricl{constructor(t,{imports:e={},onOutput:s,onThreadError:r,onDebugger:i}={},n){this.vm=t.exports;const o=Object.create(null);o.m=Object.create(null);for(const[m,l]of Object.entries(this.vm))m.startsWith("native-")&&(o.m[m.slice(7)]=l);this.onOutput=s,this.onThreadError=r,this.onDebugger=i,this.debugSessions=new Map,this.encoder=new TextEncoder,this.decoder=new TextDecoder("utf-8",{fatal:!0}),this.realOrigin=performance.now(),this.runTime=0,this.activeStart=null,this.sleepTime=0;const a=globalThis.process?.cpuUsage;if(this.cpuUsage=a&&(()=>{const{user:m,system:l}=a();return(m+l)/1e3}),this.cpuOrigin=this.cpuUsage?.()??0,this.vm["host-services"]){const m=new WebAssembly.Instance(Y,{host:{service:S((l,g)=>this.hostService(l,g),"service")}});this.vm["host-services"].set(0,m.exports.service)}this.vm.initialize();const d=n?le(this.vm,new Uint8Array(n),o):[];if(this.vm["native-services"]){this.nativeModules=new WeakMap;const m=new WebAssembly.Instance(X,{host:{service:S((l,g,x)=>{const A=this.vm["javascript-depth"].value;this.vm["javascript-depth"].value=A+1;try{const E=this.vm["native-code-storage"](l);let T=this.nativeModules.get(E);if(!T){const[c,p]=this.vm["native-code-bytes"](l),u=new Uint8Array(this.vm.memory.buffer,c,p).slice(),v=new WebAssembly.Module(u);T=loadNativeInstance(v,u,this.vm,o);T.length=p;T.code=this.vm["core-native-code"]?.(E,c,p)??null,this.nativeModules.set(E,T)}const y=this.vm["native-code-entry"](l),I=y<0?"entry":`entry${y}`;if(T.entries&&(!Number.isInteger(y)||y<0||y>=T.entries.functions.length))throw new Error(`Invalid native entry metadata: requested entry ${y} is outside the table.`);const f=T.entries?T.entries.functions[y]:T.instance.exports[I];if(typeof f!="function")throw new Error(`Missing native entry ${I}.`);let h=this.vm["core-native-function"](f,g,x,T.length,T.code);if(T.entries){const c=T.entries.direct[y];if(c){const p=c.certified?"core-native-attach-certified-root":"native-attach-direct-root";h=this.vm[p](h,c.entry,c.arity),c.usage!==void 0&&(h=this.vm["native-set-argument-usage"](h,c.usage))}T.grant?.(h);return h}for(let c=0;c<=16;c++){const p=`direct-${I}-${c}`,u=T.instance.exports[p];if(u){const v=T.proofs?.named.has(p)?"core-native-attach-certified-root":"native-attach-direct-root";h=this.vm[v](h,u,c);const b=T.instance.exports[`argument-usage-${I}`]?.value;typeof b=="number"&&(h=this.vm["native-set-argument-usage"](h,b));break}}T.grant?.(h);return h}catch(E){if(E instanceof WebAssembly.Exception)throw E;if(this.javascript)return this.vm["native-module-error"](this.javascript.makeText(String(E.message).slice(0,1024)));throw E}finally{this.vm["javascript-depth"].value=A}},"service")}});this.vm["native-services"].set(0,m.exports.service)}if(i!==void 0&&typeof i!="function")throw new TypeError("onDebugger must be a function.");const k=i?{miriclDebugger:{stop:S((m,l)=>this.debugStopped(m,l),"stop"),close:S(m=>this.debugClosed(m),"close")}}:{};this.vm["javascript-services"]&&(this.javascript=new se(this,{...e,...k,miriclCore:{saveImage:S(m=>{try{return this.mountFile(m,this.saveImage()),""}catch(l){return l.message}},"saveImage")}}));for(const{table:m,entries:l}of d)this.javascript.weakHashTables.restore(m,l);if(this.vm["thread-services"]&&typeof WebAssembly.Suspending=="function"&&(this.threads=new ee(this)),i&&this.threads&&this.vm["debugger-connected"]&&(this.vm["debugger-connected"].value=1),this.vm["seed-random"]){const m=globalThis.crypto.getRandomValues(new Uint32Array(4));this.vm["seed-random"](...m)}}static async decompress(t){const e=ArrayBuffer.isView(t)?new Uint8Array(t.buffer,t.byteOffset,t.byteLength):new Uint8Array(t);return e[0]!==31||e[1]!==139?e:new Uint8Array(await new Response(new Blob([e]).stream().pipeThrough(new DecompressionStream("gzip"))).arrayBuffer())}static async instantiate(t,e){const s=Object.prototype.toString.call(t)==="[object WebAssembly.Module]",r=s?WebAssembly.Module.customSections(t,"miricl.core"):[];if(r.length>1)throw new Error("Duplicate Miricl image sections.");const{base:i,payload:n}=s?{base:t,payload:r[0]}:ie(await Miricl.decompress(t)),o=await WebAssembly.instantiate(i),a=new Miricl(o.instance??o,e,n);if(!s&&a.vm["core-object-type"]&&(a.imageBase=i),e?.dev){let d;try{
const {DevRepl} = await import('./dev-repl.mjs');
if(e.dev===!0||e.dev.filesystem!==!1){
const {DevFilesystem} = await import('./dev-filesystem.mjs');
d=new DevFilesystem(a,e.dev.filesystem??!0)}a.dev=new DevRepl(a,e.dev),a.dev.filesystem=d}catch(k){throw d?.close(),a.close(),k}}if(n)try{const{output:d}=a.vm["core-restart"]?a.threads?await a.threads.evaluate("",{},!0):a.evaluate("",{},!0):await a.evaluateAsync("(miricl-core::%restart-image)",{eof:!0});d&&a.onOutput?.(d)}catch(d){throw a.close(),d}return a}saveImage(){if(!this.imageBase)throw new Error("Saving a Miricl image requires the original Wasm bytes.");if(!this.vm["core-checkpoint-safe"]())throw new Error("Saving a Miricl image requires a single Lisp thread.");return ae(this.vm,this.imageBase,this.javascript?.weakHashTables)}failure(t){const e=this.vm.error.value,s=this.text(this.vm["text-output-length"].value);!e&&this.vm["capture-backtrace"]&&this.vm["capture-backtrace"](),this.vm.unwind();const r=e?this.text(this.vm["format-error"]()):t.message;let i="";if(this.vm["format-backtrace"])try{i=this.text(this.vm["format-backtrace"]())}catch{this.vm.unwind()}return new MiriclError(r,e,s,i,t)}hostService(t,e){switch(t){case 0:return Date.now()/1e3+2208988800;case 1:return performance.now()-this.realOrigin;case 2:return this.cpuUsage?this.cpuUsage()-this.cpuOrigin:this.runTime+(this.activeStart===null?0:performance.now()-this.activeStart-this.sleepTime);case 3:{this.sleepBuffer??=new Int32Array(typeof SharedArrayBuffer=="function"?new SharedArrayBuffer(4):new WebAssembly.Memory({initial:1,maximum:1,shared:!0}).buffer);const s=performance.now();try{Atomics.wait(this.sleepBuffer,0,0,e)}catch{return-1}return this.sleepTime+=performance.now()-s,0}default:return-1}}text(t){return this.decoder.decode(new Uint8Array(this.vm.memory.buffer,0,t))}mountFile(t,e){if(typeof t!="string")throw new TypeError("mountFile expects a string path.");const s=S(r=>`"${r.replace(/["\\]/g,"\\$&")}"`,"string");if(e instanceof ArrayBuffer||ArrayBuffer.isView(e)){const r=e instanceof ArrayBuffer?new Uint8Array(e):new Uint8Array(e.buffer,e.byteOffset,e.byteLength),i=this.vm["filesystem-services"]?.get(0);this.vm["filesystem-services"]?.set(0,null);try{if(this.vm["filesystem-mount"]&&this.javascript){const n=this.javascript.makeText(t),o=this.vm["javascript-buffer"](r.length);return new Uint8Array(this.vm.memory.buffer,o,r.length).set(r),this.vm["filesystem-mount"](n,r.length),{output:"",incomplete:!1,quit:!1}}return this.evaluate(`(cl:progn
          (cl:with-open-file (stream ${s(t)} :direction :output
              :element-type '(cl:unsigned-byte 8) :if-exists :supersede)
            (cl:write-sequence '#(${r.join(" ")}) stream)) (cl:values))`,{eof:!0})}catch(n){throw n instanceof MiriclError?n:this.failure(n)}finally{this.vm["filesystem-services"]?.set(0,i??null)}}if(typeof e!="string")throw new TypeError("mountFile expects UTF-8 text or a byte buffer.");return this.evaluate(`(cl::register-source-file ${s(t)} ${s(e)})`,{eof:!0})}async readFile(t){if(typeof t!="string")throw new TypeError("readFile expects a string path.");if(this.vm["filesystem-local-data"]&&this.javascript)try{const[r,i]=this.vm["filesystem-local-data"](this.javascript.makeText(t));if(r>=0)return new Uint8Array(this.vm.memory.buffer,r,i).slice()}catch(r){throw this.failure(r)}const e=`"${t.replace(/["\\]/g,"\\$&")}"`,{output:s}=await this.evaluateAsync(`(cl:with-open-file
        (stream ${e} :element-type '(cl:unsigned-byte 8))
      (cl:let ((bytes (cl:make-array (cl:file-length stream)
                                    :element-type '(cl:unsigned-byte 8))))
        (cl:read-sequence bytes stream)
        (cl:write-string (cl:map 'cl:string (cl:function cl:code-char) bytes))
        (cl:values)))`,{eof:!0});return Uint8Array.from(s,r=>r.charCodeAt(0))}debugStopped(t,e){const[s,r,i,n,o,a,d,k,m,l,g,x,A,E,T,y]=t,I=new Map,f=m.split(`
`).flatMap(u=>{const v=/^\s*(\d+): (.*)$/.exec(u);if(!v)return[];const b=Number(v[1]),M=l.findIndex(W=>W[0]===b),j=l[M];return j&&I.set(b,M),[{id:b,name:v[2],inspectable:!!j,form:j?.[2]??null,locals:j?.[3].map(([W,L])=>({name:W,value:L}))??[]}]});l.forEach(([u,v,b,M],j)=>{f.some(W=>W.id===u)||(I.set(u,j),f.push({id:u,name:v,inspectable:!0,form:b,locals:M.map(([W,L])=>({name:W,value:L}))}))});const h=A?{values:E,output:T,...y?{error:y}:{}}:null,c=new re(this,{sessionId:s,stopId:r,threadId:i,threadName:n,level:o,parentSessionId:a||null,condition:{type:d,message:k},backtrace:m,frames:f,restarts:g.map(([u,v],b)=>({id:b,name:u,description:v})),canStep:x,result:h}),p=this.debugSessions.get(s);this.debugSessions.set(s,{stop:c,reply:e,indices:I}),p?.pending&&A&&(y?p.pending.reject(new Error(y)):p.pending.resolve({values:E,output:T})),queueMicrotask(()=>this.onDebugger?.({type:"stopped",stop:c}))}debugClosed(t){const e=this.debugSessions.get(t);if(!e)return;this.debugSessions.delete(t),e.pending?.op==="eval"?e.pending.reject(new Error("Debugger evaluation was interrupted.")):e.pending?.resolve();const{threadId:s,level:r,parentSessionId:i}=e.stop;queueMicrotask(()=>this.onDebugger?.({type:"closed",sessionId:t,threadId:s,level:r,parentSessionId:i}))}debuggerSessions(){return[...this.debugSessions.values()].map(t=>t.stop)}assertDebugStop(t){const e=this.debugSessions.get(t.sessionId);if(!e||e.stop.stopId!==t.stopId||e.stop.threadId!==t.threadId)throw new Error("This debugger stop is no longer active.");if(!e.reply||[...this.debugSessions.values()].some(s=>s.stop.parentSessionId===t.sessionId))throw new Error("This debugger session is busy or suspended by a nested debugger.");return e}async debugCommand(t,{op:e,frame:s=0,source:r=""}){const i=this.assertDebugStop(t);if(!["eval","restart","abort","into","over","out","resume"].includes(e))throw new TypeError("Unknown debugger command.");if(!Number.isSafeInteger(s)||s<0||typeof r!="string")throw new TypeError("Debugger commands require a nonnegative frame index and a source string.");if(["into","over","out","resume"].includes(e)&&!t.canStep)throw new Error("This stop cannot resume without invoking an available restart.");if(e==="eval"){if(!i.indices.has(s))throw new Error("This frame has no interpreter debugging information.");s=i.indices.get(s)}if(e==="restart"&&!t.restarts.some(d=>d.id===s))throw new Error("This restart does not exist at this stop.");const n=i.reply,o=`"${r.replace(/["\\]/g,"\\$&")}"`,a=new Promise((d,k)=>{i.pending={resolve:d,reject:k,op:e}});i.reply=null;try{n(`(:${e} ${s} ${o})`),this.threads.schedule()}catch(d){i.pending.reject(d)}return a}close(){for(const t of this.debugSessions.values())t.pending?.reject(new Error("The interpreter was closed."));this.debugSessions.clear(),this.dev?.close(),this.threads?.close()}evaluateAsync(t,e){return this.threads?this.threads.evaluate(t,e):Promise.resolve(this.evaluate(t,e))}evaluate(t,{eof:e=!1}={},s=!1){if(this.javascript?.depth>0)throw new Error("Use a Lisp callback to reenter an active interpreter.");if(this.threads?.main)throw new Error("An asynchronous evaluation is already running.");this.threads?.initialized&&this.vm["thread-enter"](0),this.vm["thread-active"]&&(this.vm["thread-active"].value=0);const r=this.encoder.encode(t),i=r.length-this.vm.memory.buffer.byteLength;i>0&&this.vm.memory.grow(Math.ceil(i/65536)),new Uint8Array(this.vm.memory.buffer).set(r),this.vm.error.value=0;let n;this.activeStart=performance.now(),this.sleepTime=0;try{n=this.vm["evaluate-source"](s?-1:r.length)}catch(a){throw this.failure(a)}finally{this.runTime+=performance.now()-this.activeStart-this.sleepTime,this.activeStart=null,this.threads?.initialized&&this.vm["thread-save"]()}const o=this.vm["text-status"].value;if(e&&o===1)throw new MiriclError("Incomplete input.",16);return{output:this.text(n),incomplete:o===1,quit:o===2}}}
export {Miricl,MiriclError};
