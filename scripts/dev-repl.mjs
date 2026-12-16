class DevRepl{constructor(e,s=!0){if(s===!0&&(s={}),!s||typeof s!="object")throw new TypeError("dev must be true or a configuration object.");if(this.url=new URL(s.url??"ws://127.0.0.1:4006/repl"),!["ws:","wss:"].includes(this.url.protocol))throw new TypeError("The development REPL URL must use ws: or wss:.");if(this.delay=s.reconnectDelay??500,!Number.isFinite(this.delay)||this.delay<0)throw new TypeError("reconnectDelay must be a nonnegative number.");this.readLine=s.readLine,this.onStatus=s.onStatus,this.interpreter=e,this.encoder=new TextEncoder,this.closed=!1,this.evaluate=e.evaluateAsync,this.evaluations=Promise.resolve(),this.queuedEvaluate=(...r)=>{const i=this.evaluations.then(()=>(this.filesystem?.refresh(),this.evaluate.call(e,...r)));return this.evaluations=i.catch(()=>{}),i},this.output=e.onOutput,this.threadError=e.onThreadError,this.forwardOutput=r=>{this.send(r),this.output?.(r)},this.forwardThreadError=r=>{this.send(this.errorText(r)),this.threadError?.(r)},e.evaluateAsync=this.queuedEvaluate,e.onOutput=this.forwardOutput,e.onThreadError=this.forwardThreadError,this.connect()}status(e){this.state=e,this.onStatus?.(e)}connect(){if(this.closed)return;this.status("connecting");let e;try{e=new WebSocket(this.url)}catch{this.retry();return}this.socket=e,e.binaryType="arraybuffer";const s={socket:e,decoder:new TextDecoder("utf-8",{fatal:!0}),firstLine:true,lines:"",source:"",queuedBytes:0,queue:Promise.resolve()};e.onopen=()=>{this.socket===e&&this.status("connected")},e.onmessage=({data:r})=>{if(typeof r=="string"&&(r=this.encoder.encode(r)),s.queuedBytes+=r.byteLength,s.queuedBytes>1048576){e.close(1009,"Input queue full");return}s.queue=s.queue.then(async()=>{if(this.closed||this.socket!==e||e.readyState!==WebSocket.OPEN)return;s.lines+=s.decoder.decode(r,{stream:!0}),s.queuedBytes-=r.byteLength;let i;for(;(i=s.lines.indexOf(`
`))!==-1;){const line = s.lines.slice(0, i + 1);
s.lines = s.lines.slice(i + 1);
if (line.length + s.source.length > 1048576) throw new Error("REPL input exceeds 1 MiB.");
try {
  if (this.readLine) {
    //~ The guest language owns incomplete forms and prints its namespace prompt.
    const result = await this.readLine(line.replace(/\r?\n$/u, ""), s.firstLine);
    s.firstLine = false;
    this.send(result.output, e);
  } else {
    if (!s.source && line.trim() === ",details") {
      this.send((s.trace || "No previous error trace.") + "\nmiricl> ", e);
      continue;
    }
    s.trace = "";
    if (!s.source) this.submission = (this.submission ?? 0) + 1;
    s.source += line;
    const result = await this.interpreter.evaluateAsync(s.source,
      {source: "<dev-" + this.submission + ">", revision: this.submission});
    this.send(result.output, e);
    if (result.quit) { this.close(4000); return; }
    if (!result.incomplete) s.source = "";
    this.send(result.incomplete ? "...> " : "miricl> ", e);
  }
} catch (error) {
  s.source = "";
  s.trace = this.safe(error.backtrace);
  this.send(this.errorText(error), e);
  if (this.readLine) { e.close(1011, "REPL evaluation failed"); return; }
  this.send("miricl> ", e);
}
if(this.closed||this.socket!==e||e.readyState!==WebSocket.OPEN)return}if(s.lines.length+s.source.length>1048576)throw new Error("REPL input exceeds 1 MiB.")}).catch(i=>{this.send(this.errorText(i),e),e.close(1007,"Invalid input")})},e.onerror=()=>{},e.onclose=()=>{this.socket===e&&this.retry()}}retry(){this.closed||(this.status("disconnected"),this.timer=setTimeout(()=>this.connect(),this.delay))}send(e,s=this.socket){if(!e||this.closed||s!==this.socket||s?.readyState!==WebSocket.OPEN)return;const r=this.encoder.encode(e);for(let i=0;i<r.length;i+=16384){if(s.bufferedAmount>1048576){s.close(1009,"Output queue full");return}s.send(r.subarray(i,i+16384))}}
safe(text) {
  return String(text ?? "").replace(/[\x00-\x09\x0b-\x1f\x7f-\x9f\u061c\u200e\u200f\u2028-\u202e\u2066-\u2069]/gu,
    c => "\\u" + c.charCodeAt(0).toString(16).padStart(4, "0"));
}
errorText(e) {
  return (e.output ?? "") + this.safe(e.diagnostic?.text ? e.diagnostic.text + "\n" :
    "Error: " + e.message + "\n" + (e.backtrace ?? ""));
}
close(e=1e3){if(this.closed)return;this.closed=!0,this.filesystem?.close(),clearTimeout(this.timer),this.socket?.close(e);const s=this.interpreter;s.evaluateAsync===this.queuedEvaluate&&(s.evaluateAsync=this.evaluate),s.onOutput===this.forwardOutput&&(s.onOutput=this.output),s.onThreadError===this.forwardThreadError&&(s.onThreadError=this.threadError),this.status("closed")}}
export {DevRepl};
