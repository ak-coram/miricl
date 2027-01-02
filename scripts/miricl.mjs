// Browser and Node adapter. Lisp reading, evaluation and printing run in Wasm.
// An exported, typed import wrapper can be placed in the core's service table.
// This leaves the core import-free and lets other hosts install native services.
import {javascriptInspection} from './javascript-inspection.mjs';

const i32 = 0x7f, f64 = 0x7c, externref = 0x6f, funcref = 0x70;
function hostBridge(parameters, results) {
  const service = [7, ...new TextEncoder().encode('service')];
  // All section lengths and counts in these signatures fit in one byte.
  const signature = [1, 0x60, parameters.length, ...parameters, results.length, ...results];
  return new WebAssembly.Module(new Uint8Array([
    0,97,115,109,1,0,0,0,
    1,signature.length,...signature,
    2,16,1,4,104,111,115,116,...service,0,0,
    7,11,1,...service,0,0,
  ]));
}
const serviceBridge = hostBridge([i32, f64], [f64]);
const javascriptBridge = hostBridge([i32, externref, externref, externref, i32], [externref]);
const rawBridge = hostBridge([i32, i32, externref, externref, externref, externref, externref, i32], [externref]);
const typeCodes = {__proto__: null, undefined: 0, object: 1, boolean: 2, number: 3,
  bigint: 4, string: 5, symbol: 6, function: 7};
const testBridge = new WebAssembly.Instance(hostBridge([i32, externref, externref], [i32]), {
  host: {service: (op, a, b) => op === 48 ? a === b : typeCodes[typeof a]}
}).exports.service;
const waitBridge = hostBridge([externref, externref], [externref]);
const nativeCompilerBridge = hostBridge([externref, externref, externref], [externref]);

// JSPI preserves the evaluator's native Wasm stack while the common scheduler
// runs another Lisp thread. No Lisp objects leave this WebAssembly instance.
const threadBridge = hostBridge([], []);
const guestSave = Symbol();

class GreenThreads {
  constructor(owner) {
    this.owner = owner;
    this.vm = owner.vm;
    this.waiting = new Map();
    this.providers = new Set();
    this.wakes = [];
    this.running = false;
    this.initialized = false;
    this.resume = () => { this.scheduled = false; if (!this.closed) this.pump(); };
    const dispatch = () => {
      // Only a host task replenishes this budget. A coarse or frozen
      // clock must not let a chain of yields starve input and timers.
      this.until = performance.now() + 1;
      this.handoffs = 31;
      this.resume();
    };
    if (typeof globalThis.setImmediate === 'function') {
      this.postTask = () => globalThis.setImmediate(dispatch);
    } else if (typeof MessageChannel === 'function') {
      this.channel = new MessageChannel();
      this.channel.port1.onmessage = dispatch;
      this.postTask = () => this.channel.port2.postMessage(null);
    } else {
      this.postTask = () => setTimeout(dispatch, 0);
    }
    const bridge = new WebAssembly.Instance(threadBridge, {
      host: {service: new WebAssembly.Suspending(() => this.suspend())}
    });
    this.vm['thread-services'].set(0, bridge.exports.service);
    const eager = new WebAssembly.Instance(threadBridge, {host: {
      service: () => this.begin(this.vm['thread-current-id'](), this.prefixJob)
    }});
    this.vm['javascript-prefix-services'].set(0, eager.exports.service);
    this.run = WebAssembly.promising(this.vm['thread-run']);
    this.evaluateSource = WebAssembly.promising(this.vm['evaluate-source']);
  }
  startSegment() {
    this.segment = (this.segment ?? 0) + 1;
    this.running = true;
    this.owner.activeStart = performance.now();
    this.owner.sleepTime = 0;
  }
  endSegment() {
    if (this.owner.activeStart !== null)
      this.owner.runTime += performance.now() - this.owner.activeStart - this.owner.sleepTime;
    this.owner.activeStart = null;
    this.running = false;
    // Direct host exports (for example file transfers) have no promising
    // entry. Only the scheduler's next running Wasm segment may yield.
    this.vm['thread-active'].value = 0;
  }
  flushOutput() {
    if (!this.owner.onOutput || !this.owner.javascript) return;
    const output = this.owner.javascript.link(8);
    if (output !== null) this.owner.onOutput(this.owner.javascript.text(output));
  }
  suspend() {
    const id = this.vm['thread-current-id']();
    if (!this.prefixJob) {
      this.endSegment();
      this.flushOutput();
    }
    if (this.owner.closed) throw Error('The interpreter was closed.');
    const pending = Promise.withResolvers();
    this.waiting.set(id, pending);
    this.schedule(0, !this.prefixJob);
    return pending.promise;
  }
  wake(token) {
    if (this.owner.closed) return;
    this.wakes.push(token);
    this.schedule();
  }
  close() {
    this.closed = true;
    clearTimeout(this.timer);
    // A suspended JSPI stack can keep the entire VM alive. Reject the
    // suspending import so each stack unwinds out of Wasm without running
    // another Lisp instruction. Only Lisp transfers use the guest tag.
    for (const pending of this.waiting.values()) pending.reject(Error('The interpreter was closed.'));
    this.wakes.length = 0;
    this.waiting.clear();
    for (const provider of [...this.providers].reverse()) provider.close();
    this.providers.clear();
    this.channel?.port1.close();
    this.channel?.port2.close();
  }
  schedule(delay = 0, handoff = false) {
    if (this.closed) return;
    if (this.timer !== undefined) clearTimeout(this.timer);
    if (delay <= 0) {
      if (this.scheduled) return;
      this.scheduled = true;
      // JSPI must finish suspending before the next stack can run.
      if (handoff && this.handoffs > 0 && performance.now() < this.until) {
        this.handoffs--;
        queueMicrotask(this.resume);
      } else this.postTask();
    } else {
      this.timer = setTimeout(() => { this.timer = undefined; if (!this.closed) this.pump(); }, Math.min(delay, 2147483647));
    }
  }
  pump() {
    if (this.running || this.owner.closed) return;
    for (const token of this.wakes) this.vm['thread-wake'](token);
    this.wakes.length = 0;
    this.owner.javascript?.dispatch();
    const id = this.vm['thread-next']();
    if (id < 0) {
      const delay = this.vm['thread-delay']();
      if (delay >= 0) this.schedule(delay);
      return;
    }
    this.vm['thread-enter'](id);
    this.vm['thread-active'].value = 1;
    this.startSegment();
    const pending = this.waiting.get(id);
    if (pending) {
      this.waiting.delete(id);
      pending.resolve();
    } else this.begin(id);
  }
  begin(id, job) {
    const run = this.run(id);
    // JSPI executes synchronously until suspension. An immediate child
    // that finishes without suspending never owns the parent's segment.
    const inline = job && !this.waiting.has(id);
    const finish = error => {
      if (this.owner.closed) return;
      if (!inline) this.endSegment();
      let failure;
      if (error && inline) {
        this.owner.javascript.jobs.delete(job);
        job.reject(error);
      } else if (error) {
        failure = this.owner.failure(error);
        this.vm['thread-failed'](id);
      }
      if (!inline) this.flushOutput();
      this.vm['thread-retire'](id);
      this.owner.javascript?.retired(id);
      this.schedule();
      if (failure) this.owner.onThreadError?.(failure);
    };
    run.then(() => finish(), error => finish(error));
  }
  async evaluate(source, options = {}, restart = false) {
    if (this.owner.closed) throw new Error("The interpreter has been closed.");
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
        const result = await this.evaluateSource(restart ? -1 : length);
        if (this.owner.closed) throw Error('The interpreter was closed.');
        return this.owner.evaluationResult(result);
      } catch (error) {
        if (this.owner.closed) throw Error('The interpreter was closed.');
        this.vm["thread-active"].value = 0;
        throw error instanceof MiriclError ? error : this.owner.failure(error);
      } finally { if (!this.closed) this.endSegment(); }
    } finally {
      this.main = false;
      if (!this.closed) {
        this.vm["thread-save"]();
        this.vm["thread-main-state"](1);
        this.vm["thread-active"].value = 0;
        this.schedule();
      }
    }
  }
}

// Weak entries retain their payload through an ephemeron keyed by the weak
// target. In particular, a value-to-key cycle must not keep a weak key alive.
class WeakHashTables {
  constructor(host) {
    this.host = host;
    this.vm = host.vm;
    this.tables = new WeakMap();
    this.iterators = new WeakSet();
  }
  bridge(op, table, left = null, right = null) {
    return this.vm['weak-hash-bridge'](op, table, left, right);
  }
  mode(table) { return this.bridge(0, table); }
  create(table, weakness) {
    if (typeof WeakRef !== 'function' || typeof FinalizationRegistry !== 'function')
      throw new Error('This JavaScript host does not support weak references.');
    const name = this.host.text(this.host.link(7, weakness));
    if (!['KEY', 'VALUE'].includes(name)) throw new Error('Unsupported weak hash table weakness.');
    this.bridge(name === 'KEY' ? 3 : 4, table);
    this.state(table);
    return table;
  }
  state(table) {
    let state = this.tables.get(table);
    if (state) return state;
    const mode = this.mode(table);
    if (mode !== 1 && mode !== 2) throw new TypeError('Expected a weak hash table.');
    this.hasTables = true;
    state = {mode, buckets: new Map(), ephemerons: new WeakMap(), version: {}};
    state.registry = new FinalizationRegistry(record => {
      record.active = false;
      state.version = {};
      const bucket = state.buckets.get(record.hash);
      if (!bucket) return;
      const remaining = bucket.filter(item => item.active);
      if (remaining.length) state.buckets.set(record.hash, remaining);
      else state.buckets.delete(record.hash);
    });
    this.tables.set(table, state);
    return state;
  }
  target(record) { return record.weak ? record.weak.deref() : record.target; }
  pair(state, record) {
    if (!record.active) return;
    if (!record.weak) return record.pair;
    const target = record.weak.deref();
    if (target === undefined) return;
    return state.ephemerons.get(target)?.get(record);
  }
  remove(state, record) {
    if (record.active) state.version = {};
    const target = this.target(record);
    if (record.weak && target !== undefined) {
      const entries = state.ephemerons.get(target);
      entries?.delete(record);
      if (!entries?.size) state.ephemerons.delete(target);
      state.registry.unregister(record);
    }
    record.active = false;
    record.pair = undefined;
    record.target = undefined;
  }
  find(table, key) {
    const hash = this.bridge(1, table, key);
    // EQUALP can descend into an ordinary table and invoke its callbacks.
    // A comparison is usable only while the same weak backing is current.
    retry: for (;;) {
      const state = this.state(table);
      const bucket = state.buckets.get(hash);
      if (bucket) for (const record of bucket) {
        // A live weak key can read its own entry without a WeakRef dereference.
        // Keep the ordinary scan for collisions, including EQUALP callbacks.
        const hit = bucket.length === 1 && state.mode === 1 && record.active && record.weak
          && state.ephemerons.get(key)?.get(record);
        const pair = hit || this.pair(state, record);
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
  }
  set(table, key, value) {
    const found = this.find(table, key), {state, hash} = found;
    let record = found.record;
    if (record) {key = found.pair[0]; this.remove(state, record);}
    else {
      record = {hash};
      const bucket = state.buckets.get(hash) ?? [];
      bucket.push(record); state.buckets.set(hash, bucket);
    }
    const target = state.mode === 1 ? key : value;
    const pair = [key, value];
    state.version = {};
    record.active = true;
    if (target !== null && (typeof target === 'object' || typeof target === 'function')) {
      record.weak = new WeakRef(target);
      let entries = state.ephemerons.get(target);
      if (!entries) state.ephemerons.set(target, entries = new Map());
      entries.set(record, pair);
      state.registry.register(target, record, record);
    } else {
      // NIL and immediate Wasm integers cannot be weakly collected.
      record.weak = undefined; record.target = target; record.pair = pair;
    }
    return value;
  }
  delete(table, key) {
    const {state, record, hash} = this.find(table, key);
    if (!record) return false;
    this.remove(state, record);
    const remaining = state.buckets.get(hash).filter(item => item.active);
    if (remaining.length) state.buckets.set(hash, remaining); else state.buckets.delete(hash);
    return true;
  }
  clear(table) {
    const state = this.state(table);
    for (const bucket of state.buckets.values()) for (const record of bucket) this.remove(state, record);
    state.version = {};
    state.buckets.clear();
    return table;
  }
  *entries(table) {
    const state = this.state(table);
    for (const bucket of state.buckets.values()) for (const record of bucket) {
      const pair = this.pair(state, record);
      if (pair) yield pair;
    }
  }
  count(table) {
    const state = this.state(table);
    let count = 0;
    for (const [hash, bucket] of state.buckets) {
      const live = [];
      for (const record of bucket) {
        if (this.pair(state, record)) {live.push(record); count++;}
        else this.remove(state, record);
      }
      if (live.length) state.buckets.set(hash, live); else state.buckets.delete(hash);
    }
    return count;
  }
  list(table) {
    let list = null;
    for (const [key, value] of this.entries(table))
      list = this.host.link(2, this.host.link(2, key, value), list);
    return list;
  }
  iterator(table) {
    const state = this.state(table);
    // Snapshot metadata, rather than keys or values, so an iterator doesn't
    // turn all its unvisited entries into strong references.
    const iterator = {state, records: [...state.buckets.values()].flat(), index: 0};
    this.iterators.add(iterator);
    return this.host.wrap(iterator);
  }
  next(value) {
    const iterator = this.host.unwrap(value);
    if (!this.iterators.has(iterator)) throw new TypeError('Expected a weak hash table iterator.');
    while (iterator.index < iterator.records.length) {
      const pair = this.pair(iterator.state, iterator.records[iterator.index++]);
      if (pair) return this.host.link(2, pair[0], pair[1]);
    }
    return null;
  }
  restore(table, entries) {
    for (let scan = entries; scan !== null; scan = this.host.link(1, scan)) {
      const entry = this.host.link(0, scan);
      this.set(table, this.host.link(0, entry), this.host.link(1, entry));
    }
    this.bridge(5, table);
  }
}

// Node can identify proxies before inspecting them. Browsers cannot in
// general. Restrict editor queries to descriptors, tolerate inaccessible
// objects, and bound the walk even for a synthetic prototype chain.
const builtin = globalThis.process?.getBuiltinModule;
let utilTypes;
const nodeTypes = () => utilTypes ??= builtin('node:util').types;
const isProxy = value => builtin && nodeTypes().isProxy(value);
function* prototypes(value) {
  for (let depth = 0; value != null && depth < 32 && !isProxy(value); depth++) {
    yield value;
    value = Object.getPrototypeOf(value);
  }
}

function reflectPath(value, path, describe, entry) {
  if (path.length > 64) return;
  for (const [index, name] of path.entries()) {
    let descriptor;
    if (entry) {
      if (!entry.exports.has(name) || isProxy(value)) return;
      const source = name === 'default' ? value : entry.commonJS ?? value;
      descriptor = Object.getOwnPropertyDescriptor(source, name);
    } else {
      for (const object of prototypes(value)) {
        descriptor = Object.getOwnPropertyDescriptor(object, name);
        if (descriptor) break;
      }
    }
    if (!descriptor) return;
    const data = Object.hasOwn(descriptor, 'value');
    if (describe && index === path.length - 1) {
      const {kind, signature, documentation, source} = entry?.exports.get(name) ?? Object.create(null);
      return [kind ?? (data ? typeof descriptor.value : 'unknown'), signature, documentation, source];
    }
    if (!data) return;
    value = descriptor.value;
    entry = undefined;
  }
  if (entry) return [...entry.exports.keys()].sort();
  const names = new Set();
  for (const object of prototypes(value)) {
    for (const name of Object.getOwnPropertyNames(object)) {
      if (name.length <= 4096 && name.isWellFormed()) names.add(name);
      if (names.size >= 4096) return [...names].sort();
    }
  }
  return [...names].sort();
}

// Keep native ESM bindings live. For CommonJS and builtins, the entire
// module.exports is the default export. Forward other enumerable names to
// the original object, so neither loading nor help needs to invoke a getter.
function nodeModule(value) {
  const esm = nodeTypes().isModuleNamespaceObject(value);
  const namespace = esm ? value : Object.create(null);
  const names = new Map(), metadata = Object.create(null);
  if (!esm) {
    Object.defineProperty(namespace, 'default', {value, enumerable: true});
    names.set('default', metadata);
  }
  if (value != null && ['object', 'function'].includes(typeof value) && !isProxy(value)) {
    for (const name of Object.keys(value)) {
      if (names.has(name)) continue;
      if (!name.isWellFormed()) throw new TypeError('Invalid JavaScript export name.');
      if (!esm) Object.defineProperty(namespace, name, {get: () => value[name], enumerable: true});
      names.set(name, metadata);
    }
  }
  return {namespace, exports: names, commonJS: esm ? undefined : value};
}

// Complete direct dependencies only. Reading the project's own manifest
// and checking installed files needs no resolution hooks or package code.
function nodeModuleNames(project, names) {
  for (const name of builtin('node:module').builtinModules)
    names.add(name.startsWith('node:') ? name : 'node:' + name);
  const fs = builtin('node:fs'), path = builtin('node:path');
  const manifest = path.join(project, 'package.json');
  try {
    if (!fs.statSync(manifest, {throwIfNoEntry: false})?.isFile()) return;
    const data = JSON.parse(fs.readFileSync(manifest, 'utf8'));
    for (const key of ['dependencies', 'devDependencies', 'peerDependencies', 'optionalDependencies']) {
      if (!data || !Object.hasOwn(data, key)) continue;
      const dependencies = data[key];
      if (!dependencies || typeof dependencies !== 'object' || Array.isArray(dependencies)) continue;
      for (const name of Object.keys(dependencies)) {
        if (name.length > 214 || !/^(?:@[a-z0-9][\w.-]*\/)?[a-z0-9][\w.-]*$/iu.test(name)) continue;
        if (fs.statSync(path.join(project, 'node_modules', name, 'package.json'), {throwIfNoEntry: false})?.isFile())
          names.add(name);
      }
    }
  } catch {
    // Missing, unreadable or incomplete manifests leave other candidates usable.
  }
}

const callJS = Function.prototype.call.bind(Function.prototype.call);
const applyJS = Reflect.apply, constructJS = Reflect.construct;
const codePointAt = Function.prototype.call.bind(String.prototype.codePointAt);
const fromCodePoint = String.fromCodePoint;
// The raw development adapter and engines that leave the string imports
// unresolved use the linear-memory bridge. The packaged helper has no
// host imports when JS string built-ins are enabled.
function compileStringModule(bytes) {
  if (!bytes) return;
  const module = new WebAssembly.Module(new Uint8Array(bytes), {builtins: ['js-string']});
  if (!WebAssembly.Module.imports(module).length) return module;
}
const stringModule = compileStringModule(import.meta.miriclStringModule);
function stringReader() {
  if (!stringModule) return;
  // Node inlines individual code-unit reads. The bulk entry avoids a
  // per-character engine call in browsers which do not inline them.
  const {direct, bulk} = new WebAssembly.Instance(stringModule, {}).exports;
  return builtin ? direct : bulk;
}
const resolvePromise = Promise.resolve.bind(Promise);
const isTransfer = Function.prototype.call.bind(WebAssembly.Exception.prototype.is);

// Keep the observer outside the host. A forever-pending promise may keep
// the cell, but after detach it has no path to a VM through the reaction.
async function observePromise(promise, cell) {
  try { cell.value = await promise; cell.status = 0; }
  catch (error) { cell.value = error; cell.status = 1; }
  for (const wait of cell.waiters) wait.driver.wake(wait.token);
}

// Only the revocable gate and an opaque key escape into retained listeners.
function makeListener(gate, key, async) {
  return function (...args) {
    const host = gate.target;
    if (!host || host.owner.closed) {
      const error = Error('The interpreter was closed.');
      if (async) return Promise.reject(error);
      throw error;
    }
    const entry = host.listeners.get(key);
    if (async) return host.enqueue(entry, this, args);
    return host.enter(entry, this, args);
  };
}

// The bridge retains GC references directly. No integer object registry or
// finalization protocol is needed, including for retained Lisp callbacks.
class JavaScriptHost {
  #codePoints = [];
  #readString = stringReader();
  #inspection = javascriptInspection(isProxy, error => isTransfer(error, this.vm['native-transfer']));
  #printers = new WeakMap();
  #prettyDocuments = new WeakMap();
  #inspectors = new Map();
  #nativeTypes;
  #linkedEntries;

  get depth() { return this.vm['javascript-depth'].value; }
  set depth(value) { this.vm['javascript-depth'].value = value; }

  constructor(owner, imports, modules, moduleDirectory) {
    this.owner = owner;
    this.vm = owner.vm;
    this.imports = imports;
    this.modules = modules;
    this.moduleDirectory = moduleDirectory;
    this.weakHashTables = new WeakHashTables(this);
    this.depth = 0;
    this.void = Symbol('void');
    this.null = this.link(4);
    this.undefined = this.link(5);
    this.true = this.link(6);
    this.vm['javascript-undefined'].value = undefined;
    const bridge = new WebAssembly.Instance(javascriptBridge, {host: {service: this.invoke.bind(this)}});
    this.vm['javascript-services'].set(0, bridge.exports.service);
    const raw = new WebAssembly.Instance(rawBridge, {host: {service: this.raw.bind(this)}});
    this.vm['javascript-raw-services'].set(0, raw.exports.service);
    this.vm['javascript-tests'].set(0, testBridge);
    const wait = new WebAssembly.Instance(waitBridge, {host: {service: this.wait.bind(this)}});
    this.vm['javascript-waits'].set(0, wait.exports.service);
  }

  link(op, a = null, b = null) { return this.vm['javascript-link'](op, a, b); }
  kind(value) { return this.vm['javascript-info'](0, value); }
  wrap(value) { return this.vm['javascript-wrap'](value); }
  unwrap(value) { return this.vm['javascript-unwrap'](value); }
  bool(value) { return this.vm['javascript-make'](0, value ? 1 : 0, 0, 0); }
  number(value) { return this.vm['javascript-make'](1, 0, 0, value); }

  // CURSOR can be unaligned and memory can grow during either reservation.
  // Refresh the view after each Wasm call and read the current scratch contents.
  view() {
    const buffer = this.vm.memory.buffer;
    if (this.words?.buffer !== buffer) this.words = new DataView(buffer);
    return this.words;
  }

  text(value) {
    const [start, length] = this.vm['javascript-data'](value);
    if (!length) return '';
    const view = this.view();
    // Short strings fit in a single packed block. Pass the words directly.
    if (length <= 4) {
      const a = view.getUint32(start, true);
      if (length === 1) return fromCodePoint(a);
      const b = view.getUint32(start + 4, true);
      if (length === 2) return fromCodePoint(a, b);
      const c = view.getUint32(start + 8, true);
      if (length === 3) return fromCodePoint(a, b, c);
      return fromCodePoint(a, b, c, view.getUint32(start + 12, true));
    }
    // Fill one bounded argument list per VM. Only the captured intrinsics
    // consume these numbers, synchronously, before returning to user code.
    const codes = this.#codePoints;
    let result = '';
    for (let i = 0; i < length;) {
      const count = Math.min(4096, length - i);
      for (let j = 0; j < count; ++j, ++i) codes[j] = view.getUint32(start + i * 4, true);
      if (codes.length > count) codes.length = count;
      result += applyJS(fromCodePoint, undefined, codes);
    }
    return result;
  }

  reserveWords(length) {
    if (length > 0x3fffffff) throw new RangeError('JavaScript conversion is too large.');
    return this.vm['javascript-buffer'](length * 4);
  }

  textViaMemory(value) {
    // UTF-16 length bounds the scalar count. Write directly into scratch.
    // Wasm checks the scalars while copying them into the packed string.
    const start = this.reserveWords(value.length), view = this.view();
    let length = 0;
    for (let i = 0; i < value.length;) {
      const code = codePointAt(value, i);
      view.setUint32(start + length++ * 4, code, true);
      i += code > 0xffff ? 2 : 1;
    }
    const text = this.vm['javascript-make'](2, 0, length, 0);
    if (text !== null) return text;
    return value.search(/[\uD800-\uDFFF]/u);
  }

  makeText(value, guest = false) {
    // Both converters return a packed string or the offending UTF-16
    // index. A TypeError thrown by user JS is a separate condition.
    const text = this.#readString ? this.#readString(value) : this.textViaMemory(value);
    if (text === null) throw new RangeError('JavaScript conversion is too large.');
    if (typeof text !== 'number') return text;
    const error = new TypeError('JavaScript string contains an unpaired surrogate at index ' + text + '.');
    if (!guest) throw error;
    this.vm['javascript-status'].value = 3;
    return error;
  }

  makeInteger(value) {
    const sign = value < 0n ? -1 : value > 0n ? 1 : 0;
    let magnitude = value < 0n ? -value : value;
    const digits = [];
    do { digits.push(Number(magnitude & 32767n)); magnitude >>= 15n; } while (magnitude);
    const start = this.reserveWords(digits.length), view = this.view();
    for (let i = 0; i < digits.length; i++) view.setUint32(start + i * 4, digits[i], true);
    return this.vm['javascript-make'](3, sign, digits.length, 0);
  }

  integer(value) {
    const [start, length] = this.vm['javascript-data'](value), view = this.view();
    let result = 0n;
    for (let i = length; i > 0; i--) result = (result << 15n) | BigInt(view.getUint32(start + (i - 1) * 4, true));
    return this.vm['javascript-info'](2, value) < 0 ? -result : result;
  }

  toJS(value) {
    // Wasm i31 references already arrive as exact signed numbers. Boxed
    // integers still need the full digit conversion and safe-integer check.
    if (typeof value === 'number' && Object.is(value, (value << 1) >> 1)) return value;
    if (value === null) return false;
    if (value === this.true) return true;
    if (value === this.null) return null;
    if (value === this.undefined) return undefined;
    const kind = this.kind(value);
    switch (kind) {
      case 47: return this.unwrap(value);
      case 1: {
        const integer = this.integer(value);
        return integer >= -9007199254740991n && integer <= 9007199254740991n ? Number(integer) : integer;
      }
      case 2: case 3: case 4: return this.vm['javascript-info'](1, value);
      case 10: case 35: {
        // General/displaced character arrays use the runtime's STRING-CONTENTS.
        if (kind === 35 && !this.vm['javascript-info'](3, value))
          throw new TypeError('Convert arrays explicitly with js:array.');
        return this.text(value);
      }
      default: throw new TypeError('Expected a JavaScript value, string, real, boolean, or JS null/undefined sentinel.');
    }
  }

  fromJS(value, original) {
    if (value === null) return this.null;
    switch (typeof value) {
      case 'undefined': return this.undefined;
      case 'boolean': return this.bool(value);
      case 'number': return this.number(value);
      case 'bigint': return this.makeInteger(value);
      case 'string': return this.makeText(value, true);
      default: return original ?? this.wrap(value);
    }
  }

  rawValue(value) {
    if (value === this.null) return null;
    if (value === this.undefined) return undefined;
    if (this.kind(value) === 47) return this.unwrap(value);
    throw new TypeError('Expected a JS value.');
  }

  raw(op, count, fn, receiver, x, y, z, depth) {
    try {
      if (op === 41) return fn[receiver];
      if (op === 42) { fn[receiver] = x; return; }
      if (op === 43) {
        switch (count) {
          case 0: return new fn();
          case 1: return new fn(x);
          case 2: return new fn(x, y);
          case 3: return new fn(x, y, z);
          default: return constructJS(fn, this.list(x, value => this.rawValue(value)));
        }
      }
      let value;
      switch (count) {
        case 0: value = callJS(fn, receiver); break;
        case 1: value = callJS(fn, receiver, x); break;
        case 2: value = callJS(fn, receiver, x, y); break;
        case 3: value = callJS(fn, receiver, x, y, z); break;
        default: value = applyJS(fn, receiver, this.list(x, value => this.rawValue(value)));
      }
      return op === 44 ? this.observe(value) : value;
    } catch (error) { return this.thrown(error, depth); }
  }

  // Conversion codes are fixed by JS-FFI::%CONVERSION.
  box(type, value) {
    const tag = this.kind(value);
    switch (type) {
      case 0:
        if (value === null || value === this.true) return value !== null;
        break;
      case 1:
        if (tag === 3 || tag === 4) return this.toJS(value);
        if (tag === 1) {
          const integer = this.toJS(value);
          if (typeof integer === 'number') return integer;
          const n = Number(integer);
          if (Number.isFinite(n) && BigInt(n) === integer) return n;
        }
        break;
      case 2:
        if (tag === 1) return BigInt(this.toJS(value));
        break;
      case 3:
        if (this.vm['javascript-info'](3, value)) return this.text(value);
        break;
    }
    throw new TypeError('Cannot box this Lisp value.');
  }

  unbox(type, value) {
    if (type === 0 && typeof value === 'boolean') return this.bool(value);
    if (type === 1 && typeof value === 'number') return this.number(value);
    if (type === 2 && typeof value === 'bigint') return this.makeInteger(value);
    if (type === 3 && typeof value === 'string') return this.makeText(value, true);
    throw new TypeError('Incompatible JS value.');
  }

  observe(value) {
    const records = this.records ??= new WeakMap();
    if (records.has(value)) return value;
    const promise = resolvePromise(value);
    if (!records.has(promise)) {
      const cell = {status: 2, waiters: new Set()};
      records.set(promise, cell);
      observePromise(promise, cell);
    }
    return promise;
  }

  wait(request, token) {
    const {cell} = request;
    if (token === null) {
      cell.waiters.delete(request);
      this.waits.delete(request);
      return;
    }
    if (request.token && cell.status !== 2) {
      this.vm['javascript-status'].value = cell.status;
      return cell.value;
    }
    request.token = token;
    (this.waits ??= new Set()).add(request);
    if (cell.status === 2) cell.waiters.add(request);
    else request.driver.wake(token);
    this.vm['javascript-status'].value = 2;
  }

  list(value, convert = x => this.toJS(x)) {
    const result = [];
    for (let tail = value; tail !== null; tail = this.link(1, tail)) result.push(convert(this.link(0, tail)));
    return result;
  }

  // Follow the installed function and its direct-call descriptor. Each
  // index is local to its own module, including after image restoration.
  nativeCode(binding, worker) {
    const vm = this.vm;
    if (!vm['core-object-type']) return {};
    const types = this.#nativeTypes ??= coreLayout(vm).types;
    const read = object => {
      if (!object || typeof object === 'number') return;
      const layout = types[vm['core-object-type'](object)], slot = layout?.entry;
      if (!(slot > 0)) return;
      const fields = layout.read(object), fn = fields[slot];
      return {fn, index: coreEntryIndex(fn), module: fields[slot - 1],
        direct: layout.signature.startsWith('eiR', slot) ? fields[slot + 2] : null};
    };
    const main = read(binding), direct = read(main?.direct);
    const result = {entry: main?.index ?? null, worker: direct?.index ?? null};
    const target = worker ? direct : main;
    if (!target) return result;
    if (target.module === null) {
      // Only a reference from this instance identifies the linked image.
      if (!this.#linkedEntries) {
        this.#linkedEntries = new Set();
        for (const name of ['core-compiler-functions', 'core-frontend-functions']) {
          const table = vm[name];
          for (let i = 0; table && i < table.length; i++) this.#linkedEntries.add(table.get(i));
        }
      }
      if (this.#linkedEntries.has(target.fn) && this.owner.imageBase) {
        result.linked = true;
        result.bytes = this.owner.imageBase;
      }
    } else {
      const code = types[vm['core-native-bytes-type'].value];
      if (vm['core-object-type'](target.module) === code.type) {
        const bytes = result.bytes = new Uint8Array(code.length(target.module));
        for (let i = 0; i < bytes.length; i++) bytes[i] = code.read(target.module, i);
      }
    }
    return result;
  }

  callback(fn, passThis = false, flags = 0) {
    this.callbacks ??= new WeakMap();
    let modes = this.callbacks.get(fn);
    if (!modes) this.callbacks.set(fn, modes = []);
    const mode = (flags << 1) | Number(passThis);
    if (!modes[mode]) {
      const key = {};
      (this.listeners ??= new WeakMap()).set(key, {fn, passThis, raw: flags & 2, immediate: flags & 4});
      modes[mode] = makeListener(this.gate ??= {target: this}, key, flags & 1);
    }
    return modes[mode];
  }

  enter(entry, receiver, args, job) {
    const depth = this.depth;
    // An external microtask can run between JSPI returning and the driver
    // collecting the result. Preserve that segment's actual state too.
    if (!depth && this.owner.threads?.running) this.vm['thread-save']();
    const parked = !depth && this.owner.threads?.initialized ? this.vm['thread-callback-enter']() : null;
    this.depth = depth + 1;
    let result, outputText;
    try {
      let list = null;
      for (let i = args.length - 1; i >= 0; i--) list = this.link(2, this.wrap(args[i]), list);
      if (entry.passThis) list = this.link(2, this.wrap(receiver), list);
      if (job) return this.link(entry.immediate ? 10 : 9, this.link(2, entry.fn, list), this.wrap(job));
      const value = this.link(3, entry.fn, list);
      result = entry.raw ? this.rawValue(value) : this.toJS(value);
      if (!depth && this.owner.onOutput) {
        const output = this.link(8);
        if (output !== null) outputText = this.text(output);
      }
    } catch (cause) {
      if (depth) throw cause;
      throw this.owner.failure(cause);
    } finally {
      this.depth = depth;
      if (parked !== null) {
        this.vm['thread-enter'](parked);
        // An external event listener can signal a Lisp semaphore while
        // every thread is parked. There may be no timer to run the pump.
        if (!job && this.owner.threads.waiting.size) this.owner.threads.schedule();
      }
    }
    if (outputText) this.owner.onOutput(outputText);
    return result;
  }

  enqueue(entry, receiver, args) {
    return new Promise((resolve, reject) => {
      if (!this.owner.threads) throw Error('Async callbacks require JSPI.');
      const job = {resolve, reject, raw: entry.raw};
      (this.jobs ??= new Set()).add(job);
      if (entry.immediate) {
        const driver = this.owner.threads, outer = driver.prefixJob;
        driver.prefixJob = job;
        try {
          this.initialize();
          this.enter(entry, receiver, args, job);
        } catch (error) { this.jobs.delete(job); reject(error); }
        finally { driver.prefixJob = outer; }
        return;
      }
      (this.queue ??= []).push({entry, receiver, args, job});
      this.owner.threads.schedule();
    });
  }

  initialize() {
    if (!this.owner.threads.initialized) {
      this.vm['thread-save']();
      this.vm['thread-main-state'](1);
      this.owner.threads.initialized = true;
    }
  }

  dispatch() {
    if (!this.queue?.length) return;
    this.initialize();
    const queue = this.queue;
    this.queue = undefined;
    for (const {entry, receiver, args, job} of queue) {
      if (this.owner.closed) return;
      try { this.enter(entry, receiver, args, job); }
      catch (error) { this.jobs.delete(job); job.reject(error); }
    }
  }

  complete(job, result, failure) {
    if (!this.jobs?.has(job)) return null;
    let value;
    try {
      value = failure === 2 ? Error(this.text(result))
        : job.raw || failure ? this.rawValue(result) : this.toJS(result);
    } catch (error) { failure = 1; value = error; }
    (this.completions ??= new Map()).set(this.vm['thread-current-id'](), {job, failure, value});
    return null;
  }

  retired(id) {
    // Promise resolution can synchronously invoke a then getter. Restore
    // the main context and retire the callback thread before handing off.
    const completion = this.completions?.get(id);
    if (!completion) return;
    this.completions.delete(id);
    const {job, failure, value} = completion;
    if (this.jobs.delete(job)) (failure ? job.reject : job.resolve)(value);
  }

  get busy() { return !!(this.waits?.size || this.jobs?.size); }

  close() {
    if (this.gate) this.gate.target = null;
    for (const controller of this.#inspectors.values()) controller.abort();
    this.#inspectors.clear();
    if (this.waits) for (const request of this.waits) this.wait(request, null);
    if (this.jobs) {
      for (const job of this.jobs) job.reject(Error('The interpreter was closed.'));
      this.jobs.clear();
      this.completions?.clear();
    }
    this.queue = undefined;
  }

  subclass(base, pairs) {
    const methods = new Map();
    for (let i = 0; i < pairs.length; i += 2) methods.set(pairs[i], pairs[i + 1]);
    const initialize = methods.get('constructor');
    const derived = initialize ? class extends base {
      constructor(...args) {
        super(...args);
        Reflect.apply(initialize, this, args);
      }
    } : class extends base {};
    for (const [name, value] of methods)
      if (name !== 'constructor') Object.defineProperty(derived.prototype, name,
        {value, configurable: true, writable: true});
    return derived;
  }

  check(type, value) {
    if (type === 'VALUE') return value;
    if (type === 'STRING' && typeof value === 'string') return value;
    if (type === 'BOOLEAN' && typeof value === 'boolean') return value;
    if (['NUMBER', 'F32', 'F64'].includes(type) && typeof value === 'number' && Number.isFinite(value)) {
      const result = type === 'F32' ? Math.fround(value) : value;
      if (Number.isFinite(result)) return result;
    }
    if (['BIGINT', 'I64', 'I32', 'U32'].includes(type) &&
        (typeof value === 'bigint' || typeof value === 'number' && Number.isSafeInteger(value))) {
      const integer = BigInt(value);
      if (type === 'BIGINT' || type === 'I64' && integer >= -(1n << 63n) && integer < (1n << 63n)) return integer;
      if (type === 'I32' && integer >= -2147483648n && integer <= 2147483647n ||
          type === 'U32' && integer >= 0n && integer <= 4294967295n) return Number(integer);
    }
    throw new TypeError(`Value does not satisfy JavaScript binding type :${type.toLowerCase()}.`);
  }

  nodeProject() {
    return this.projectDirectory ??= builtin('node:path').resolve(this.moduleDirectory ?? '.');
  }

  moduleEntry(name, system) {
    const entry = this.modules?.get(name);
    if (!entry?.systems) return system == null ? entry : undefined;
    if (system != null) return entry.systems.get(system);
    const visible = [...entry.systems].filter(([, value]) => !value.private);
    if (visible.length <= 1) return visible[0]?.[1];
    return 'Ambiguous JavaScript module ' + name + '. Specify :system from ' +
      visible.map(([key]) => key).sort().join(', ') + '.';
  }

  requireModule(specifier) {
    const name = this.toJS(specifier);
    const registered = this.moduleEntry(name);
    if (typeof registered === 'string') return this.makeText(registered);
    if (registered) return this.wrap(registered.namespace);
    if (!builtin) return this.makeText('Supply this module to the loader or run --prepare-deps. Dynamic require needs Node.js.');
    if (!name || name.length > 4096 || /[\x00-\x1f\x7f\uD800-\uDFFF]/u.test(name))
      return this.makeText('Invalid JavaScript module specifier.');
    if (Object.hasOwn(this.imports, name) || name === 'miriclDebugger')
      return this.makeText('Conflicts with a host import.');
    let entry;
    try {
      this.require ??= builtin('node:module').createRequire(
        builtin('node:path').join(this.nodeProject(), 'package.json'));
      entry = nodeModule(this.require(name));
    } catch (error) {
      if (error instanceof WebAssembly.Exception || error instanceof WebAssembly.RuntimeError) throw error;
      return this.makeText(error?.code === 'ERR_REQUIRE_ASYNC_MODULE'
        ? 'This module needs top-level await. Preload it with import() or --prepare-deps.'
        : String(error?.message ?? error).toWellFormed());
    }
    this.modules ??= new Map();
    this.modules.set(name, entry);
    // A cached import might previously have resolved through globalThis.
    this.bindings = new WeakMap();
    return this.wrap(entry.namespace);
  }

  moduleOperation(op, specifier, key, scope) {
    const system = scope === null ? null : this.text(scope);
    const list = names => names.reduceRight((rest, name) =>
      this.link(2, name == null ? null : this.makeText(name), rest), null);
    // Operations 25–29 use a module name. Editor queries 30 and 31 also
    // accept a JavaScript receiver or NIL for the global object.
    if (op === 26 || op === 33) {
      const names = new Set(this.modules?.keys());
      for (const name of names)
        if (!this.moduleEntry(name, system)) names.delete(name);
      if (op === 33 && builtin) nodeModuleNames(this.nodeProject(), names);
      return list([...names].sort());
    }
    let entry, root;
    if (specifier === null) root = globalThis;
    else if (this.kind(specifier) === 47) root = this.unwrap(specifier);
    else {
      entry = this.moduleEntry(this.toJS(specifier), system);
      if (typeof entry === 'string') return this.makeText(entry);
      if (!entry) return op < 30 ? this.undefined : null;
      root = entry.namespace;
    }
    if (op === 25) return this.wrap(root);
    if (op === 27) return list([...entry.exports.keys()].sort());
    if (op === 29) {
      const name = this.toJS(key);
      return entry.exports.has(name) && Object.hasOwn(root, name) ? this.wrap(root[name]) : null;
    }
    const path = op === 28 ? [this.toJS(key)] : this.list(key);
    let answer;
    try { answer = reflectPath(root, path, op !== 30, entry); }
    catch (error) {
      if (error instanceof WebAssembly.Exception || error instanceof WebAssembly.RuntimeError) throw error;
      return null;
    }
    return answer ? list(answer) : null;
  }

  inspectionPage(value, start, length) {
    if (!Number.isSafeInteger(start) || start < 0 ||
        !Number.isSafeInteger(length) || length < 1 || length > 4096)
      throw new RangeError('Invalid JavaScript inspection range.');
    const {header, rows, more, count} = this.#inspection.page(value, start, length);
    const list = items => items.reduceRight((rest, x) => this.link(2, x, rest), null);
    const entries = rows.map(row => {
      const {key, label, preview, kind} = row;
      // Map and symbol keys are identities, even when their printed labels
      // coincide. Long or ill-formed keys remain selectable by row number.
      const selector = kind === 'map' || typeof key === 'symbol' ? this.wrap(key)
        : typeof key === 'number' ? this.makeInteger(BigInt(key))
        : typeof key === 'string' && key.length <= 4096 && key.isWellFormed() ? this.makeText(key)
        : key === null ? null : this.wrap(key);
      return list([selector, this.makeText(label), this.makeText(preview),
        Object.hasOwn(row, 'value') ? this.wrap(row.value) : null, this.makeText(kind)]);
    });
    return list([this.makeText(header), list(entries), this.bool(more),
      count == null ? null : this.makeInteger(BigInt(count))]);
  }

  prettyText(value, settings, startColumn) {
    // Read exactly the fixed option record supplied by JS::%PRETTY-PRINT.
    // A malformed or circular record cannot start an unbounded traversal.
    const take = () => {
      if (settings === null) throw new TypeError('Missing JavaScript printing option.');
      const v = this.toJS(this.link(0, settings));
      settings = this.link(1, settings);
      return v;
    };
    const limit = () => {
      const n = take();
      if (n === false) return Infinity;
      if (!Number.isSafeInteger(n) || n < 0) throw new RangeError('Invalid JavaScript printing limit.');
      return n;
    };
    const options = {level: limit(), length: limit(), start: limit(), stringLength: limit(),
      width: limit(), hidden: take(), prototype: take(), full: take(), clj: take()};
    if (settings !== null || !Number.isFinite(options.start) || !Number.isFinite(options.width) ||
        typeof options.full !== 'boolean' || typeof options.clj !== 'boolean' ||
        typeof options.hidden !== 'boolean' || typeof options.prototype !== 'boolean')
      throw new TypeError('Invalid JavaScript printing options.');
    // A logical block holds the flat Lisp string until it chooses a column.
    // Its lifetime also bounds the saved layout, including on nonlocal exits.
    if (startColumn === null) {
      const {flat, render} = this.#inspection.pretty(value, options, null);
      const text = this.makeText(flat);
      this.#prettyDocuments.set(text, render);
      return text;
    }
    const column = this.toJS(startColumn);
    if (!Number.isSafeInteger(column)) throw new RangeError('Invalid JavaScript printing column.');
    const chunks = this.#inspection.pretty(value, options, Math.max(0, column));
    if (!options.full) return this.makeText([...chunks].join(''));
    // Only the guest request holds the cursor alive. UNWIND-PROTECT
    // releases it immediately, even when a write aborts or reenters Lisp.
    const cursor = this.wrap(null);
    this.#printers.set(cursor, chunks);
    return cursor;
  }

  importCall(descriptor, arguments_, scope) {
    const cache = this.bindings ??= new WeakMap();
    let binding = cache.get(descriptor);
    if (!binding) {
      const [namespace, name, parameters, result] = this.list(descriptor, x => x);
      const symbolName = x => this.text(this.link(7, x));
      binding = {module: this.text(namespace), name: this.text(name),
        parameters: this.list(parameters, symbolName), result: symbolName(result)};
      cache.set(descriptor, binding);
    }
    const {module, name} = binding;
    let receiver;
    if (scope === this.true) {
      if (Object.hasOwn(this.imports, module)) receiver = this.imports[module];
    } else {
      const entry = this.moduleEntry(module, scope === null ? null : this.text(scope));
      if (typeof entry === 'string') throw new TypeError(entry);
      if (entry?.exports.has(name)) receiver = entry.namespace;
    }
    const fn = receiver != null && Object.hasOwn(receiver, name) ? receiver[name] : undefined;
    if (typeof fn !== 'function') throw new TypeError('Missing JavaScript import ' + module + '.' + name);
    const args = this.list(arguments_, x => x);
    if (args.length !== binding.parameters.length) throw new TypeError('Wrong JavaScript import arity.');
    for (let i = 0; i < args.length; i++) {
      const type = binding.parameters[i];
      const numeric = ['NUMBER', 'F32', 'F64'].includes(type) && [1, 2, 3, 4].includes(this.kind(args[i]));
      args[i] = this.check(type, numeric ? this.vm['javascript-info'](1, args[i]) : this.toJS(args[i]));
    }
    const value = applyJS(fn, receiver, args);
    if (binding.result === 'PROMISE') return this.wrap(this.observe(value));
    if (binding.result === 'VOID') return this.void;
    const checked = this.check(binding.result, value);
    if (binding.result === 'VALUE') return this.wrap(checked);
    if (['I32', 'U32', 'I64', 'BIGINT'].includes(binding.result)) return this.makeInteger(BigInt(checked));
    if (binding.result === 'F32') return this.vm['javascript-make'](4, 0, 0, checked);
    return this.fromJS(checked);
  }

  // The host may call Lisp again before its service returns. Publish status
  // only at the return boundary, after all such calls have finished.
  invoke(op, a, b, c, depth) {
    try {
      const value = this.service(op, a, b, c);
      if (value !== this.void) return value;
      this.vm['javascript-status'].value = 2;
      return null;
    } catch (cause) { return this.thrown(cause, depth); }
  }

  thrown(cause, depth) {
    this.depth = depth;
    // Test only the VM's actual exception tag. A thrown JS proxy, even
    // a revoked one, must never be inspected via instanceof or toString.
    let transfer = false;
    try { transfer = isTransfer(cause, this.vm['native-transfer']); } catch {}
    if (transfer) throw cause;
    this.vm['javascript-status'].value = 1;
    return cause;
  }

  service(op, a, b, c) {
    switch (op) {
      case 2: return this.wrap(a === null ? globalThis : globalThis[this.toJS(a)]);
      case 3: return this.wrap(this.toJS(a)[this.toJS(b)]);
      case 4: {
        if (!Reflect.set(this.toJS(a), this.toJS(b), this.toJS(c))) throw new TypeError('JavaScript property is not writable.');
        return c;
      }
      case 5: case 39: {
        const result = applyJS(this.toJS(a), this.toJS(b), this.list(c));
        return this.wrap(op === 39 ? this.observe(result) : result);
      }
      case 7: return this.wrap(Reflect.construct(this.toJS(a), this.list(c)));
      case 8: return this.kind(a) === 47 ? a : this.wrap(this.toJS(a));
      case 9: return this.fromJS(this.unwrap(a), a);
      case 10: return this.makeText(typeof this.toJS(a));
      case 11: return this.bool(this.toJS(a) === this.toJS(b));
      case 12: return this.wrap(this.callback(a, b !== null, c ?? 0));
      case 13: return this.wrap(this.list(a));
      case 14: return this.importCall(a, b, c);
      case 15: return this.weakHashTables.create(a, b);
      case 16: {
        const mode = this.weakHashTables.mode(a);
        return this.makeInteger(BigInt(mode));
      }
      case 17: {
        const pair = this.weakHashTables.find(a, b).pair;
        return pair ? this.link(2, pair[0], pair[1]) : null;
      }
      case 18: return this.weakHashTables.set(a, b, c);
      case 19: return this.bool(this.weakHashTables.delete(a, b));
      case 20: return this.makeInteger(BigInt(this.weakHashTables.count(a)));
      case 21: return this.weakHashTables.clear(a);
      case 22: return this.weakHashTables.list(a);
      case 23: return this.weakHashTables.iterator(a);
      case 24: return this.weakHashTables.next(a);
      case 25: case 26: case 27: case 28: case 29: case 30: case 31: case 33: return this.moduleOperation(op, a, b, c);
      case 32: return this.requireModule(a);
      case 34: return this.wrap(this.subclass(this.toJS(a), this.list(b)));
      case 35: {
        // Keep inherited accessors out of both the target write and descriptor.
        Object.defineProperty(this.toJS(a), this.toJS(b), {
          __proto__: null, value: this.toJS(c), enumerable: true, writable: true, configurable: true,
        });
        return a;
      }
      case 38: {
        const promise = this.observe(a);
        return {driver: this.owner.threads, cell: this.records.get(promise)};
      }
      case 45: return this.wrap(this.box(a, b));
      case 46: return this.unbox(a, b);
      case 49: return this.makeText(this.#inspection.summary(this.unwrap(a), b !== null));
      case 50: return this.prettyText(this.unwrap(a), b, c);
      case 51: return this.complete(this.unwrap(a), b, c);
      case 52: {
        const chunk = this.#printers.get(a).next();
        return chunk.done ? null : this.makeText(chunk.value);
      }
      case 53: {
        const chunks = this.#printers.get(a);
        this.#printers.delete(a);
        chunks?.return();
        return null;
      }
      case 54: return this.inspectionPage(this.unwrap(a), this.toJS(b), this.toJS(c));
      case 55: {
        if (!this.owner.onInspect) return null;
        const handle = this.wrap(null);
        this.#inspectors.set(handle, new AbortController());
        return handle;
      }
      case 56: {
        const {signal} = this.#inspectors.get(a);
        const [header, entries, start, more, parent, message, display] = this.unwrap(b);
        const rows = entries.map(([label, preview, selectable, keySelectable]) =>
          ({label, preview, selectable, keySelectable}));
        return this.wrap(this.observe(this.owner.onInspect({signal, header, rows, start, more, parent, message, display})));
      }
      case 57: {
        const controller = this.#inspectors.get(a);
        this.#inspectors.delete(a);
        controller?.abort();
        return null;
      }
      case 58: {
        const column = this.toJS(b), prefix = this.toJS(c);
        if (!Number.isSafeInteger(column) || !Number.isSafeInteger(prefix) || prefix < 0)
          throw new RangeError('Invalid JavaScript printing column or prefix.');
        return this.makeText(this.#prettyDocuments.get(a)(Math.max(0, column), prefix));
      }
      case 59: {
        // A browser origin has no bearing on the machine running Lisp.
        let name;
        try { name = builtin?.('node:os').hostname(); }
        catch { return null; }
        return name ? this.makeText(name) : null;
      }
      case 61: {
        const {entry, worker, bytes} = this.nativeCode(a, b !== null);
        if (!bytes) return null;
        // Give the Lisp decoder a fresh vector, never writable module storage.
        const type = this.#nativeTypes[this.vm['core-vector-type'].value];
        const data = type.create(bytes.length);
        for (let i = 0; i < bytes.length; i++) type.set(data, i, bytes[i]);
        return this.link(2, data, this.makeInteger(BigInt(b === null ? entry : worker)));
      }
      default: throw new RangeError('Unknown JavaScript bridge operation.');
    }
  }
}

export class MiriclError extends Error {
  constructor(message, code, output = '', backtrace = '', cause) {
    super(message, {cause});
    this.name = 'MiriclError';
    this.code = code;
    this.output = output;
    this.backtrace = backtrace;
    if (backtrace) this.stack += `\n${backtrace}`;
  }
}

// A handle belongs to one paused activation, never to the frontend's selection.
class DebuggerStop {
  #owner;
  constructor(owner, snapshot) { this.#owner = owner; Object.assign(this, snapshot); }
  get snapshot() { return {...this}; }
  locals(frameId) {
    const frame = this.frames.find(frame => frame.id === frameId);
    this.#owner.assertDebugStop(this);
    if (!frame?.inspectable) return Promise.reject(new Error('This frame has no interpreter debugging information.'));
    return Promise.resolve(frame.locals);
  }
  evaluate(frameId, source) { return this.#owner.debugCommand(this, {op: 'eval', frame: frameId, source}); }
  inspect(frameId, index) { return this.#owner.debugCommand(this, {op: 'inspect', frame: frameId, index}); }
  invokeRestart(restartId, {argumentsSource = '', frameId} = {}) {
    return this.#owner.debugCommand(this, {op: 'restart', frame: restartId, source: argumentsSource, frameId});
  }
  step(mode) { return this.#owner.debugCommand(this, {op: mode}); }
  resume() { return this.#owner.debugCommand(this, {op: 'resume'}); }
  abort() { return this.#owner.debugCommand(this, {op: 'abort'}); }
}

const coreSectionName = new TextEncoder().encode('miricl.core');
const coreImageVersion = 30;

class CoreWriter {
  bytes = new Uint8Array(32);
  position = 0;
  // Keep writer field offsets stable across column predictors.
  trends; highLane; previousWord;
  immediate; delta; targets;
  planes; wideBytes; flags; patch; history; previousLength;
  opaqueBytes; modules;

  reserve(length) {
    const end = this.position + length;
    if (end <= this.bytes.length) return;
    // Wire lengths and the offsets used to revisit decoded records are u32.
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

class CoreReader {
  constructor(bytes) {
    this.bytes = bytes;
    this.view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    this.position = 0;
  }
  byte() {
    if (this.position === this.bytes.length) throw new Error('Truncated Miricl image.');
    return this.bytes[this.position++];
  }
  take(length) {
    const end = this.position + length;
    if (end > this.bytes.length) throw new Error('Truncated Miricl image.');
    const value = this.bytes.subarray(this.position, end);
    this.position = end;
    return value;
  }
  word() {
    const first = this.bytes[this.position++];
    if (first < 128) return first;
    if (first === undefined) throw new Error('Truncated Miricl image.');
    let value = first & 127;
    for (let shift = 7; shift <= 28; shift += 7) {
      const byte = this.bytes[this.position++];
      if (byte === undefined) throw new Error('Truncated Miricl image.');
      if (shift === 28 && byte > 15) throw new Error('Invalid integer in Miricl image.');
      value |= (byte & 127) << shift;
      if (byte < 128) return value >>> 0;
    }
    throw new Error('Invalid integer in Miricl image.');
  }
  wide() {
    const marker = this.word();
    if (marker === 0) return 0n;
    if (marker !== 1) throw new Error('Invalid numeric field in Miricl image.');
    if (this.position + 8 > this.bytes.length) throw new Error('Truncated Miricl image.');
    const value = this.view.getBigInt64(this.position, true);
    this.position += 8;
    return value;
  }
  fieldMask(length) {
    const mask = this.word();
    if (mask >= 2 ** length) throw new Error('Invalid object field mask in Miricl image.');
    return mask;
  }
  field(type) {return type === 'l' || type === 'L' ? this.wide() : this.word();}
}

function* wasmSections(bytes) {
  const reader = new CoreReader(bytes);
  reader.take(8);
  while (reader.position < bytes.length) {
    const start = reader.position;
    const kind = reader.word();
    const payload = reader.take(reader.word());
    yield {kind, payload, start, end: reader.position};
  }
}

function coreImageParts(bytes) {
  let payload, start, end;
  for (const section of wasmSections(bytes)) {
    if (section.kind !== 0) continue;
    const reader = new CoreReader(section.payload);
    const name = reader.take(reader.word());
    if (name.length !== coreSectionName.length || !name.every((byte, i) => byte === coreSectionName[i])) continue;
    if (payload) throw new Error('Duplicate Miricl image sections.');
    payload = section.payload.subarray(reader.position);
    ({start, end} = section);
  }
  if (!payload) return {base: bytes};
  const base = new Uint8Array(bytes.length - (end - start));
  base.set(bytes.subarray(0, start));
  base.set(bytes.subarray(end), start);
  return {base, payload};
}

const coreSigned = value => ((value << 1) ^ (value >> 31)) >>> 0;
const coreUnsigned = value => (value >>> 1) ^ -(value & 1);
const coreReference = type => type === 'r' || type === 'R';
const savedEntries = new WeakMap();
const coreEntryIndex = entry => {
  const saved = savedEntries.get(entry);
  if (saved) return saved.index;
  const name = entry?.name;
  if (!/^\d+$/.test(name) || Number(name) > 0xffffffff)
    throw new Error('Missing Wasm function index in Miricl image.');
  return Number(name);
};

function coreLayout(vm) {
  const types = [];
  let roots;
  for (const [name, read] of Object.entries(vm)) {
    const [prefix, key, signature] = name.split(':');
    if (prefix === 'core-roots') roots = {signature: key, read};
    if (signature && (prefix === 'core-array' || prefix === 'core-read')) {
      types[Number(key)] = {type: Number(key), signature, array: prefix === 'core-array', read: vm[`core-read:${key}`] ?? read,
        length: prefix === 'core-array' ? read : null, create: vm[`core-new:${key}`], set: vm[`core-set:${key}`],
        entry: signature.indexOf('e')};
    }
  }
  if (!roots) throw new Error('This runtime does not support Miricl images.');
  return {roots, types};
}

function weakImageEntries(vm, {roots, types}, weakTables) {
  const snapshots = new Map();
  if (!weakTables?.hasTables) return snapshots;
  const reachable = new Set(), queue = [], tables = [];
  function enqueue(value) {
    if (value === null || typeof value === 'number' || reachable.has(value)) return;
    reachable.add(value); queue.push(value);
  }
  roots.read().forEach((value, i) => {if (coreReference(roots.signature[i])) enqueue(value);});
  let cursor = 0;
  function trace() {
    while (cursor < queue.length) {
      const object = queue[cursor++], id = vm['core-object-type'](object), type = types[id];
      if (!type) throw new Error('The image contains a thread or a host object that cannot be restored.');
      if (type.array) {
        if (coreReference(type.signature)) for (let i = 0; i < type.length(object); i++) enqueue(type.read(object, i));
      } else {
        const values = type.read(object);
        const weak = id === vm['core-hash-table-type'].value && (values[0] & 63) === 29 && values[1] < 0;
        if (weak) tables.push({object, mode: -values[1], pairs: [...weakTables.entries(object)], kept: new Set()});
        for (let i = 0; i < type.signature.length; i++)
          if (coreReference(type.signature[i]) && !(weak && (i === 5 || i === 6))) enqueue(values[i]);
      }
    }
  }
  trace();
  // Ephemeron values can make further keys reachable. Iterate to a fixed
  // point, preserving strong application roots and discarding weak-only cycles.
  let progress;
  do {
    progress = false;
    for (const table of tables) for (const pair of table.pairs) {
      if (table.kept.has(pair)) continue;
      const target = pair[table.mode === 1 ? 0 : 1];
      if (target !== null && typeof target !== 'number' && !reachable.has(target)) continue;
      table.kept.add(pair); enqueue(pair[0]); enqueue(pair[1]); progress = true;
    }
    trace();
  } while (progress);
  for (const table of tables) {
    let entries = null;
    for (const [key, value] of table.kept)
      entries = weakTables.host.link(2, weakTables.host.link(2, key, value), entries);
    snapshots.set(table.object, entries);
  }
  return snapshots;
}

// Roots and the restore scratch buffer use absolute even words for object IDs.
const maxCoreId = 0x7ffffffe;
// Ranked columns use 236 inline ranks and 16 tags for pages of 256 ranks.
const coreReferenceCacheSize = 252;
const coreInlineRanks = coreReferenceCacheSize - 16, coreRankLimit = 4096;

// Misra-Gries keeps a bounded set of frequent targets. Each full sweep
// cancels distinct occurrences, bounding total work by the column length.
function coreRankedTargets(targets) {
  const counts = new Map(), reader = new CoreReader(targets);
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
  const targets = new CoreReader(column.targets.result()), tags = column.result();
  const ids = coreRankedTargets(targets.bytes), ranks = new Map();
  const delta = column.delta;
  delta.word(ids.length);
  for (let rank = 0; rank < ids.length; rank++) {
    const previous = rank && rank !== coreInlineRanks ? ids[rank - 1] : 0;
    delta.word(ids[rank] - previous);
    ranks.set(ids[rank], rank);
  }

  const side = ids.length ? new CoreWriter() : null, misses = side ? new CoreWriter() : delta;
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
    // Keep the delta column entirely varints for byte-position packing.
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

// Give traversal columns one layout even when they use different predictors.
class RestoreColumn extends CoreReader {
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
    column.side = new CoreReader(column.bytes.subarray(end));
    column.bytes = column.bytes.subarray(0, end);
    streams.push(column.side);
  }
  column.delta = delta;
}

function coreIdDelta(id, previous) {
  let delta = id - previous;
  if (delta >= maxCoreId / 2) delta -= maxCoreId;
  if (delta < -maxCoreId / 2) delta += maxCoreId;
  return coreSigned(delta);
}

// Logical column ordinals follow graph traversal, independent of physical order.
function coreColumn(columns, slot, open) {
  return columns[slot] ??= open();
}

function corePackedDimension(value) {
  if (value < 0 || value > 536870910) throw new Error('Invalid packed vector dimension in Miricl image.');
  return value;
}

// A packed vector's only edge discovers its private blocks next. Four
// characters fill a v128, exposed as two i64 words. Other kinds keep
// an explicit length (-1). No expected child is represented by undefined.
function coreBlockWords(dimension, kind) {
  if (kind < 1 || kind > 38 || (kind === 3 && dimension))
    throw new Error('Invalid packed vector layout in Miricl image.');
  return kind === 1 ? 2 * Math.ceil(dimension / 4) : -1;
}

function invalidPackedStorage(index) {
  throw new Error(`Invalid packed vector storage ownership at object ${index} in Miricl image.`);
}

// Descriptors differing only in which fields discover new objects
// share every field column and its predictor in traversal order.
function coreFieldColumns(types) {
  const dictionaries = types.map(() => new Map());
  return ({type}, mask = 0, prefix = 0) => {
    const key = mask * 128 + prefix, entries = dictionaries[type];
    let columns = entries.get(key);
    if (!columns) entries.set(key, columns = []);
    return columns;
  };
}

// Each split scalar uses the previous high word in graph traversal order.
// The field column retains small changes, grouped by the preceding column.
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
      high = prediction + coreUnsigned(column.word());
      if (high < 0 || high > 33554431) throw new Error("Invalid scalar field in Miricl image.");
    } else column.word(coreSigned(high - prediction));
    const delta = high - previous;
    if (Math.abs(delta) < 256) column.trends[lane] = delta;
    previous = high;
    previousLane = column.highLane;
    return high;
  };
}

// Only reference-array payloads use the first discovering struct field as a
// predictor. Roots and array elements use the shared group zero.
const coreOriginCount = 16;
function coreFieldOrigin(type, slot) {
  return (type * 13 + slot + 1) % coreOriginCount;
}

function coreArrayColumns(columns, origin, signature, length) {
  if (!origin || !length || !coreReference(signature)) return columns;
  return (columns.origins ??= [])[origin] ??= [];
}

const coreShortReferenceLength = 7, coreLongNarrowLength = 24;
const coreMatchLimit = 4096, coreOperandLanes = 11;
function coreMatchMinimum(filtered) { return filtered ? 12 : 16; }

// Each collision replaces the predictor. Only the same payload column and
// exact length can reuse an earlier row's already discovered references.
const coreRowLimit = 512;
function coreReferenceRow(rows, column, kind, length, origin) {
  if (!coreReference(kind) || length <= coreShortReferenceLength || length > coreRowLimit) return;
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

// Byte frame lengths are minimal. The embedded Wasm retains its own LEBs.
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

// Only native storage supplies module lengths. Group short wrappers by
// exact byte length and keep encounter order within each group. The
// original body sizes select the groups without a separate permutation.
const coreShortBodyLimit = 64;
const coreBodyGroup = size => Math.min(size - 1, coreShortBodyLimit);

function splitCoreModules(bytes, modules) {
  const gaps = new CoreWriter(), metadata = new CoreWriter();
  const groups = Array.from({length: coreShortBodyLimit + 1}, () => new CoreWriter());
  let base = 0, start = 0;
  try {
    for (const length of modules) {
      for (const {kind, payload, end} of wasmSections(bytes.subarray(base, base + length))) {
        if (kind !== 10) continue;
        const offset = base + end - payload.length;
        const section = new CoreReader(payload);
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
    // Unsupported section framing can still use the ordinary byte filter.
    return;
  }
  if (base !== bytes.length || !gaps.position ||
      bytes.length + gaps.position + 5 * (2 + coreShortBodyLimit + coreOperandLanes) > 0xffffffff) return;
  metadata.append(bytes.subarray(start));
  const output = new CoreWriter();
  writeCoreFrame(output, gaps.result());
  writeCoreFrame(output, metadata.result());
  const bodies = new CoreWriter();
  bodies.reserve(bytes.length - metadata.position);
  for (const [i, group] of groups.entries()) {
    if (i < coreShortBodyLimit) output.word(group.position);
    bodies.append(group.result());
  }
  output.append(splitCoreOperands(bodies.result()));
  return output.result();
}

function joinCoreModules(frame, fail) {
  const gaps = new CoreReader(readCoreFrame(frame)), metadata = new CoreReader(readCoreFrame(frame));
  const extents = Array.from({length: coreShortBodyLimit}, () => coreImageWord(frame, 'native body extent'));
  const long = new CoreReader(joinCoreOperands(frame.bytes.subarray(frame.position)));
  const groups = extents.map(size => new CoreReader(long.take(size)));
  groups.push(long);
  const output = new Uint8Array(metadata.bytes.length + long.bytes.length);
  let at = 0;
  function copy(bytes) {
    output.set(bytes, at);
    at += bytes.length;
  }
  // Preserve the original count and length bytes, including padded LEBs.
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

// Wasm call and return_call, i32.const, local access and ref.func
// predict different following bytes. These contexts operate on arbitrary
// bytes, including incomplete operands and data outside instructions.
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

// A local.get before i32.const and a constant after the raw bytes 20 00
// have distinct first digits. Keep continuations and deltas in the
// original family. The next main byte follows up to three raw digits.
function coreFirstLane(lane, raw, marker, main, next) {
  if (raw[marker] === 0x20 && next < main.length && main[next] === 0x41) return 9;
  if (lane === 2 && marker >= 2 && raw[marker - 2] === 0x20 && raw[marker - 1] === 0) return 10;
  return lane;
}

function splitCoreOperands(bytes) {
  const lanes = Array.from({length: coreOperandLanes}, () => new CoreWriter());
  const previous = new Uint8Array(4 * 256);
  for (let index = 0; index < bytes.length;) {
    const byte = bytes[index++];
    lanes[0].byte(byte);
    const lane = coreOperandLane(byte);
    if (!lane || index === bytes.length) continue;
    const start = index;
    for (let digit = 0; digit < 3 && index < bytes.length; digit++)
      if (bytes[index++] < 128) break;
    let first = bytes[start];
    // Keep an incomplete first digit at EOF verbatim. With a second
    // digit, retain the continuation bit while coding the difference.
    if (start + 1 < index) {
      const key = (lane - 1) * 256 + bytes[start + 1];
      first = 128 | ((first - previous[key]) & 127);
      previous[key] = bytes[start];
    }
    lanes[coreFirstLane(lane, bytes, start - 1, bytes, index)].byte(first);
    for (let i = start + 1; i < index; i++) lanes[lane + 4].byte(bytes[i]);
  }
  const output = new CoreWriter();
  for (const lane of lanes) writeCoreFrame(output, lane.result());
  return output.result();
}

function joinCoreOperands(bytes) {
  const frame = new CoreReader(bytes);
  const lanes = Array.from({length: coreOperandLanes}, () => readCoreFrame(frame));
  if (frame.position !== bytes.length) throw new Error('Invalid byte filter extent in Miricl image.');
  const size = lanes.reduce((total, lane) => total + lane.length, 0);
  const main = lanes[0], positions = new Uint32Array(coreOperandLanes);
  const laneFor = Uint8Array.from({length: 256}, (_, byte) => coreOperandLane(byte));
  const previous = new Uint8Array(4 * 256);
  const output = new Uint8Array(size);
  // Every output byte consumes one bounded lane byte. Filling the output
  // therefore exhausts all lanes, including a partial operand at EOF.
  for (let index = 0, cursor = 0; index < size;) {
    if (cursor === main.length) throw new Error('Truncated Miricl image.');
    const byte = output[index++] = main[cursor++];
    const lane = laneFor[byte];
    if (!lane) continue;
    const first = coreFirstLane(lane, output, index - 1, main, cursor);
    for (let digit = 0; digit < 3 && index < size; digit++) {
      const source = digit ? lane + 4 : first;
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

// Keep similar byte distributions near each other in the outer compressor's
// window. Bound both the histogram sample and the nearest-neighbor search.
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
  // An eligible default is a strict majority of the first 2*limit+1 bytes.
  let candidate, votes = 0;
  for (let i = 0; i <= 2 * limit; i++) {
    if (!votes) candidate = bytes[i];
    votes += bytes[i] === candidate ? 1 : -1;
  }
  const frame = new CoreWriter();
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

// Split canonical unsigned LEB32 words by digit position. The last lane
// holds both fourth and fifth digits, in their original order.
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
  // An empty bitmap cannot save space. Zero introduces a long-match frame.
  if (!size) return unpackCoreBytes(new CoreReader(bytes.subarray(4)), group);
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
    // The total unencoded size must fit twice the group's physical payload.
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
    // Reserve the existing sparse columns' expansion credit before bitmaps.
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
    // Reserve all bitmap savings first. Charge only the additional saving
    // when a long-match frame (including its marker) beats a bitmap.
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
    // Offsets are relative to the group's payload. One-based starts
    // distinguish empty columns from missing directory entries.
    bounds[2 * index] = end + 1;
    end += wire.word();
    if (end > wire.bytes.length - wire.position) throw new Error('Truncated Miricl image columns.');
    bounds[2 * index + 1] = end;
  }
  return {bounds, encodings, bytes: wire.take(end), budget: end, next: 0};
}

function unpackCoreColumn(group, bytes) {
  const frame = new CoreReader(bytes);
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

// Separate literals, length tokens, overflow values and backward distances
// for the outer image compressor. Hashes only select candidates for comparison.
function packCoreBytes(bytes, filtered = false, columnBudget = 0) {
  const size = bytes.length;
  if (size < 4096) return null;
  const bits = Math.ceil(Math.log2(size));
  const cap = filtered ? 20 : 18;
  const minimum = coreMatchMinimum(filtered);
  // On large columns, reserve the expansion budget for longer copies.
  const threshold = columnBudget && size > 1048576 ? 48 : minimum;
  const heads = new Uint32Array(2 ** Math.min(bits, cap));
  const windowSize = 2 ** Math.min(bits - 1, cap);
  const links = new Uint32Array(windowSize);
  const literals = new CoreWriter(), tokens = new CoreWriter(), extras = new CoreWriter();
  const distances = Array.from({length: 5}, () => new CoreWriter());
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
    for (let probe = 0; probe < 256 && candidate >= 0; probe++) {
      if (bytes[candidate + best] === bytes[index + best]) {
        let count = 0;
        while (count < limit && bytes[candidate + count] === bytes[index + count]) count++;
        if (count > best && index - candidate <= 0xffffffdf) {
          best = count;
          distance = index - candidate;
          if (best === limit) break;
        }
      }
      // The bucket still identifies these bytes beyond the ring, but its
      // predecessor slot can already have been reused.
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
    // Keep a longer one-byte lookahead match for the next iteration.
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
    // Leave a literal suffix if the next copy could exceed the expansion
    // budget. Ignore the next token and frame overhead for an upper bound.
    const run = left - start, length = end - left - minimum;
    const saving = end - run - literals.position - tokens.position - extras.position - distanceBytes;
    if (columnBudget ? saving > columnBudget : filtered && saving > 3 * size / 4) break;
    literals.append(bytes.subarray(start, left));
    tokens.byte(Math.min(run, 7) | Math.min(length, 31) << 3);
    if (run >= 7) extras.word(run - 7);
    if (length >= 31) extras.word(length - 31);
    // Codes 0..32 encode signed changes of up to 16. Larger changes
    // carry the absolute distance above that range.
    const delta = back - previous;
    let code = Math.abs(delta) <= 16 ? coreSigned(delta) : back + 32;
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
  const frame = new CoreWriter();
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
  // Validate exact coverage and each backward reference before allocating the output.
  const minimum = coreMatchMinimum(filtered);
  const [literals, tokens, extraData, ...distances] = columns;
  if (tokens.length > size / minimum) fail();
  // One validated triple per token, bounded by the minimum copy length.
  const copies = new Uint32Array(tokens.length * 3);
  function check() {
    const extras = new CoreReader(extraData);
    const positions = [0, 0, 0, 0, 0];
    let out = 0, pos = 0, previous = 0, cursor = 0;
    for (let index = 0; ; index++) {
      const last = index === tokens.length;
      const token = last ? 0 : tokens[index];
      let run = token & 7;
      if (last || run === 7) run += coreFrameWord(extras);
      if (run > size - out || run > literals.length - pos) fail();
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
      const distance = code <= 32 ? previous + coreUnsigned(code) : code - 32;
      if (distance <= 0 || distance > out || count > coreMatchLimit || count > size - out) fail();
      previous = distance;
      copies[cursor++] = run;
      copies[cursor++] = count;
      copies[cursor++] = distance;
      out += count;
    }
    if (out !== size || pos !== literals.length || extras.position !== extraData.length ||
        distances.some((d, i) => positions[i] !== d.length)) fail();
  }
  check();
  const bytes = new Uint8Array(size);
  let position = 0, offset = 0;
  for (let cursor = 0; cursor < copies.length;) {
    const run = copies[cursor++], count = copies[cursor++], distance = copies[cursor++];
    if (run >= 64) bytes.set(literals.subarray(position, position + run), offset);
    else for (let j = 0; j < run; j++) bytes[offset + j] = literals[position + j];
    position += run;
    offset += run;
    if (count >= 64 && count <= distance) bytes.copyWithin(offset, offset - distance, offset - distance + count);
    else for (let j = 0; j < count; j++) bytes[offset + j] = bytes[offset + j - distance];
    offset += count;
  }
  bytes.set(literals.subarray(position), offset);
  if (filtered === 2) return joinCoreModules(new CoreReader(bytes), fail);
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
  // Compare exact delta-stream ULEB bytes against four little-endian bytes per word.
  let size = 0, previous = columns[4]?.previousWord ?? 0;
  for (let index = 0; index < length; index++) {
    const value = coreSigned(layout.read(object, index));
    const delta = coreSigned(value - previous);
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

// Bootstrap initialization consumes and drops the original passive segments.
// Only snapshot-capable instances need an owned copy of their name records.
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

// IDs follow first occurrence in base-table order. Keep the expanded names
// and their reverse index local to one capture or restore.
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
        // Keep bank positions, since unrelated symbols can share these names.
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
  let occupied = 0, high = false;
  for (let index = 0; index < length; index++) {
    const value = layout.read(object, index);
    if (value & ~0xff000000ffn) {
      flags.byte(0);
      return false;
    }
    high ||= !!(value & 0x8000000080n);
    if (value) occupied = 2 * index + (value > 255n ? 2 : 1);
  }
  const padding = Math.min(3, 2 * length - occupied);
  // Modes 1..128 and 129..244 select independent byte columns and
  // short histories. Preset modes 245..248 share the first history.
  const data = coreColumn(columns, high ? 8 : 6, open), count = 2 * length - padding;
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
    const previous = shortNarrowHistory(data), limit = Math.min(count, data.previousLength ?? 0, high ? 28 : 31);
    while (prefix < limit && previous[prefix] === data.bytes[start + prefix]) prefix++;
    previous.set(data.bytes.subarray(start, data.position));
    data.previousLength = count;
    if (!high && count - prefix >= 3 && preset) {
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
  flags.byte(1 + padding + 4 * prefix + (high ? 128 : 0));
  return true;
}

function readNarrowCoreArray(mode, columns, length, open, openBytes, preset) {
  const named = mode >= 245, high = !named && mode > 128;
  if (high) mode -= 128;
  const prefix = named ? 0 : (mode - 1) >>> 2, count = 2 * length - ((mode - 1) & 3);
  const short = length < coreLongNarrowLength, slot = high ? 8 : 6;
  if (mode > 248 || (named && !short) || prefix > count || prefix > (short ? columns[slot]?.previousLength ?? 0 : 0))
    throw new Error('Invalid wide array encoding in Miricl image.');
  const data = coreColumn(columns, slot, openBytes);
  if (!short) return data.take(count);
  const previous = shortNarrowHistory(data);
  if (named) {
    const id = coreImageWord(coreColumn(columns, 7, open), 'bootstrap name'), name = preset?.().names[id];
    if (name === undefined || name.length !== count) throw new Error('Invalid bootstrap name reference.');
    for (let j = 0; j < count; j++) previous[j] = name.charCodeAt(j);
  } else {
    if (count - prefix > data.bytes.length - data.position) throw new Error('Truncated Miricl image.');
    for (let j = prefix; j < count; j++) previous[j] = data.bytes[data.position++];
  }
  data.previousLength = count;
  return previous.subarray(0, count);
}

// Visit fresh children in element order. Queue long arrays' children
// behind earlier batches and keep short arrays on the depth-first stack.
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
  const record = new CoreWriter();
  record.word(1); // Passive data segment
  record.word(coldSize);
  for (const {kind, start, end, payload} of wasmSections(base)) {
    if (kind !== 11) continue;
    // The emitter places the cold segment last. Its extent comes from the
    // live VM, and all earlier data records and unrelated sections stay opaque.
    const prefix = payload.length - record.position - coldSize;
    if (prefix < 1 || !record.result().every((byte, i) => payload[prefix + i] === byte) ||
        payload[prefix + record.position] !== 1) break;
    const header = new CoreWriter();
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

function captureCore(vm, base, weakTables, tables, coldSize) {
  const preset = coreNameLookup(tables);
  const layouts = coreLayout(vm), weak = weakImageEntries(vm, layouts, weakTables);
  const packedType = vm['core-packed-type'].value, blocksType = vm['core-blocks-type'].value;
  const roots = new CoreWriter(), headers = new CoreWriter(), streams = [headers], pending = [], deferred = [], ids = new Map();
  const columns = coreFieldColumns(layouts.types);
  const rows = [], changed = new Uint8Array(coreRowLimit / 8);
  const highWord = coreHighWords();
  let descriptors = 0;
  function open() {
    const column = new CoreWriter();
    streams.push(column);
    return column;
  }
  function writeReference(column, value, layout, slot) {
    if (value === null) return column.byte(0);
    if (typeof value === 'number') {
      if (column === roots) return column.word(coreSigned(value) * 2 + 1);
      column.byte(2);
      return (column.immediate ??= open()).word(coreSigned(value));
    }
    let id = ids.get(value);
    if (id === undefined) {
      id = ids.size + 1;
      if (id > maxCoreId) throw new Error('Too many objects in Miricl image.');
      const origin = layout ? coreFieldOrigin(layout.type, slot) : 0;
      // The largest packed ID is below 2^35, exactly representable in JS.
      ids.set(value, id * coreOriginCount + origin);
      pending.push(value);
      if (layout) return true;
      if (column !== roots) return column.byte(1);
    } else id = Math.floor(id / coreOriginCount);
    if (column === roots) return column.word(2 * id);
    // Reserve the logical lane on first use, before ranks are known.
    if (!column.targets) {
      column.delta = open();
      column.targets = new CoreWriter();
    }
    column.byte(3);
    column.targets.word(id);
  }
  function scalar(column, word) {
    column.word(coreSigned(word - (column.previousWord ?? 0)));
    column.previousWord = word;
  }
  function field(column, kind, value, layout, slot) {
    if (coreReference(kind)) return writeReference(column, value, layout, slot);
    else if (kind.toLowerCase() === 'l') writeCoreWide(column, value, open);
    else if (slot === 1 && layout.type === packedType) column.word(corePackedDimension(value));
    else scalar(column, kind === 'e' ? coreEntryIndex(value) : coreSigned(value));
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
    if (coreReference(kind)) writeReference(roots, value);
    else if (kind.toLowerCase() === 'l') roots.wide(value);
    else roots.word(coreSigned(value));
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
      const positional = coreReference(signature) && length <= coreShortReferenceLength;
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
        if (coreReference(kind) ? value !== null : kind === 'e' || (value !== 0 && value !== 0n))
          mask |= 1 << slot;
      }
      // Slot 31 sets the sign bit. The header needs an unsigned word.
      mask >>>= 0;
      const split = (mask & 1) && signature[0].toLowerCase() === 'i';
      const first = split ? coreSigned(values[0]) : 0, prefix = split ? first & 127 : undefined;
      const cols = columns(layout, mask, prefix);
      if (split) highWord(coreColumn(cols, 0, open), first >>> 7);
      // Record discovery as IDs are assigned. Two fields can name the
      // same new child, and only the first omits its reference tag.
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
  const framing = new CoreWriter();
  framing.word(0);
  if (roots.position > 0xffffffff - 1 - coreSectionName.length) throw new Error('Miricl image section exceeds the 32-bit size limit.');
  framing.word(1 + coreSectionName.length + roots.position);
  framing.word(coreSectionName.length);
  framing.append(coreSectionName);
  base = savedCoreBase(base, coldSize);
  const image = new Uint8Array(base.length + framing.position + roots.position);
  image.set(base);
  image.set(framing.result(), base.length);
  image.set(roots.result(), base.length + framing.position);
  return image;
}

function compactNativeEntries(module, bytes, imports, exports) {
  const sections = WebAssembly.Module.customSections(module, 'miricl.entries');
  const fail = reason => { throw new Error(`Invalid native entry metadata: ${reason}.`); };
  const exported = exports.some(entry => entry.name === 'entries' && entry.kind === 'table');
  if (!sections.length) {
    if (exported) fail('missing section for entries table');
    for (const {kind} of wasmSections(bytes)) if (kind === 8) fail('start function is not permitted');
    return null;
  }
  if (sections.length !== 1) fail('duplicate section');
  const reader = new CoreReader(new Uint8Array(sections[0]));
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
  for (const {kind, payload} of wasmSections(bytes)) {
    if (kind === 8) fail('start function is not permitted');
    if (kind !== 4) continue;
    if (table) fail('duplicate table section');
    const section = new CoreReader(payload);
    if (section.word() !== 1 || section.byte() !== 112 || section.word() !== 1 ||
        section.word() !== size || section.word() !== size || section.position !== payload.length)
      fail('expected one fixed funcref table matching the entries');
    table = true;
  }
  if (!table || imports.some(entry => entry.kind === 'table')) fail('entry table must be defined by the module');
  if (!exported) fail('missing entries table export');
  return {count, size, descriptors};
}

// Common operand shapes in the source-site scanner. Leave zero for
// opcodes requiring separate decoding and for unsupported instructions.
const nativeOperand = new Uint8Array(256).fill(1, 69, 197);
for (const op of [0,1,5,11,15,26,209,211]) nativeOperand[op] = 1; // No operands.
for (const op of [2,3,4,8,12,13,16,18,32,33,34,35,208,210]) nativeOperand[op] = 2; // One word.

// Read the validated interface and compact table layout once for both
// the source scanner and the independent bounded proof reader.
function nativeLayout(module, bytes, listed, expanded) {
  const imports = WebAssembly.Module.imports(module), exports = WebAssembly.Module.exports(module);
  // Restore aliases follow the original exports. Only the original
  // interface can satisfy a listing or participate in executable proofs.
  if (expanded) exports.length -= expanded.end - expanded.first;
  if (listed && !exports.length) throw new Error('A native module has no export section with entries.');
  const compact = compactNativeEntries(module, bytes, imports, exports);
  const bounds = listed && nativeLocationBounds(bytes, imports, exports, compact);
  return {imports, exports, compact, bounds};
}

// Check executable sites once per module, even when the image contains
// only a factory. A private worker can hold every site of its otherwise
// empty packet. Equal packets can have different attached workers.
function nativeLocationBounds(bytes, imports, exports, compact, serialized) {
  // Classify imports once. Most calls do not affect a source marker,
  // closure constructor or worker attachment.
  const names = imports.filter(row => row.kind === 'function').map(({module, name}) => {
    if (module === 'm') {
      if (['close','close-fixed','close-cached','close1','close2','close3'].includes(name)) return 'close';
      if (['site','debug-close','same-entry','close-scalar','attach-direct','attach-direct-usage'].includes(name))
        return name;
    }
    return null;
  });
  // Four words per role: child ordinal, packet, optional worker and
  // highest marker. -1 is outside both the ordinal and function domains.
  const first = names.length, named = new Map(), roles = [], sites = [], boxed = new Map();
  const fail = () => { throw new Error('Invalid native source instruction or owner.'); };
  const closures = names.includes('debug-close');
  let table;
  function skip(reader, op) {
    if (op === 66) {
      // A source marker only consumes an i32, never an i64.
      while (reader.byte() >= 128) {}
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
      else if ([27,28,31,32,33,34].includes(sub)) reader.byte();
      else if (![14,17,80,81,171,173,174].includes(sub)) fail();
    } else fail();
  }
  function scan(reader, index) {
    const size = reader.word(), end = reader.position + size;
    // The Wasm engine has already validated types, stacks and instruction
    // encodings. Consume immediates of the emitter's subset only. A byte
    // inside a constant, branch table or SIMD shuffle is never an opcode.
    for (let groups = reader.word(); groups--; ) {
      reader.word();
      const type = reader.byte();
      if (type === 99 || type === 100) reader.word();
    }
    const body = reader.bytes;
    let refs = [];
    // Record instruction ordinals only for potential operands. Every
    // instruction advances n, so any intervening instruction breaks adjacency.
    let max = 0, prefix = 0, owner = -3, constant = -3, ref = -3, immediate = 0, child, after, reset;
    // Keep the section reader across bodies. The engine validated their
    // sizes and encodings. Check that the scanner consumes each one exactly.
    for (let n = 0; reader.position < end; n++) {
      const op = body[reader.position++], shape = nativeOperand[op];
      if (shape === 1) continue;
      if (op === 65) {
        constant = n;
        let b, shift = 0;
        immediate = 0;
        do {
          b = body[reader.position++];
          immediate |= (b & 127) << shift;
          shift += 7;
        } while (b >= 128);
        // A fifth group already sets the sign bit of this validated i32.
        if (shift < 32 && (b & 64)) immediate |= -1 << shift;
        continue;
      }
      if (!shape) {
        skip(reader, op);
        continue;
      }
      const arg = body[reader.position] < 128 ? body[reader.position++] : reader.word();
      if (op === 32) {
        if (arg === n) prefix++;
        if (arg === 0) owner = n;
      }
      // NATIVE-ELIDE-LOOP-VALUE-CLEARS can invalidate its clean flag
      // after a closure constructor or worker attachment. Only this
      // adjacent pair consumes its own i32 and leaves both the closure
      // and its externref owner untouched (Wasm checks the local type).
      else if (op === 33 && child && !reset && n === after + 2 && constant === n - 1 && immediate === 0) {
        after = n;
        reset = true;
      } else if (op === 210) {
        ref = n;
        if (arg < first || refs.length === 2) fail();
        if (closures) refs.push(arg);
      } else if (op === 16 || op === 18) {
        const name = names[arg];
        if (name === null) continue;
        if (name === 'site' || name === 'debug-close') {
          if (op !== 16 || owner !== n - 2 || constant !== n - 1 || immediate < 0) fail();
          if (name === 'site') max = Math.max(max, immediate);
          else {
            if (!child || n !== after + 3) fail();
            roles.push(immediate, child[0], child[1] ?? -1, 0);
            child = null;
          }
        } else if (closures && name === 'same-entry') {
          if (refs.length !== 1 || ref !== n - 1) fail();
          refs.pop();
        } else if (closures && (name === 'close' || name === 'close-scalar')) {
          if (child || refs.length !== (name === 'close-scalar' ? 2 : 1)) fail();
          child = refs;
          refs = [];
          after = n;
          reset = false;
        } else if (closures && (name === 'attach-direct' || name === 'attach-direct-usage')) {
          if (!child || child.length !== 1 || refs.length !== 1 || (name === 'attach-direct' ? ref : constant) !== n - 1 ||
              n !== after + (name === 'attach-direct' ? 2 : 3)) fail();
          child.push(refs.pop());
          after = n;
          reset = false;
        } else if (op === 16 && arg >= first && n === prefix && (n === 5 || n === 17)) {
          // A multiple-value adapter forwards all padded parameters to
          // the private worker before boxing its results.
          boxed.set(index, arg);
        }
      }
    }
    if (child || (closures && refs.length) || reader.position !== end) fail();
    sites[index] = max;
  }
  for (const {kind, payload} of wasmSections(bytes)) {
    const reader = new CoreReader(payload);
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
      for (let j = first, end = first + reader.word(); j < end; j++) scan(reader, j);
    }
  }
  const single = named.has('entry');
  if (compact && !table) fail();
  const entryStart = roles.length;
  let direct = compact?.count;
  for (let j = 0; ; j++) {
    const name = single ? 'entry' : 'entry' + j;
    const packet = compact ? j < compact.count ? table[j] : undefined : named.get(name);
    if (packet === undefined) break;
    let worker = compact?.descriptors[j] ? table[direct++] : named.get('scalar-' + name);
    if (!compact) {
      for (let k = 0; k <= 16; k++) {
        const target = named.get('direct-' + name + '-' + k);
        if (target !== undefined) {worker = target; break;}
      }
    }
    roles.push(-1, packet, worker ?? -1, 0);
    if (single) break;
  }
  const claimed = new Uint8Array(sites.length);
  for (let i = 0; i < roles.length; i += 4) {
    const packet = roles[i + 1], worker = roles[i + 2], target = boxed.get(worker);
    if (sites[packet] === undefined || worker >= 0 && sites[worker] === undefined) fail();
    claimed[packet] = 1;
    if (worker >= 0) claimed[worker] = 1;
    if (target !== undefined) claimed[target] = 1;
    roles[i + 3] = Math.max(sites[packet], sites[worker] || 0, sites[target] || 0);
  }
  if (roles.length === entryStart || sites.some((max, index) => max && !claimed[index])) fail();
  const data = {roles: serialized ? new Float64Array(roles) : roles, entryStart, single, marked: sites.some(Boolean)};
  return [first, sites.length, bytes.length, serialized ? data : nativeLocationChecker(data), roles.length / 4];
}

// Keep the scanner's results separate from the closure over the restoring
// VM's vectors. Only the former can cross a worker boundary.
function nativeLocationChecker({roles, entryStart, single, marked}) {
  const fail = () => { throw new Error('Invalid native source instruction or owner.'); };
  return (indices, maps, ids, vectors, saved) => {
    if (indices === null) {
      if (marked) throw new Error('Missing native source descriptor.');
      return;
    }
    const at = vectors.read, count = vectors.length(indices);
    const length = ids === null ? 0 : vectors.length(ids);
    const entries = (roles.length - entryStart) / 4;
    if (!saved && length !== (single ? 0 : entries)) fail();
    const owners = new Map(), unlisted = new Set();
    function check(id, role) {
      const packet = roles[role + 1], worker = roles[role + 2], max = roles[role + 3];
      if (!Number.isInteger(id) || id < 0 || id >= count) fail();
      const index = at(indices, id), map = maps === null ? null : at(maps, id);
      const old = owners.get(id);
      if (old !== undefined && (roles[old + 1] !== packet || roles[old + 2] !== worker) ||
          index !== null && index !== packet || map !== null && at(map, 0) !== packet) fail();
      if ((map === null ? 0 : at(map, 3)) !== max)
        throw new Error('Invalid native source marker range at ordinal ' + id + '.');
      owners.set(id, role);
    }
    for (let i = 0; i < entryStart; i += 4) check(roles[i], i);
    let next = 0;
    for (let i = 0, role = entryStart; i < entries; i++, role += 4) {
      if (single) check(0, role);
      else if (!saved) check(at(ids, i), role);
      else if (next < length && at(ids, next) === i) {
        if (next + 1 >= length) fail();
        check(at(ids, next + 1), role);
        next += 2;
      } else if (roles[role + 3]) fail();
      else unlisted.add(roles[role + 1]);
    }
    if (saved && next !== length) fail();
    for (let id = 0; id < count; id++)
      if (!owners.has(id) && (at(indices, id) !== null || maps !== null && at(maps, id) !== null)) fail();
    return (id, packet, worker, map) => {
      // Check each installed owner, including siblings sharing a descriptor.
      if (map !== (maps === null ? null : at(maps, id))) fail();
      const expected = owners.get(id);
      if (expected !== undefined ? roles[expected + 1] !== packet || worker !== undefined && worker !== roles[expected + 2]
                   : !unlisted.has(packet)) fail();
    };
  };
}

// Some engines keep a copy of the constructor's entire caller URL for
// every module. A data URL can contain the whole embedded adapter. Keep
// that constructor in a short standalone module in data URL embeddings.
let nativeWasmModule = bytes => new WebAssembly.Module(bytes);

// Preflighting a bundle without a descriptor must inspect the module
// that will actually supply its entries. A mutable Lisp byte string is
// the cache key, not the authority for an existing instance.
function cachedNativeModule(owner, imports, code, unmarked) {
  const vm = owner.vm, key = vm['native-code-storage'](code);
  let loaded = owner.nativeModules.get(key);
  if (!loaded) {
    const [address, size] = vm['native-code-bytes'](key);
    const bytes = new Uint8Array(vm.memory.buffer, address, size).slice();
    const module = nativeWasmModule(bytes);
    const check = WebAssembly.Module.imports(module).some(row => row.module === 'm' && row.name === 'site')
      ? () => nativeLayout(module, bytes, true).bounds[3](null) : null;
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
  table.set(1, new WebAssembly.Instance(nativeCompilerBridge, {host:{service(code, ids, info) {
    try {
      if (info === null) {
        cachedNativeModule(owner, imports, code, true);
        return null;
      }
      // This private snapshot must match the installed module byte
      // for byte before the runtime can attach any of its maps.
      const [address, size] = vm['native-code-bytes'](code);
      const bytes = new Uint8Array(vm.memory.buffer, address, size);
      const {bounds} = nativeLayout(nativeWasmModule(bytes), bytes, true);
      bounds[3](vectors.read(info, 0), vectors.read(info, 1), ids, vectors, false);
      return null;
    } catch (error) {
      if (error instanceof WebAssembly.Exception) throw error;
      return owner.javascript.makeText(String(error.message).slice(0, 256).toWellFormed());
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
    // Public workers require a single externref result. Reserve -2 and -3
    // for a private tuple body with exactly five externref parameters and
    // that many externref results. Reject unsupported type encodings.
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
    for (const {kind, payload} of wasmSections(bytes)) {
      spend();
      const section = new CoreReader(payload);
      if (kind === 1) {
        for (let n = count(section); n--; ) {
          const form = section.byte();
          if (form === 96) {
            const parameters = externCount(section), results = externCount(section);
            arities.push(results === 1 ? parameters :
              parameters === 5 && (results === 2 || results === 3) ? -results : -1);
            continue;
          }
          // Recognize only the fixed GC prefix, preserving type indices.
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
      // 0 is unknown, 1 is NIL, and 2+n is Lisp argument n. The closure
      // and padding arguments cannot authorize a returned value.
      try {
        const body = bodies[index - functions.length], width = arity <= 4 ? 4 : 16;
        if (!body || body.length > 1024 || arities[types[index - functions.length]] !== width + 1) return 0;
        const reader = new CoreReader(body), locals = [0], stack = [];
        for (let arg = 0; arg < width; arg++) locals.push(arg < arity ? arg + 2 : 0);
        for (let groups = count(reader); groups--; ) {
          const n = count(reader);
          if (locals.length + n > 64 || reader.byte() !== 111) return 0;
          for (let j = 0; j < n; j++) locals.push(1); // externref locals initialize to NIL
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
    // Saved bindings never consume direct certifications. Recheck the
    // independent projection and packet authorities on every install.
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
    // At direct method entry local 0 is the closure and local 1 is the
    // lexical context. This proof depends on neither arity nor imports.
    // The module has passed Wasm validation. Every LOCAL.GET 1 starts
    // with 20 01 or 20 81 hex, even for an overlong unsigned LEB. An
    // accidental match inside another instruction only costs a proof.
    let contextBudget = 65536;
    function ignoresFirst(body) {
      if (body.length > 2048 || (contextBudget -= body.length) < 0) return false;
      for (let i = 0; i + 1 < body.length; i++) {
        if (body[i] !== 32 || (body[i + 1] & 127) !== 1) continue;
        // Register allocation can reuse an unused parameter. Stop at
        // control flow that could bypass the store. A call can observe
        // this activation's local only after an explicit LOCAL.GET.
        const reader = new CoreReader(body);
        for (let n = reader.word(); n--; ) {
          reader.word();
          if (![127,126,125,124,123,111,109,108,112].includes(reader.byte())) return false;
        }
        for (;;) {
          const op = reader.byte();
          if (op === 2 || op === 208) {
            if (reader.byte() !== (op === 2 ? 64 : 111)) return false; // BLOCK, REF.NULL EXTERN
          } else if (op === 32 || op === 33 || op === 34) {
            if (reader.word() === 1) return op !== 32;
          } else if ([16,35,65,66,210].includes(op)) {
            // CALL, GLOBAL.GET, integer constants and REF.FUNC each
            // carry one validated LEB, possibly signed or padded.
            while (reader.byte() >= 128) {}
          } else if (op === 251) {
            if (![15,26,27,28,29].includes(reader.word())) return false;
          // Only DROP, numeric operations, REF.IS_NULL and REF.EQ
          // remain among the no-immediate instructions.
          } else if (op < 26 || nativeOperand[op] !== 1) return false;
        }
      }
      return true;
    }
    // The engine has validated the signed i32 encoding. The fifth
    // group, if present, already contains the sign bit.
    function integer(reader) {
      let b, value = 0, shift = 0;
      do {
        b = reader.byte();
        value |= (b & 127) << shift;
        shift += 7;
      } while (b >= 128);
      if (shift < 32 && (b & 64)) value |= -1 << shift;
      return value;
    }
    // Wasm validation supplies the stack and branch typing. No branch
    // escapes the final result publication. SITE and fixed CAPTURE are
    // the only owner observations. A poll must precede every fork.
    // Only the grouped caller can satisfy the additional obligations
    // encoded above the 13-bit source bound.
    let leafBudget = 65536;
    const tuplePrefix = [0,32,0,32,1,32,2,32,3,32,4,16];
    function leafSites(body, width) {
      if (body.length > 512 || (leafBudget -= body.length) < 0) return 0;
      const used = new Set();
      let reader = new CoreReader(body), steps = 0;
      let depth = 0, highest = 0, locals = 0, captures = 0, flags = 0, straight = true;
      // The fixed-result adapter forwards the owner and four slots verbatim
      // to one local tuple body, then publishes every component in order.
      // Charge both bodies to one proof and authenticate both sets of imports
      // against the wrapper's instance. Never follow another local call.
      if (width === 4 && tuplePrefix.every((b, i) => body[i] === b)) {
        reader.position = tuplePrefix.length;
        const index = reader.word() - functions.length;
        if (index < 0 || index >= bodies.length || reader.byte() !== 16) return 0;
        const count = -arities[types[index]], publish = functions[reader.word()];
        if ((count !== 2 && count !== 3) || publish?.module !== 'm' ||
            publish.name !== 'return' + count || arities[publish.type] !== count ||
            reader.byte() !== 11 || reader.position !== body.length) return 0;
        const inner = bodies[index];
        if (body.length + inner.length > 512 || (leafBudget -= inner.length) < 0) return 0;
        used.add(publish.name);
        flags = 32768;
        steps = 8; // Five LOCAL.GETs, two CALLs and END.
        body = inner;
        reader = new CoreReader(body);
      }
      function imported() {
        const target = functions[reader.word()];
        if (target?.module !== 'm') return;
        used.add(target.name);
        return target.name;
      }
      for (let groups = reader.word(); groups--; ) {
        if ((locals += reader.word()) > 64 || reader.byte() !== 111) return 0;
      }
      for (; steps + captures < 128; steps++) {
        const op = reader.byte();
        if (op === 32) {
          if (reader.word()) continue;
          if (reader.byte() !== 65) return 0;
          const index = integer(reader);
          if (index < 0 || reader.byte() !== 16) return 0;
          const name = imported();
          if (name === 'capture') captures = Math.max(captures, index + 1);
          else if (name === 'site' && index && index <= 4096) highest = Math.max(highest, index);
          else return 0;
        } else if (op === 33 || op === 34) {
          if (!reader.word()) return 0;
        } else if (op === 208) {
          if (reader.byte() !== 111) return 0;
        } else if (op === 65) {
          // I32.CONST, REF.I31, EXTERN.CONVERT_ANY.
          while (reader.byte() >= 128) {}
          if (reader.byte() !== 251 || reader.word() !== 28 ||
              reader.byte() !== 251 || reader.word() !== 27) return 0;
        } else if (op === 2 || op === 4) {
          if (![64,111].includes(reader.byte()) || ++depth > 16) return 0;
          if (op === 4) straight = false;
        } else if (op === 11) {
          if (!depth--) {
            if (!(flags & 32768) || reader.position !== body.length) return 0;
            return {bits:(captures << 16) | flags | (highest + 1), used};
          }
        } else if (op === 12 || op === 13) {
          if (reader.word() >= depth) return 0;
          straight = false;
        } else if (op === 16 || op === 18) {
          const name = imported();
          if (op === 16) {
            if (name === 'eq-test' || name === 'eq-inline' || name === 'boolean') continue;
            if (name === 'poll' && straight) { straight = false; flags |= 8192; continue; }
            if (name === 'js-eq-test') { flags |= 16384; continue; }
          }
          if (flags & 32768) return 0; // A tuple body cannot publish its own group.
          if (name === 'return2' || name === 'return3') flags |= 32768;
          else if (name !== 'return1') return 0;
          if (depth || reader.byte() !== 11 || reader.position !== body.length) return 0;
          return {bits:(captures << 16) | flags | (highest + 1), used};
        } else if (![5,26,69,209].includes(op)) return 0; // ELSE, DROP, I32.EQZ, REF.IS_NULL
      }
      return 0;
    }
    // Validate a single path through a narrow direct worker on physical
    // i31 arguments and an i31 arithmetic result. Only the runtime knows
    // which operation codes have that contract. It must also admit every
    // read slot, the live map and the live literal at each use.
    let loopBudget = 65536;
    function loopWorker(body) {
      if (body.length > 512 || (loopBudget -= body.length) < 0) return;
      const reader = new CoreReader(body), locals = [-1,0,1,2,3], stack = [], blocks = [];
      const used = new Set();
      // The four origins and one immediate are the only operand sources.
      // The result, a known true predicate and the type literal are distinct.
      const literal = 4, result = 5, truth = 6, type = 7;
      let n = 0, code = 0, left, right = 0, immediate, reads = 0, poll = 0, highest = 0, slot = 0, checked = false;
      try {
        for (let groups = reader.word(); groups--; ) {
          const count = reader.word();
          if (reader.byte() !== 111 || locals.length + count > 64) return;
          locals.length += count;
        }
        while (reader.position < body.length) {
          const op = reader.byte();
          if (op === 32) {
            const origin = locals[reader.word()];
            if (origin === undefined) return;
            if (origin >= 0 && origin < literal) reads |= 1 << origin;
            stack.push(origin);
          } else if (op === 33 || op === 34) {
            const local = reader.word();
            if (!local || !stack.length) return;
            locals[local] = stack.at(-1);
            if (op === 33) stack.pop();
          } else if (op === 65) {
            const value = integer(reader);
            if (body[reader.position] === 251) {
              if (reader.byte() !== 251 || reader.word() !== 28 ||
                  reader.byte() !== 251 || reader.word() !== 27 ||
                  value !== (value << 1 >> 1) || immediate !== undefined && value !== immediate) return;
              immediate = value;
              stack.push(literal);
            } else stack.push(value);
          } else if (op === 66) {
            const b = reader.byte();
            if (b !== 0 && b !== 127) return;
            stack.push(b);
          } else if (op === 2) {
            const t = reader.byte();
            if (t !== 64 && t !== 111) return;
            blocks.push(stack.length + (t === 111));
          } else if (op === 11) {
            if (blocks.pop() !== stack.length) return;
          } else if (op === 209) {
            // REF.IS_NULL of the proven true result followed by BR_IF.
            if (stack.pop() !== truth || reader.byte() !== 13 || reader.word() >= blocks.length) return;
          } else if (op === 12) {
            // Follow only a forward exit that discards no stack values.
            // Consume each skipped instruction, including its immediates,
            // through the selected block's END before examining the rest.
            let depth = reader.word() + 1;
            if (blocks[blocks.length - depth] !== stack.length) return;
            blocks.length -= depth;
            while (depth) {
              const next = reader.byte();
              if (next === 11) depth--;
              else if (next === 65 || next === 66) { while (reader.byte() >= 128) {} }
              else if (next >= 2 && next <= 4) {
                if (![64,111].includes(reader.byte())) return;
                depth++;
              } else if (nativeOperand[next] === 2) reader.word();
              else if (nativeOperand[next] !== 1) return;
            }
          } else if (op === 16 || op === 18) {
            const target = functions[reader.word()];
            if (target?.module !== 'm') return;
            const name = target.name;
            used.add(name);
            if (name === 'return1') {
              if (op !== 18 && reader.byte() !== 15 &&
                  (blocks.length || body[reader.position - 1] !== 11 || reader.position !== body.length)) return;
              const answer = stack.pop();
              if (stack.length || !!slot !== checked ||
                  (n ? answer !== result : !(answer >= 0 && answer < literal))) return;
              return {used, args:[n,code,n ? left : answer,right,immediate ?? 0,reads,poll,highest,slot]};
            }
            if (op !== 16) return;
            if (name === 'site' || name === 'literal') {
              const index = stack.pop();
              if (stack.pop() !== -1) return;
              if (name === 'site') {
                if (!(index > 0 && index <= 4096)) return;
                highest = Math.max(highest, index);
              } else {
                if (slot || !(index >= 0 && index < 255)) return;
                slot = index + 1;
                stack.push(type);
              }
            } else if (name === 'poll') {
              if (poll++) return;
            } else if (name === 'integer-p-inline') {
              const source = stack.pop();
              if (!(source >= 0 && source <= result)) return;
              stack.push(truth);
            } else if (name === 'standard-call1' || name === 'standard-call2' || name === 'ieee-binary') {
              if (n) return;
              n = name === 'standard-call1' ? 1 : 2;
              if (n === 2) right = stack.pop();
              left = stack.pop();
              code = stack.pop();
              if (!(left >= 0 && left <= literal && right >= 0 && right <= literal)) return;
              stack.push(result);
            } else if (name === 'typep-integer-range') {
              if (!n || !slot || checked || stack.pop() !== 127 || stack.pop() !== 0 ||
                  stack.pop() !== type || stack.pop() !== result || stack.pop() !== 2) return;
              checked = true;
              stack.push(truth);
            } else return;
          } else return;
        }
      } catch {}
    }
    const projections = new Map();
    const scalarPackets = new Map(), checkedPackets = new Map();
    function firstIngress(reader) {
      // Only a call to this instance's real ingress before *any* other
      // instruction can receive a runtime-owned packet. No forwarding
      // copies of the foreign argument, including a leading LOCAL.TEE.
      for (let groups = count(reader); groups--; ) {
        reader.word();
        if (![127,126,125,124,123,111,109,108,112].includes(reader.byte())) return false;
      }
      if (reader.byte() !== 32 || reader.word() !== 1 || reader.byte() !== 16) return false;
      const call = functions[reader.word()];
      if (call?.module !== 'm' || call.name !== 'ingress-arguments' || arities[call.type] !== 1) return 0;
      const store = reader.byte();
      if ((store !== 33 && store !== 34) || reader.word() !== 1) return 0;
      // A TEE here copies only the replacement, after the checked
      // ingress. A TEE before the CALL would preserve foreign storage.
      return firstArityCheck(reader, store === 34) ? 2 : 1;
    }
    // Permission 2 extends the handoff only to this packet's initial
    // count check. No local can alias it before then. Empty BLOCKs and
    // the initial environment read are inert. The source marker revokes
    // the handoff before its general decoder can signal or service work.
    function firstArityCheck(reader, tee) {
      function imported(name) {
        const row = functions[reader.word()];
        return row?.module === 'm' && row.name === name;
      }
      function immediate() {
        if (reader.byte() !== 65) return false;
        reader.word();
        return true;
      }
      function checked() {
        return immediate() && immediate() && reader.byte() === 16 && imported('check-arguments');
      }
      if (tee) return checked();
      if (reader.bytes[reader.position] === 16) {
        reader.byte();
        if (!imported('environment') || reader.byte() !== 33 || reader.word() < 2) return false;
      }
      while (reader.bytes[reader.position] === 2) {
        spend();
        reader.byte();
        if (reader.byte() !== 64) return false;
      }
      if (reader.byte() !== 32) return false;
      let local = reader.word();
      if (local === 0) {
        if (!immediate() || reader.byte() !== 16 || !imported('site') || reader.byte() !== 32) return false;
        local = reader.word();
      }
      return local === 1 && checked();
    }
    const prefix = [0,32,0,65,127,32,1,208,111,208,111,208,111,208,111,18];
    for (let worker = 0; worker < bodies.length && budget > 0; worker++) {
      const signature = arities[types[worker]];
      if (signature === 2) {
        const body = new CoreReader(bodies[worker]), permission = firstIngress(body);
        if (permission) checkedPackets.set(functions.length + worker, permission);
        // The packet entry must forward its actual owner and packet to this
        // particular worker, with the sentinel count and all padding intact.
        if (body.bytes.length > prefix.length && prefix.every((b, j) => body.bytes[j] === b)) {
          body.position = prefix.length;
          const target = body.word();
          if (body.byte() === 11 && body.position === body.bytes.length && bodies[target - functions.length]) {
            const mask = scalarDiscardCounts(new CoreReader(bodies[target - functions.length]), functions);
            if (mask) scalarPackets.set(functions.length + worker, {target, mask});
          }
        }
      }
      const width = signature === 5 ? 4 : signature === 17 ? 16 : 0;
      if (!width) continue;
      const index = functions.length + worker, origin = projection(index, width);
      const discard = ignoresFirst(bodies[worker]);
      const leaf = leafSites(bodies[worker], width);
      const loop = width === 4 && loopWorker(bodies[worker]);
      if (origin || discard || leaf || loop) projections.set(index, {width, origin, discard, leaf, loop});
    }
    return {named, compact: certified, projections, scalarPackets, checkedPackets, functionExports};
  } catch {
    return null;
  }
}

function bindCompactNativeEntries(layout, instance, vm, proofs, saved) {
  if (!layout) return null;
  const table = instance.exports.entries;
  if (!(table instanceof WebAssembly.Table) || table.length !== layout.size)
    throw new Error('Invalid native entry metadata: exported table does not match its layout.');
  function read(index, signature) {
    const entry = table.get(index);
    if (typeof entry !== 'function' || !vm['native-entry-valid'](entry, signature))
      throw new Error(`Invalid native entry metadata: entry ${index} has the wrong function signature.`);
    return entry;
  }
  // Saved bindings select functions by index. Check every slot but only
  // materialize attachment descriptors for an ordinary installation.
  const functions = [], direct = [];
  for (let index = 0; index < layout.count; index++) {
    const entry = read(index, 0);
    if (!saved) functions.push(entry);
  }
  let slot = layout.count;
  for (const descriptor of layout.descriptors) {
    const arity = (descriptor & 31) - 1;
    const entry = descriptor && read(slot, arity <= 4 ? 1 : 2);
    if (!saved) direct.push(descriptor ? {certified: proofs?.compact.has(slot) ?? false,
      entry, arity, usage: (descriptor >>> 5) ? (descriptor >>> 5) - 1 : undefined} : null);
    if (descriptor) slot++;
  }
  return saved ? null : {functions, direct};
}

const projectionAuthorities = new WeakMap();
const scalarPacketAuthorities = new WeakMap();
function scalarDiscardCounts(reader, imports) {
  for (let groups = reader.word(); groups--; ) {
    if (groups > 31) return 0;
    reader.word();
    if (![127,126,125,124,111,109].includes(reader.byte())) return 0;
  }
  // No instruction may use or copy any operand before checked ingress.
  // After the store, arbitrary subsequent code can see only its result.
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
const projectionBridge = hostBridge([funcref, i32], [i32]);
const arityBridge = hostBridge([funcref, funcref, externref, i32, i32], [externref]);
function attachRoot(vm, fn, entry, arity, usage, certified) {
  if (typeof usage === "number") {
    if (!Number.isInteger(usage) || usage < 0 || usage >= 2 ** arity)
      throw new Error("Invalid native argument usage mask.");
    if (!certified) return vm["core-attach-direct-root-usage"](fn, entry, arity, usage);
  }
  const attached = vm[certified ? "core-native-attach-certified-root" : "native-attach-direct-root"](fn, entry, arity);
  if (certified) bindLoopWorker(vm, entry, attached);
  return certified && typeof usage === "number" ? vm["native-set-argument-usage"](attached, usage) : attached;
}
function bindLoopWorker(vm, worker, code) {
  const loop = projectionAuthorities.get(vm)?.get(worker)?.loop;
  if (loop) vm['core-install-loop-worker'](code, ...loop.args);
}
const scalarOwnerBridge = hostBridge([externref, i32], [i32]);
const scalarPacketBridge = hostBridge([funcref, funcref], [i32]);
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
  table.set(1, new WebAssembly.Instance(scalarPacketBridge, {host:{service(packet, worker) {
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
      bindLoopWorker(vm, worker, code);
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
    // Independent permissions for context discard (bit 0) and execution
    // without a frame (width bit 1, SITE bound bits 2..14, then poll,
    // wrapper exclusion, multiple results and checked capture extent).
    if (arity === -1) return (p?.discard ? 1 : 0) | (p?.leaf ? (p.leaf << 2) | (p.width === 16 ? 2 : 0) : 0);
    return p && p.width === (arity <= 4 ? 4 : 16) && p.origin <= arity + 1 ? p.origin : 0;
  }}}).exports.service);
}
const nativeInterfaceLimit = 1 << 20;
const pollTypes = [0x7e, 0x7f, 0x7f];
function promoteNative(bytes, offsets) {
  const promoted = bytes.slice();
  for (const offset of offsets) promoted[offset] = 1;
  return nativeWasmModule(promoted);
}
function instantiateNative(module, bytes, vm, imports, descriptors, promoted) {
  // WebAssembly ref.eq accepts eqref operands. Compare the actual exported
  // Wasm functions here, preserving identity across every module instance.
  if (descriptors.some(entry => entry.module === "m" && entry.name === "same-entry"))
    imports = {__proto__: null, ...imports, m: {__proto__: imports.m,
      "same-entry": (actual, expected) => actual === expected ||
        (savedEntries.get(actual)?.target ?? actual) === (savedEntries.get(expected)?.target ?? expected)}};
  if (!promoted && !descriptors.some(entry => entry.module === "p" ||
      entry.module === "m" && entry.name === "poll-token")) {
    return new WebAssembly.Instance(module, imports);
  }

  const fail = reason => { throw new Error(`Invalid native poll imports: ${reason}.`); };
  const offsets = [];
  let tokenIndex = -1, sectionCount = 0;
  for (const {kind, payload} of wasmSections(bytes)) {
    if (++sectionCount > 256) fail("too many Wasm sections");
    if (kind === 8) fail("start function");
    if (kind !== 2 && kind !== 7) continue;
    if (payload.length > nativeInterfaceLimit) fail("oversized import or export section");
    const section = new CoreReader(payload);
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
              section.take(1)[0] !== pollTypes[slot]) fail("unexpected poll global");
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
    if (promoted) module = nativeWasmModule(bytes);
    return new WebAssembly.Instance(module, {...imports, p: {epoch: 0n, active: 1, debug: 1}});
  }

  // Only bind live state after checking the immutable imports and every
  // actual export. Require the exact same promotion on a prepared module.
  if (promoted?.length !== offsets.length || !offsets.every((offset, i) => promoted[i] === offset))
    module = promoteNative(bytes, offsets);
  return new WebAssembly.Instance(module, {
    ...imports, p: {epoch, active, debug},
    m: {__proto__: imports.m, "poll-token": token},
  });
}

function exposeNativeEntries(bytes, indices, aliases, part) {
  if (!part) {
    for (const row of wasmSections(bytes)) if (row.kind === 7) { part = row; break; }
    if (!part) throw new Error("A saved native module has no export section.");
  }
  const {payload, start, end} = part;
  const reader = new CoreReader(payload), count = reader.word(), section = new CoreWriter();
  const added = aliases ? indices.size : indices.end - indices.first;
  if (!aliases && payload.length + added > nativeInterfaceLimit) return;
  section.reserve(Math.min(nativeInterfaceLimit, payload.length + 8 * added + 4));
  section.word(count + added);
  section.append(payload.subarray(reader.position));
  function add(index, name) {
    // Aliases contain only ASCII digits and underscores.
    section.word(name.length);
    for (let i = 0; i < name.length; i++) section.byte(name.charCodeAt(i));
    section.word(0);
    section.word(index);
  }
  if (aliases) for (const index of indices) add(index, aliases.get(index));
  else for (let i = indices.first; i < indices.end; i++) add(i, '_' + i);
  // Speculative aliases must not make an otherwise valid set of
  // requested exports exceed the poll validator's section bound.
  if (!aliases && section.position > nativeInterfaceLimit) return;
  const result = new CoreWriter();
  result.reserve(bytes.length - payload.length + section.position + 4);
  result.append(bytes.subarray(0, start));
  result.word(7);
  result.word(section.position);
  result.append(section.result());
  result.append(bytes.subarray(end));
  return result.result();
}

function savedNativeHeader(bytes) {
  let first = 0, count = 0, promoted, functions;
  for (const part of wasmSections(bytes)) {
    const {kind, payload} = part;
    if (kind === 2) {
      const reader = new CoreReader(payload);
      for (let n = reader.word(); n--; ) {
        const scope = reader.word(), start = reader.position;
        reader.position += scope;
        const field = reader.word();
        reader.position += field;
        const tag = reader.byte();
        if (tag === 0) first++;
        else if (tag === 4) reader.byte();
        else if (tag === 3 && scope === 1 && payload[start] === 112 &&
            reader.byte() === pollTypes[promoted?.length ?? 0] && reader.byte() === 0) {
          (promoted ??= []).push(payload.byteOffset - bytes.byteOffset + reader.position - 1);
          continue;
        } else return;
        reader.word();
      }
    } else if (kind === 3) {
      functions = part;
      count = new CoreReader(payload).word();
      if (16 * count >= bytes.length) return;
    } else if (kind === 7 && count) {
      return {first, count, promoted, functions, exports: part};
    }
  }
}

// A saved closure or a fresh proof can need any defined function. Expose
// these in one compilation, even before worker discovery knows the live
// indices. Section 7 follows all imports, so poll offsets stay fixed.
function expandSavedNative(bytes, header) {
  if (!header) return;
  const {first, count, promoted} = header;
  const expanded = {first, end: first + count, promoted};
  expanded.bytes = exposeNativeEntries(bytes, expanded, null, header.exports);
  if (expanded.bytes) return expanded;
}

function validatedNativeHeader(bytes) {
  // An extra export can declare REF.FUNC and promotion can permit a
  // GLOBAL.SET. Validate the original before either change. The ordinary
  // constructor diagnoses a rejected module with the engine's exact error.
  return WebAssembly.validate(bytes) ? savedNativeHeader(bytes) ?? null : null;
}

function compileSavedNative(bytes, header = validatedNativeHeader(bytes)) {
  const expanded = expandSavedNative(bytes, header);
  if (expanded) {
    const {bytes: copy, promoted} = expanded;
    try {
      return {module: promoted ? promoteNative(copy, promoted) : nativeWasmModule(copy), expanded};
    } catch (error) {
      // A colliding name or engine export limit needs exact aliases.
      if (!(error instanceof WebAssembly.CompileError)) throw error;
    }
  }
  return {module: nativeWasmModule(bytes)};
}

// Eager machine-code generation can cost many times the size of the saved
// Wasm. Keep native modules with a fixed entry table in their precompiled
// form until first use. These three shared adapter modules provide a batch
// of forwarding functions for each saved signature. Sixty-four slots keep
// every I32.CONST a single signed byte. Allocate more batches as needed.
const forwardingModules = [];
function appendSection(writer, kind, payload) {
  writer.byte(kind);
  writer.word(payload.length);
  writer.append(payload);
}
function forwardingModule(arity) {
  const module = new CoreWriter(), code = new CoreWriter();
  module.append([0,97,115,109,1,0,0,0]);
  appendSection(module, 1, [2,96,0,0,96,arity,...Array(arity).fill(externref),1,externref]);
  appendSection(module, 2, [1,1,109,1,102,0,0]); // m.f, the initializer
  appendSection(module, 3, [64,...Array(64).fill(1)]);
  appendSection(module, 4, [1,funcref,1,64,64]);
  appendSection(module, 7, [1,1,116,1,0]); // t, the private target table
  // Export only the table. Take just the needed forwarders out of it,
  // leaving their slots empty until first use.
  appendSection(module, 9, [1,0,65,0,11,64,...Array.from({length:64}, (_, i) => i + 1)]);
  code.word(64);
  for (let i = 0; i < 64; i++) {
    // TABLE.GET, REF.IS_NULL, IF, CALL initializer, END. The initializer
    // returns before any native code can yield, throw or call back into us.
    const body = [0,65,i,37,0,209,4,64,16,0,11];
    for (let j = 0; j < arity; j++) body.push(32,j);
    body.push(65,i,19,1,0,11); // RETURN_CALL_INDIRECT
    code.byte(body.length);
    code.append(body);
  }
  appendSection(module, 10, code.result());
  return nativeWasmModule(module.result());
}

function forwardSavedNative(bytes, vm, imports, requested, arities) {
  const bindings = new Map(), batches = [];
  let pending = [];
  function initialize() {
    // No start functions or imported tables. Installation does not run
    // guest code. Publish all targets together from this exact instance.
    const loaded = loadNativeInstance(null, bytes, vm, imports, requested, false);
    for (const [table, slot, saved] of pending) {
      saved.target = loaded.bindings.get(saved.index);
      table.set(slot, saved.target);
    }
    bytes = requested = pending = null;
  }
  for (const index of requested) {
    const arity = arities.get(index);
    let batch = batches[arity];
    if (!batch || batch.used === 64) {
      const module = forwardingModules[arity] ??= forwardingModule(arity);
      const {exports} = new WebAssembly.Instance(module, {m:{f:initialize}});
      batches[arity] = batch = {table: exports.t, used: 0};
    }
    const slot = batch.used++, entry = batch.table.get(slot);
    batch.table.set(slot, null);
    const saved = {index};
    savedEntries.set(entry, saved);
    bindings.set(index, entry);
    pending.push([batch.table, slot, saved]);
  }
  return bindings;
}

// Check the complete, unchanged Wasm before considering this path. Use
// a disposable module with the exact import/type prefix and a trap body
// per distinct signature to link the imports and validate every table
// slot without retaining machine code for the whole library. Only the
// original bytes can supply executable entries or proof authority.
function deferSavedNative(bytes, vm, imports, requested, listed, header) {
  const {functions, first, promoted} = header;
  const tableExport = [1,7,101,110,116,114,105,101,115,1,0]; // entries
  const original = header.exports.payload;
  if (original.length !== tableExport.length || !original.every((v, i) => v === tableExport[i])) return;
  // The probe exposes fewer aliases than activation. For poll modules,
  // leave the exact size check to the eager loader unless even all defined
  // functions fit. The count can grow by four bytes and each alias needs
  // at most a length, '_' and ten digits, a kind and a five-byte index.
  if (promoted && original.length + 4 + 18 * header.count > nativeInterfaceLimit) return;
  const types = new Map(), indices = new Uint32Array(header.count);
  const declarations = new CoreReader(functions.payload);
  declarations.word();
  for (let i = 0; i < indices.length; i++) {
    const type = declarations.word();
    if (!types.has(type)) types.set(type, first + types.size);
    indices[i] = types.get(type);
  }
  const check = new CoreWriter();
  check.append(bytes.subarray(0, 8));
  for (const {kind, payload, start, end} of wasmSections(bytes)) {
    if (kind === 3 || kind === 10) {
      const section = new CoreWriter();
      section.word(types.size);
      for (const type of types.keys()) {
        if (kind === 3) section.word(type);
        else section.append([3,0,0,11]); // no locals, UNREACHABLE, END
      }
      appendSection(check, kind, section.result());
    } else if (kind === 9) {
      const reader = new CoreReader(payload), section = new CoreWriter();
      let active = false;
      for (let n = reader.word(); n--; ) {
        const flags = reader.word();
        if (flags === 3 && !reader.byte()) {
          for (let k = reader.word(); k--; ) reader.word();
          continue;
        }
        if (flags || active || reader.byte() !== 65 || reader.byte() || reader.byte() !== 11) return;
        active = true;
        const length = reader.word();
        section.append([1,0,65,0,11]);
        section.word(length);
        for (let j = 0; j < length; j++) {
          const index = indices[reader.word() - first];
          if (index === undefined) return;
          section.word(index);
        }
      }
      if (!active) return;
      appendSection(check, kind, section.result());
    } else if ([0,1,2,4,7].includes(kind)) check.append(bytes.subarray(start, end));
    else return;
  }
  const aliases = {first, end: first + types.size};
  const probe = exposeNativeEntries(check.result(), aliases);
  if (!probe) return;
  const module = promoted ? promoteNative(probe, promoted) : nativeWasmModule(probe);
  const {imports: descriptors, compact, bounds} = nativeLayout(module, bytes, listed, aliases);
  if (!compact) return;
  const instance = instantiateNative(module, probe, vm, imports, descriptors, promoted);
  bindCompactNativeEntries(compact, instance, vm, null, requested);
  const arities = new Map();
  for (const index of requested) {
    const signature = indices[index - first];
    if (signature === undefined) return;
    const entry = instance.exports['_' + signature];
    const valid = vm['native-entry-valid'];
    const arity = valid(entry, 0) ? 2 : valid(entry, 1) ? 5 : valid(entry, 2) ? 17 : 0;
    if (!arity) return;
    arities.set(index, arity);
  }
  return {bindings: forwardSavedNative(bytes, vm, imports, requested, arities), bounds};
}

function loadNativeInstance(module, bytes, vm, imports, requested, listed, prepared, defer) {
  let expanded = prepared?.expanded;
  if (!module) {
    const header = validatedNativeHeader(bytes);
    if (header && defer) {
      const saved = deferSavedNative(bytes, vm, imports, requested, listed, header);
      if (saved) return saved;
    }
    ({module, expanded} = compileSavedNative(bytes, header));
  }
  // Only discovery can tell which saved modules require source checks.
  // Repeat a failed speculative scan for the ordinary diagnostic.
  if (listed && !prepared?.bounds) prepared = undefined;
  const layout = prepared ?? nativeLayout(module, bytes, listed, expanded);
  const {compact, bounds} = layout;
  const descriptors = layout.imports ?? WebAssembly.Module.imports(module);
  if (prepared && listed) bounds[3] = nativeLocationChecker(bounds[3]);
  const proofs = prepared ? prepared.proofs : nativeDirectProofs(bytes, compact, descriptors, layout.exports, requested);
  const known = projectionAuthorities.get(vm);
  const candidates = known && proofs?.projections;
  const packets = scalarPacketAuthorities.get(vm);
  const scalars = packets && imports.m['scalar-ingress'] === vm['native-scalar-ingress'] && proofs?.scalarPackets;
  const checked = packets && imports.m['ingress-arguments'] === vm['native-ingress-arguments'] && proofs?.checkedPackets;
  const targets = new Set(requested);
  if (checked) for (const index of checked.keys()) targets.add(index);
  if (candidates) for (const index of candidates.keys()) targets.add(index);
  if (scalars) for (const [packet, {target}] of scalars) { targets.add(packet); targets.add(target); }
  // Use private aliases only when they cover every requested and proven
  // target. Imported or missing indices need the ordinary path.
  if (expanded) for (const index of targets) {
    if (index >= expanded.first && index < expanded.end) continue;
    expanded = null;
    module = nativeWasmModule(bytes);
    break;
  }
  let names;
  if (expanded) bytes = expanded.bytes;
  else if (targets.size) {
    names = new Map();
    const missing = new Set();
    for (const [name, index] of proofs?.functionExports ?? []) {
      if (targets.has(index)) names.set(index, name);
    }
    const used = new Set((layout.exports ?? WebAssembly.Module.exports(module)).map(entry => entry.name));
    for (const index of targets) {
      if (names.has(index)) continue;
      let alias = '_' + index;
      while (used.has(alias)) alias += '_';
      names.set(index, alias);
      missing.add(index);
    }
    if (missing.size) {
      bytes = exposeNativeEntries(bytes, missing, names);
      module = nativeWasmModule(bytes);
    }
  }
  const instance = instantiateNative(module, bytes, vm, imports, descriptors, expanded?.promoted);
  const entry = index => instance.exports[expanded ? '_' + index : names.get(index)];
  const exact = name => typeof imports.m[name] === 'function' && imports.m[name] === vm['native-' + name];
  if (candidates) {
    const returns = exact('return1');
    for (const [index, proof] of candidates) {
      if (proof.loop && ![...proof.loop.used].every(exact)) proof.loop = null;
      const leaf = proof.leaf && [...proof.leaf.used].every(exact) ? proof.leaf.bits : 0;
      known.set(entry(index), returns ? {...proof, leaf} : {discard:proof.discard, width:proof.width, leaf});
    }
  }
  if (scalars) for (const [packet, {target, mask}] of scalars)
    packets.set(entry(packet), {worker:entry(target), mask});
  // A null worker selects the distinct immediate-ingress query. These
  // entries cannot also begin with the scalar packet forwarding sequence.
  if (checked) {
    const checkedImports = ['environment', 'site', 'check-arguments'].every(exact);
    for (const [index, mask] of checked)
      packets.set(entry(index), {worker:null, mask:checkedImports ? mask : 1});
  }
  const entries = bindCompactNativeEntries(compact, instance, vm, proofs, requested);
  const bindings = requested && new Map();
  if (bindings) for (const index of requested) bindings.set(index, entry(index));
  return {instance, entries, proofs, bindings, bounds: listed && bounds};
}

// A disposable worker imports this exact embedded adapter. It receives
// only private copies of the packed native column and its length stream.
// The executable, its layout and its proofs all come from the same slice.
const nativeWorkerTag = '#miricl-native';
function prepareNativeColumn(source, lengths, transfers) {
  const bytes = unpackCoreBytes(new CoreReader(source)), data = new CoreReader(bytes);
  transfers.push(bytes.buffer);
  const sizes = new CoreReader(lengths), items = [];
  // Bound speculative metadata and its structured clone independently
  // of the byte budget. Larger graphs still have the ordinary reader.
  let budget = 65536;
  while (sizes.position < lengths.length) {
    const part = data.take(sizes.word()), {module, expanded} = compileSavedNative(part);
    for (const {kind, payload} of wasmSections(part)) {
      if ((kind === 2 || kind === 3 || kind === 7) && (budget -= new CoreReader(payload).word()) < 0) return;
    }
    const layout = nativeLayout(module, part, false, expanded), {imports, exports, compact} = layout;
    if ((budget -= compact?.size ?? 0) < 0) return;
    // Code without a listing can use instructions outside the source
    // scanner's subset. A listed module must pass the scan at load time.
    try { layout.bounds = nativeLocationBounds(part, imports, exports, compact, true); }
    catch {}
    if (layout.bounds && (budget -= layout.bounds[4]) < 0) return;
    const proofs = nativeDirectProofs(part, compact, imports, exports, true);
    if (expanded) transfers.push(expanded.bytes.buffer);
    if (layout.bounds) transfers.push(layout.bounds[3].roles.buffer);
    items.push({module, compact, bounds: layout.bounds, expanded, proofs});
  }
  if (data.position === bytes.length) return {bytes, items};
}

if (import.meta.url.endsWith(nativeWorkerTag) && typeof DedicatedWorkerGlobalScope === 'function') {
  self.onmessage = ({data}) => {
    try {
      const transfers = [], result = prepareNativeColumn(...data, transfers);
      self.postMessage(result, result ? transfers : []);
    } catch { self.postMessage(null); }
  };
}

const largeNativeColumn = ({source, lengths}) => source.length > 2 * 1024 * 1024 || lengths.length > 1024;
function startNativeWorker(payload) {
  if (!payload || payload.byteLength < 262144 ||
      typeof Worker !== 'function' || !import.meta.url.startsWith('data:')) return;
  let worker, url, timer;
  function close() {
    clearTimeout(timer);
    worker?.terminate();
    if (url) URL.revokeObjectURL(url);
    worker = url = null;
  }
  try {
    const script = 'import ' + JSON.stringify(import.meta.url + nativeWorkerTag);
    url = URL.createObjectURL(new Blob([script], {type: 'text/javascript'}));
    worker = new Worker(url, {type: 'module'});
    const pending = new Promise(resolve => {
      worker.onmessage = event => resolve(event.isTrusted ? event.data : null);
      worker.onerror = event => {event.preventDefault(); resolve(null);};
      worker.onmessageerror = () => resolve(null);
      timer = setTimeout(() => resolve(null), 5000);
    }).finally(close);
    function submit(source, lengths) {
      if (!worker || source.length < 131072 || largeNativeColumn({source, lengths})) return;
      try {
        const data = [source.slice(), lengths.slice()];
        worker.postMessage(data, data.map(a => a.buffer));
        return pending;
      } catch { close(); }
    }
    return {submit, close};
  } catch {
    // CSP, unavailable nested workers or unsupported transfers.
    close();
  }
}

function* restoreCore(vm, imageBytes, runtimeImports, tables, parallel) {
  const preset = coreNameLookup(tables);
  const arrayType = vm["core-array-type"].value;
  const hashTableType = vm["core-hash-table-type"]?.value;
  const scanType = vm["core-strong-hash-scan-type"]?.value;
  const {roots: rootLayout, types} = coreLayout(vm), wire = new CoreReader(imageBytes);
  const vectorType = vm['core-vector-type'].value;
  const pairs = types[vm['core-cons-type'].value], makePair = vm['native-cons'];
  const [functionIndexType, functionSlotsType, functionPagesType, ...functionRoots] =
    vm["core-function-binding-layout"]();
  const type = vm["core-object-type"];
  const functionIndex = types[functionIndexType];
  const liveIndex = rootLayout.read()[functionRoots[0]];
  const [liveSlots, livePages] = functionIndex.read(liveIndex);
  // The writer uses the first matching WasmGC type, which can have a
  // different layout ID from the declaration used by the typed setters.
  const indexType = type(liveIndex), slotsType = type(liveSlots), pagesType = type(livePages);
  const isSlots = id => id === slotsType || id === functionSlotsType;
  const isPages = id => id === pagesType || id === functionPagesType;
  // Packed storage is checked during discovery. Binding indices and
  // page directories need a later pass over their target layouts.
  const typedObjects = [];
  const wide = kind => kind === 'l' || kind === 'L';
  let columns = coreFieldColumns(types);
  function descriptor(layout, mask, fresh, prefix) {
    const {signature, entry} = layout;
    if (entry >= 0 && !(mask & 1 << entry)) throw new Error("Missing native entry in Miricl image.");
    const slots = [], immutable = [], mutable = [], references = [];
    let width = 0;
    for (let slot = 0; slot < signature.length; slot++) {
      const field = signature[slot];
      if (fresh & 1 << slot && (!(mask & 1 << slot) || !coreReference(field)))
        throw new Error('Invalid discovery mask in Miricl image.');
      if (mask & 1 << slot) {
        slots.push(slot);
        width += wide(field) ? 2 : 1;
      }
      if (field === field.toLowerCase()) immutable.push(slot);
      else mutable.push(slot);
      if (field === "r" && mask & 1 << slot) references.push(slot);
    }
    // The low seven wire bits suffice for the six-bit object tag. Physical
    // array and hash headers still require checks with corrupt or absent tags.
    const tag = signature.startsWith("iIlrRRR") ? coreUnsigned(prefix ?? 0) & 63 : 0;
    const inspect = tag === 8 || tag === 9 || tag === 23 || tag === 29 || tag === 35 ||
      entry >= 0 || layout.type === packedType ||
      layout.type === arrayType || layout.type === hashTableType;
    const {type, array, read, create, set} = layout;
    return {type, signature, array, read, create, set, entry, prefix, mask, fresh, tag, inspect,
      columns: columns(layout, mask, prefix), slots, width, immutable, mutable, references,
      checkStorage: array || signature === types[packedType].signature ||
        signature === functionIndex.signature || type === scanType,
      typedStorage: layout.type === indexType || layout.type === functionIndexType || isPages(layout.type),
      rowWidth: !layout.array && /^IR+$/.test(signature) ? signature.length : 0,
      directPair: layout === pairs && signature === 'IRR' && mask !== 0 && !(mask & 1),
      values: Array.from(signature, field => wide(field) ? 0n : 0),
      mutableData: mutable.some(slot => mask & 1 << slot), needsSet: mutable.length > 0};
  }
  // Each visit overwrites every serialized slot. The others retain their
  // wire defaults. A suspended immutable visit rereads its record on return.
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
  const rootFields = [...rootLayout.signature].map(kind => wire.field(kind));
  const objectCount = wire.word();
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
  const streams = [];
  let headers = open();
  function openBytes() {
    const data = new RestoreColumn(unpackCoreBytes(open()));
    streams.push(data);
    return data;
  }
  if (objectCount > maxCoreId || objectCount > headers.bytes.length) throw new Error("Invalid object count in Miricl image.");
  const rows = [];
  const highWord = coreHighWords();
  // Each object is discovered once. The depth-first stack and the queue
  // of deferred array children grow from opposite ends of the same buffer.
  let discovered = 0, top = 0, head = objectCount, tail = objectCount;
  const pending = new Uint32Array(objectCount);
  rootFields.forEach((value, slot) => {
    if (!coreReference(rootLayout.signature[slot]) || !value || value & 1) return;
    const id = value / 2;
    if (id > discovered + 1 || id > objectCount) throw new Error('Invalid object reference in Miricl image roots.');
    if (id > discovered) {
      discovered = id;
      pending[top++] = id;
    }
  });
  const incoming = new Uint8Array(objectCount + 1), overflow = new Map();
  const offsets = new Uint32Array(objectCount + 1), layoutIds = new Uint32Array(objectCount + 1);
  const layouts = [null], objects = new Array(objectCount + 1), modules = new Map();
  // Later validation revisits individual records in dependency order. Materialize
  // only their field values, with absolute references, in an indexed scratch buffer.
  // Dense mutable rows keep slot offsets. Other records pack only present
  // fields, storing wide values in two words in wire byte order.
  let words = new Uint32Array(0), wordCount = 0, byteView;
  function reserveWords(count) {
    const start = wordCount, end = start + count;
    if (end > 0xffffffff) throw new Error('Miricl image buffer exceeds the 32-bit size limit.');
    if (end > words.length) {
      // Budget a common three-word row plus one extra word per object.
      // Bound the initial estimate even for very large header streams.
      const estimate = Math.max(Math.ceil(words.length * 1.5),
        Math.min(objectCount * 4, words.length ? words.length * 2 : 1 << 24));
      const capacity = Math.min(0xffffffff, Math.max(end, estimate));
      const grown = new Uint32Array(capacity);
      grown.set(words);
      words = grown;
      byteView = new Uint8Array(words.buffer);
    }
    wordCount = end;
    return start;
  }
  const carOrigin = coreFieldOrigin(pairs.type, 1), cdrOrigin = coreFieldOrigin(pairs.type, 2);
  function decodeMutableRow(id, layout) {
    const start = offsets[id] = reserveWords(layout.rowWidth);
    // Even fresh edges open their shared column in traversal order.
    if (layout.directPair) {
      if (layout.mask & 2) {
        const car = coreColumn(layout.columns, 1, open);
        words[start + 1] = layout.fresh & 2 ? discover(carOrigin) : reference(car, false);
      }
      if (layout.mask & 4) {
        const cdr = coreColumn(layout.columns, 2, open);
        words[start + 2] = layout.fresh & 4 ? discover(cdrOrigin) : reference(cdr, false);
      }
      // Null reserves a mutable identity. Undefined still marks unfinished
      // immutable dependencies. Keep saved hashes and all-default rows eager.
      objects[id] = null;
    } else {
      for (const slot of layout.slots)
        words[start + slot] = fieldWord(coreColumn(layout.columns, slot, open), layout, slot);
      objects[id] = layout.create();
    }
  }
  const nativeBytes = new Map(), nativeBytesType = vm['core-native-bytes-type'].value;
  let nativeColumn;
  const listingBounds = new Map(), locationOwners = [];
  let packedBytes = 0, blockWords, packedOwner, orphan;
  const digitsType = vm['core-digits-type'].value;
  const scratch = vm['javascript-buffer'], memory = vm.memory, narrow = vm['core-blocks-from-narrow'];
  const packedType = vm['core-packed-type'].value, blocksType = vm['core-blocks-type'].value;
  const maxScratchBytes = 1024 * 1024;
  let scratchView;
  function stageBytes(bytes) {
    const address = scratch(bytes.length) >>> 0;
    if (scratchView?.buffer !== memory.buffer) scratchView = new Uint8Array(memory.buffer);
    scratchView.set(bytes, address);
    return address;
  }
  function wideBytes(column, mask, target, start) {
    const planes = column.planes ??= [];
    for (let j = 0; j < 8; j++)
      if (mask & (1 << j)) target[start + j] = coreColumn(planes, j, open).byte();
  }
  function scalar(column) {
    return column.previousWord = ((column.previousWord ?? 0) + coreUnsigned(column.word())) >>> 0;
  }
  function discover(origin, defer) {
    const id = ++discovered;
    if (id > objectCount) throw new Error('Invalid object reference in Miricl image.');
    layoutIds[id] = origin;
    if (defer) pending[--tail] = id;
    else pending[top++] = id;
    return 2 * id;
  }
  function fieldWord(column, layout, slot) {
    // The column still opens in traversal order for fresh struct edges.
    // Their validated discovery bit replaces the entire reference tag.
    if (layout.fresh & 1 << slot) return discover(coreFieldOrigin(layout.type, slot));
    if (slot === 0 && layout.prefix !== undefined) return highWord(column) * 128 + layout.prefix;
    if (coreReference(layout.signature[slot])) return reference(column, false);
    if (slot === 1 && layout.type === packedType) return coreSigned(corePackedDimension(column.word()));
    return scalar(column);
  }
  function reference(column, array, defer) {
    const tag = column.byte();
    if (tag === 0) return 0;
    if (tag === 1) {
      if (!array) throw new Error('Invalid discovery mask in Miricl image.');
      return discover(0, defer);
    }
    if (tag === 2) {
      const immediate = (column.immediate ??= open()).word();
      if (immediate > 0x7fffffff) throw new Error('Invalid immediate in Miricl image.');
      return 2 * immediate + 1;
    }
    if (!column.delta) readCoreRanks(column, open(), objectCount, streams);
    const ids = column.ranked;
    let id;
    if (tag === 3) {
      const delta = column.delta.word();
      if (delta >= maxCoreId) throw new Error('Invalid object reference delta in Miricl image.');
      id = (column.previousMiss ?? 0) + coreUnsigned(delta);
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
  function packedArray(layout, packed) {
    const native = layout.type === nativeBytesType, length = packed.length;
    // Bound transient linear memory independently of the module length.
    if ((native || layout.type === digitsType) && scratch) {
      const make = native ? vm['core-native-code'] : vm['core-digits-from-bytes'];
      if (length <= maxScratchBytes) return make(null, stageBytes(packed), length);
      const array = layout.create(length);
      for (let offset = 0; offset < length; offset += maxScratchBytes) {
        const chunk = packed.subarray(offset, offset + maxScratchBytes);
        // With a destination, make reads from the current scratch cursor.
        stageBytes(chunk);
        make(array, offset, chunk.length);
      }
      return array;
    }
    const array = layout.create(length);
    for (let j = 0; j < length; j++) layout.set(array, j, packed[j]);
    return array;
  }
  function numericArray(id, layout, length) {
    const cols = layout.columns, integer = layout.signature === 'i';
    if (integer) {
      const mode = coreColumn(cols, 2, open).byte();
      if (layout.type === nativeBytesType) {
        if (mode !== 1) throw new Error('Native code must use packed byte storage in Miricl image.');
        // All native rows share a single opaque byte stream. Record their
        // validated lengths in encounter order before attaching any code.
        if (!nativeColumn) {
          const frame = open();
          nativeColumn = {source: frame.take(frame.bytes.length), lengths: cols[0].bytes};
        }
        nativeBytes.set(id, {length});
        incoming[id] = 255;
        return;
      }
      if (mode > 2) throw new Error('Invalid array encoding in Miricl image.');
      const data = coreColumn(cols, 3, openBytes);
      if (mode === 1) return packedArray(layout, data.take(length));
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
        if (layout.type === blocksType && scratch && data.length <= maxScratchBytes)
          return narrow(stageBytes(data), data.length);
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
      for (let j = 0; j < length; j++) layout.set(array, j, coreUnsigned(scalar(column)));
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
  function decodeLongReferences(id, payload, layout, length, origin) {
    let column = coreColumn(payload, 4, open);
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
    if (count > column.bytes.length - column.position) throw new Error('Invalid array length in Miricl image.');
    const offset = offsets[id] = reserveWords(length + 1);
    words[offset] = length;
    if (!row) {
      for (let j = 0; j < length; j++) words[offset + 1 + j] = reference(column, true, true);
    } else {
      for (let j = 0; j < length; j++) {
        if (!changed || (changed[j >>> 3] & 1 << (j & 7))) row.values[j] = reference(column, true, true);
        words[offset + 1 + j] = row.values[j];
      }
    }
  }
  function decodeArray(id, layout, origin) {
    const cols = layout.columns;
    const lengths = coreColumn(cols, 0, open);
    const length = blockWords >= 0 ? blockWords : lengths.word();
    if (length > 0x7fffffff || (layout.type === blocksType && (length & 1)))
      throw new Error('Invalid array length in Miricl image.');
    if (layout.type === blocksType) packedBytes += 8 * length;
    const vector = layout.type === vectorType;
    const meta = vector ? coreColumn(cols, 1, open).word() : 0;
    if (!coreReference(layout.signature)) objects[id] = numericArray(id, layout, length);
    else {
      const payload = coreArrayColumns(cols, origin, layout.signature, length);
      if (length <= coreShortReferenceLength) {
        const offset = offsets[id] = reserveWords(length + 1);
        words[offset] = length;
        const start = top;
        for (let j = 0; j < length; j++)
          words[offset + 1 + j] = reference(coreColumn(payload, 5 + j, open), true);
        for (let left = start, right = top - 1; left < right; left++, right--) {
          const child = pending[left];
          pending[left] = pending[right];
          pending[right] = child;
        }
      } else decodeLongReferences(id, payload, layout, length, origin);
      objects[id] = layout.create(length);
    }
    if (meta) vm['core-set-vector-word'](objects[id], meta);
    if (layout.type === blocksType) {
      // The packed vector's only edge must have discovered this array
      // immediately before it. Other incoming edges are checked after fill.
      if (blockWords === undefined) orphan ??= id;
      else {
        const owner = layouts[layoutIds[packedOwner]], values = owner.values;
        objects[packedOwner] = owner.create(coreUnsigned(values[1]), coreUnsigned(values[2]), objects[id]);
        incoming[id] = 1;
        blockWords = undefined;
      }
    }
  }
  function decodeRecord(id, layout) {
    const cols = layout.columns;
    let pos = offsets[id] = reserveWords(layout.width);
    for (const slot of layout.slots) {
      const column = coreColumn(cols, slot, open), kind = layout.signature[slot];
      if (wide(kind)) {
        const mask = column.byte();
        // Fresh words already contain zero for all omitted bytes.
        if (mask) wideBytes(column, mask, byteView, pos * 4);
        pos += 2;
      } else {
        words[pos++] = layout.values[slot] = fieldWord(column, layout, slot);
      }
    }
    if (layout.type === packedType) {
      packedOwner = id;
      blockWords = coreBlockWords(coreUnsigned(layout.values[1]), coreUnsigned(layout.values[2]));
    } else if (layout.entry >= 0) {
      const entry = layout.entry, code = layout.values[entry - 1];
      if (layout.values[3] || (code & 1)) throw new Error('Invalid native code reference in Miricl image.');
      let module = modules.get(code);
      if (!module) modules.set(code, module = {entries: new Set()});
      module.entries.add(layout.values[entry]);
      if (layout.signature.endsWith('riR')) module.debug = true;
      // Native functions and debug wrappers have a size and direct-code field.
      // Direct-code records share the module but carry no size.
      if (layout.signature[entry + 2] === 'R') {
        const size = coreUnsigned(layout.values[entry + 1]);
        if (size < 0 || (!code && size) || (module.size !== undefined && module.size !== size))
          throw new Error('Invalid native code size in Miricl image.');
        module.size = size;
      }
    } else if (!layout.immutable.length) objects[id] = layout.create();
  }
  function discoverObjects(start) {
    for (let index = start; index < objectCount; index++) {
      const id = top ? pending[--top] : head > tail ? pending[--head] : 0;
      if (!id) throw new Error('Unreachable object in Miricl image.');
      let header = headers.word();
      if (!header) {
        const layout = types[headers.word()];
        if (!layout) throw new Error("Invalid object type in Miricl image.");
        const mask = layout.array ? 0 : headers.fieldMask(layout.signature.length);
        const fresh = layout.array ? 0 : headers.fieldMask(layout.signature.length);
        const prefix = mask & 1 && layout.signature[0].toLowerCase() === "i" ? headers.word() : undefined;
        if (prefix > 127) throw new Error("Invalid scalar prefix in Miricl image.");
        header = layouts.push(descriptor(layout, mask, fresh, prefix)) - 1;
      }
      const layout = layouts[header];
      if (!layout) throw new Error("Invalid object header in Miricl image.");
      if ((blockWords !== undefined && layout.type !== blocksType) ||
          (layout.type === packedType && !(layout.fresh & 8))) invalidPackedStorage(id);
      // Undecoded entries hold the first-discovery group (zero for roots).
      const origin = layoutIds[id];
      layoutIds[id] = header;
      if (layout.typedStorage) typedObjects.push(id);
      if (layout.array) {
        decodeArray(id, layout, origin);
        if (!start && parallel && nativeColumn) return index + 1;
      } else if (layout.rowWidth) {
        decodeMutableRow(id, layout);
      } else {
        decodeRecord(id, layout);
      }
    }
  }
  const resume = discoverObjects(0);
  if (nativeColumn) {
    const {source, lengths} = nativeColumn;
    const job = resume && parallel.submit(source, lengths);
    // Let the browser dispatch the worker's message before running
    // the rest of discovery. A microtask does not afford that turn.
    if (job) yield new Promise(resolve => setTimeout(resolve, 0));
    if (resume) discoverObjects(resume);
    const prepared = job && (yield job);
    if (prepared && prepared.items.length !== nativeBytes.size)
      throw new Error('Invalid native module count in Miricl image.');
    const bytes = prepared?.bytes ?? unpackCoreBytes(new CoreReader(source));
    // Raw byte columns can still alias the input. Deferred initialization
    // must use exactly the private bytes checked during restoration.
    const data = new RestoreColumn(!source[0] && largeNativeColumn(nativeColumn) ? bytes.slice() : bytes);
    streams.push(data);
    let index = 0;
    for (const [id, row] of nativeBytes) {
      row.bytes = data.take(row.length);
      row.prepared = prepared?.items[index++];
      objects[id] = packedArray(types[nativeBytesType], row.bytes);
    }
  }
  if (wire.position !== imageBytes.length || group.next !== group.bounds.length ||
      streams.some(column => column.position !== column.bytes.length))
    throw new Error("Unexpected data after Miricl image.");
  if (orphan) invalidPackedStorage(orphan);
  const defer = nativeColumn && largeNativeColumn(nativeColumn);
  // All fields now live in WORDS. Release the column buffers before the
  // engine allocates native instances and the remaining graph identities.
  for (const layout of layouts) if (layout) layout.columns = null;
  streams.length = rows.length = 0;
  columns = headers = group = nativeColumn = null;
  const view = new DataView(words.buffer);
  function readArrayReferences(offset, visit) {
    const length = words[offset];
    for (let slot = 0; slot < length; slot++) visit(slot, words[offset + 1 + slot]);
  }
  const storageType = reference => reference && !(reference & 1) ? layouts[layoutIds[reference >>> 1]]?.type : -1;
  // Check typed storage edges before invoking the generated GC constructors and setters.
  typedObjects.sort((a, b) => a - b);
  for (const index of typedObjects) {
    const layout = layouts[layoutIds[index]];
    if (layout.type === indexType || layout.type === functionIndexType) {
      const [dense, pages] = fields(layout, offsets[index]);
      if (!isSlots(storageType(dense)) || !isPages(storageType(pages)))
        throw new Error(`Invalid symbol index storage at object ${index} in Miricl image.`);
    } else if (isPages(layout.type)) {
      readArrayReferences(offsets[index], (slot, reference) => {
        if (reference && !isSlots(storageType(reference)))
          throw new Error(`Invalid symbol index page ${slot} at object ${index} in Miricl image.`);
      });
    }
  }
  for (const [code, module] of modules) {
    if (code) {
      const row = nativeBytes.get(code >>> 1);
      if (!row) throw new Error('Invalid native code reference in Miricl image.');
      const {bytes, prepared} = row;
      if (module.size !== undefined && bytes.length !== module.size)
        throw new Error('Invalid native code size in Miricl image.');
      const {bindings, bounds} = loadNativeInstance(prepared?.module,
        bytes, vm, runtimeImports, module.entries, module.debug, prepared, defer);
      if (bounds) listingBounds.set(objects[code >>> 1], bounds);
      modules.set(code, bindings);
    } else {
      const entries = new Map();
      for (const name of ['core-compiler-functions', 'core-frontend-functions']) {
        const table = vm[name];
        for (let j = 0; table && j < table.length; j++) {
          const entry = table.get(j);
          entries.set(coreEntryIndex(entry), entry);
        }
      }
      modules.set(code, entries);
    }
  }
  nativeBytes.clear();
  function resolve(word, layout, slot) {
    if (!word) return null;
    if (word & 1) return coreUnsigned(word >>> 1);
    const index = word >>> 1, value = objects[index];
    if (value === undefined) throw new Error('Invalid object reference in Miricl image.');
    const count = incoming[index];
    if (count === 255) {
      if (slot !== layout?.entry - 1) throw new Error('Invalid native code reference in Miricl image.');
    } else if (layout?.type !== scanType || (slot !== 1 && slot !== 2)) {
      if (count < 254) incoming[index] = count + 1;
      else if (isSlots(layouts[layoutIds[index]].type)) overflow.set(index, (overflow.get(index) ?? 254) + 1);
    }
    // Earlier references, including self references, need a shared shell.
    return value ?? (objects[index] = pairs.create());
  }
  function decodeField(kind, word, layout, slot) {
    if (coreReference(kind)) return resolve(word, layout, slot);
    if (kind === 'i' || kind === 'I') return coreUnsigned(word);
    if (kind === 'e') {
      const entry = modules.get(layout.values[slot - 1])?.get(word);
      if (!entry) throw new Error('Invalid native entry in Miricl image.');
      return entry;
    }
    return word;
  }
  // Discovery has exhausted both ends of PENDING. Reuse it for the
  // immutable dependency stack, whose depth cannot exceed objectCount.
  const visiting = new Uint8Array(objectCount + 1), argsBySize = [];
  const argumentsFor = n => argsBySize[n] ??= new Array(n);
  function construct(owner, layout, values) {
    if (layout.signature === 'iIlrRRR') {
      objects[owner] = layout.create(coreUnsigned(values[0]), values[2], resolve(values[3]));
      return;
    }
    const args = argumentsFor(layout.immutable.length);
    for (let j = 0; j < args.length; j++) {
      const slot = layout.immutable[j];
      args[j] = decodeField(layout.signature[slot], values[slot], layout, slot);
    }
    objects[owner] = layout.create(...args);
  }
  function constructObjects() {
    for (let id = 1; id <= objectCount; id++) {
      if (objects[id] !== undefined) continue;
      pending[top++] = id;
      while (top) {
        const owner = pending[top - 1], layout = layouts[layoutIds[owner]];
        visiting[owner] = 1;
        const values = fields(layout, offsets[owner]);
        let dependency = 0;
        for (const slot of layout.references) {
          const word = values[slot];
          if (word && !(word & 1) && objects[word >>> 1] === undefined) {
            dependency = word >>> 1;
            if (dependency > objectCount || visiting[dependency]) throw new Error("Invalid immutable reference in Miricl image.");
            break;
          }
        }
        if (dependency) {
          pending[top++] = dependency;
          continue;
        }
        construct(owner, layout, values);
        visiting[owner] = 0;
        top--;
      }
    }
  }
  constructObjects();
  function fillArray(object, layout, start) {
    const length = words[start];
    // Every reference array is allocated with nullable elements.
    for (let slot = 0; slot < length; slot++) {
      const word = words[start + 1 + slot];
      if (word) layout.set(object, slot, resolve(word));
    }
  }
  function fillRecord(object, layout, pos) {
    const values = fields(layout, pos);
    if (layout.signature === 'iIlrRRR') {
      layout.set(object, coreUnsigned(values[1]), resolve(values[4]), resolve(values[5]), resolve(values[6]));
      return;
    }
    const args = argumentsFor(layout.mutable.length);
    for (let j = 0; j < args.length; j++) {
      const slot = layout.mutable[j];
      args[j] = decodeField(layout.signature[slot], values[slot]);
    }
    layout.set(object, ...args);
  }
  // Fresh children have larger IDs. Fill them first so ordinary pairs
  // can be constructed once with the same nullable eq casts as CORE-SET.
  function fillObjects() {
    for (let index = objectCount; index; index--) {
      const layout = layouts[layoutIds[index]], object = objects[index];
      if (layout.array) {
        if (coreReference(layout.signature)) fillArray(object, layout, offsets[index]);
      } else if (layout.needsSet) {
        if (layout.rowWidth === 3) {
          const pos = offsets[index];
          const car = resolve(words[pos + 1]), cdr = resolve(words[pos + 2]);
          // Either edge may have requested this row's identity.
          if (objects[index] === null) objects[index] = makePair(car, cdr);
          else layout.set(objects[index], coreUnsigned(words[pos]), car, cdr);
        } else fillRecord(object, layout, offsets[index]);
        // Only skip subsequent all-default setters once the generated
        // Wasm casts have accepted the default fields for this layout.
        layout.needsSet = layout.mutableData;
      }
    }
  }
  fillObjects();
  const roots = rootFields.map((value, index) => decodeField(rootLayout.signature[index], value));
  const slotSymbols = vm["core-slot-symbol-roots"]().map(index => roots[index]);
  const instanceStorage = new Map();
  const backing = new Set();
  const targets = new Map();
  const weakTables = [];
  const privateStorage = new Map();
  const validateHashTable = vm["hash-validate-restored"];
  const hashStorage = vm["hash-restored-storage"];
  function checkObject(index, layout) {
    if (layout.entry >= 0 && layout.signature[layout.entry + 2] === "R")
      vm["core-intern-restored-arity"](objects[index]);
    if (layout.entry >= 0 && layout.signature.endsWith('riR')) locationOwners.push(index);
    else if (layout.signature === 'iIlrRRR') {
      if ((layout.tag === 8 && layout.read(objects[index])[1] === 2147483641) ||
          (layout.tag === 9 && layout.read(objects[index])[1] === -1)) locationOwners.push(index);
    }
    if (layout.type === arrayType || layout.tag === 35) {
      try {
        const role = vm["core-check-array"](objects[index]);
        if (role) {
          const storage = layout.read(objects[index])[4];
          if (role === 2) targets.set(objects[index], storage);
          else backing.add(storage);
        }
      } catch (cause) {
        throw new Error(`Invalid array header at object ${index} in Miricl image.`, {cause});
      }
    }
    if (layout.tag === 23) {
      try {
        const values = vm["core-instance-values"](objects[index]);
        if (values !== null) {
          const [, , , , owner, descriptor] = layout.read(objects[index]);
          const claim = instanceStorage.get(descriptor);
          if (claim) {
            if (claim.owner !== owner) throw new Error("Descriptor shared across classes.");
            claim.edges += 2;
          } else {
            if (!vm["core-check-slot-layout"](descriptor, owner, ...slotSymbols))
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
        if (!vm["core-check-packed"](objects[index])) throw new Error("Invalid vector layout.");
      } catch (cause) {
        throw new Error(`Invalid packed vector at object ${index} in Miricl image.`, {cause});
      }
    }
    if (layout.type !== hashTableType && layout.tag !== 29) return;
    const table = objects[index];
    let refs;
    try {
      const fields = layout.read(table);
      // HASH-RESTORED-STORAGE validates before exposing either descriptor.
      // Its failure result (all nulls) is ambiguous only without storage.
      if (fields[6] !== null) {
        refs = hashStorage(table);
        if (refs[0] !== fields[6] || refs[6] !== fields[17]) refs = undefined;
      } else if (validateHashTable(table) === 1) {
        if (fields[1] < 0) weakTables.push({table, entries: fields[5]});
        refs = [];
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
  function checkObjects() {
    for (let index = 1; index <= objectCount; index++) {
      const layout = layouts[layoutIds[index]];
      if (!layout.inspect) continue;
      checkObject(index, layout);
    }
  }
  checkObjects();
  // Validate diagnostic data before publishing roots. Only generated WasmGC
  // accessors are used here; even malformed tables cannot run a Lisp reader,
  // printer, condition handler, or source lookup. Never follow names as paths.
  if (locationOwners.length) {
    const vectors = types[vm['core-vector-type'].value], at = vectors.read;
    const visited = new Map(), number = new DataView(new ArrayBuffer(8));
    let work = wordCount + imageBytes.length + packedBytes;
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
      const [, size, kind] = types[packedType].read(value);
      require(size <= limit && (kind === 1 || (kind === 3 && !size)), 'Invalid location text bounds.');
      return size;
    }
    function operators(names) {
      for (let j = length(names, 1, 12); j; ) text(at(names, --j), 128);
    }
    // The packed site stream is shared by HIR, native code and detached
    // definition anchors. Check complete runs before publishing any roots.
    const records = [];
    let stream;
    function validateLocationData(data, pool, count, level, anchor = false) {
      const descriptions = anchor ? 1 : length(pool, 0, 4096);
      require(natural(count) && count > 0 && count <= 4096 && descriptions <= count,
        'Invalid source location count.');
      const size = text(data, count * 23);
      require(size >= count && (work -= size) >= 0, 'Invalid source location data size.');

      for (let i = 0; i < descriptions; i++) {
        const description = anchor ? pool : at(pool, i);
        const width = length(description, 3, 9);
        require(width === 3 || width === 9, 'Invalid source description.');
        const flags = at(description, 0), source = at(description, 1), revision = at(description, 2);
        let excerpt = null, base = null, name = null, arity = null, parents = null, inline = null;
        if (width === 9) {
          excerpt = at(description, 3);
          base = at(description, 4);
          name = at(description, 5);
          arity = at(description, 6);
          parents = at(description, 7);
          inline = at(description, 8);
        }
        const quality = flags & 3;
        // Match COPY-LOCATION-ENTRY. Bit 7 is only valid on guest sites.
        require(natural(flags) && (flags < 96 || (flags >= 128 && flags < 224 && (flags & 4))) &&
          quality && quality <= level && (!anchor || (flags & 8)),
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
        const record = records[i] ??= {};
        record.source = source;
        record.base = base;
        record.span = excerpt === null ? 0 : text(excerpt, 240);
      }
      const [address, lengthInWords] = vm['javascript-data'](data);
      require(size === lengthInWords, 'Invalid source storage.');
      if (stream?.buffer !== vm.memory.buffer) stream = new DataView(vm.memory.buffer);
      const octet = i => {
        const b = i < size ? stream.getUint32(address + i * 4, true) : 256;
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
        require(id <= descriptions && (!anchor || tag === 4), 'Invalid source description ID.');
        require(!mode || line, 'Missing previous source position.');
        if (!id || records[id - 1].source === null) {
          require(!mode, 'Missing source coordinates.');
          continue;
        }
        const {base, span} = records[id - 1];
        const residual = mode === 1 ? 0 : coreUnsigned(word()), lines = mode ? mode - 1 : coreUnsigned(word());
        const width = word(), next = word();
        // The estimate can exceed 32 bits. Only explicit residuals permit
        // fallback to the previous start when the estimate is out of range.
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
      validateLocationData(data, pool, count, level);
      return count;
    }
    let markers, keyword;
    function definition(attributes) {
      function pair(item) {
        require(type(item) === pairs.type, 'Invalid definition metadata.');
        return pairs.read(item);
      }
      const [, parameters, anchor] = pair(attributes);
      if (anchor !== null) {
        const [, data, description] = pair(anchor);
        validateLocationData(data, description, 1, 1, true);
      }
      const invalid = 'Invalid function signature.';
      if (!markers) {
        markers = new Map();
        for (const [bank, slot, name] of preset().markers) {
          const symbols = slotSymbols[bank], array = types[slotsType];
          require(isSlots(type(symbols)) && slot < array.length(symbols), invalid);
          const symbol = array.read(symbols, slot), header = types[type(symbol)];
          require(header?.signature === 'iIlrRRR' && (header.read(symbol)[0] & 63) === 6, invalid);
          if (name === 'UNKNOWN') keyword = header.read(symbol)[5];
          markers.set(symbol, name);
        }
        require(keyword, invalid);
      }
      if (markers.get(parameters) === 'UNKNOWN') return;
      // Bound the entire tree as in %COPY-SIGNATURE, including dotted tails.
      // Keep symbol identities and list structure. Other literals are opaque.
      let remaining = 4096, characters = 4096;
      function signature(value, depth) {
        require(depth <= 32 && --remaining >= 0, 'Invalid function signature depth or size.');
        if (value === null) return null;
        if (Number.isInteger(value)) return false;
        const header = types[type(value)];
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
            // At most 256 bits, including the negative endpoint -2^256.
            const limbs = types[type(digits)];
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
      // Follow COMPILER-MACRO-PARAMETERS without entering Lisp before root
      // publication. Defaults and keyword names introduce no bindings.
      const seen = new Set(), list = Array.isArray;
      const parts = ['', '&OPTIONAL', '&REST', '&KEY', '&ALLOW-OTHER-KEYS', '&AUX'];
      function bindings(items, outer) {
        let mode = '';
        function bind(name, pattern) {
          if (pattern && (name === null || list(name))) return bindings(name);
          require(name && !list(name) && !markers.has(name), invalid);
          const [, id, , , , home] = types[type(name)].read(name);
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
    function checkLocation(index) {
      const layout = layouts[layoutIds[index]], fields = layout.read(objects[index]), slot = layout.entry;
      try {
        if (slot < 0 && fields[1] === -1) {
          if (fields[5] !== null) definition(fields[5]);
        } else if (slot >= 0) {
          const module = fields[slot - 1], code = fields[slot + 3], id = fields[slot + 4];
          let record = visited.get(code);
          if (!record) {
            const bounds = listingBounds.get(module), header = types[type(code)];
            require(bounds && header?.signature === 'iIlrRRR', 'Invalid native listing descriptor.');
            const [tag, size, , , indices, maps, extra] = header.read(code);
            require((tag & 63) === 9 && size === bounds[2], 'Invalid native listing storage.');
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
            visited.set(code, record = {module, count, check: bounds[3](indices, maps, extra, vectors, true)});
          }
          require(record.module === module && natural(id) && id < record.count,
            'Invalid native listing generation.');
          const direct = fields[slot + 2];
          const worker = direct === null ? null : types[type(direct)].read(direct);
          require(!worker || worker[slot - 1] === module, 'Invalid native source worker.');
          record.check(id, coreEntryIndex(fields[slot]), worker ? coreEntryIndex(worker[slot]) : undefined,
            fields[slot + 5]);
        } else {
          const payload = fields[4];
          length(payload, 2);
          const functions = at(payload, 1);
          number.setBigInt64(0, fields[2]);
          const id = number.getFloat64(0);
          require(natural(id) && type(functions) === vectors.type && id < vectors.length(functions),
            'Invalid HIR function ordinal.');
          if (visited.has(payload)) return;
          visited.set(payload, null);
          const count = length(functions, 1, 1048576);
          for (let i = 0; i < count; i++) {
            const fn = at(functions, i);
            length(fn, 14);
            const info = at(fn, 6), level = at(fn, 12);
            require(natural(level) && level <= 3, 'Invalid HIR debug level.');
            // Plain HIR may omit the map. Any marker still requires one.
            const limit = info === null || length(info, 3, 4) === 3 ? 0 : locationMap(at(info, 3), i, level);
            const blocks = at(fn, 5);
            for (let n = length(blocks, 1, wordCount); n; ) {
              const block = at(blocks, --n);
              length(block, 3);
              const code = at(block, 2);
              require((work -= text(code, work)) >= 0 && vm['core-check-hir-locations'](code, limit),
                'Invalid HIR location instruction.');
            }
          }
        }
      } catch (cause) {
        throw new Error(`Invalid source locations at object ${index} in Miricl image: ${cause.message}`, {cause});
      }
    }
    for (const index of locationOwners) checkLocation(index);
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
    const directory = types[type(pages)];
    const length = directory.length(pages);
    for (let slot = 0; slot < length; slot++) {
      const page = directory.read(pages, slot);
      if (page !== null) claim(page);
    }
  }
  function checkStorage() {
    for (let index = 1; index <= objectCount; index++) {
      const layout = layouts[layoutIds[index]];
      // Only arrays, packed vectors and binding indices can be private
      // storage. A cursor additionally has two uncounted edges to check.
      if (!layout.checkStorage) continue;
      if (incoming[index] !== 1 && (layout.type === blocksType || backing.has(objects[index]))) {
        invalidPackedStorage(index);
      }
      // Both slot descriptors and values are WasmGC arrays. Several layout
      // IDs can describe the same physical array type.
      const instance = layout.array && instanceStorage.get(objects[index]);
      if (instance && (overflow.get(index) ?? incoming[index]) !== instance.edges)
        throw new Error(`Aliased instance storage at object ${index} in Miricl image.`);
      // Hash storage and bindings always claim one edge. Instance descriptors
      // can claim several and must be checked even when only one edge arrived.
      if (incoming[index] !== 1) {
        const claim = privateStorage.get(objects[index]);
        if (claim) throw new Error(`Invalid hash table at object ${claim.index} in Miricl image: aliased private storage.`);
        const binding = bindingStorage.get(objects[index]);
        if (binding) throw new Error(`Aliased ${binding} binding storage at object ${index} in Miricl image.`);
      }
      if (layout.type === scanType) {
        // This immutable edge was skipped above. A live cursor may share its
        // owner's descriptor. A stale cursor holds an unclaimed descriptor.
        const [owner, storage, source] = layout.read(objects[index]);
        for (const root of [storage, source]) {
          const claim = privateStorage.get(root);
          if (type(root) === blocksType || backing.has(root) || bindingStorage.has(root) || instanceStorage.has(root) ||
              (claim && (!claim.descriptor || claim.table !== owner))) {
            throw new Error(`Invalid hash table cursor at object ${index} in Miricl image: foreign private storage.`);
          }
        }
      }
    }
  }
  checkStorage();
  const invalidRoot = vm["core-set-roots"](...roots);
  if (invalidRoot) {
    const name = functionNames[functionRoots.indexOf(invalidRoot - 1)];
    const location = name ? `${name} bindings` : `core root ${invalidRoot - 1}`;
    throw new Error(`Invalid ${location} in Miricl image.`);
  }
  return weakTables;
}

const deferredLoad = Symbol();
export class Miricl {
  #nameRecords;
  #coldSize;

  constructor(instance, options = {}, payload, imageBase) {
    // Direct construction always runs to completion synchronously. Only
    // instantiate can drive the private initializer across worker waits.
    if (instance !== deferredLoad) this.#initialize(instance, options, payload, imageBase, false).next();
  }

  *#initialize(instance, {imports = {}, onOutput, onThreadError, onDebugger, onInspect, moduleRegistry, moduleDirectory, moduleBundle} = {}, payload, imageBase, parallel) {
    this.moduleBundle = moduleBundle;
    this.vm = instance.exports;
    // Keep actual Wasm functions and tags, shared by every native module and
    // saved entry in this runtime. Null prototypes expose only owned exports.
    const runtimeImports = Object.create(null);
    runtimeImports.m = Object.create(null);
    for (const [name, value] of Object.entries(this.vm))
      if (name.startsWith('native-')) runtimeImports.m[name.slice(7)] = value;
    // Poll and identity overrides inherit only this VM's fixed namespace.
    // Delayed linking must see the same imports as the initial checks.
    Object.freeze(runtimeImports.m);
    Object.freeze(runtimeImports);
    this.onOutput = onOutput;
    this.onThreadError = onThreadError;
    this.onDebugger = onDebugger;
    this.onInspect = onInspect;
    this.debugSessions = new Map();
    this.encoder = new TextEncoder();
    this.decoder = new TextDecoder('utf-8', {fatal: true});
    this.realOrigin = performance.now();
    this.runTime = 0;
    this.activeStart = null;
    this.sleepTime = 0;
    const cpuUsage = globalThis.process?.cpuUsage;
    this.cpuUsage = cpuUsage && (() => {const {user, system} = cpuUsage(); return (user + system) / 1000;});
    this.cpuOrigin = this.cpuUsage?.() ?? 0;
    // Same realm test for a window and its workers. Node also has a
    // navigator and fetch. Bare JS embeddings can have neither host API.
    const hostKind = this.vm['host-kind'];
    if (hostKind) {
      const browser = globalThis.window === globalThis ||
        typeof WorkerGlobalScope === 'function' && globalThis instanceof WorkerGlobalScope;
      // Deno and Bun expose the Node APIs. A browser bundler may inject
      // process.versions without providing Node's module loader.
      const node = globalThis.Bun?.version || globalThis.Deno?.version?.deno ||
        (globalThis.process?.versions?.node && (!browser || typeof builtin === 'function'));
      hostKind.value = node ? 1 : browser ? 2 : 0;
    }
    if (this.vm['host-services']) {
      const bridge = new WebAssembly.Instance(serviceBridge, {host: {service: (op, value) => this.hostService(op, value)}});
      this.vm['host-services'].set(0, bridge.exports.service);
    }

    this.#coldSize = this.vm["core-cold-size"]?.();
    if (!payload && this.#coldSize === 0) throw new Error("Missing miricl.core graph in saved Miricl image.");
    const nameRecords = (payload || imageBase) && this.vm["core-object-type"] ? collectCoreNameRecords(this.vm) : undefined;
    if (imageBase && this.vm["core-object-type"]) {
      this.imageBase = imageBase;
      this.#nameRecords = nameRecords;
    }
    this.vm.initialize(payload ? 1 : 0);
    bindProjectionAuthority(this.vm);
    bindScalarOwners(this.vm);
    bindArityDescriptors(this.vm);
    bindNativeLocations(this, runtimeImports);
    const restoredWeak = payload ? yield* restoreCore(this.vm, new Uint8Array(payload), runtimeImports, nameRecords, parallel) : [];
    if (this.vm['native-services']) {
      this.nativeModules = new WeakMap();
      const bridge = new WebAssembly.Instance(nativeCompilerBridge, {host: {service: (code, literals, name) => {
        // Runtime helpers can reach cooperative checkpoints while copying
        // boxed code bytes. This synchronous JS frame cannot be suspended.
        const depth = this.vm['javascript-depth'].value;
        this.vm['javascript-depth'].value = depth + 1;
        try {
          const compiled = cachedNativeModule(this, runtimeImports, code);
          const index = this.vm['native-code-entry'](code);
          const exportName = index < 0 ? 'entry' : `entry${index}`;
          if (compiled.entries && (!Number.isInteger(index) || index < 0 || index >= compiled.entries.functions.length))
            throw new Error(`Invalid native entry metadata: requested entry ${index} is outside the table.`);
          const entry = compiled.entries ? compiled.entries.functions[index] : compiled.instance.exports[exportName];
          if (typeof entry !== 'function') throw new Error(`Missing native entry ${exportName}.`);
          let function_ = this.vm['core-native-function'](entry,
            literals, name, compiled.length, compiled.code);
          if (compiled.entries) {
            const direct = compiled.entries.direct[index];
            if (direct) function_ = attachRoot(this.vm, function_, direct.entry, direct.arity, direct.usage, direct.certified);
            return attachScalarRoot(this.vm, function_, compiled, exportName);
          }
          for (let arity = 0; arity <= 16; arity++) {
            const directName = `direct-${exportName}-${arity}`;
            const direct = compiled.instance.exports[directName];
            if (direct) {
              const usage = compiled.instance.exports[`argument-usage-${exportName}`]?.value;
              function_ = attachRoot(this.vm, function_, direct, arity, usage, compiled.proofs?.named.has(directName));
              break;
            }
          }
          return attachScalarRoot(this.vm, function_, compiled, exportName);
        } catch (error) {
          if (error instanceof WebAssembly.Exception) throw error;
          // Translate rejected serialized metadata into an ordinary guest
          // condition, so HANDLER-CASE and subsequent loads keep working.
          if (this.javascript)
            return this.vm['native-module-error'](this.javascript.makeText(String(error.message).slice(0, 1024).toWellFormed()));
          throw error;
        } finally {
          this.vm['javascript-depth'].value = depth;
        }
      }}});
      this.vm['native-services'].set(0, bridge.exports.service);
    }
    if (onDebugger !== undefined && typeof onDebugger !== 'function')
      throw new TypeError('onDebugger must be a function.');
    if (onInspect !== undefined && typeof onInspect !== 'function')
      throw new TypeError('onInspect must be a function.');
    const debuggerImports = onDebugger ? {miriclDebugger: {
      stop: (data, reply) => this.debugStopped(data, reply),
      close: sessionId => this.debugClosed(sessionId),
    }} : {};
    if (this.vm['javascript-services'])
      this.javascript = new JavaScriptHost(this, {...imports, ...debuggerImports, miriclCore: {
        saveImage: filename => {
          try { (this.writeImage ?? this.mountFile).call(this, filename, this.saveImage(guestSave)); return ''; }
          catch (error) {return error.message;}
        },
      }}, moduleRegistry, moduleDirectory);
    for (const {table, entries} of restoredWeak) this.javascript.weakHashTables.restore(table, entries);
    if (this.vm['thread-services'] && typeof WebAssembly.Suspending === 'function')
      this.threads = new GreenThreads(this);
    if (onDebugger && this.threads && this.vm['debugger-connected'])
      this.vm['debugger-connected'].value = 1;
    if (this.vm['seed-random']) {
      const seed = globalThis.crypto.getRandomValues(new Uint32Array(4));
      this.vm['seed-random'](...seed);
    }
  }

  // Accept both raw and level-9 gzip distribution files. Detect the bytes,
  // since HTTP Content-Encoding may already have decompressed a response.
  static async decompress(bytes) {
    const view = ArrayBuffer.isView(bytes)
      ? new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength) : new Uint8Array(bytes);
    if (view[0] !== 0x1f || view[1] !== 0x8b) return view;
    return new Uint8Array(await new Response(new Blob([view]).stream()
      .pipeThrough(new DecompressionStream('gzip'))).arrayBuffer());
  }

  static async instantiate(bytes, options) {
    if (import.meta.url.startsWith('data:')) {
      // Keep the import dynamic through bundling and adapter extensions.
      const url = new URL('data:text/javascript,export default bytes=>new WebAssembly.Module(bytes)');
      nativeWasmModule = (await import(url)).default;
    }
    const isModule = Object.prototype.toString.call(bytes) === '[object WebAssembly.Module]';
    const sections = isModule ? WebAssembly.Module.customSections(bytes, 'miricl.core') : [];
    if (sections.length > 1) throw new Error('Duplicate Miricl image sections.');
    const {base, payload} = isModule ? {base: bytes, payload: sections[0]}
      : coreImageParts(await Miricl.decompress(bytes));
    // Start the worker before instantiation so it can accept the native
    // column as soon as the graph's typed traversal identifies it.
    const parallel = startNativeWorker(payload);
    let interpreter;
    try {
      const result = await WebAssembly.instantiate(base);
      interpreter = new Miricl(deferredLoad);
      const load = interpreter.#initialize(result.instance ?? result, options, payload, isModule ? undefined : base, parallel);
      for (let step = load.next(); !step.done;) step = load.next(await step.value);
    } finally { parallel?.close(); }
    try {
      if (interpreter.vm['filesystem-services'] && interpreter.threads)
        interpreter.downloads = await interpreter.openFilesystem(true, 1);
      if (options?.dev) await interpreter.connectDevelopment(options.dev);
      if (payload) {
        const {output} = interpreter.vm['core-restart']
          ? (interpreter.threads ? await interpreter.threads.evaluate('', {}, true) : interpreter.evaluate('', {}, true))
          : await interpreter.evaluateAsync('(miricl-core::%restart-image)', {eof: true});
        if (output) interpreter.onOutput?.(output);
      }
      return interpreter;
    } catch (error) {
      interpreter.close();
      throw error;
    }
  }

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

  saveImage(origin) {
    if (this.closed) throw Error('The interpreter has been closed.');
    if (!this.imageBase) throw new Error('Saving a Miricl image requires the original Wasm bytes.');
    if (origin === guestSave ? this.javascript.depth !== 1 :
      this.threads?.main || this.activeStart !== null || this.javascript?.depth)
      throw Error('Saving a Miricl image requires an idle main thread.');
    if (this.javascript?.busy || this.threads?.waiting.size ||
        (this.threads && [...this.threads.providers].some(provider => provider.requests.size)))
      throw Error('Cannot save a Miricl image with waiting threads or queued callbacks.');
    if (!this.vm['core-checkpoint-safe']())
      throw new Error('Saving a Miricl image requires a single Lisp thread and no live sockets.');
    return captureCore(this.vm, this.imageBase, this.javascript?.weakHashTables, this.#nameRecords, this.#coldSize);
  }

  prepareInput(source, {source: name, revision, line = 1, column = 1, start = 0, eof = false}) {
    if (typeof source !== 'string') throw new TypeError('Expected source text.');
    const bridge = this.javascript;
    const valid = (value, min) => Number.isSafeInteger(value) && value >= min && value <= 0x3fffffff;
    if (!valid(line, 1) || !valid(column, 1) || !valid(start, 0) ||
        (name != null && typeof name !== "string") ||
        (revision != null && (typeof revision === "string"
          ? revision.length > 256 || [...revision].length > 128 : !valid(revision, 0))))
      throw new TypeError("Invalid source name, revision or starting position.");
    // Convert metadata before using scratch for source. Publish the
    // request only after the entire input has passed validation.
    const label = name == null ? null : bridge.makeText(name);
    const version = revision == null ? null : typeof revision === 'string'
      ? bridge.makeText(revision) : bridge.makeInteger(BigInt(revision));
    const memory = this.vm.memory;
    let {read, written} = this.encoder.encodeInto(source, new Uint8Array(memory.buffer));
    // Replacing an unpaired surrogate writes three bytes for one JS unit.
    // No character contributes a negative difference. A partial write
    // says nothing about the unread suffix, so check the original then too.
    if ((read !== source.length || written - read >= 2) && !source.isWellFormed())
      throw new TypeError('Expected source text without unpaired surrogates.');
    if (read < source.length) {
      // READ counts UTF-16 units and stops before a partial character.
      // Size the remaining bytes exactly and refresh the view after growth.
      const tail = this.encoder.encode(source.slice(read));
      memory.grow(Math.ceil((written + tail.length - memory.buffer.byteLength) / 65536));
      new Uint8Array(memory.buffer, written, tail.length).set(tail);
      written += tail.length;
    }
    this.vm['diagnostic-request'](label, version, start, line, column, eof ? 1 : 0);
    this.vm.error.value = 0;
    return written;
  }

  diagnostic(warnings = false) {
    const root = this.vm["diagnostic-event"](warnings ? 1 : 0);
    if (!root) return warnings ? [] : undefined;
    // The bridge already exposes CAR, CDR, SYMBOL-NAME and scalar conversion.
    // A plist starts with a keyword. Sequences contain records or strings.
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
    return {output, incomplete, quit: status >= 2, warnings,
      ...(status >= 2 ? {exitCode: status - 2} : {}),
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

  hostService(operation, argument) {
    switch (operation) {
      case 0: return Date.now() / 1000 + 2208988800;
      case 1: return performance.now() - this.realOrigin;
      case 2: return this.cpuUsage ? this.cpuUsage() - this.cpuOrigin
        : this.runTime + (this.activeStart === null ? 0 : performance.now() - this.activeStart - this.sleepTime);
      case 3: {
        // A shared WASM memory also works in workers where the JS
        // SharedArrayBuffer constructor is unavailable (for example file:).
        this.sleepBuffer ??= new Int32Array(typeof SharedArrayBuffer === 'function'
          ? new SharedArrayBuffer(4) : new WebAssembly.Memory({initial: 1, maximum: 1, shared: true}).buffer);
        const start = performance.now();
        try { Atomics.wait(this.sleepBuffer, 0, 0, argument); }
        catch { return -1; } // A browser main thread cannot block; use a worker.
        this.sleepTime += performance.now() - start;
        return 0;
      }
      default: return -1;
    }
  }

  text(length) {
    // Always reacquire memory: printing can grow it and detach the old buffer.
    return this.decoder.decode(new Uint8Array(this.vm.memory.buffer, 0, length));
  }

  mountFile(path, source) {
    if (typeof path !== 'string') {
      throw new TypeError('mountFile expects a string path.');
    }
    // CL strings escape quotes and backslashes; newlines remain literal.
    const string = value => `"${value.replace(/["\\]/g, '\\$&')}"`;
    if (source instanceof ArrayBuffer || ArrayBuffer.isView(source)) {
      const bytes = source instanceof ArrayBuffer ? new Uint8Array(source)
        : new Uint8Array(source.buffer, source.byteOffset, source.byteLength);
      // Explicit mounts always create local files, including in dev mode.
      const provider = this.vm['filesystem-services']?.get(0);
      this.vm['filesystem-services']?.set(0, null);
      try {
        if (this.vm['filesystem-mount'] && this.javascript) {
          const name = this.javascript.makeText(path);
          const start = this.vm['javascript-buffer'](bytes.length);
          new Uint8Array(this.vm.memory.buffer, start, bytes.length).set(bytes);
          this.vm['filesystem-mount'](name, bytes.length);
          return {output: '', incomplete: false, quit: false};
        }
        return this.evaluate(`(cl:progn
          (cl:with-open-file (stream ${string(path)} :direction :output
              :element-type '(cl:unsigned-byte 8) :if-exists :supersede)
            (cl:write-sequence '#(${bytes.join(' ')}) stream)) (cl:values))`, {eof: true});
      } catch (cause) { throw cause instanceof MiriclError ? cause : this.failure(cause); }
      finally { this.vm['filesystem-services']?.set(0, provider ?? null); }
    }
    if (typeof source !== 'string') throw new TypeError('mountFile expects UTF-8 text or a byte buffer.');
    return this.evaluate(`(cl::register-source-file ${string(path)} ${string(source)})`, {eof: true});
  }

  async bundleModules(path) {
    return this.moduleBundle(await this.readFile(path), {execute: false});
  }

  async loadModuleBundle(path) {
    return this.moduleBundle(await this.readFile(path), {execute: true});
  }

  async loadModule(specifier, path) {
    if (typeof specifier !== 'string') throw new TypeError('Expected a JavaScript module specifier.');
    await this.moduleBundle(await this.readFile(path), {execute: true, specifier});
    // A module may export a callable named "then". Keep its namespace out
    // of promise resolution even when returning to the embedding page.
    return {namespace: this.javascript.modules.get(specifier).namespace};
  }

  async readFile(path) {
    if (typeof path !== 'string') throw new TypeError('readFile expects a string path.');
    if (this.vm['filesystem-local-data'] && this.javascript) {
      try {
        const [start, length] = this.vm['filesystem-local-data'](this.javascript.makeText(path));
        if (start >= 0) return new Uint8Array(this.vm.memory.buffer, start, length).slice();
      } catch (cause) { throw this.failure(cause); }
    }
    const name = `"${path.replace(/["\\]/g, '\\$&')}"`;
    // Use the ordinary file API, including asynchronous dev reads. Transport
    // byte values as character codes through the existing text output channel.
    const {output} = await this.evaluateAsync(`(cl:with-open-file
        (stream ${name} :element-type '(cl:unsigned-byte 8))
      (cl:let ((bytes (cl:make-array (cl:file-length stream)
                                    :element-type '(cl:unsigned-byte 8))))
        (cl:read-sequence bytes stream)
        (cl:write-string (cl:map 'cl:string (cl:function cl:code-char) bytes))
        (cl:values)))`, {eof: true});
    return Uint8Array.from(output, character => character.charCodeAt(0));
  }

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
    const stop = new DebuggerStop(this, {sessionId, stopId, threadId, threadName, level, parentSessionId: parentSessionId || null,
      condition: {type, message}, diagnostic, backtrace, frames, restarts, canStep, result});
    const previous = this.debugSessions.get(sessionId);
    this.debugSessions.set(sessionId, {stop, reply, indices});
    if (previous?.pending && hasResult) {
      if (error) previous.pending.reject(new Error(error));
      else previous.pending.resolve({values, output});
    }
    queueMicrotask(() => this.onDebugger?.({type: "stopped", stop}));
  }

  debugClosed(sessionId) {
    const entry = this.debugSessions.get(sessionId);
    if (!entry) return;
    this.debugSessions.delete(sessionId);
    if (entry.pending?.op === 'eval') entry.pending.reject(new Error('Debugger evaluation was interrupted.'));
    else entry.pending?.resolve();
    const {threadId, level, parentSessionId} = entry.stop;
    queueMicrotask(() => this.onDebugger?.({type: 'closed', sessionId, threadId, level, parentSessionId}));
  }

  debuggerSessions() { return [...this.debugSessions.values()].map(entry => entry.stop); }

  assertDebugStop(stop) {
    const entry = this.debugSessions.get(stop.sessionId);
    if (!entry || entry.stop.stopId !== stop.stopId || entry.stop.threadId !== stop.threadId)
      throw new Error('This debugger stop is no longer active.');
    if (!entry.reply || [...this.debugSessions.values()].some(child => child.stop.parentSessionId === stop.sessionId))
      throw new Error('This debugger session is busy or suspended by a nested debugger.');
    return entry;
  }

  async debugCommand(stop, {op, frame = 0, source = '', frameId, index}) {
    const entry = this.assertDebugStop(stop);
    if (!['eval', 'inspect', 'restart', 'abort', 'into', 'over', 'out', 'resume'].includes(op))
      throw new TypeError('Unknown debugger command.');
    if (!Number.isSafeInteger(frame) || frame < 0 || typeof source !== 'string')
      throw new TypeError('Debugger commands require a nonnegative frame index and a source string.');
    if (['into', 'over', 'out', 'resume'].includes(op) && !stop.canStep)
      throw new Error('This stop cannot resume without invoking an available restart.');
    if (op === 'inspect') {
      const target = stop.frames.find(f => f.id === frame);
      if (!this.onInspect || !target?.inspectable || target.language ||
          !Number.isSafeInteger(index) || index < 0 || index >= target.locals.length)
        throw new Error('Choose a local in an inspectable Common Lisp frame.');
    }
    if (op === 'eval' || op === 'inspect') {
      if (!entry.indices.has(frame)) throw new Error('This frame has no interpreter debugging information.');
      frame = entry.indices.get(frame);
    }
    if (op === 'restart' && !stop.restarts.some(restart => restart.id === frame))
      throw new Error('This restart does not exist at this stop.');
    let selected = '';
    if (op === 'restart' && frameId !== undefined) {
      if (!entry.indices.has(frameId)) throw new Error('Choose an inspectable frame for restart arguments.');
      selected = ' ' + entry.indices.get(frameId);
    }
    const reply = entry.reply;
    const quoted = `"${source.replace(/["\\]/g, '\\$&')}"`;
    const result = new Promise((resolve, reject) => {entry.pending = {resolve, reject, op};});
    entry.reply = null;
    try { reply(`(:${op} ${frame} ${op === 'inspect' ? index : quoted}${selected})`); this.threads.schedule(); }
    catch (error) {entry.pending.reject(error);}
    return result;
  }

  close() {
    if (this.closed) return;
    this.closed = true;
    const dispose = () => {
      this.javascript?.close();
      this.threads?.close();
      for (const entry of this.debugSessions.values()) entry.pending?.reject(new Error('The interpreter was closed.'));
      this.debugSessions.clear();
      this.dev?.close();
    };
    // Let synchronous JS and Wasm frames return before removing services.
    if (this.javascript?.depth || this.activeStart !== null) queueMicrotask(dispose);
    else dispose();
  }

  evaluateAsync(source, options) {
    return this.threads ? this.threads.evaluate(source, options) : Promise.resolve(this.evaluate(source, options));
  }

  evaluate(source, options = {}, restart = false) {
    if (this.closed) throw Error('The interpreter has been closed.');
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
