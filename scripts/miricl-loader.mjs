// Generic host launcher. The image carries its matching, self-contained adapter.
const coreHeader = [0,97,115,109,1,0,0,0];
const componentHeader = [0,97,115,109,13,0,1,0];
const headerIs = (bytes, header) => bytes.length >= 8 && header.every((value, i) => bytes[i] === value);

async function imageBytes(source, stream = false) {
  if (ArrayBuffer.isView(source)) return new Uint8Array(source.buffer, source.byteOffset, source.byteLength).slice();
  if (source instanceof ArrayBuffer) return new Uint8Array(source.slice(0));
  // Checking Response initializes Node's HTTP stack, even for local paths.
  if (typeof source === 'string' || source instanceof URL) {
    const name = String(source);
    if (globalThis.process?.versions?.node && !/^(?:https?|data|blob):/u.test(name)) {
      const {readFile} = await import('node:fs/promises');
      return new Uint8Array(await readFile(name.startsWith('file:') ? new URL(name) : name));
    }
    source = await fetch(source);
  }
  if (source instanceof Response) {
    if (!source.ok) throw new Error(`Cannot load image: ${source.status} ${source.statusText}`);
    source = source.body;
  } else if (source instanceof Blob) source = source.stream();
  if (!(source instanceof ReadableStream))
    throw new TypeError('Expected image bytes, a byte stream, a Blob, a Response, a pathname or a URL.');
  return stream ? source : new Uint8Array(await new Response(source).arrayBuffer());
}

const imageLimit = 512 * 1024 * 1024;

async function imageData(source, compile) {
  const data = await imageBytes(source, true);
  if (!(data instanceof ReadableStream)) {
    const gzip = data[0] === 0x1f && data[1] === 0x8b;
    return [gzip ? await gunzip(data, imageLimit, 'Image') : data];
  }
  // Fetch may already have decoded Content-Encoding. Sniff both bytes
  // of the gzip signature, even for files split after the first byte.
  const reader = data.getReader();
  const prefix = [];
  let gzip = false;
  try {
    for (;;) {
      const {value, done} = await reader.read();
      if (done) break;
      if (!(value instanceof Uint8Array)) throw new TypeError('Expected a byte stream.');
      if (!value.byteLength) continue;
      if (!prefix.length && value.length === 1 && value[0] === 0x1f) {
        prefix.push(Uint8Array.of(0x1f));
        continue;
      }
      gzip = prefix.length ? value[0] === 0x8b : value[0] === 0x1f && value[1] === 0x8b;
      prefix.push(value);
      break;
    }
  } finally {reader.releaseLock();}
  let input = data.pipeThrough(new TransformStream({start(controller) {
    for (const chunk of prefix) controller.enqueue(chunk);
  }}));
  if (gzip) input = input.pipeThrough(new DecompressionStream('gzip'));

  // The compiler and the adapter must observe identical bytes, even if a
  // caller reuses its buffers. Bound inflation before either reader sees it.
  let length = 0;
  const checked = input.pipeThrough(new TransformStream({transform(chunk, controller) {
    if (!(chunk instanceof Uint8Array)) throw new TypeError('Expected a byte stream.');
    if (gzip && (length += chunk.byteLength) > imageLimit) throw new RangeError('Image decompression limit exceeded.');
    controller.enqueue(gzip ? chunk : new Uint8Array(chunk));
  }}));
  if (!compile || !WebAssembly.compileStreaming)
    return [new Uint8Array(await new Response(checked).arrayBuffer())];
  const [copy, wasm] = checked.tee();
  const response = new Response(wasm, {headers: {'Content-Type': 'application/wasm'}});
  const [bytes, compiled] = await Promise.all([
    new Response(copy).arrayBuffer(),
    WebAssembly.compileStreaming(response).catch(() => null),
  ]);
  return [new Uint8Array(bytes), compiled];
}

// Application bundles and filesystem archives are mounted as files. They
// use the same streaming decoder, without compiling or executing the bytes.
export async function readMiriclFile(source) {
  const [bytes] = await imageData(source, false);
  return bytes;
}

async function gunzip(bytes, limit, label) {
  // Count output bytes directly to avoid Response and an untrusted gzip size.
  const chunks = [];
  let length = 0;
  await new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'))
    .pipeTo(new WritableStream({write(chunk) {
      if ((length += chunk.byteLength) > limit) throw new RangeError(label + ' decompression limit exceeded.');
      chunks.push(chunk);
    }}));
  const data = new Uint8Array(length);
  let start = 0;
  for (const chunk of chunks) {
    data.set(chunk, start);
    start += chunk.byteLength;
  }
  return data;
}

function* customSections(bytes, section, bounds) {
  let position = 8;
  const decoder = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true});
  const word = limit => {
    let value = 0;
    for (let shift = 0; shift < 35; shift += 7) {
      if (position >= limit) throw new Error('Truncated image section length.');
      const byte = bytes[position++];
      if (shift === 28 && byte > 15) throw new Error('Image section length exceeds u32.');
      value += (byte & 127) * 2 ** shift;
      if (byte < 128) return value;
    }
    throw new Error('Invalid image section length.');
  };
  while (position < bytes.length) {
    const start = position, kind = bytes[position++], length = word(bytes.length), end = position + length;
    if (end > bytes.length) throw new Error('Image section exceeds its container.');
    if (kind === 0) {
      const size = word(end);
      if (size > end - position) throw new Error('Truncated image custom section name.');
      const name = decoder.decode(bytes.subarray(position, position + size));
      position += size;
      if (name === section) {
        if (bounds) Object.assign(bounds, {start, end});
        yield bytes.subarray(position, end);
      }
    }
    position = end;
  }
}

export function extractComponentCore(bytes, section, source = 'Wasm component') {
  if (!headerIs(bytes, componentHeader)) throw new Error(`Expected a Wasm component in ${source}.`);
  const [core, duplicate] = customSections(bytes, section);
  if (duplicate) throw new Error(`Duplicate ${section} sections in ${source}.`);
  if (!core) throw new Error(`Missing ${section} section in ${source}.`);
  if (!headerIs(core, coreHeader)) throw new Error(`Expected a core Wasm image in the ${section} section of ${source}.`);
  return core;
}

const jsSection = 'miricl.js.gz';
const validText = text => typeof text === 'string' && text.isWellFormed();
function checkSpecifier(name) {
  if (!validText(name) || !name.length || name.length > 4096 || /[\x00-\x1f\x7f]/u.test(name))
    throw new TypeError('Invalid JavaScript module specifier.');
}

async function decodeBundle(bytes) {
  if (bytes.length > 33 * 1024 * 1024) throw new RangeError('Oversized ' + jsSection + ' section.');
  const json = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true})
    .decode(await gunzip(bytes, 32 * 1024 * 1024, jsSection));
  const graphs = JSON.parse(json);
  if (!Array.isArray(graphs) || !graphs.length) throw new TypeError('Invalid ' + jsSection + ' manifest.');
  const names = new Map();
  for (const graph of graphs) validateGraph(graph, names);
  return graphs;
}

function validateGraph(bundle, names) {
  if (!validText(bundle?.code) || !bundle.code.length ||
      !Array.isArray(bundle.modules) || !bundle.modules.length ||
      Object.keys(bundle).some(key => !['code', 'modules', 'standalone', 'system'].includes(key)) ||
      (Object.hasOwn(bundle, 'standalone') && (bundle.standalone !== true || bundle.modules.length !== 1)))
    throw new TypeError('Invalid ' + jsSection + ' manifest.');
  if (bundle.system !== undefined) checkSpecifier(bundle.system);
  for (const row of bundle.modules) {
    if (!Array.isArray(row) || !(row.length === 2 || (row.length === 3 && row[2] === true && bundle.system))) throw new TypeError('Invalid JavaScript module entry.');
    const [name, keys] = row;
    checkSpecifier(name);
    if (conflicts(names, name, bundle.system)) throw new Error('Duplicate JavaScript module ' + name);
    register(names, name, bundle.system, null);
    if (!Array.isArray(keys) || !keys.every(validText) || new Set(keys).size !== keys.length)
      throw new TypeError('Invalid JavaScript exports for ' + name);
  }
}

function putBundle(image, compressed, {start = image.length, end = image.length} = {}) {
  // Keep the original compressed bytes with the adapter. The ordinary image
  // writer replaces only the Lisp graph, preserving both sections on resave.
  const name = new TextEncoder().encode(jsSection);
  const header = [0];
  let length = 1 + name.length + compressed.length;
  while (length >= 128) {
    header.push((length & 127) | 128);
    length >>>= 7;
  }
  header.push(length, name.length, ...name);
  const bytes = new Uint8Array(image.length - (end - start) + header.length + compressed.length);
  bytes.set(image.subarray(0, start));
  bytes.set(header, start);
  bytes.set(compressed, start + header.length);
  bytes.set(image.subarray(end), start + header.length + compressed.length);
  return bytes;
}

function moduleEntries(record, label) {
  if (!record || typeof record !== 'object' || Array.isArray(record))
    throw new TypeError('Expected an object for ' + label);
  return Object.getOwnPropertyNames(record).map(key => {
    const descriptor = Object.getOwnPropertyDescriptor(record, key);
    if (!Object.hasOwn(descriptor, 'value')) throw new TypeError('Expected a data property for ' + label);
    return [key, descriptor.value];
  });
}

function indexModule(name, namespace, declared = []) {
  if (!namespace || typeof namespace !== 'object')
    throw new TypeError('Invalid JavaScript namespace for ' + name);
  // CommonJS wrappers can add exports at initialization. Keep those names
  // too, without reading any value through an accessor.
  const exports = new Map(), unknown = Object.create(null);
  for (const key of Object.getOwnPropertyNames(namespace)) {
    if (key === '__esModule' && !Object.getOwnPropertyDescriptor(namespace, key).enumerable) continue;
    if (!validText(key)) throw new TypeError('Invalid export name for ' + name);
    exports.set(key, unknown);
  }
  for (const key of declared)
    if (!exports.has(key)) throw new Error('Missing JavaScript export ' + name + '.' + key);
  return {namespace, exports};
}

// Host imports and standalone entries retain exclusive names. Two named
// graphs may share a specifier when they belong to different systems.
function conflicts(registry, name, system) {
  if (!registry?.has(name)) return false;
  const systems = registry.get(name)?.systems;
  return !systems || system === undefined || systems.has(system);
}

function register(registry, name, system, entry) {
  if (system === undefined) registry.set(name, entry);
  else {
    if (!registry.has(name)) registry.set(name, {systems: new Map()});
    registry.get(name).systems.set(system, entry);
  }
}

function checkName(registry, imports, name, system) {
  if (conflicts(registry, name, system) || Object.hasOwn(imports, name) || name === 'miriclCore' || name === 'miriclDebugger')
    throw new Error('Conflicting JavaScript module ' + name);
}

function prepareRegistry({modules = {}, moduleMetadata = {}, imports}, graphs = []) {
  const registry = new Map();
  function reserve(name, entry, system) {
    checkName(registry, imports, name, system);
    register(registry, name, system, entry);
  }
  for (const [name, namespace] of moduleEntries(modules, 'modules')) {
    checkSpecifier(name);
    reserve(name, indexModule(name, namespace));
  }
  for (const [name, info] of moduleEntries(moduleMetadata, 'moduleMetadata')) {
    const entry = registry.get(name);
    if (!entry) throw new Error('Unknown JavaScript module ' + name);
    for (const [key, fields] of moduleEntries(info, name)) {
      if (!entry.exports.has(key)) throw new Error('Unknown JavaScript export ' + name + '.' + key);
      const metadata = Object.create(null);
      for (const [field, value] of moduleEntries(fields, key)) {
        if (!['kind', 'signature', 'documentation', 'source'].includes(field) || !validText(value))
          throw new TypeError('Invalid JavaScript export metadata for ' + name + '.' + key);
        metadata[field] = value;
      }
      entry.exports.set(key, metadata);
    }
  }
  for (const graph of graphs) for (const [name] of graph.modules) reserve(name, null, graph.system);
  return registry;
}

async function initializeModules(registry, {code, modules, standalone, system}) {
  // Hosts cache ESM by URL. Import one fresh graph for each VM, keeping all
  // references inside the graph shared. A wrapper also prevents a standalone
  // export named "then" from being called by dynamic import's promise.
  const url = source => 'data:text/javascript,' + encodeURIComponent(source);
  const entry = url(code) + '#' + crypto.getRandomValues(new Uint32Array(4)).join('-');
  const source = standalone
    ? url('import * as ns from ' + JSON.stringify(entry) + '; export default [ns];') : entry;
  const {default: namespaces} = await import(source).catch(cause => {
    // ES modules can throw any value. Preserve it for an embedding host
    // and give the worksheet and Lisp file service a usable diagnostic.
    const names = modules.map(([name]) => name).join(', ');
    let detail;
    try { detail = String(cause); }
    catch { detail = 'unprintable exception'; }
    throw new Error(`Cannot initialize JavaScript module ${names}: ${detail}`, {cause});
  });
  if (!Array.isArray(namespaces) || namespaces.length !== modules.length)
    throw new TypeError('JavaScript entry does not match the module manifest.');
  modules.forEach(([name, keys, hidden], i) => {
    const entry = indexModule(name, namespaces[i], keys);
    if (hidden) entry.private = true;
    register(registry, name, system, entry);
  });
}

// The VM restores application graphs from its own files. Retain the bytes of
// explicit host loads separately, since those files need not survive a save.
async function installGraphs(vm, bytes, graphs, signal, resident, initialized) {
  const host = vm.javascript, image = vm.imageBase;
  if (!host || !image) throw new Error('JavaScript bundles require a saveable JavaScript runtime.');
  const bounds = {};
  const [previous] = customSections(image, jsSection, bounds);
  const current = previous ? await decodeBundle(previous) : [];
  const known = new Set(current.map(graph => JSON.stringify(graph)));
  const fresh = graphs.filter(graph => !known.has(JSON.stringify(graph)) && !initialized.has(JSON.stringify(graph)));
  if (!fresh.length) return;
  const check = () => {
    signal?.throwIfAborted();
    for (const graph of fresh) for (const [name] of graph.modules)
      checkName(host.modules, host.imports, name, graph.system);
  };
  check();
  if (!resident && (previous || !bytes)) {
    const data = new TextEncoder().encode(JSON.stringify([...current, ...fresh]));
    if (data.length > 32 * 1024 * 1024) throw new RangeError(jsSection + ' exceeds 32 MiB.');
    const stream = new Blob([data]).stream().pipeThrough(new CompressionStream('gzip'));
    bytes = new Uint8Array(await new Response(stream).arrayBuffer());
  }
  const next = resident ? image : putBundle(image, bytes, bounds);
  const staged = new Map();
  for (const graph of fresh) {
    signal?.throwIfAborted();
    await initializeModules(staged, graph);
  }
  // A concurrent explicit Node require may have claimed a name during
  // import. Publish the entire registry change and the new image together.
  check();
  host.modules ??= new Map();
  for (const [name, entry] of staged) {
    if (entry.systems) for (const [system, value] of entry.systems) register(host.modules, name, system, value);
    else host.modules.set(name, entry);
  }
  host.bindings = new WeakMap();
  if (resident) for (const graph of fresh) initialized.add(JSON.stringify(graph));
  vm.imageBase = next;
}

function bundleService() {
  const initialized = new Set();
  let pending = Promise.resolve();
  return async function (bytes, {execute, specifier, signal, resident}) {
    let graphs;
    if (specifier !== undefined) {
      // An explicitly named, self-contained ES module needs no manifest.
      // Derive the names from the live namespace after the host imports it.
      checkSpecifier(specifier);
      if (bytes.length > 32 * 1024 * 1024) throw new RangeError('JavaScript file exceeds 32 MiB.');
      const code = new TextDecoder('utf-8', {fatal: true}).decode(bytes);
      graphs = [{standalone: true, code: code || '\n', modules: [[specifier, []]]}];
      bytes = undefined;
    } else graphs = await decodeBundle(bytes);
    if (execute) {
      const request = pending.then(() => installGraphs(this, bytes, graphs, signal, resident, initialized));
      pending = request.catch(() => {});
      await request;
    }
    return [...new Set(graphs.flatMap(graph => graph.modules.map(([name]) => name)))].sort();
  };
}

// A worksheet can opt into the same project files as DevFilesystem. Blob
// workers receive the page's absolute filesystem base in their startup data.
async function projectBundle({filesystem = true}, target) {
  const base = new URL(filesystem === true ? '/' : filesystem,
    globalThis.location?.href ?? 'http://127.0.0.1:8000/');
  if (!['http:', 'https:'].includes(base.protocol))
    throw new TypeError('The development filesystem URL must use http: or https:.');
  if (!base.pathname.endsWith('/')) base.pathname += '/';
  const path = 'deps/' + (entriesKey(target) ?? '@entries') + '-modules.js.gz';
  const response = await fetch(new URL('__miricl__/fs/read/' + path, base),
    {cache: 'no-store', credentials: 'same-origin', redirect: 'error'});
  if (response.status === 404) return;
  if (!response.ok) throw new Error('Development filesystem: HTTP ' + response.status + ' for ' + path);
  return imageBytes(response);
}

async function readImage(source, jsBundle, dev, target) {
  let [bytes, compiled] = await imageData(source, true);
  if (headerIs(bytes, componentHeader)) {
    bytes = extractComponentCore(bytes, 'miricl.node-compiler');
    compiled = null;
  }
  if (!headerIs(bytes, coreHeader)) throw new Error('Expected a core Wasm image.');
  // Only successful streaming compilation validates the complete input.
  // Components, buffered sources and failed streams use the ordinary check.
  // A saved image instantiates a different module without the graph.
  let graph, repeated;
  try { [graph, repeated] = customSections(bytes, 'miricl.core'); }
  catch (error) { throw new WebAssembly.CompileError(error.message); }
  if (!compiled) {
    if (!graph) await WebAssembly.compile(bytes);
    else if (!WebAssembly.validate(bytes)) throw new WebAssembly.CompileError('Invalid Wasm image.');
  }
  if (repeated) throw new Error('Duplicate Miricl image sections.');
  const [compressed, duplicate] = customSections(bytes, 'miricl.adapter.gz');
  if (!compressed || duplicate) throw new Error('Expected one embedded MIRICL JavaScript adapter.');
  const [embedded, second] = customSections(bytes, jsSection);
  if (second) throw new Error('Duplicate ' + jsSection + ' sections.');
  let supplied;
  if (jsBundle !== undefined) supplied = await imageBytes(jsBundle);
  else if (!embedded && dev?.jsBundle === true && dev.filesystem !== false) supplied = await projectBundle(dev, target);
  if (embedded && supplied && (embedded.length !== supplied.length || !embedded.every((b, i) => b === supplied[i])))
    throw new Error('The image already contains a different ' + jsSection + ' bundle.');
  const payload = embedded ?? supplied;
  const bundle = payload && await decodeBundle(payload);
  if (supplied && !embedded) bytes = putBundle(bytes, supplied);
  return {image: bytes, compressed, bundle};
}

async function importAdapter(compressed) {
  const sourceBytes = await gunzip(compressed, 8 * 1024 * 1024, 'Adapter');
  const adapter = new TextDecoder('utf-8', {fatal: true}).decode(sourceBytes);
  const exports = await import('data:text/javascript,' + encodeURIComponent(adapter));
  if (typeof exports.Miricl?.instantiate !== 'function') throw new Error('Embedded adapter does not export Miricl.');
  return exports;
}

export async function getMiriclAdapter(source) {
  const {image, compressed} = await readImage(source);
  return {image, adapter: await importAdapter(compressed)};
}

// Select source before any application code is read. A saved VM keeps this
// build choice independently of the environment that restores the image.
function checkBuildTarget(target) {
  if (target === undefined || target === 'all' || target === 'portable') return target;
  const hosts = ['browser', 'node', 'wasi'];
  const names = typeof target === 'string' && target.split(',');
  if (!names || new Set(names).size !== names.length || names.some(name => !hosts.includes(name)))
    throw new RangeError('--target expects portable, all or a comma-separated selection of browser, node and wasi.');
  return names.length === hosts.length ? 'all' : names.sort().join(',');
}

export function entriesKey(target) {
  const name = checkBuildTarget(target);
  return name && name !== 'portable' ? '@entries~' + name.replaceAll(',', '+') : undefined;
}

export async function loadMiricl(source, options = {}) {
  const target = checkBuildTarget(options.target);
  const {image, compressed, bundle} = await readImage(source, options.jsBundle, options.dev, target);
  const host = {...options, imports: {...options.imports}};
  host.moduleRegistry = bundle || host.modules !== undefined || host.moduleMetadata !== undefined
    ? prepareRegistry(host, bundle) : undefined;
  const adapter = await importAdapter(compressed);
  if (bundle) for (const graph of bundle) await initializeModules(host.moduleRegistry, graph);
  host.moduleBundle = bundleService();
  // Pass the actual bytes. An unrelated caller-supplied compiled Module must
  // never stand in for the executable whose metadata the adapter validates.
  const interpreter = await adapter.Miricl.instantiate(image, host);
  Object.defineProperty(interpreter, 'adapter', {value: adapter});
  if (target !== undefined) {
    try {
      const value = target.includes(',') ? `'(:${target.replaceAll(',', ' :')})` : ':' + target;
      await interpreter.evaluateAsync(`(miricl:select-build-target ${value})`, {eof: true});
    } catch (error) {interpreter.close(); throw error;}
  }
  return interpreter;
}
