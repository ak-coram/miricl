// Reflection shared by the printers and the paged inspectors. Never dispatch
// through the inspected object's getters, conversion methods or iterators.
const {getOwnPropertyDescriptor: descriptor, getPrototypeOf: parent, hasOwn} = Object;
const {ownKeys} = Reflect;
const uncurry = method => Function.prototype.call.bind(method);
const getter = (prototype, key) => uncurry(descriptor(prototype, key).get);
const symbolName = getter(Symbol.prototype, 'description');
const typed = parent(Uint8Array.prototype);
const typedName = getter(typed, Symbol.toStringTag), typedLength = getter(typed, 'length');
const dataLength = getter(DataView.prototype, 'byteLength'), getByte = uncurry(DataView.prototype.getUint8);
const isArray = Array.isArray, isView = ArrayBuffer.isView;
const dateTime = uncurry(Date.prototype.getTime), dateISO = uncurry(Date.prototype.toISOString);
const regexpSource = getter(RegExp.prototype, 'source');
const regexpFlags = Object.entries({hasIndices: 'd', global: 'g', ignoreCase: 'i',
  multiline: 'm', dotAll: 's', unicode: 'u', unicodeSets: 'v', sticky: 'y'})
  .filter(([name]) => descriptor(RegExp.prototype, name))
  .map(([name, flag]) => [getter(RegExp.prototype, name), flag]);
const mapEntries = uncurry(Map.prototype.entries), mapNext = uncurry(parent(new Map().entries()).next);
const setValues = uncurry(Set.prototype.values), setNext = uncurry(parent(new Set().values()).next);
const sizes = {
  __proto__: null,
  Map: getter(Map.prototype, 'size'), Set: getter(Set.prototype, 'size'),
  ArrayBuffer: getter(ArrayBuffer.prototype, 'byteLength'),
  SharedArrayBuffer: typeof SharedArrayBuffer === 'function' && getter(SharedArrayBuffer.prototype, 'byteLength')
};
const boxed = {__proto__: null};
for (const type of [Number, String, Boolean, BigInt, Symbol]) boxed[type.name] = uncurry(type.prototype.valueOf);

const indexed = 'element', inaccessible = '#<inaccessible>';
const marker = '...', previewLimit = 128;
const bigLimit = 10n ** 128n;
function scalar(value, full) {
  if (typeof value === 'undefined') return 'undefined';
  if (typeof value === 'bigint')
    return full || (value > -bigLimit && value < bigLimit) ? value + 'n' : marker;
  return Object.is(value, -0) ? '-0' : String(value);
}

// Keep valid pairs intact at both the truncation boundary and internal chunk
// boundaries. Unicode regexp mode leaves valid supplementary characters alone.
function boundary(text, end) {
  return end < text.length && text.charCodeAt(end) >= 0xdc00 && text.charCodeAt(end) <= 0xdfff &&
    text.charCodeAt(end - 1) >= 0xd800 && text.charCodeAt(end - 1) <= 0xdbff ? end - 1 : end;
}
const escapes = {'"': '\\"', '\\': '\\\\', '\n': '\\n', '\r': '\\r', '\t': '\\t', '\b': '\\b', '\f': '\\f'};
function escape(unit) {
  return escapes[unit] ?? '\\u' + unit.charCodeAt(0).toString(16).toUpperCase().padStart(4, '0');
}
function* literal(value, limit, budget) {
  if (typeof value === 'symbol') {
    const name = symbolName(value);
    yield '(Symbol';
    if (name !== undefined) { yield ' '; yield* literal(name, limit, budget); }
    yield ')';
  } else if (typeof value === 'string') {
    const end = boundary(value, Math.min(value.length, limit));
    let start = 0;
    yield '"';
    while (start < end && (!budget || budget.chars > 0)) {
      const next = boundary(value, Math.min(start + 1024, end));
      yield value.slice(start, next).replace(/["\\\x00-\x1f\x7f-\x9f\u2028\u2029\uD800-\uDFFF]/gu, escape);
      start = next;
    }
    yield start < value.length ? '" #<truncated, length ' + value.length + '>' : '"';
  } else yield scalar(value, budget?.full);
}
const preview = value => [...literal(value, previewLimit)].join('');

function summaryText({name, size, number}, clj) {
  const suffix = size == null ? '' : clj ? ' ' + size : '(' + size + ')';
  const text = name + suffix + (number == null ? '' : ' ' + number);
  return clj ? '#object[js/' + text + ']' : text;
}

export function javascriptInspection(isProxy, isTransfer) {
  // Traps can throw arbitrary values, even revoked proxies or a transfer
  // from Lisp. Test the latter by the VM's own exception tag only.
  const failed = Symbol();
  function reflect(read) {
    try { return read(); }
    catch (error) {
      let transfer;
      try { transfer = isTransfer(error); } catch {}
      if (transfer) throw error;
      return failed;
    }
  }
  function data(object, key) {
    const d = descriptor(object, key);
    if (d && hasOwn(d, 'value')) return d.value;
  }
  function className(prototype) {
    const ctor = data(prototype, 'constructor');
    if (typeof ctor !== 'function' || isProxy(ctor) || data(ctor, 'prototype') !== prototype) return;
    const name = data(ctor, 'name');
    if (typeof name === 'string' && name.length <= 96 && /^[$_\p{ID_Start}][$\p{ID_Continue}]*$/u.test(name))
      return name;
  }
  function objectInfo(value) {
    if (isProxy(value)) return {name: 'Proxy', opaque: true};
    if (typeof value === 'function') return {name: 'Function'};
    if (isArray(value)) {
      const size = data(value, 'length');
      return Number.isSafeInteger(size) && size >= 0 ? {name: 'Array', size, kind: indexed} :
        {name: 'Array', opaque: true};
    }
    if (isView(value)) {
      const name = typedName(value);
      return name ? {name, size: typedLength(value), kind: indexed} :
        {name: 'DataView', size: dataLength(value), kind: 'bytes'};
    }
    // A name is a hint, never permission to call arbitrary methods. Check
    // brands with intrinsics, including for subclasses and foreign realms.
    let name;
    const seen = new Set();
    for (let p = parent(value); p && p !== Object.prototype && seen.size < 16 && !seen.has(p); p = parent(p)) {
      if (isProxy(p)) break;
      seen.add(p);
      const type = className(p);
      if (!type) continue;
      name ??= type;
      if (sizes[type]) {
        const size = sizes[type](value);
        const kind = type === 'Map' ? 'map' : type === 'Set' ? 'set' : 'bytes';
        return {name, size, kind};
      }
      if (boxed[type]) {
        const inner = boxed[type](value);
        return {name: 'boxed ' + type, inner, size: typeof inner === 'string' ? inner.length : undefined};
      }
      if (type === 'Date' || type === 'RegExp') return {name, kind: type};
    }
    return {name: name ?? 'Object'};
  }
  function classify(value) {
    if (value === null) return {name: 'null', primitive: true};
    switch (typeof value) {
      case 'string': return {name: 'String', size: value.length, primitive: true};
      case 'number': return {name: 'Number', number: scalar(value), primitive: true};
      case 'bigint': return {name: 'BigInt', number: scalar(value), primitive: true};
      case 'boolean': return {name: 'Boolean', number: scalar(value), primitive: true};
      case 'symbol': return {name: 'Symbol', primitive: true};
      case 'undefined': return {name: 'undefined', primitive: true};
    }
    const info = reflect(() => objectInfo(value));
    return info === failed ? {name: 'Object', opaque: true} : info;
  }
  function summary(value, clj = false) { return summaryText(classify(value), clj); }

  function fromDescriptor(d, key, kind) {
    if (d === failed) return {key, kind, preview: inaccessible};
    if (!d) return {key, kind, preview: '#<hole>'};
    if (hasOwn(d, 'value')) return {key, kind, value: d.value};
    return {key, kind, preview: d.get ? d.set ? '#<getter/setter>' : '#<getter>' :
      d.set ? '#<setter>' : '#<accessor>'};
  }

  // Pages of indexed collections never ask for all their keys. For ordinary
  // objects ownKeys itself can require a complete key array. Charge that
  // separately from the descriptors actually visited and the rows emitted.
  // A null row is an omission caused by a work limit.
  function* entries(value, info, start, budget) {
    const {size, kind} = info;
    const indices = kind === indexed || typeof info.inner === 'string';
    if (kind === indexed || kind === 'bytes' || (budget.page && indices)) {
      const bytes = kind === 'bytes' && info.name !== 'DataView' ? reflect(() => new Uint8Array(value)) : null;
      for (let key = start; key < size; key++) {
        if (kind === 'bytes') {
          const byte = bytes === failed ? failed : bytes ? bytes[key] : reflect(() => getByte(value, key));
          yield byte == null || byte === failed ? {key, kind: indexed, preview: inaccessible} :
            {key, kind: indexed, value: byte};
        } else {
          const d = reflect(() => descriptor(value, key));
          yield d && d !== failed && !d.enumerable && !budget.hidden ?
            {key, kind: indexed, preview: '#<hidden>'} : fromDescriptor(d, key, indexed);
        }
      }
    } else if (kind === 'map' || kind === 'set') {
      const map = kind === 'map';
      const iterator = map ? mapEntries(value) : setValues(value);
      for (let i = 0; i < size; i++) {
        if (i < start && --budget.scan < 0) { yield null; return; }
        const item = map ? mapNext(iterator) : setNext(iterator);
        if (item.done) break;
        if (i >= start) yield map ? {kind, key: item.value[0], value: item.value[1]} :
          {kind, key: i, value: item.value};
      }
    }
    if (budget.page && size != null) return;
    if (budget.keys <= 0 || (indices && size > budget.keys)) { yield null; return; }
    if (size != null && !hasOwn(info, 'inner')) start = Math.max(0, start - size);
    const keys = reflect(() => ownKeys(value));
    if (keys === failed) { yield {key: null, kind: 'inaccessible', preview: inaccessible}; return; }
    budget.keys -= keys.length;
    for (const key of keys) {
      if (--budget.scan < 0) { yield null; return; }
      const symbol = typeof key === 'symbol';
      if (indices && !symbol && key.length <= 16 && Number.isInteger(+key) &&
          +key >= 0 && +key < size && String(+key) === key) continue;
      const d = reflect(() => descriptor(value, key));
      if (!d || (d !== failed && !d.enumerable && !budget.hidden)) continue;
      if (start > 0) { start--; continue; }
      yield fromDescriptor(d, key, symbol ? 'symbol' : 'property');
    }
  }

  function page(value, start, length) {
    const info = classify(value), rows = [];
    let header = 'JS ' + summaryText(info);
    if (typeof value === 'string' || typeof value === 'symbol') header += ' ' + preview(value);
    if (info.primitive || info.opaque) return {header, rows, more: false, count: 0};
    const extra = reflect(() => details(value, info));
    if (extra !== failed) for (const item of extra) header += ' ' + preview(item);
    // Neither ordinary enumerable properties nor the built-in map and set
    // iterators support random access. Limit their prefix scan as well as
    // the returned page. Indexed containers jump directly to START.
    const budget = {page: true, scan: 1048576, keys: Infinity};
    let more = false, limited = false;
    const text = x => {
      const child = classify(x);
      return child.primitive ? preview(x) : summaryText(child);
    };
    for (const row of entries(value, info, start, budget)) {
      if (rows.length >= length) { more = true; break; }
      if (!row) {
        rows.push({kind: 'inaccessible', key: null, label: marker, preview: '#<scan limit>'});
        limited = true;
        break;
      }
      row.label = row.kind === 'inaccessible' ? '' : row.kind === indexed || row.kind === 'set' ?
        '[' + row.key + ']' : text(row.key);
      if (hasOwn(row, 'value')) row.preview = text(row.value);
      rows.push(row);
    }
    const count = info.size ?? (more || limited || (start && !rows.length) ? null : start + rows.length);
    return {header, rows, more, count};
  }

  function details(value, info) {
    if (hasOwn(info, 'inner')) return [info.inner];
    if (info.kind === 'Date') return [Number.isNaN(dateTime(value)) ? 'Invalid Date' : dateISO(value)];
    if (info.kind === 'RegExp') {
      let flags = '';
      for (const [test, flag] of regexpFlags) if (test(value)) flags += flag;
      return [regexpSource(value), flags];
    }
    return [];
  }
  function prototypeName(value) {
    const p = parent(value);
    return p === null ? 'null' : isProxy(p) ? 'Proxy' : className(p) ?? summary(p);
  }

  // Generators suspend at child visits. Drive them with an explicit stack
  // so neither large depths nor cycles consume the host's JS call stack.
  function* walk(root, options, budget) {
    const {level, length, stringLength, clj} = options;
    const seen = new WeakMap();
    let serial = 0;
    function* visit(value, depth) {
      if (budget.chars <= 0) { yield marker; return; }
      const previous = seen.get(value);
      if (previous) { previous.shared = true; yield '#' + previous.id + '#'; return; }
      const info = classify(value);
      if (info.primitive) {
        if (clj && !depth) yield '#js ';
        yield* literal(value, stringLength, budget);
        return;
      }
      const {name, kind} = info;
      const sequence = kind === indexed || kind === 'set' || kind === 'bytes';
      const tag = name === 'Object' || name === 'Array' ? '#js ' : '#js/' + name + ' ';
      const group = {open: true, text: clj ? tag + (sequence ? '[' : '{') : '(' + name};
      // The opener itself can complete the next block of streaming output.
      if (depth < level && !info.opaque) {
        group.id = ++serial;
        seen.set(value, group);
      }
      let first = clj;
      function separator() {
        const text = first ? '' : ' ';
        first = false;
        return {soft: group, text};
      }
      yield group;
      if (depth >= level) { yield separator(); yield marker; }
      else if (info.opaque) { yield separator(); yield inaccessible; }
      else {
        const extra = reflect(() => details(value, info));
        if (extra === failed) { yield separator(); yield inaccessible; }
        else for (const item of extra) {
          yield separator();
          yield* literal(item, stringLength, budget);
        }
        const start = depth ? 0 : options.start;
        if (start) { yield separator(); yield marker; }
        let count = 0;
        for (const row of entries(value, info, start, budget)) {
          yield separator();
          if (!row || count++ >= length || --budget.rows < 0 || budget.chars <= 0) {
            yield marker;
            break;
          }
          if (row.kind === 'map' || row.kind === 'property' || row.kind === 'symbol') {
            yield {visit: row.key};
            yield ' ';
          }
          if (hasOwn(row, 'value')) yield {visit: row.value};
          else yield row.preview;
        }
        if (options.prototype && budget.chars > 0) {
          const proto = reflect(() => prototypeName(value));
          yield separator();
          yield '[[Prototype]] ' + (proto === failed ? inaccessible : proto);
        }
      }
      yield {close: group, text: clj ? sequence ? ']' : '}' : ')'};
    }
    const wrapper = {open: true, text: '#<JS:VALUE'};
    if (!clj) { yield wrapper; yield {soft: wrapper, text: ' '}; }
    const stack = [visit(root, 0)];
    while (stack.length) {
      const {value, done} = stack[stack.length - 1].next();
      if (done) stack.pop();
      else if (hasOwn(value, 'visit')) stack.push(visit(value.visit, stack.length));
      else yield value;
    }
    if (!clj) yield {close: wrapper, text: '>'};
  }

  function pretty(value, options) {
    const {full, hidden, width} = options;
    const budget = {full, hidden, rows: full ? Infinity : 1024, chars: full ? Infinity : 32768,
      scan: full ? Infinity : 8192, keys: full ? Infinity : 8192};
    return layout(walk(value, options, budget), budget, width);
  }
  return {summary, page, pretty};
}

// Measure a bounded block of tokens, then lay it out. Groups wider than
// the block break across lines. Label every object emitted before the last
// block because a future chunk may refer back to it. Short output needs
// labels only for actual references. No second walk over live JS objects.
function* layout(tokens, budget, width) {
  const block = [], chunk = 8192;
  let length = 0, column = 0;
  function* flush(final) {
    let at = 0;
    for (const token of block) {
      if (token.open) {
        token.at = at;
        if (token.id && (!final || token.shared)) token.text = '#' + token.id + '=' + token.text;
      }
      at += token.text.length;
      if (token.close) token.close.width = at - token.close.at;
    }
    let output = '';
    for (const token of block) {
      if (token.open && !(token.width <= width - column))
        token.newline = '\n' + ' '.repeat(Math.min(column + 2, 32, Math.floor(width / 2)));
      if (token.text && token.soft?.newline) {
        output += token.soft.newline;
        column = token.soft.newline.length - 1;
      } else {
        output += token.text;
        column += token.text.length;
      }
      while (output.length >= chunk) {
        const end = boundary(output, chunk);
        yield output.slice(0, end);
        output = output.slice(end);
      }
    }
    if (output) yield output;
    block.length = length = 0;
  }
  for (const part of tokens) {
    const token = typeof part === 'string' ? {text: part} : part;
    block.push(token);
    length += token.text.length;
    budget.chars -= token.text.length + (token.soft ? 33 : token.open ? 8 : 0);
    if (budget.full && length >= chunk) yield* flush(false);
  }
  yield* flush(true);
}
