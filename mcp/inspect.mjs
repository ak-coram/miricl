// Follow the exact binding selected in Lisp. Entry indices are local to the
// module, so keep the two byte arrays distinct when the worker is elsewhere.
import fs from 'node:fs/promises';
import {createHash} from 'node:crypto';

function inspectEntry(vm, binding, view) {
  function entry(object) {
    if (!object) return;
    const type = vm['core-object-type'](object);
    const key = Object.keys(vm).find(name => name.startsWith(`core-read:${type}:`));
    const signature = key?.split(':')[2];
    const slot = signature?.indexOf('e') ?? -1;
    if (slot < 1) return;
    const fields = vm[key](object), index = fields[slot]?.name;
    if (!/^\d+$/.test(index)) return;
    return {index: Number(index), code: fields[slot - 1],
      direct: signature.startsWith('eiR', slot) ? fields[slot + 2] : null};
  }
  const main = entry(binding), worker = entry(main?.direct);
  const info = {entry: main?.index ?? null, worker: worker?.index ?? null};
  const selected = view === 'worker' ? worker : main;
  const type = vm['core-native-bytes-type']?.value;
  if (!selected?.code || vm['core-object-type'](selected.code) !== type)
    return {info, bytes: null};
  const size = vm[`core-array:${type}:i`](selected.code);
  const bytes = Buffer.alloc(size), read = vm[`core-read:${type}`];
  for (let i = 0; i < size; i++) bytes[i] = read(selected.code, i);
  info.moduleId = createHash('sha256').update(bytes).digest('hex');
  info.moduleBytes = size;
  return {info, bytes: view === 'summary' ? null : bytes.toString('latin1')};
}

export async function connectInspector(vm, bridge, asset) {
  const script = asset ? asset('mcpInspect').toString() : await fs.readFile(new URL('inspect.lisp', import.meta.url), 'utf8');
  let inspect;
  bridge.listen = fn => { inspect = fn; };
  await vm.evaluateAsync(script, {source: '/mcp/inspect.lisp', eof: true});
  return request => runInspector(vm, bridge, inspect, request);
}

async function runInspector(vm, bridge, inspect, request) {
  const callbacks = new WeakMap(), original = vm.javascript.callback;
  let metadata;
  Object.assign(bridge, {
    describe(callback, description) {
      const binding = callbacks.get(callback);
      if (!binding) throw Error('Cannot identify the selected function.');
      const {info, bytes} = inspectEntry(vm.vm, binding, request.view);
      metadata = {...description, ...info};
      return {...info, bytes};
    },
  });
  vm.javascript.callback = function (binding, ...args) {
    const callback = original.call(this, binding, ...args);
    callbacks.set(callback, binding);
    return callback;
  };
  try {
    const result = await inspect(request.package, request.symbol, request.view);
    return {...result, ...request, ...metadata};
  } finally {
    vm.javascript.callback = original;
    delete bridge.describe;
  }
}
