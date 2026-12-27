// Follow the exact binding selected in Lisp. Entry indices are local to the
// module, so keep the two byte arrays distinct when the worker is elsewhere.
import fs from 'node:fs/promises';
import {createHash} from 'node:crypto';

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
      const {bytes, ...info} = vm.javascript.nativeCode(binding, request.view === 'worker');
      if (bytes) {
        info.moduleId = createHash('sha256').update(bytes).digest('hex');
        info.moduleBytes = bytes.length;
      }
      metadata = {...description, ...info};
      return info;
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
