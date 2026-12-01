import assert from 'node:assert/strict';

export function genericMetadataFixture(vm, expression) {
  const evaluate = source => vm.evaluate(source, {eof: true}).output;
  const object = form => {
    const saved = vm.javascript.callback;
    let reader;
    vm.javascript.callback = function (callback) {
      reader = callback;
      return saved.call(this, callback);
    };
    try { evaluate(`(progn (js:callback (lambda () ${form})) (values))`); }
    finally { vm.javascript.callback = saved; }
    assert.ok(reader);
    return vm.vm['native-call0'](reader);
  };
  const read = value => {
    const type = vm.vm['core-object-type'](value);
    const reader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
    assert.ok(reader);
    return {type, fields: vm.vm[reader](value), signature: reader.split(':').at(-1)};
  };
  // The graph codec can supply a replacement canonical property root.
  // Publishing through its setter drops the process-local checked cache.
  const state = read(object(expression)).fields[5];
  const {type, fields, signature} = read(state);
  const setRoot = (root, cache = null) => {
    const mutableFields = [...signature].flatMap((kind, index) =>
      kind === kind.toUpperCase() ? [index === 5 ? root : index === 6 ? cache : fields[index]] : []);
    vm.vm[`core-set:${type}`](state, ...mutableFields);
  };
  return {object, root: fields[5], setRoot, restore: () => setRoot(fields[5])};
}
