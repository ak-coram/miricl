// Packed image bytes cannot answer whether the restored heap has retained
// a comment. Follow actual GC references starting from every saved root.
export function restoredMarkers(vm, markers) {
  const min = Math.min(...markers.map(text => text.length));
  const core = vm.vm, layouts = [];
  const objects = new Set(), found = new Set();
  const enqueue = value => {if (value !== null && typeof value === 'object') objects.add(value);};
  function visit(fields, signature) {
    for (let i = 0; i < signature.length; i++) if (/[rR]/u.test(signature[i])) enqueue(fields[i]);
  }
  for (const [name, accessor] of Object.entries(core)) {
    const [kind, id, signature] = name.split(':');
    if (kind === 'core-roots') visit(accessor(), id);
    if (kind === 'core-read' && signature) layouts[id] = {signature, read: accessor};
    if (kind === 'core-array') layouts[id] = {signature, length: accessor, read: core['core-read:' + id]};
  }
  for (const object of objects) {
    const id = core['core-object-type'](object);
    const {signature, length, read} = layouts[id];
    if (length) {
      if (/[rR]/u.test(signature)) for (let i = length(object); i; ) enqueue(read(object, --i));
    } else {
      const fields = read(object);
      if (id === core['core-packed-type'].value && fields[2] === 1 && fields[1] >= min) {
        const text = vm.javascript.text(object);
        for (const marker of markers) if (text.includes(marker)) found.add(marker);
      }
      visit(fields, signature);
    }
  }
  return found;
}
