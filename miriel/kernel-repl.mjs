function connect(vm, kind) {
  if (typeof vm.evaluateElisp !== 'function') throw Error('Expected a miriel image.');
  const mode = kind === 'miriel-hir' ? 'hir' : 'native';
  return {
    info: {mode},
    evaluate: (source, file, requestId) => vm.evaluateElisp(source, {mode, file, requestId}),
  };
}

const guest = {image: 'build/miriel/site/miriel.wasm', connect, sources: 'miriel', language: 'elisp'};
export const mirielKinds = {miriel: guest, 'miriel-hir': guest};
