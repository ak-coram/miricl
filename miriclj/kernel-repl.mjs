// The packaged image carries its own matching Clojure adapter.
function connect(vm, kind) {
  if (typeof vm.evaluateClojure !== 'function') throw Error('Expected a packaged miriclj image.');
  const mode = kind === 'miriclj-hir' ? 'hir' : 'native';
  return {
    info: {mode, clojureVersion: vm.clojureFunction('clojure.core/clojure-version')()},
    evaluate: (source, file, requestId) => vm.evaluateClojure(source, {mode, file: file ?? 'repl.clj', requestId}),
  };
}

const image = 'build/miriclj/site/miriclj-image.wasm.gz';
export const miricljKinds = {
  miriclj: {image, connect, sources: 'miriclj', language: 'clojure'},
  'miriclj-hir': {image, connect, sources: 'miriclj', language: 'clojure'},
};
