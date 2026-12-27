export function guestOptions(vm) {
  if (typeof vm.evaluateClojure !== 'function') return {};
  return {
    language: 'clojure', namespace: vm.clojureNamespace,
    clojureVersion: vm.clojureFunction('clojure.core/clojure-version')(),
    evaluate: (source, file, requestId) => vm.evaluateClojure(source, {file, requestId}),
  };
}
