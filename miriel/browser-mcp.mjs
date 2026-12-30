export function guestOptions(vm) {
  if (typeof vm.evaluateElisp !== 'function') return {};
  return {
    language: 'elisp',
    evaluate: (source, file, requestId) => vm.evaluateElisp(source, {file, requestId}),
  };
}
