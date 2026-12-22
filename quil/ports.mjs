// Apply only to the browser's copies. Check source anchors when updating the
// submodules so a changed upstream allocation path can't slip through.
export function portSource(path, text) {
  function anchor(token, count = 1) {
    const parts = text.split(token);
    if (parts.length !== count + 1)
      throw new Error('Review the Quil browser port for ' + path + ' at ' + token);
    return parts[0].length;
  }
  function replace(token, replacement, count) {
    anchor(token, count);
    text = text.replaceAll(token, () => replacement);
  }
  function omit(first, next) {
    const start = anchor(first), end = anchor(next);
    if (end <= start) throw new Error('Unexpected source order in ' + path);
    text = text.slice(0, start) + text.slice(end);
  }

  switch (path) {
    case 'quil/deps/magicl/src/high-level/allocation.lisp':
      // Use MAGICL's default Lisp allocator, without the static-vectors backend.
      omit('(declaim (ftype allocator c-allocator))', '(declaim (type allocator *default-allocator*))');
      break;
    case 'vendor/qvm/src/allocator.lisp':
      omit('(defmethod allocate-vector ((descr c-allocation))', '(defclass posix-shared-memory-allocation');
      break;
    case 'vendor/qvm/src/classical-memory.lisp':
      // A displaced array keeps its backing storage alive. Keep QVM's region
      // and access checks, dropping only foreign allocation and cleanup.
      replace("(cffi:foreign-alloc ':uint8 :initial-element 0 :count", '(quil.octets:allocate');
      omit('         ;; XXX DANGER WILL ROBINSON DANGER', '         (obj (%make-classical-memory size pointer))');
      replace('    (tg:finalize obj free-pointer)\n', '');
      replace('cffi:null-pointer', 'quil.octets:allocate');
      replace('cffi:inc-pointer', 'quil.octets:advance');
      replace('cffi:foreign-pointer', 'quil.octets:storage', 2);
      replace('cffi:mem-aref', 'quil.octets:ref', 12);
      if (text.includes('cffi:')) throw new Error('Unsupported foreign access in ' + path);
      break;
    case 'vendor/qvm/src/state-representation.lisp':
      replace('tg:finalize', 'quil.octets:register-finalizer', 2);
      break;
    case 'vendor/quilc/src/frontend-options.lisp':
      // The browser has a mounted data file but no host ASDF source registry.
      omit('(or (uiop:getenv "QUILC_STANDARD_GATES_FILE")', '(asdf:system-relative-pathname "cl-quil"');
      replace('(asdf:system-relative-pathname "cl-quil" "src/quil/stdgates.quil"))',
              '"/vendor/quilc/src/quil/stdgates.quil"');
      break;
    case 'vendor/quilc/src/parser.lisp':
      // Use the characters directly. Reader names vary by Lisp implementation.
      replace('#\\DAGGER', '#\\†');
      replace('#\\HELM_SYMBOL', '#\\⎈');
      replace('#\\OCR_FORK', '#\\⑂');
      break;
    case 'vendor/quilc/src/define-compiler.lisp':
      // miricl represents a backquote with a distinct reader operator.
      // Use cl-quil's own read-time test for that representation.
      replace('(or allegro sbcl ecl ccl clisp)', '(or allegro sbcl ecl ccl clisp miricl)', 2);
      break;
    case 'vendor/quilc/src/addresser/temporal-addresser.lisp':
      // The optional hardware cost bounds require decomposing random
      // unitary matrices with LAPACK. Without them the temporal addresser
      // uses the duration of the instructions on the selected device.
      replace("(warm-up-addresser-state instance #'fill-cost-bound)",
              "#-miricl (warm-up-addresser-state instance #'fill-cost-bound)");
      break;
    case 'vendor/quilc/src/pragmas.lisp':
      // Parse EXPECTED_REWIRING and CURRENT_REWIRING with cl-quil's own
      // rewiring reader from ast.lisp. Avoid sending editor input through
      // the full Lisp reader, even with reader evaluation disabled.
      replace('(make-rewiring-from-l2p (read-from-string rewiring-string))',
              '(make-rewiring-from-string rewiring-string)', 2);
      break;
  }
  return text;
}
