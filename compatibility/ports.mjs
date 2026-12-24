// Shared ASDF ports. Applications verify and mount their own pinned sources
// under /deps, then apply these edits to the guest copies only.
export const compatibilityFiles = [
  ['trivial-features/tf-miricl.lisp', '/deps/trivial-features/src/tf-miricl.lisp'],
  ['bordeaux-threads/apiv1.lisp', '/deps/bordeaux-threads/apiv1/impl-miricl.lisp'],
  ['bordeaux-threads/apiv2.lisp', '/deps/bordeaux-threads/apiv2/impl-miricl.lisp'],
  ['bordeaux-threads/atomics.lisp', '/deps/bordeaux-threads/apiv2/atomics-miricl.lisp'],
  ['closer-mop/packages.lisp', '/deps/closer-mop/packages-miricl.lisp'],
  ['gray-streams/miricl-gray.asd', '/deps/miricl-gray/miricl-gray.asd'],
  ['gray-streams/miricl-gray.lisp', '/deps/miricl-gray/miricl-gray.lisp'],
  ['gray-streams/trivial-gray-streams.lisp', '/deps/trivial-gray-streams/miricl.lisp']
];

// The caller's patch function checks that each source and anchor exists once.
export function patchCompatibility(patch) {
  patch('/deps/trivial-features/trivial-features.asd', [
    ['#-(or sbcl clisp', '#-(or miricl sbcl clisp'],
    ['(:file "tf-mezzano" :if-feature :mezzano)',
     '(:file "tf-mezzano" :if-feature :mezzano)\n     (:file "tf-miricl" :if-feature :miricl)']
  ]);
  patch('/deps/bordeaux-threads/bordeaux-threads.asd', [
    ['        mezzano\n        mkcl', '        mezzano\n        miricl-threads\n        mkcl'],
    [':trivial-features :trivial-garbage', ':trivial-features #-miricl :trivial-garbage'],
    ['(:file "bordeaux-threads")\n                         (:file "impl-abcl"',
     '(:file "bordeaux-threads")\n                         (:file "impl-miricl" :if-feature :miricl-threads)\n                         (:file "impl-abcl"'],
    ['(:file "timeout-interrupt")',
     '(:file "timeout-interrupt")\n                         (:file "impl-miricl" :if-feature :miricl-threads)'],
    ['(:file "atomics" :if-feature (:not :abcl))',
     '(:file "atomics" :if-feature (:and (:not :abcl) (:not :miricl-threads)))\n                         (:file "atomics-miricl" :if-feature :miricl-threads)']
  ]);
  patch('/deps/bordeaux-threads/apiv1/bordeaux-threads.lisp', [
    ['#-(or ccl sbcl)', '#-(or ccl sbcl miricl)']
  ]);
  patch('/deps/bordeaux-threads/apiv2/api-threads.lisp', [
    ['(trivial-garbage:make-weak-hash-table #-(or genera amilisp) :weakness #-(or genera amilisp) :key)',
     '#+miricl (js:make-weak-hash-table :weakness :key)\n  #-miricl (trivial-garbage:make-weak-hash-table #-(or genera amilisp) :weakness #-(or genera amilisp) :key)']
  ]);
  patch('/deps/bordeaux-threads/apiv2/api-semaphores.lisp',
    ['(defstruct (%semaphore', '(deftype semaphore', '(defun %signal-semaphore', '(defun %wait-on-semaphore'].map(form => [
      `#-(or abcl allegro ccl ecl lispworks mezzano sbcl)\n${form}`,
      `#-(or abcl allegro ccl ecl lispworks mezzano sbcl miricl)\n${form}`
    ]));
  patch('/deps/trivial-gray-streams/package.lisp', [
    ['#+sbcl :sb-gray', '#+miricl :miricl-gray\n               #+sbcl :sb-gray'],
    ['#-(or sbcl allegro cmu clisp openmcl lispworks ecl clasp mkcl abcl mocl genera mezzano dotcl clamiga egcl miser) ...',
     '#-(or miricl sbcl allegro cmu clisp openmcl lispworks ecl clasp mkcl abcl mocl genera mezzano dotcl clamiga egcl miser) ...']
  ]);
  patch('/deps/trivial-gray-streams/trivial-gray-streams.asd', [
    [':serial t\n  :components ((:file "package") (:file "streams"))',
     ':depends-on ("miricl-gray")\n  :serial t\n  :components ((:file "package") (:file "streams") (:file "miricl" :if-feature :miricl))']
  ]);
  patch('/deps/closer-mop/closer-mop.asd', [
    ['((:file "closer-mop-packages")',
     '((:file "closer-mop-packages" :if-feature (:not :miricl))\n   (:file "packages-miricl" :if-feature :miricl)']
  ]);
  patch('/deps/closer-mop/closer-mop-shared.lisp', [
    ['#+(or clisp scl mezzano)\n(progn\n  (declaim (inline classp))',
     '#+(or clisp scl mezzano miricl)\n(progn\n  (declaim (inline classp))'],
    ['#+(or abcl allegro clisp clozure ecl clasp lispworks mcl mezzano sbcl)\n  initargs',
     '#+(or abcl allegro clisp clozure ecl clasp lispworks mcl mezzano sbcl miricl)\n  initargs']
  ]);
}
