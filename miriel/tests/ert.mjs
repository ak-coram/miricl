// Named, unmodified tests from the pinned GNU Emacs checkout. Most source
// files also contain top-level editor setup that cannot run in miriel.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {readFile} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const path = file => fileURLToPath(new URL(file, import.meta.url));
const eieio = 'lisp/emacs-lisp/eieio-tests/eieio';
const fixtures = {
  'src/thread': ['(defvar threads-test-global ', '(defun threads-test-thread1 ',
    '(defvar threads-test-binding ', '(defun threads-test-thread2 '],
  'src/fns': ['(defun cyc1 ', '(defun cyc2 ', '(defun dot1 ', '(defun dot2 '],
  'lisp/emacs-lisp/seq': ['(defmacro with-test-sequences ', '(defun same-contents-p '],
  'lisp/emacs-lisp/map': ['(defmacro with-maps-do ', '(defmacro with-empty-maps-do '],
  'lisp/emacs-lisp/pcase': ['(pcase-defmacro pcase-tests-plus ', '(defun pcase-tests-grep '],
  'lisp/emacs-lisp/cl-macs': ['(cl-defstruct (mystruct\n'],
  'lisp/emacs-lisp/cl-generic': ['(cl-defgeneric (setf cl--generic-1) ',
    '(cl-defstruct cl-generic-struct-parent ', '(cl-defstruct (cl-generic-struct-child1 ',
    '(cl-defstruct (cl-generic-struct-child11 ', '(cl-defstruct (cl-generic-struct-child2 '],
  [eieio]: ['(defclass class-a ', '(defclass class-b ', '(defclass class-ab ',
    '(defclass abstract-class ', '(defvar eitest-ab ', '(defvar eitest-a ', '(defvar eitest-b ',
    '(defvar eieio-test-permuting-value ', '(defvar eitest-pvinit ', '(eval-and-compile\n',
    '(defclass inittest '],
};
const suites = {
  'src/thread': ['threads-is-one', 'threads-threadp', 'threads-type', 'threads-all-threads',
    'threads-main-thread', 'threads-name', 'threads-basic', 'threads-join', 'threads-join-self',
    'threads-let-binding', 'threads-mutexp', 'threads-mutexp-2', 'threads-mutex-type',
    'threads-mutex-lock-unlock', 'threads-mutex-recursive', 'threads-condvarp',
    'threads-condvarp-2', 'threads-condvar-type', 'threads-condvar-mutex',
    'threads-condvar-name', 'threads-condvar-name-2', 'thread-set-buffer-disposition'],
  'src/floatfns': [...['cos', 'sin', 'tan', 'isnan', 'exp', 'expt', 'log', 'sqrt',
    'abs', 'logb', 'ceiling', 'floor', 'round', 'truncate', 'fceiling', 'ffloor',
    'fround', 'ftruncate'].map(name => 'floatfns-tests-' + name),
    'divide-extreme-sign', 'logb-extreme-fixnum', 'fround-fixnum', 'bignum-to-float',
    'bignum-abs', 'bignum-expt', 'bignum-logb', 'bignum-mod', 'bignum-round',
    'special-round', 'big-round'],
  'src/lread': ['lread-empty-int-literal', 'lread-long-hex-integer', 'lread-escaped-lf', 'lread-misc'],
  'src/editfns': ['format-with-field'],
  'src/timefns': ['time-equal-p-nil-nil', 'time-rounding-tests', 'time-convert-forms',
    'encode-time-dst-numeric-zone', 'encode-time-alternate-apis', 'current-time-zone', 'decode-then-encode-time'],
  'src/eval': ['eval-tests--bug24673', 'eval-tests--let-with-circular-defs', 'defvar/bug31072',
    'eval-tests-19790-backquote-comma-dot-substitution', 'eval-bad-specbind',
    'eval-tests--handler-bind', 'eval-tests--error-id'],
  'src/data': ['data-tests-+', 'data-tests-/', 'data-tests-number-predicates', 'data-tests-number-to-string',
    'data-tests-1+', 'data-tests-1-', 'data-tests-logand', 'data-tests-logcount-2', 'data-tests-logior',
    'data-tests-logxor', 'data-tests-minmax', 'data-tests-fset', 'data-tests-defalias',
    'binding-test-set-constant-t', 'binding-test-set-constant-nil', 'binding-test-set-constant-keyword',
    'binding-test-set-constant-itself', 'data-tests-make_symbol_constant'],
  'src/fns': ['fns-tests-identity', 'fns-tests-safe-length', 'fns-tests-mapconcat',
    'test-bignum-hash', 'test-hash-table', 'test-hash-table-wrong-keywords', 'test-remhash',
    'test-clrhash', 'test-hash-table-p', 'test-hash-table-count', 'test-maphash',
    'test-copy-hash-table', 'fns--define-hash-table-test',
    'test-cycle-length', 'test-cycle-safe-length', 'test-cycle-member', 'test-cycle-memq',
    'test-cycle-memql', 'test-cycle-assq', 'test-cycle-assoc', 'test-assoc-testfn',
    'test-cycle-rassq', 'test-cycle-rassoc', 'test-cycle-delq', 'test-cycle-delete',
    'test-cycle-reverse', 'test-cycle-nconc', 'test-cycle-plist-get', 'test-cycle-plist-member',
    'test-cycle-plist-put', 'plist-get/odd-number-of-elements', 'plist-put/odd-number-of-elements',
    'plist-member/improper-list', 'test-plist', 'test-bignum-eql'],
  'lisp/emacs-lisp/seq': ['test-setf-seq-elt', 'test-seq-drop', 'test-seq-take',
    'test-seq-drop-while', 'test-seq-take-while', 'test-seq-map-indexed', 'test-seq-do-indexed',
    'test-seq-filter', 'test-seq-remove', 'test-seq-remove-at-position', 'test-seq-count',
    'test-seq-reduce', 'test-seq-some', 'test-seq-find', 'test-seq-contains',
    'test-seq-contains-should-return-the-elt', 'test-seq-contains-p', 'test-seq-contains-p-with-nil',
    'test-seq-every-p', 'test-seq-set-equal-p', 'test-seq-empty-p', 'test-seq-sort', 'test-seq-uniq',
    'test-seq-concatenate', 'test-seq-mapcat', 'test-seq-partition', 'test-seq-group-by',
    'test-seq-reverse', 'test-seq-into', 'test-seq-union', 'test-seq-intersection',
    'test-seq-difference', 'test-seq-let', 'test-seq-setq', 'test-seq-min-max',
    'test-seq-into-sequence', 'test-seq-position', 'test-seq-positions', 'test-seq-sort-by',
    'test-seq-random-elt-signal-on-empty', 'test-seq-into-and-identity', 'test-seq-first',
    'test-seq-rest', 'test-seq-split', 'test-seq-uniq-list', 'test-seq-keep'],
  'lisp/emacs-lisp/map': ['test-map-plist-p', 'test-map-elt', 'test-map-elt-default',
    'test-map-elt-testfn-alist', 'test-map-elt-testfn-plist', 'test-map-elt-gv',
    'test-map-elt-with-nil-value', 'test-map-put!-new-keys', 'test-map-put!-alist',
    'test-map-put!-plist', 'test-map-put-alist-new-key', 'test-map-put-testfn-alist',
    'test-map-put-return-value', 'test-map-insert-empty', 'test-map-insert', 'test-map-delete',
    'test-map-delete-empty', 'test-map-delete-alist', 'test-map-nested-elt',
    'test-map-nested-elt-default', 'test-mapp', 'test-map-keys', 'test-map-values', 'test-map-pairs',
    'test-map-apply', 'test-map-do', 'test-map-keys-apply', 'test-map-values-apply',
    'test-map-filter', 'test-map-remove', 'test-map-empty-p', 'test-map-contains-key',
    'test-map-contains-key-testfn', 'test-map-some', 'test-map-every-p', 'test-map-into-hash-test',
    'test-map-into-empty', 'test-map-let', 'test-map-let-default', 'test-map-merge-with',
    'test-map-merge-empty', 'test-map-plist-pcase', 'test-map-plist-pcase-default',
    'test-map-pcase-matches', 'test-map-setf-alist-insert-key', 'test-map-setf-alist-overwrite-key',
    'test-map-setf-plist-insert-key', 'test-map-setf-plist-overwrite-key',
    'test-hash-table-setf-insert-key', 'test-hash-table-setf-overwrite-key',
    'test-setf-map-with-function', 'test-map-length', 'test-map-copy', 'test-map-copy-alist',
    'test-map-plist-member', 'test-map-plist-put'],
  'lisp/emacs-lisp/pcase': ['pcase-tests-base', 'pcase-tests-bugs', 'pcase-tests-macro',
    'pcase-tests-tests', 'pcase-tests-vectors', 'pcase-tests-bug14773', 'pcase-tests-or-vars'],
  'lisp/emacs-lisp/cl-lib': ['cl-lib-test-values-list', 'cl-lib-multiple-value-list',
    'cl-lib-test-first', 'cl-lib-test-second', 'cl-lib-test-third', 'cl-lib-test-fourth',
    'cl-lib-test-fifth', 'cl-lib-test-sixth', 'cl-lib-test-seventh', 'cl-lib-test-eighth',
    'cl-lib-test-ninth', 'cl-lib-test-tenth', 'cl-lib-test-mapcar', 'cl-lib-test-list*'],
  'lisp/emacs-lisp/cl-seq': ['cl-seq-endp-test', 'cl-seq-reduce-test', 'cl-find-if-test',
    'cl-find-if-not-test', 'cl-seq-position-test', 'cl-position-if-test', 'cl-seq-count-test',
    'cl-count-if-test'],
  'lisp/emacs-lisp/cl-macs': ['cl-lib-struct-accessors', 'cl-lib-defstruct-record',
    'cl-defstruct/builtin-type', 'cl-lib-test-typep'],
  'lisp/emacs-lisp/cl-generic': ['cl-generic-test-00', 'cl-generic-test-01-eql',
    'cl-generic-test-02-struct', 'cl-generic-test-03-setf',
    'cl-generic-test-04-overlapping-tagcodes', 'cl-generic-test-05-alias',
    'cl-generic-test-06-multiple-dispatch', 'cl-generic-test-07-apo',
    'cl-generic-test-08-after/before', 'cl-generic-test-11-next-method-p'],
  [eieio]: ['eieio-test-02-abstract-class', 'eieio-test-06-allocate-objects',
    'eieio-test-07-make-instance', 'eieio-test-14-slots', 'eieio-test-16-slot-makeunbound',
    'eieio-test-19-slot-type-checking', 'eieio-test-20-class-allocated-slots',
    'eieio-test-21-eval-at-construction-time', 'eieio-test-23-inheritance-check',
    'eieio-test-24-object-predicates'],
};

export async function selectedTests(selection = suites, helpers = fixtures) {
  const cases = [], setup = [], files = [], seen = new Set();
  for (const [suite, names] of Object.entries(selection)) {
    const file = 'miriel/upstream/test/' + suite + '-tests.el';
    const local = path('../../' + file);
    files.push(local);
    const text = await readFile(local, 'utf8');
    assert.match(text.split('\n')[0], /lexical-binding:\s*t\b/u, file);
    // The selected declarations start at column zero. Only find their
    // boundaries here. The guest reader handles strings, escapes and data.
    const starts = [...text.matchAll(/^\(/gmu)];
    function declaration(form) {
      const matches = starts.filter(({index}) => text.startsWith(form, index));
      assert.equal(matches.length, 1, 'Expected one ' + form + ' in ' + file);
      const start = matches[0].index;
      const end = starts[starts.indexOf(matches[0]) + 1]?.index ?? text.length;
      const prefix = text.slice(0, start);
      return {source: text.slice(start, end), file, line: prefix.split('\n').length,
        start: [...prefix].length};
    }
    for (const form of helpers[suite] ?? []) setup.push(declaration(form));
    for (const name of names) {
      assert(!seen.has(name), 'Duplicate ERT selection ' + name);
      seen.add(name);
      cases.push({name, ...declaration('(ert-deftest ' + name + ' ')});
    }
  }
  return {cases, setup, files};
}

function reference({files, cases}) {
  execFileSync('emacs', ['-Q', '--batch', ...files.flatMap(file => ['-l', file]),
    '-l', path('ert-reference.el'), ...cases.map(test => test.name)], {stdio: 'inherit'});
}

async function run(image, {cases, setup}, mode, app, preload, imports) {
  const vm = await loadMiricl(image, {imports});
  try {
    for (const file of [...preload, 'ert.el'])
      await vm.evaluateElisp(await readFile(path(file), 'utf8'), {file, mode});
    for (const {name, source, file, line, start} of [...setup, ...cases]) {
      try {
        const {value} = await vm.evaluateElisp(source, {mode, file, line, start, lexical: true});
        if (name) assert.equal(value, name);
      } catch (error) {
        throw new Error(mode + ' failed ' + (name ?? 'fixture') + ' at ' + file + ':' + line + '\n' +
          (error.diagnostic?.text ?? error.message));
      }
    }
    console.log(app + ' ' + mode + ' passed ' + cases.length + ' selected upstream ERT tests');
  } finally {vm.close();}
}

export async function runSelectedTests(image, tests, {app, emacs, preload = [], imports}) {
  if (emacs) reference(tests);
  for (const mode of ['hir', 'native']) await run(image, tests, mode, app, preload, imports);
}

if (import.meta.main) {
  const args = process.argv.slice(2);
  const image = args.find(arg => !arg.startsWith('-')) ?? path('../../build/miriel/site/miriel.wasm');
  await runSelectedTests(image, await selectedTests(), {
    app: 'miriel', emacs: args.includes('--emacs'), preload: ['ert-libraries.el'],
  });
}
