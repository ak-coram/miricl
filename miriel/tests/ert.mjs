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
  'src/eval': ["(dolist (form '(let let*))"],
  'src/lread': ['(defun lread-test-read-and-print ', '(defconst lread-test-circle-cases\n'],
  'src/timefns': ['(defun timefns-tests--decode-time ', '(defun timefns-tests--have-leap-seconds '],
  'src/thread': ['(defvar threads-test-global ', '(defun threads-test-thread1 ',
    '(defvar threads-test-binding ', '(defun threads-test-thread2 '],
  'src/data': ['(defun mock-bool-vector-count-consecutive ', '(defun test-bool-vector-bv-from-hex-string ',
    '(defun test-bool-vector-count-consecutive-tc ', '(defconst bool-vector-test-vectors\n',
    '(defun test-bool-vector-apply-mock-op ', '(defun test-bool-vector-binop ',
    '(defconst data-tests--float-greater-than-fixnums ', '(defun data-tests-popcnt ',
    '(defun data-tests-check-sign '],
  'src/fns': ['(defun cyc1 ', '(defun cyc2 ', '(defun dot1 ', '(defun dot2 ',
    '(defconst fns-tests--string-lessp-cases\n', '(defun fns-tests--collate-enabled-p ',
    '(defun fns-tests-concat ', '(defun fns-tests--string-repeat '],
  'lisp/subr': ['(defun subr-tests--butlast-ref '],
  'lisp/emacs-lisp/seq': ['(defmacro with-test-sequences ', '(defun same-contents-p ',
    '(defun seq-tests--list-subseq-ref '],
  'lisp/emacs-lisp/map': ['(defmacro with-maps-do ', '(defmacro with-empty-maps-do '],
  'lisp/emacs-lisp/pcase': ['(pcase-defmacro pcase-tests-plus ', '(defun pcase-tests-grep '],
  'lisp/emacs-lisp/cl-seq': ['(defmacro cl-seq-tests--relet* ', '(defun cl--oddp-safe '],
  'lisp/emacs-lisp/cl-macs': ['(cl-defstruct (mystruct\n'],
  'lisp/emacs-lisp/cl-generic': ['(cl-defgeneric (setf cl--generic-1) ',
    '(cl-defstruct cl-generic-struct-parent ', '(cl-defstruct (cl-generic-struct-child1 ',
    '(cl-defstruct (cl-generic-struct-child11 ', '(cl-defstruct (cl-generic-struct-child2 '],
  [eieio]: ['(defclass class-a ', '(defclass class-b ', '(defclass class-ab ',
    '(defclass abstract-class ', '(defvar eitest-ab ', '(defvar eitest-a ', '(defvar eitest-b ',
    '(defvar eieio-test-permuting-value ', '(defvar eitest-pvinit ', '(eval-and-compile\n',
    '(defclass inittest ', '(defclass slotattr-base ', '(defclass slotattr-ok ',
    '(with-no-warnings ; FIXME: Make more specific.\n  (defclass slotattr-class-base ',
    '(defclass slotattr-class-ok ', '(defvar eitest-CLONETEST1 ', '(defvar eitest-CLONETEST2 ',
    '(cl-defstruct eieio-test--struct '],
};
const suites = {
  'src/process': ['process-num-processors'],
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
  'src/print': ['test-dots', 'test-prin1-to-string-overrides', 'print-unibyte-symbols'],
  'src/lread': ['lread-empty-int-literal', 'lread-long-hex-integer', 'lread-escaped-lf', 'lread-misc',
    'lread-circle', 'lread-record-1', 'lread-function-source', 'lread-lread--substitute-object-in-subtree',
    'lread-char-modifiers', 'lread-char-escape-eof', 'lread-char-surrogate-1',
    'lread-char-surrogate-2', 'lread-char-surrogate-3', 'lread-char-surrogate-4',
    'lread-many-modifiers', 'lread-string-to-number-trailing-dot', 'lread-float'],
  'src/editfns': ['format-with-field', 'format-properties', 'propertize/error-even-number-of-args',
    'format-c-float', 'format-binary-zero', 'format-binary-floats', 'format-binary-nonzero-integers',
    'format-sharp-0-x', 'format-%d-large-float', 'format-%x-large-float', 'read-large-integer',
    'format-%o-negative-float', 'format-%d-float', 'format-bignum'],
  'src/textprop': ['textprop-tests-format'],
  'src/timefns': ['time-equal-p-nil-nil', 'time-rounding-tests', 'time-convert-forms',
    'format-time-string-with-zone', 'format-time-string-with-outlandish-zone',
    'format-time-string-with-bignum-on-32-bit', 'format-time-string-padding-minimal-deletes-unneeded-zeros',
    'format-time-string-padding-minimal-retains-needed-zeros', 'format-time-string-padding-spaces',
    'format-time-string-padding-zeros-adds-on-insignificant-side',
    'encode-time-dst-numeric-zone', 'encode-time-alternate-apis', 'current-time-zone', 'decode-then-encode-time'],
  'src/eval': ['eval-tests--bug24673', 'eval-tests--let-with-circular-defs', 'defvar/bug31072',
    'eval-tests-19790-backquote-comma-dot-substitution', 'eval-bad-specbind',
    'eval-tests-defvaralias', 'eval-tests--internal-delete-indirect-variable',
    'eval-tests--handler-bind', 'eval-tests--error-id'],
  'src/data': ['data-tests-+', 'data-tests-/', 'data-tests-number-predicates', 'data-tests-number-to-string',
    'data-tests-1+', 'data-tests-1-', 'data-tests-logand', 'data-tests-logcount-2', 'data-tests-logior',
    'data-tests-logxor', 'data-tests-minmax', 'data-tests-fset', 'data-tests-defalias',
    'data-tests-bare-symbol',
    'binding-test-set-constant-t', 'binding-test-set-constant-nil', 'binding-test-set-constant-keyword',
    'binding-test-set-constant-itself', 'data-tests-make_symbol_constant',
    'bool-vector-count-population-all-0-nil', 'bool-vector-count-population-all-1-t',
    'bool-vector-count-population-1-nil', 'bool-vector-count-population-1-t',
    'bool-vector-count-consecutive', 'bool-vector-intersection-op', 'bool-vector-union-op',
    'bool-vector-xor-op', 'bool-vector-set-difference-op', 'bool-vector-change-detection', 'bool-vector-not',
    'data-tests-=', 'data-tests-<', 'data-tests->', 'data-tests-<=', 'data-tests->=',
    'data-tests-logcount', 'data-tests-bignum', 'data-tests-%-mod', 'data-tests-mod-0'],
  'src/fns': ['fns-tests-identity', 'fns-tests-length', 'fns-tests-safe-length', 'fns-tests-string-bytes',
    'fns-tests-reverse', 'fns-tests-nreverse',
    'fns-tests-equal-symbols-with-position', 'fns-value<-symbol-with-pos',
    'fns-tests-reverse-bool-vector', 'fns-tests-nreverse-bool-vector',
    'fns-tests-mapconcat', 'fns-tests-mapcan', 'test-nthcdr-simple', 'test-nthcdr-circular',
    'test-proper-list-p', 'test-vector-delete', 'length-equals-tests', 'fns-vconcat', 'fns-append',
    'fns--copy-alist', 'fns-tests-string-lessp', 'test-string-distance',
    'fns-tests-string-version-lessp', 'fns-tests-collate-strings', 'fns-tests-collate-sort',
    'test-bignum-hash', 'test-hash-table', 'test-hash-table-wrong-keywords', 'test-remhash',
    'test-clrhash', 'test-hash-table-p', 'test-hash-table-count', 'test-maphash',
    'test-copy-hash-table', 'fns--define-hash-table-test', 'test-hash-function-that-mutates-hash-table',
    'test-cycle-length', 'test-cycle-safe-length', 'test-cycle-member', 'test-cycle-memq',
    'test-cycle-memql', 'test-cycle-assq', 'test-cycle-assoc', 'test-assoc-testfn',
    'test-cycle-rassq', 'test-cycle-rassoc', 'test-cycle-delq', 'test-cycle-delete',
    'fns-tests-equal-including-properties', 'fns-tests-equal-including-properties/string-prop-vals',
    'string-search', 'fns--string-to-unibyte-multibyte', 'fns-concat',
    'fns-value<-type-mismatch', 'fns-value<-circle',
    'fns-value<-bool-vector', 'fns-tests-base64-encode-string', 'fns-test-base64url-encode-string',
    'fns-tests-base64-decode-string',
    'test-cycle-reverse', 'test-cycle-nconc', 'test-cycle-plist-get', 'test-cycle-plist-member',
    'test-cycle-plist-put', 'plist-get/odd-number-of-elements', 'plist-put/odd-number-of-elements',
    'plist-member/improper-list', 'test-plist', 'test-bignum-eql',
    'fns-tests-equality-nan', 'fns-tests-random'],
  'lisp/subr': ['subr-test-apply-partially', 'subr-test-zerop', 'subr-test-plusp', 'subr-test-minusp',
    'subr-test-oddp', 'subr-test-evenp', 'subr-test-caaar', 'subr-test-caadr',
    'number-sequence-test', 'subr-test-xor',
    'subr-tests--dolist--wrong-number-of-args', 'subr-tests--dolist--every-element-is-handled',
    'subr-tests--dolist--returns-spec-result', 'subr-tests--dolist--does-not-shadow-tail-binding',
    'subr-tests--gensym', 'ignore-error-tests', 'string-replace', 'test-ensure-list',
    'test-string-lines', 'test-plistp', 'subr-butlast', 'subr--delete-dups',
    'hash-table-contains-p', 'subr-test-split-string', 'subr-string-trim-left',
    'subr-string-trim-right', 'subr-string-trim'],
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
    'test-seq-subseq', 'test-seq-mapn-circular-lists', 'test-seq-random-elt-take-all',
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
    'cl-lib-test-ninth', 'cl-lib-test-tenth', 'cl-lib-test-mapcar', 'cl-lib-test-list*',
    'cl-lib-test-pushnew', 'cl-digit-char-p', 'cl-lib-test-copy-list', 'cl-lib-test-subst',
    'cl-lib-test-acons', 'cl-lib-test-pairlis', 'cl-lib-test-nth-value', 'cl-test-ldiff',
    'cl-lib-adjoin-test', 'cl-constantly'],
  'lisp/emacs-lisp/cl-seq': ['cl-seq-endp-test', 'cl-seq-reduce-test', 'cl-find-if-test',
    'cl-find-if-not-test', 'cl-seq-position-test', 'cl-position-if-test', 'cl-seq-count-test',
    'cl-count-if-test',
    'cl-union-test-00', 'cl-seq-fill-test', 'cl-seq-replace-test', 'cl-lib-test-remove',
    'cl-seq-remove-test', 'cl-remove-if-test', 'cl-lib-test-remove-if-not', 'cl-remove-if-not-test',
    'cl-seq-delete-test', 'cl-delete-if-test', 'cl-delete-if-not-test', 'cl-delete-duplicates-test',
    'cl-seq-remove-duplicates-test', 'cl-seq-substitute-test', 'cl-seq-substitute-if-test',
    'cl-seq-substitute-if-not-test', 'cl-seq-nsubstitute-test', 'cl-lib-test-string-position',
    'cl-count-if-not-test', 'cl-lib-test-mismatch', 'cl-seq-mismatch-test', 'cl-seq-search-test',
    'cl-seq-bignum-eql', 'cl-sort-test', 'cl-stable-sort-test', 'cl-merge-test', 'cl-member-test',
    'cl-member-if-test', 'cl-member-if-not-test', 'cl-assoc-test', 'cl-assoc-if-test',
    'cl-assoc-if-not-test', 'cl-rassoc-test', 'cl-rassoc-if-test', 'cl-rassoc-if-not-test',
    'cl-lib-test-set-functions', 'cl-intersection-test', 'cl-nintersection-test',
    'cl-set-difference-test', 'cl-nset-difference', 'cl-nset-difference-test',
    'cl-set-exclusive-or-test', 'cl-nset-exclusive-or-test', 'cl-subsetp-test', 'cl-subst-if-test',
    'cl-subst-if-not-test', 'cl-nsubst-test', 'cl-nsubst-if-test', 'cl-nsubst-if-not-test',
    'cl-sublis-test', 'cl-nsublis-test', 'cl-tree-equal-test'],
  'lisp/emacs-lisp/cl-extra': ['cl-lib-test-remprop', 'cl-get', 'cl-lib-test-coerce-to-vector',
    'cl-extra-test-coerce', 'cl-extra-test-equalp', 'cl-getf', 'cl-extra-test-mapc',
    'cl-extra-test-mapl', 'cl-extra-test-mapcar', 'cl-extra-test-map', 'cl-extra-test-maplist',
    'cl-concatenate', 'cl-extra-test-mapcan', 'cl-extra-test-mapcon', 'cl-extra-test-some',
    'cl-extra-test-every', 'cl-extra-test-notany', 'cl-extra-test-notevery', 'cl-extra-test-gcd',
    'cl-extra-test-lcm', 'cl-extra-test-isqrt', 'cl-extra-test-floor', 'cl-extra-test-ceiling',
    'cl-extra-test-truncate', 'cl-extra-test-round', 'cl-extra-test-mod', 'cl-extra-test-rem',
    'cl-extra-test-signum', 'cl-extra-test-subseq', 'cl-extra-test-revappend', 'cl-extra-test-nreconc',
    'cl-extra-test-list-length', 'cl-extra-test-tailp'],
  'lisp/emacs-lisp/cl-macs': ['cl-lib-struct-accessors', 'cl-lib-defstruct-record',
    'cl-defstruct/builtin-type', 'cl-lib-test-typep',
    'cl-macs-loop-and-arrays', 'cl-macs-loop-destructure', 'cl-macs-loop-destructure-nil',
    'cl-macs-loop-destructure-cons', 'cl-loop-destructuring-with', 'cl-macs-loop-for-as-arith',
    'cl-macs-loop-for-as-in-list', 'cl-macs-loop-for-as-on-list',
    'cl-macs-loop-for-as-equals-then', 'cl-macs-loop-for-as-across', 'cl-macs-loop-for-as-hash',
    'cl-macs-loop-with', 'cl-macs-loop-accum', 'cl-macs-loop-collect', 'cl-macs-loop-append/nconc',
    'cl-macs-loop-count', 'cl-macs-loop-max/min', 'cl-macs-loop-sum', 'cl-macs-loop-repeat',
    'cl-macs-loop-always', 'cl-macs-loop-never', 'cl-macs-loop-thereis', 'cl-macs-loop-while',
    'cl-macs-loop-until', 'cl-macs-loop-do', 'cl-macs-loop-when', 'cl-macs-loop-if',
    'cl-macs-loop-unless', 'cl-macs-loop-named', 'cl-macs-loop-initially', 'cl-macs-loop-finally',
    'cl-macs-loop-being-elements', 'cl-macs-loop-being-symbols', 'cl-macs-loop-vconcat',
    'cl-macs-loop-for-as-equals-and', 'cl-macs-loop-conditional-step-clauses', 'cl-macs--progv',
    'cl-macs--test-cl-block-lexbind-bug-75498', 'cl-lib-test-gensym', 'cl-the'],
  'lisp/emacs-lisp/cl-generic': ['cl-generic-test-00', 'cl-generic-test-01-eql',
    'cl-generic-test-02-struct', 'cl-generic-test-03-setf',
    'cl-generic-test-04-overlapping-tagcodes', 'cl-generic-test-05-alias',
    'cl-generic-test-06-multiple-dispatch', 'cl-generic-test-07-apo',
    'cl-generic-test-08-after/before', 'cl-generic-test-10-weird',
    'cl-generic-test-11-next-method-p', 'cl-generic-test-12-context', 'cl-generic-test-13-head'],
  [eieio]: ['eieio-test-02-abstract-class', 'eieio-test-06-allocate-objects',
    'eieio-test-07-make-instance', 'eieio-test-14-slots', 'eieio-test-16-slot-makeunbound',
    'eieio-test-19-slot-type-checking', 'eieio-test-20-class-allocated-slots',
    'eieio-test-21-eval-at-construction-time', 'eieio-test-22-init-forms-dont-match-runnable',
    'eieio-test-23-inheritance-check', 'eieio-test-24-object-predicates',
    'eieio-test-30-slot-attribute-override', 'eieio-test-31-slot-attribute-override-class-allocation',
    'eieio-test-32-slot-attribute-override-2',
    'eieio-test-32-test-clone-boring-objects', 'eieio-test-defstruct-slot-value'],
};

// A column-zero opening parenthesis can also occur in a multiline
// string or a nested form. Stop at this declaration's matching close.
// The guest reader still interprets the original source and escapes.
function declarationEnd(text, start, file) {
  let depth = 0, quoted = false;
  for (let i = start; i < text.length; i++) {
    const c = text[i];
    if (c === '\\') i++;
    else if (c === '"') quoted = !quoted;
    else if (quoted) continue;
    else if (c === ';') {
      i = text.indexOf('\n', i);
      if (i < 0) break;
    } else if (c === '?' && /[\s('\[,`]/u.test(text[i - 1]) && /[();"]/u.test(text[i + 1])) {
      i++; // Literal punctuation such as ?( in older tests.
    } else if (c === '(') depth++;
    else if (c === ')' && --depth === 0) return i + 1;
  }
  throw Error('Unclosed test declaration in ' + file + ' at offset ' + start);
}

export async function selectedTests(selection = suites, helpers = fixtures, declarations = {}) {
  const cases = [], setup = [], seen = new Set();
  for (const [suite, names] of Object.entries(selection)) {
    const file = 'miriel/upstream/test/' + suite + '-tests.el';
    const text = await readFile(path('../../' + file), 'utf8');
    assert.match(text.split('\n')[0], /lexical-binding:\s*t\b/u, file);
    const starts = [...text.matchAll(/^\(/gmu)];
    function declaration(form, name) {
      // Some test macros put the name on the following line.
      const matches = starts.filter(({index}) => {
        if (!text.startsWith(form, index)) return false;
        if (!name) return true;
        const tail = text.slice(index + form.length);
        return /^\s/u.test(tail) && tail.trimStart().startsWith(name + ' ');
      });
      assert.equal(matches.length, 1, 'Expected one ' + form + ' in ' + file);
      const start = matches[0].index;
      const end = declarationEnd(text, start, file);
      const prefix = text.slice(0, start);
      return {source: text.slice(start, end), file, line: prefix.split('\n').length,
        start: [...prefix].length};
    }
    for (const form of helpers[suite] ?? []) setup.push(declaration(form));
    for (const name of names) {
      assert(!seen.has(name), 'Duplicate ERT selection ' + name);
      seen.add(name);
      cases.push({name, ...declaration('(' + (declarations[suite] ?? 'ert-deftest'), name)});
    }
  }
  return {cases, setup};
}

function reference({cases}) {
  // GNU suites can declare unrelated tests with identical names, e.g.
  // test-indentation in both elisp-mode-tests.el and sh-script-tests.el.
  const suites = new Map();
  for (const {file, name} of cases) {
    if (!suites.has(file)) suites.set(file, []);
    suites.get(file).push(name);
  }
  for (const [file, names] of suites) {
    execFileSync('emacs', ['-Q', '--batch', '-l', path('../../' + file),
      '-l', path('ert-reference.el'), ...names], {stdio: 'inherit'});
  }
}

async function run(image, {cases, setup}, mode, app, preload, imports, runner) {
  const vm = await loadMiricl(image, {imports});
  try {
    // The full editor runs GNU ERT. Portable suites use the assertion
    // macros in ert.el when the editor dependencies are unavailable.
    for (const file of preload)
      await vm.evaluateElisp(await readFile(path(file), 'utf8'), {file, mode});
    const execute = runner && vm.elispFunction(runner)();
    for (const {name, source, file, line, start} of [...setup, ...cases]) {
      try {
        const {value} = await vm.evaluateElisp(source, {mode, file, line, start, lexical: true});
        if (name) {
          assert.equal(value, name);
          if (runner) assert.equal(await execute(name), name);
        }
      } catch (error) {
        throw new Error(mode + ' failed ' + (name ?? 'fixture') + ' at ' + file + ':' + line + '\n' +
          (error.diagnostic?.text ?? error.message));
      }
    }
    console.log(app + ' ' + mode + ' passed ' + cases.length + ' selected upstream ERT tests');
  } finally {vm.close();}
}

export async function runSelectedTests(image, tests, {app, emacs, preload = [], imports, runner}) {
  if (emacs) reference(tests);
  for (const mode of ['native', 'hir']) await run(image, tests, mode, app, preload, imports, runner);
}

if (import.meta.main) {
  const args = process.argv.slice(2);
  const image = args.find(arg => !arg.startsWith('-')) ?? path('../../build/miriel/site/miriel.wasm');
  await runSelectedTests(image, await selectedTests(), {
    app: 'miriel', emacs: args.includes('--emacs'), preload: ['ert-libraries.el', 'ert.el'],
  });
}
