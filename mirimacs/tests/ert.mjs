// node mirimacs/tests/ert.mjs [image.wasm] [--emacs]
// Use the original test declarations, setup forms and source locations.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {runSelectedTests, selectedTests} from '../../miriel/tests/ert.mjs';

const tests = await selectedTests({
  'src/lread': ['lread-unintern'],
  'lisp/emacs-lisp/rx': ['rx-pcase'],
  'src/timefns': ['current-time-zone', 'decode-then-encode-time', 'format-time-string-with-zone'],
  'src/fns': ['fns-tests-compare-strings'],
  'src/data': ['binding-test-manual', 'binding-test-setq-default'],
  'src/buffer': ['test-buffer-base-buffer-indirect', 'test-buffer-base-buffer-non-indirect'],
  'src/keymap': ['keymap-make-keymap', 'keymap-define-key/keymap', 'keymap-lookup-key/too-long',
    'keymap-lookup-key/list-of-keymaps', 'keymap-define-key/menu-item',
    'keymap---get-keyelt/runs-menu-item-filter', 'keymap-where-is-internal',
    'keymap-where-is-internal/remap', 'keymap-where-is-internal/menu-item',
    'keymap-where-is-internal/firstonly-t'],
  'lisp/subr': ['subr-tests-add-hook-depth', 'subr-test-define-prefix-command', 'subr-replace-regexp-in-string'],
  'src/search': ['search-test--replace-match-update-data'],
  'src/regex-emacs': ['regex-word-cc-fallback-test', 'regex-repeat-limit',
    'regexp-unibyte-unibyte', 'regexp-multibyte-multibyte', 'regexp-unibyte-multibyte',
    'regexp-multibyte-unibyte', 'regexp-case-fold', 'regexp-atomic-failure',
    'regexp-tests-zero-width-assertion-repetition', 'regex-emacs-syntax-properties',
    'regex-tests-mutual-exclusive-inf-rec'],
  'src/cmds': ['self-insert-command-with-negative-argument', 'forward-line-with-bignum'],
  'src/chartab': ['chartab-test-range-setting'],
  'src/charset': ['charset-decode-char', 'charset-tests-define-charset'],
  'src/undo': ['undo-test-buffer-modified'],
}, {
  'src/timefns': ['(defun timefns-tests--decode-time '],
  'src/data': ['(defvar binding-test-buffer-A ', '(defvar binding-test-buffer-B ',
    '(defvar binding-test-some-local ', '(with-current-buffer binding-test-buffer-A\n'],
  'src/keymap': ['(defun keymap-tests--make-keymap-test '],
  'lisp/subr': ['(defvar subr-tests--hook '],
  'src/chartab': ['(defun chartab-set-and-test '],
});

const args = process.argv.slice(2);
const image = args.find(arg => !arg.startsWith('-')) ??
  fileURLToPath(new URL('../../build/mirimacs/mirimacs-node.wasm', import.meta.url));
const {editorImports} = await import(new URL('host.mjs', pathToFileURL(image)));
await runSelectedTests(image, tests, {app: 'mirimacs', emacs: args.includes('--emacs'),
  imports: editorImports()});
if (args.includes('--emacs')) {
  const file = fileURLToPath(new URL('regexp-corpus.el', import.meta.url));
  const source = execFileSync('emacs', ['-Q', '--batch', '-l', file], {encoding: 'utf8'});
  const vm = await loadMiricl(image, {imports: editorImports()});
  try {
    for (const mode of ['hir', 'native']) {
      const {value} = await vm.evaluateElisp(source, {mode, lexical: true, file: 'regexp-corpus-cases.el'});
      assert.match(value, /^\([1-9]\d* 0 nil\)$/u, mode + ' match results and register offsets');
      console.log(mode, value.slice(1, value.indexOf(' ')), 'exported GNU Emacs regexp cases matched.');
    }
  } finally {vm.close();}
}
