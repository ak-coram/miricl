// node mirimacs/tests/run.mjs [build/mirimacs]
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm, stat} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {libraryJobs, mountLibraryCompilerSources} from '../../scripts/mirimacs-libraries.mjs';
import {testEieioAutoload} from '../../miriel/tests/eieio.mjs';
import {exercise} from './exercise.mjs';
import {reportHistory} from './history.mjs';

{
  // The root has many small files. Share it between runners but keep the
  // same ordered batches in each disposable compiler here and in CI.
  const peers = ['d', 'e', 'f'].map(dir => [dir + '/a.el', dir + '/b.el']);
  const expected = [['a.el', 'b.el', 'c.el'], ...peers, ['x.el', 'y.el', 'z.el']];
  const files = expected.flat().map((name, index) => ({name, index, size: name.includes('/') ? 2 : 1}));
  const batches = jobs => jobs.map(job => job.files).sort((a, b) => a[0].index - b[0].index);
  const local = batches(libraryJobs(files, 0, 1));
  const shards = Array.from({length: 4}, (_, i) => libraryJobs(files, i, 4));
  assert.deepEqual(batches(shards.flat()), local);
  assert.deepEqual(local.map(batch => batch.map(file => file.name)), expected);
  const root = shards.filter(shard => shard.some(job => !job.files[0].name.includes('/')));
  assert.ok(root.length > 1);
}

const read = name => readFile(new URL(name, import.meta.url), 'utf8');
const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-test-'));
try {
  const result = await exercise({base: pathToFileURL(site + path.sep), target: 'node', directory,
    editorSource: await read('editor.el'),
    expressions: await read('evaluate-expression.el'),
    nativeSource: await read('native-entry.lisp') + await read('native.lisp') + await read('preload.lisp') +
      await read('local-pipe.lisp'),
    eglotSource: await read('eglot.el'), lspSource: await read('lsp.el'),
    inferiorLispSource: await read('inferior-lisp.el'), sessionsSource: await read('sessions.el'),
    historySource: await read('history.lisp'),
    charsetSource: await read('charset-map.el'), directorySource: await read('directories.el'),
    threadSources: [['miriel/threads.el', await read('../../miriel/tests/threads.el'), 'threads-ok'],
      ['mirimacs/threads.el', await read('threads.el'), 'editor-threads-ok']],
    facesSource: await read('faces.el'), webSource: await read('web.el'),
    webInputSource: await read('web-input.el'), webSearchSource: await read('web-search.el'),
    languagesSource: await read('languages.el'), oclosureSource: await read('oclosure.el')});
  if (process.platform !== 'win32') {
    const child = await stat(path.join(directory, 'mirimacs-private-directory/child'));
    assert.equal(child.mode & 0o777, 0o700 & ~process.umask());
  }
  console.log('Node editor and native library initialization passed. Ready in', Math.round(result.ready), 'ms.');
  reportHistory('Node', result.history);
} finally {await rm(directory, {recursive: true, force: true});}

const {editorImports} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const sourceReads = new Set();
const vm = await loadMiricl(path.join(site, 'mirimacs-node.wasm'), {imports: editorImports({
  source: async name => {
    sourceReads.add(name);
    throw Error('Unexpected library source read ' + name);
  },
})});
try {
  await testEieioAutoload(vm);
  for (const mode of ['hir', 'native']) {
    for (const lexical of [false, true]) {
      for (const [file, expected] of Object.entries({
        '../../miriel/tests/hooks.el': 'hooks-ok', 'invisible.el': 'invisible-ok',
        '../../miriel/tests/arity.el': 'arity-ok',
        '../../miriel/tests/cl-lib.el': 't', '../../miriel/tests/cl-seq.el': 't',
        '../../miriel/tests/cl-generic.el': 't',
        '../../miriel/tests/error-message.el': 'error-message-ok',
        '../../miriel/tests/shorthands.el': 'shorthands-ok', '../../miriel/tests/time.el': 'time-ok',
        '../../miriel/tests/char-table.el': 'char-table-ok',
        'marker-numbers.el': 'marker-numbers-ok',
        'indent-scroll.el': 'indent-scroll-ok', 'file-case.el': 'file-case-ok',
        'local-variables.el': 'local-variables-ok',
        '../../miriel/tests/coding.el': 'coding-ok', '../../miriel/tests/reader-chars.el': 'reader-chars-ok',
        'coding-region.el': 'coding-region-ok',
        'pipe.el': 'pipe-ok', 'subst-char.el': 'subst-char-ok',
        'output.el': 'output-ok', 'move-column.el': 'move-column-ok', 'fields.el': 'fields-ok',
        'insert-inherit.el': 'insert-inherit-ok',
        'copy-keymap.el': 'copy-keymap-ok',
        'read-only.el': 'read-only-ok',
        'where-is.el': 'where-is-ok', 'narrow.el': 'narrow-ok', 'parse.el': 'parse-ok', 'scan.el': 'scan-ok',
        'buffer.el': 't', 'characters.el': 'characters-ok', 'input.el': 'input-ok',
        'minibuffer.el': 'minibuffer-ok', 'timers.el': 'timer-ok',
        'motion.el': 'motion-ok', 'window.el': 'window-ok',
        'configuration.el': 'configuration-ok',
        'category.el': 'category-ok', 'read-properties.el': 'read-properties-ok', 'overlay.el': 'overlay-ok',
        'skip-chars.el': 'skip-chars-ok', 'threads.el': 'editor-threads-ok',
        'evaluation.el': 'evaluation-ok', 'handler.el': 'handler-ok', 'syntax.el': 'syntax-ok',
        '../../miriel/tests/completion.el': 'completion-ok', 'platform.el': 'platform-ok',
        'key-description.el': 'description-ok',
        'regexp-groups.el': 'regexp-groups-ok',
        'regexp-cases.el': 'regexp-cases-ok',
        'regexp-context.el': 'regexp-context-ok', 'regexp-grammar.el': 'regexp-grammar-ok',
        'regexp-search.el': 'regexp-search-ok', 'buffer-properties.el': 'buffer-properties-ok',
        'search.el': '(8 (6 8) t (5 8) 9 nil 6 10 13 11 nil 5 invalid-regexp t)',
        'replace.el': String.raw`(("😀Two:ONE!" "😀ONE-[Two]!" "😀\\2-Two!" "😀ONE TWO-Two!" "😀ONE-New NaMe!" (1 8 1 4 5 8)) (".b" "\\-\\?" error error args-out-of-range "ok") "a<01>b<23>" (nil 255 98) (error "界abc!" nil "界xabcy!" 7 2 7) ("a界😀bc" 4 6 2 4 6))`,
        'keymap.el': '((1 134217729 65 33554433 C-s-f1) (open switch open 2 nil) (local-open open open local-open switch) (forward forward global-forward 1) (local-open alternate-open nil nil nil fallback) (alternate-open open nil) (error error wrong-type-argument wrong-type-argument local-open))',
        'properties.el': '((nil t nil nil t) (bold italic "Help" nil) (nil 255 nil highlight) (nil (face italic mouse-face bold)) (wrong-number-of-arguments wrong-type-argument args-out-of-range args-out-of-range italic))',
        '../../miriel/tests/regexp.el': '(0 (0 4 3 4) 0 (0 4 0 4) 4 (4 7 4 7) 1 (1 2 1 2) 0 (0 3 0 3) nil 2 (2 5) 0 (t (0 1 nil nil 0 1)) 1 (0 1 nil nil 0 1) nil (2 3 nil nil) 1 invalid-regexp args-out-of-range 0)',
      })) {
        const {value} = await vm.evaluateElisp(await read(file), {file, mode, lexical});
        assert.equal(value, expected, file + ' ' + mode + ' lexical=' + lexical);
      }
    }
  }
  await vm.evaluateAsync(await read('viewport.lisp'), {source: '/tests/viewport.lisp', eof: true});
  console.log('Guest editor tests passed in lexical and dynamic modes, HIR and native.');
  for (const name of ['grammars', 'text-tables']) {
    const file = name + '.el';
    const {value} = await vm.evaluateElisp(await read(file), {file, mode: 'hir'});
    assert.equal(value, name + '-ok');
  }
  vm.mountFile('/mirimacs/tests/library-functions.el', Buffer.from(await read('library-functions.el')));
  vm.mountFile('/mirimacs/tests/launcher.el', Buffer.from(await read('launcher.el')));
  await mountLibraryCompilerSources(vm);
  for (const file of ['../library-compiler.lisp', 'native-entry.lisp', 'library-functions.lisp']) {
    const result = await vm.evaluateAsync(await read(file), {source: '/mirimacs/tests/' + file, eof: true});
    assert.ok(!result.incomplete && !result.quit, file);
  }
  // Use the packaged file's exact name for a user submission. Do this
  // last because the submission deliberately replaces a cl-lib function.
  for (const lexical of [false, true]) {
    const {value} = await vm.evaluateElisp(await read('cl-submission.el'), {
      file: '/.mirimacs/31.1/lisp/emacs-lisp/cl-lib.el', mode: 'native', lexical, load: true,
    });
    assert.equal(value, '(mine (a b))');
  }
  assert.deepEqual([...sourceReads], [], 'Guest tests fetched library source');
  console.log('Generated CEDET libraries and Unicode text tables passed after restore.');
} catch (error) {
  console.error(error.diagnostic?.text ?? error.message);
  process.exitCode = 1;
} finally {vm.close();}
