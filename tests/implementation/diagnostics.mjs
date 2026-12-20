// Source ranges and delivery at the real text evaluator boundary. Reuse the
// same submissions in the compiler-free evaluator, portable HIR and native CL.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const file = await readFile(new URL('diagnostics.lisp', import.meta.url), 'utf8');
const parts = file.split(/^;;; @([\w-]+)\r?\n/mu);
const source = Object.create(null);
for (let i = 1; i < parts.length; i += 2) source[parts[i]] = parts[i + 1].trimEnd();
const batch = '/batch.lisp';
const selected = (text, site, base = 0) => Array.from(text).slice(site.start - base, site.end - base).join('');

async function exercise(path, mode) {
  const vm = await loadMiricl(path, {
    imports: {diagnostics: {fail() { throw new Error('private host exception'); }}},
  });
  const options = {eof: true, source: 'listener.lisp', revision: 3};
  const evaluate = (input, config) => vm.evaluate(input, {...options, ...config});
  const run = name => evaluate(source[name]);
  const check = (name, expected = 'T') => assert.equal(run(name).output.trim(), expected, name);
  function failure(input, config) {
    let escaped;
    try { evaluate(input, config); } catch (error) { escaped = error; }
    assert.ok(escaped?.code && escaped.diagnostic, String(escaped ?? input));
    const {diagnostic} = escaped;
    assert.equal(diagnostic.message, escaped.message);
    assert.equal(diagnostic.language, 'common-lisp');
    assert.equal(diagnostic.severity, 'error');
    assert.ok(diagnostic.id && diagnostic.phase && diagnostic.kind && diagnostic.message);
    assert.ok(diagnostic.text.includes(diagnostic.kind));
    return escaped;
  }
  function expansion(diagnostic, text, base = 0) {
    assert.equal(diagnostic.phase, 'expand');
    assert.equal(diagnostic.kind, 'macro-error');
    assert.match(diagnostic.message, /Expected a literal quantity, got QTY/iu);
    assert.equal(selected(text, diagnostic.primary, base), '(outer qty)');
    assert.deepEqual(diagnostic.expansion.slice(-2).map(step => step.operator), ['OUTER', 'INNER']);
    assert.equal(diagnostic.expansion.at(-1).status, 'failed');
  }
  try {
    if (mode === 'hir') run('hir');
    run('definitions');
    vm.mountFile(batch, source.file);
    const compiled = failure(source.compile).diagnostic;
    expansion(compiled, source.file);
    assert.equal(compiled.primary.source, batch);
    assert.equal(compiled.operation, 'compile-file');
    assert.match(compiled.definition, /INVOICE$/u);
    assert.equal(compiled.primary.line, 3);
    assert.equal(compiled.primary.column, 3);

    expansion(failure(source.outer).diagnostic, source.outer);
    const local = failure(source.shadow).diagnostic;
    assert.equal(local.phase, 'expand');
    assert.match(local.message, /local LOCAL-VALUE/iu);
    assert.equal(selected(source.shadow, local.primary), '(outer local-value)');
    const generated = failure(source.bad).diagnostic;
    assert.equal(selected(source.bad, generated.primary), '(bad qty)');
    assert.equal(generated.expansion.at(-1).operator, 'BAD');
    assert.match(generated.expansion.at(-1).output, /\(IF QTY\)/iu);
    assert.match(generated.message, /IF.*consequent/iu);
    const forwarded = failure(source.forward).diagnostic;
    assert.equal(selected(source.forward, forwarded.primary), '(bad qty)');
    assert.deepEqual(forwarded.expansion.map(step => step.operator), ['PASS-THROUGH', 'BAD']);
    const duplicate = failure(source.duplicate).diagnostic;
    assert.equal(duplicate.primary.start, source.duplicate.indexOf('cost 2'));
    assert.equal(selected(source.duplicate, duplicate.primary), 'cost');
    assert.ok(duplicate.related.some(item => item.start === source.duplicate.indexOf('cost 1')));
    const parameters = failure(source.parameters).diagnostic;
    assert.equal(parameters.primary.start, source.parameters.indexOf('price) 0'));
    assert.ok(parameters.related.some(item => item.start === source.parameters.indexOf('price')));
    assert.equal(selected(source.rest, failure(source.rest).diagnostic.primary), '&rest');
    assert.equal(selected(source.quality, failure(source.quality).diagnostic.primary), '(debug 4)');
    const computed = failure(source.computed).diagnostic;
    assert.equal(computed.primary?.start, undefined);
    assert.match(computed.form, /IF 42/u);
    const binding = failure(source['computed-binding']).diagnostic;
    assert.equal(binding.primary?.start, undefined);
    assert.match(binding.path, /LET binding 2$/u);
    assert.equal(failure(source['computed-shared']).diagnostic.path, undefined);
    const pair = failure(source['short-pair']).diagnostic;
    assert.equal(pair.phase, 'expand');
    assert.equal(pair.argument, 2);
    assert.match(pair.message, /Expected 2, got 1/iu);
    assert.equal(selected(source['short-pair'], pair.primary), source['short-pair']);
    const dotted = failure(source['dotted-pair']).diagnostic;
    assert.equal(dotted.argument, 1);
    assert.match(dotted.condition, /TYPE-ERROR$/u);
    assert.match(failure(source['nested-pair']).diagnostic.path, /argument 1 .*element 2/u);
    assert.equal(failure(source['empty-pattern']).diagnostic.argument, 2);
    check('default-pair', '((1) 1 1)');
    check('pairs', '42');
    const names = source['macro-parameters'];
    const repeated = failure(names).diagnostic;
    assert.equal(repeated.primary.start, names.indexOf('price)'));
    assert.ok(repeated.related.some(item => item.start === names.indexOf('price')));
    const rest = source['macro-rest'];
    assert.equal(selected(rest, failure(rest).diagnostic.primary), '&rest');
    for (const test of ['macro-cycle', 'macro-tree-cycle']) {
      assert.match(failure(source[test]).diagnostic.message, /circular destructuring/iu);
      check('dotted-pattern', '42');
    }
    const deep = failure(source.deep).diagnostic;
    assert.ok(deep.truncated && deep.expansion.length < 22);
    assert.equal(selected(source.deep, deep.primary), source.deep);
    const cycle = failure(source.cyclic).diagnostic;
    assert.equal(selected(source.cyclic, cycle.primary), source.cyclic);
    check('ok', '42');
    run('set-hook');
    const hooked = failure(source.outer).diagnostic;
    check('reset-hook', '1');
    assert.equal(hooked.message, 'Hook called');
    assert.ok(hooked.expansion.at(-1).hook);
    assert.equal(hooked.phase, 'expand');
    const invalid = source.file.replace('outer', 'bad');
    vm.mountFile(batch, invalid);
    const rejected = failure(source.compile).diagnostic;
    assert.equal(rejected.kind, 'compiler-input-error');
    assert.equal(selected(invalid, rejected.primary), '(bad qty)');
    assert.match(rejected.expansion.at(-1).output, /\(IF QTY\)/iu);

    const region = source.region.replaceAll(/\r?\n/gu, '\r\n');
    const config = {source: 'buffer', revision: 'r2', start: 17, line: 8, column: 7};
    const edited = failure(region, config).diagnostic;
    expansion(edited, region, config.start);
    assert.equal(edited.primary.line, config.line + 1);
    assert.equal(edited.primary.column, 2);
    assert.equal(edited.primary.revision, config.revision);
    for (const revision of [-1, 2 ** 30, 'x'.repeat(129), '📄'.repeat(129)])
      assert.throws(() => evaluate(region, {revision}), /revision/iu);
    for (const revision of [2 ** 30 - 1, '📄'.repeat(128)])
      assert.equal(failure(region, {revision}).diagnostic.primary.revision, revision);
    const pending = evaluate(source['unfinished-input'], {eof: false});
    assert.ok(pending.incomplete && pending.pending);
    assert.equal(pending.pending.severity, 'pending');
    assert.equal(pending.pending.primary.line, 2);
    assert.equal(failure(source['unfinished-input']).diagnostic.phase, 'read');
    assert.match(run('counts').output, /^\(0 /u);
    vm.mountFile(batch, source.unfinished);
    const eof = failure(source.compile).diagnostic;
    assert.equal(eof.kind, 'end-of-file');
    assert.equal(eof.primary.source, batch);
    assert.equal(selected(source.unfinished, eof.primary), '(');
    assert.equal(eof.primary.line, 2);
    vm.mountFile(batch, source['compile-time']);
    const compileTime = failure(source.compile).diagnostic;
    assert.equal(compileTime.phase, 'compile-time', compileTime.text);
    assert.equal(compileTime.primary.source, batch);
    vm.mountFile('/batch.wasm', Uint8Array.of(0, 97, 115, 109, 1, 0, 0, 0, 1));
    const damaged = failure(source['load-artifact']).diagnostic;
    assert.equal(damaged.phase, 'decode', damaged.text);
    assert.equal(damaged.artifact, '/batch.wasm');
    assert.equal(damaged.sectionStart, 8);
    assert.equal(damaged.primary.start, undefined);
    vm.mountFile(batch, source['load-time']);
    run('compile');
    const initializer = failure(source['load-artifact']).diagnostic;
    assert.equal(initializer.phase, 'initialize', initializer.text);
    assert.equal(initializer.message, 'initializer failure');
    check('ok', '42');
    for (const [name, opener] of [['unfinished-comment', '#|'], ['unfinished-string', '"']]) {
      const partial = evaluate(source[name], {eof: false}).pending;
      assert.equal(selected(source[name], partial.primary), opener);
      assert.equal(failure(source[name]).diagnostic.kind, 'end-of-file');
    }
    for (const [name, rule, token] of [
      ['unexpected', 'unmatched-close', ')'], ['invalid-dot', 'dotted-tail', '3'],
      ['bad-radix', 'radix', '#99r'], ['unknown-dispatch', 'unknown-dispatch', '#?'],
      ['bad-package', 'unknown-package', source['bad-package']],
      ['bad-external', 'nonexternal-symbol', source['bad-external']],
      ['bad-structure', 'structure-constructor', source['bad-structure']],
      ['feature', 'feature-form', '#+(bogus 1)'], ['feature-not', 'feature-not', '#-(not x y)'],
      ['bad-label', 'missing-label', '#2#'], ['bad-vector', 'vector-length', '#1(1 2)']
    ]) {
      const d = failure(source[name]).diagnostic;
      assert.equal(d.phase, 'read', name);
      assert.equal(d.rule, rule, d.text);
      assert.equal(selected(source[name], d.primary).toLowerCase(), token, name);
    }
    const labels = failure(source['same-label']).diagnostic;
    assert.equal(labels.rule, 'duplicate-label');
    assert.equal(labels.primary.start, source['same-label'].lastIndexOf('#1='));
    assert.ok(labels.related.some(site => site.start === source['same-label'].indexOf('#1=') &&
      selected(source['same-label'], site) === '#1='));
    const effectsBefore = run('counts').output.trim().match(/\d+/gu).map(Number);
    expansion(failure(source.read).diagnostic, source.read);
    assert.equal(failure(source['read-effect']).diagnostic.rule, 'read-eval-disabled');
    assert.match(run('reader').output, /^\(42\)/u);
    const effectsAfter = run('counts').output.trim().match(/\d+/gu).map(Number);
    assert.deepEqual(effectsAfter, [effectsBefore[0] + 2, effectsBefore[1] + 1, effectsBefore[2]]);
    check('feature-skip', '42');
    const stream = failure(source.stream).diagnostic;
    assert.equal(stream.primary.source, 'parts');
    assert.equal(stream.primary.line, 2);
    assert.equal(stream.primary.start, '42\n(2 . 3 '.length);
    const reader = failure(source['reader-failure']).diagnostic;
    assert.equal(reader.message, 'bad bang');
    assert.equal(reader.phase, 'read');
    assert.equal(reader.primary.source, 'reader');
    assert.equal(selected('(hello ! goodbye)', reader.primary), '!');
    assert.equal(Number(run('counts').output.match(/\d+/u)[0]), effectsAfter[0] + 1);
    const foreign = failure(source.foreign).diagnostic;
    assert.equal(foreign.kind, 'javascript-error');
    assert.match(foreign.message, /JavaScript/u);
    assert.doesNotMatch(JSON.stringify(foreign), /private host exception/u);
    const badType = failure(source.type).diagnostic;
    assert.equal(badType.kind, 'type-error');
    assert.equal(badType.operator, '+');
    assert.equal(badType.argument, 2);
    assert.equal(selected(source.type, badType.primary), '"two"');
    assert.equal(badType.expected, 'NUMBER');
    assert.equal(badType.actual, '"two"');
    assert.equal(failure(source.explicit).diagnostic.actual, 'NIL');
    assert.match(failure(source.unknown).message, /PRICE/u);
    if (mode === 'source') {
      for (const name of ['optional-body', 'roundtrip-body']) {
        const input = source[name];
        const site = failure(input).diagnostic.primary;
        assert.equal(selected(input, site), 'price', name);
        assert.equal(site.start, input.lastIndexOf('price'), name);
      }
    }
    const missing = failure(source.missing).diagnostic;
    assert.equal(missing.operation, 'load');
    assert.match(missing.message, /not-here\.lisp/iu);
    check('absent', 'NIL');
    const unavailable = failure(source['cannot-open']).diagnostic;
    assert.equal(unavailable.operation, 'open');
    assert.match(unavailable.path, /not-here\.lisp/iu);
    assert.match(failure(source['missing-fn']).message, /MISSING-PRICE/u);
    const division = failure(source.div).diagnostic;
    assert.equal(division.kind, 'division-by-zero');
    assert.equal(division.operator, '/');
    assert.match(division.actual, /2 0/u);
    for (const name of ['vector-index', 'vector-set', 'bit-index', 'linear-index']) {
      const d = failure(source[name]).diagnostic;
      assert.equal(d.kind, 'type-error');
      assert.equal(d.limit, 2, d.text);
      assert.equal(d.actual, '4');
      assert.equal(d.axis, name === 'linear-index' ? undefined : 0, d.text);
    }
    for (const [name, rule, evidence] of [
      ['subscript', 'array-subscript', /axis 1.*4/iu], ['rank', 'array-subscript', /2.*1/u],
      ['contents', 'array-contents', /axis 1.*1/iu], ['index', 'index-bounds', /4.*5/u],
      ['empty', 'empty-vector', /fill pointer/iu], ['growth', 'not-adjustable', /adjustable/iu],
      ['element', 'element-type', /UNSIGNED-BYTE 8.*300/u],
      ['inactive', 'inactive-restart', /NO-RESTART/u], ['throw', 'unmatched-throw', /NO-MATCHING-CATCH/u],
      ['misspelled-clause', 'loop-clause', /DOZZ/u], ['class', 'missing-class', /CLASS-MISSING/u],
      ['package-conflict', 'package-name-taken', /COMMON-LISP/u],
      ['method', 'no-applicable-method', /ITEM-PRICE/u], ['slot', 'missing-slot', /LINE-ITEM.*COST/u],
      ['not-function', 'function-designator', /bogus/u], ['dot-list', 'dotted-list', /tail.*2/u],
      ['cycle-list', 'circular-list', /cycle/iu]
    ]) {
      const d = failure(source[name]).diagnostic;
      assert.equal(d.rule, rule, d.text);
      assert.match(d.message, evidence, d.text);
    }
    check('ok', '42');

    const ordered = run('ordered');
    assert.match(ordered.output, /before-[\s\S]*one[\s\S]*-between-[\s\S]*two[\s\S]*-after/u);
    assert.deepEqual(ordered.warnings.map(item => item.message), ['one', 'two']);
    assert.ok(ordered.warnings.every(item => item.severity === 'warning' && item.primary));
    assert.deepEqual(run('silent').warnings, []);
    const many = run('many-warnings');
    assert.match(many.output, /warning 47/u);
    assert.ok(many.warnings.length < 48 && many.warnings.at(-1).truncated);
    const macroWarning = run('warning-macro').warnings.find(warning => warning.phase === 'expand');
    assert.equal(macroWarning.expansion.at(-1).status, 'expanding');
    assert.equal(selected(source['warning-macro'], macroWarning.primary), '(diag-warning)');
    assert.match(run('redirect').output, /^"Warning: redirected/u);
    check('handled');
    const first = failure(source.same), second = failure(source.same);
    assert.equal(first.message, 'original report');
    assert.notEqual(first.diagnostic.id, second.diagnostic.id);
    assert.match(run('counts').output, / 2\)\s*$/u);
    const broken = failure(source.partial);
    assert.match(broken.output, /first/u);
    assert.match(broken.diagnostic.condition, /DIAG-BROKEN/u);
    assert.doesNotMatch(broken.message, /broken reporter/u);
    const controls = failure(source.controls).diagnostic;
    assert.equal(controls.message, 'x\x1by\u202ez');
    assert.match(controls.text, /x\\u001by\\u202ez/iu);
    const fallback = failure(source['broken-provider']);
    assert.equal(fallback.message, 'preserved');
    assert.equal(fallback.diagnostic.primary.source, options.source);
    const hidden = failure(source.suppressed).diagnostic;
    assert.ok(hidden.hideExcerpts);
    assert.doesNotMatch(JSON.stringify(hidden), /private/u);
    check('flag-style');
    check('flag-warning');
    vm.mountFile('/flag.lisp', source['style-file']);
    check('flag-file', '(T T NIL)');
    vm.mountFile('/flag.lisp', source['warning-file']);
    check('flag-file', '(T T T)');
    vm.mountFile('/notes.lisp', source['notes-file']);
    vm.mountFile('/later.lisp', source['notes-later']);
    check('notes-unit');
    check('notes-lexical');
    if (mode === 'native') {
      check('notes-types');
      check('notes-private');
    }
    const plain = run('notes-plain');
    assert.match(plain.output, /note.*INVOICE-QTY/iu);
    assert.deepEqual(plain.warnings, []);
    check('malformed');
    check('privacy');
    check('exit-keywords', ':QUIT\n:EXIT\n(:QUIT :EXIT :QUIT)');
    check('exit-invalid');
    check('exit-cancel', ':STILL-HERE');
    const exited = run('exit-cleanup');
    assert.equal(exited.quit, true);
    assert.equal(exited.exitCode, 23);
    assert.equal(exited.output.trim(), 'clean');
    assert.equal(run('exit-replace').exitCode, 0);
    check('ok', '42');
  } finally { vm.close(); }
}

const minimal = join(dirname(image), 'miricl-interpreter.wasm');
for (const mode of ['source', 'hir', 'native']) {
  console.log('Diagnostics in', mode);
  await exercise(mode === 'native' ? image : minimal, mode);
}
