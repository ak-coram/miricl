// Test guest error metadata at the evaluator boundary. Every rejection is
// followed by another call in the same instance, including cyclic inputs.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const compiler = process.argv[2] ?? 'miricl.wasm';
const interpreter = join(dirname(compiler), 'miricl-interpreter.wasm');
const file = await readFile(new URL('argument-diagnostics.lisp', import.meta.url), 'utf8');
const sections = file.split(/^;;; @([\w-]+)\r?\n/mu);
const samples = new Map();
for (let i = 1; i < sections.length; i += 2) samples.set(sections[i], sections[i + 1].trimEnd());

async function exercise(path, mode) {
  const vm = await loadMiricl(path);
  const run = name => vm.evaluate(samples.get(name), {source: 'arguments.lisp', eof: true}).output.trim();
  function failure(name, kind) {
    let problem;
    try {run(name);} catch (error) {problem = error;}
    assert.ok(problem?.diagnostic, `${mode} ${name} - ${problem ?? 'no failure'}`);
    const report = problem.diagnostic;
    assert.equal(report.kind, kind, `${mode} ${name} - ${report.text}`);
    return report;
  }
  try {
    if (mode === 'hir') run('hir');
    run('definitions');
    for (const [name, operator, argument, written] of [
      ['repeated', '+', 1, '"same"'], ['late', '+', 10, 'nil'], ['single', '-', 1, '"no"'],
      ['product', '*', 3, '"no"'], ['quotient', '/', 3, '"no"'], ['ordered', '<', 2, '#c(2 3)'],
      ['order-first', '>=', 1, ':bad'], ['distinct', '/=', 4, ':bad'], ['maximum', 'MAX', 2, ':bad'],
      ['step', '1-', 1, 'nil'], ['dynamic', '+', 2, samples.get('dynamic')],
      ['inner', '+', 2, samples.get('inner').slice(5, -1)],
    ]) {
      const d = failure(name, 'type-error');
      assert.equal(d.operator, operator, d.text);
      assert.equal(d.argument, argument, d.text);
      assert.equal(d.primary.start, samples.get(name).indexOf(written), d.text);
      assert.equal(samples.get(name).slice(d.primary.start, d.primary.end), written, d.text);
    }
    assert.equal(run('numeric-condition'), 'T');
    const many = 2147483647;
    for (const [name, actual, min, max] of [
      ['one', 1, 2, 2], ['extra', 3, 2, 2], ['optional', 3, 1, 2], ['missing', 0, 1, 2],
      ['unbounded', 1, 2, many], ['spliced', 4, 2, 2], ['pair', 1, 2, 2],
      ['primitive', 1, 2, 2], ['unary', 0, 1, many], ['comparison', 1, 2, many],
      ['character', 0, 1, many], ['sequence', 2, 3, many], ['apply', 1, 2, many],
      ['generic-missing', 0, 1, 2], ['generic-extra', 3, 1, 2],
    ]) {
      const d = failure(name, 'arity');
      assert.deepEqual([d.actual, d.minimum, d.maximum], [actual, min, max], d.text);
      assert.match(d.condition, /PROGRAM-ERROR$/u);
    }
    for (const [name, rule, value] of [
      ['unknown', 'unknown-keyword', ':COUT'], ['nil', 'unknown-keyword', 'NIL'],
      ['invalid', 'invalid-keyword', '42'], ['odd', 'odd-keywords', ':PRICE'],
      ['duplicate', 'unknown-keyword', ':COUT'], ['primitive-unknown', 'unknown-keyword', ':KYE'],
      ['primitive-odd', 'odd-keywords', ':START1'], ['stream-odd', 'odd-keywords', ':END'],
      ['package', 'unknown-keyword', ':NICKANMES'],
      ['initarg', 'unknown-keyword', ':AMOUT'], ['generic-unknown', 'unknown-keyword', ':COUT'],
      ['generic-odd', 'odd-keywords', ':COUNT'],
    ]) {
      const d = failure(name, 'program-error');
      assert.equal(d.rule, rule, d.text);
      assert.equal(d.actual, value, d.text);
    }
    for (const name of ['dotted', 'circular', 'bad-pair']) {
      const d = failure(name, 'type-error');
      assert.equal(d.rule, 'apply-tail', d.text);
      assert.match(d.message, /APPLY/iu);
      assert.ok(d.actual && d.expected);
    }
    assert.equal(run('preserve'), 'T');
    assert.equal(run('unpublished'), 'T');
    assert.equal(run('generic-ok'), '6');
    assert.equal(run('ok'), '(10 1 15 1 12)');
    if (mode === 'source') run('source-cerror');
    run('cerror');
    assert.equal(run('check-cerror'), 'T', `${mode} CERROR`);
    if (mode !== 'source') {
      vm.mountFile('/cerror.lisp', samples.get('cerror'));
      run('file-cerror');
      assert.equal(run('check-cerror'), 'T', `${mode} COMPILE-FILE CERROR`);
    }
  } finally {vm.close();}
}
await exercise(interpreter, 'source');
await exercise(interpreter, 'hir');
await exercise(compiler, 'native');
console.log('Argument diagnostics passed in source, HIR and native evaluators.');
