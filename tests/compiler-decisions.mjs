import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {collectCompilationStatistics, readCompilationStatistics} from '../scripts/compilation-statistics.mjs';

const [image = 'miricl.wasm'] = process.argv.slice(2);
const statsEnv = 'MIRICL_COMPILER_STATISTICS_DIRECTORY';
const temporary = process.env[statsEnv] ? null : await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-decisions-'));
if (temporary) process.env[statsEnv] = temporary;
let vm;
try {
  vm = await loadMiricl(await fs.readFile(image));
  vm.mountFile('/compiler-decisions.lisp', await fs.readFile(new URL('compiler-decisions.lisp', import.meta.url)));
  vm.evaluate('(setq miricl-compiler:*compile-evaluations* nil) (values)');
  await collectCompilationStatistics(vm, {workload: 'compiler-decisions', phase: 'Decision fixtures',
    workloadScope: 'diagnostic', compilationMode: 'native'}, async () => {
    await vm.evaluateAsync('(load "/compiler-decisions.lisp") (values)', {eof: true});
    const rows = await readCompilationStatistics(vm);
    function has(rule, detail) {
      return rows.some(row => row.rule === rule && row.count > 0 && detail(row.detail));
    }
    const applied = detail => detail === 'applied' || detail.startsWith('applied/');
    for (const family of ['constant-branch', 'lexical-inline', 'checked-integer-arithmetic',
      'native-tail-call', 'raw-integer-operand', 'integer-recurrences',
      'terminal-landing', 'control-result', 'restart-signal-result']) {
      assert.ok(has(`decision/${family}`, applied), `${family} applies`);
      assert.ok(has(`decision/${family}`, detail => !applied(detail)), `${family} records a rejection`);
      assert.ok(has(`decision-coverage/${family}`, detail => detail === 'measured'), `${family} records coverage`);
    }
    assert.ok(has('decision/lexical-inline', detail => detail === 'notinline'), 'local NOTINLINE veto');
    assert.ok(has('decision/native-tail-call', detail => detail === 'debug-policy'), 'tail call debug veto');
    const groups = rows.filter(row => row.rule === 'decision/integer-recurrences');
    const total = items => items.reduce((sum, row) => sum + row.count, 0);
    for (const [family, outcomes] of [
      ['terminal-landing', ['applied/forward', 'applied/loop', 'landing-work', 'debug-policy']],
      ['control-result', ['applied/primary', 'applied/discard', 'full-result']],
      ['restart-signal-result', ['applied/primary', 'applied/discard', 'full-result']],
    ]) {
      const rule = 'decision/' + family, coverage = 'decision-coverage/' + family;
      for (const outcome of outcomes)
        assert.ok(has(rule, detail => detail === outcome), `${family} records ${outcome}`);
      assert.ok(has(coverage, detail => detail === 'modules'), family);
      assert.equal(total(rows.filter(row => row.rule === rule)),
        total(rows.filter(row => row.rule === coverage && row.detail === 'measured')), family);
    }
    for (const [rule, mode] of [
      ['control-discard', 'restart-case'], ['control-primary', 'handler-case'],
      ['restart-full', 'error'], ['restart-full', 'signal'],
      ['restart-discard', 'signal'], ['restart-primary', 'signal'],
    ]) assert.ok(has('lowering/' + rule, detail => detail === mode), `${rule} records ${mode}`);
    for (const site of ['control', 'restart-signal', 'block-match'])
      assert.ok(has(`lowering/${site}-sites`, detail => detail === ''), `${site} survives pruning`);
    const accepted = total(groups.filter(row => applied(row.detail)));
    assert.equal(total(groups), total(rows.filter(row =>
      row.rule === 'decision-coverage/integer-recurrences' && row.detail === 'measured')));
    for (const width of ['i31', 'i64'])
      assert.ok(has('decision/integer-recurrences', detail => detail === 'applied/' + width), width);
    for (const feature of ['affine-pair', 'reference-callback', 'numeric-worker', 'service-boundary',
      'guarded-read', 'guarded-reference']) {
      const count = total(rows.filter(row => row.rule === 'optimization/integer-recurrences' && row.detail === feature));
      assert.ok(count > 0 && count <= accepted, `${feature} present at most once per accepted group`);
    }
    for (const rule of ['lowering/wasm-input-bytes', 'lowering/wasm-output-bytes', 'size-units/wasm-body-optimization'])
      assert.ok(has(rule, detail => detail === ''), `Wasm optimizer reports ${rule}`);
    for (const field of ['input', 'output', 'units'])
      assert.ok(has(`size-${field}/wasm-outlining`, detail => detail === ''), `Wasm outlining reports ${field}`);
  });
  console.log('Compiler decisions: applied and rejected opportunities, coverage, and runtime results.');
} finally {
  vm?.close();
  if (temporary) {
    delete process.env[statsEnv];
    await fs.rm(temporary, {recursive: true, force: true});
  }
}
