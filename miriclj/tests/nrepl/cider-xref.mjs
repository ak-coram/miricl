import assert from 'node:assert/strict';
import {connect, readForms} from './wire.mjs';

export async function ciderXref(port) {
  const code = await readForms('cider-xref.clj');
  const ns = 'cider.xref-shapes', side = 'cider.xref-side';
  const linked = 'cider.xref-linked', bump = ns + '/bump', live = ns + '/live-bump';
  const shape = ns + '/Shape', square = 'cider.xref_shapes.Square';
  const source = '/external/src/cider/xref_shapes.clj';
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const run = async (op, fields = {}) => {
      const replies = await peer.request({op, session, ...fields});
      assert.ok(!replies.some(r => r.status?.some(s => s === 'error' || s === 'eval-error')),
        JSON.stringify(replies));
      return replies;
    };
    const query = async (op, fields) => (await run('cider/' + op, fields)).at(-1)[op];
    const evaluate = async name => (await run('eval', {code: code[name]})).filter(r => 'value' in r).at(-1)?.value;
    const deps = sym => query('fn-deps', {ns: side, sym});
    const refs = sym => query('fn-refs', {ns: side, sym});
    const who = sym => query('who-implements', {ns: side, sym});
    const type = sym => query('type-protocols', {ns: side, sym});
    const declaring = () => query('protocols-with-method', {method: 'surface'});
    const names = entries => entries.map(row => row.name);
    const located = (entries, name, form, field = 'name') => {
      const row = entries.find(entry => entry[field] === name);
      assert.ok(row, JSON.stringify(entries));
      assert.equal(row.file, source);
      assert.equal(row['file-url'], source);
      assert.equal(row.line, 1 + code.shapes.split('\n').findIndex(line => line.startsWith(form)));
      assert.equal(row.column, 1);
      return row;
    };
    const {ops} = (await run('describe')).at(-1);
    for (const op of ['who-implements', 'type-protocols', 'protocols-with-method', 'fn-refs', 'fn-deps']) {
      assert.ok(ops['cider/' + op]);
      const bad = await peer.request({op: 'cider/' + op, session, method: 7, sym: ['x']});
      assert.ok(bad.at(-1).status.includes('error'), JSON.stringify(bad));
    }
    await run('load-file', {file: code.shapes, 'file-path': source});
    await run('eval', {code: code.consumer});
    // The metadata comparator increments calls. CIDER subscribes to state
    // before evaluation, so even the automatic update must only read entries.
    await run('cider/get-state');
    const hidden = await run('eval', {code: code.hidden});
    const state = hidden.find(r => r.status?.includes('state'))?.['changed-namespaces'];
    assert.equal(state[side].interns.Internal.private, 'true');
    assert.equal(await evaluate('calls'), '0');
    const info = (await run('cider/info', {ns: side, sym: 'Internal'})).at(-1);
    assert.deepEqual([info.ns, info.name, info.doc], [side, 'Internal', 'Hidden']);
    const {completions} = (await run('cider/complete',
      {ns: side, prefix: 'Intern', 'extra-metadata': ['doc']})).at(-1);
    assert.equal(completions.find(c => c.candidate === 'Internal').doc, 'Hidden');
    assert.ok(!(await query('ns-vars', {ns: side})).includes('Internal'));
    const matches = (await run('cider/apropos',
      {query: 'Hidden', 'search-ns': side, 'docs?': 't', 'privates?': 't'})).at(-1);
    assert.ok(names(matches['apropos-matches']).includes(side + '/Internal'));
    assert.equal(await evaluate('calls'), '0');
    const implementations = await who(shape);
    assert.equal(implementations.kind, 'protocol');
    located(implementations.impls, square, '(defrecord Square');
    located(implementations.impls, 'cider.xref_shapes.Point', '(deftype Point');
    located(implementations.impls, 'cider.xref_shapes.Label', '(deftype Label');
    const text = implementations.impls.find(row => row.name === 'clojure.lang.String');
    assert.ok(text && !text['file-url']);
    assert.ok(!names(implementations.impls).some(name => name === 'nil' || name.includes('REIFY')));
    assert.deepEqual(await who('s/Shape'), implementations);
    for (const sym of ['s/Square', square, 'Point', 's/square', 's/square-class',
                       'anonymous', 's/Label', 'String']) {
      assert.equal(located(await type(sym), shape, '(defprotocol Shape').doc, 'Measure a shape.');
    }
    const protocols = await declaring();
    located(protocols, shape, '(defprotocol Shape');
    assert.ok(protocols.some(p => p.name === side + '/Wall' && !p['file-url']));
    assert.ok(!names(protocols).includes(side + '/Internal'));
    assert.ok(!names(protocols).includes(ns + '/original'));
    assert.deepEqual(await query('protocols-with-method', {method: 'outline'}), []);
    assert.deepEqual(await type('Unknown'), []);
    for (const sym of ['Border', 'map', 'unresolved']) assert.equal((await who(sym)).kind, 'other');

    const multi = await who('s/draw');
    assert.equal(multi.kind, 'multimethod');
    const values = multi['dispatch-values'];
    assert.deepEqual(values, [':point', ':square', '[:label :text]', 'clojure.lang.String'].sort());
    assert.deepEqual(multi.impls.map(row => row['dispatch-value']), values);
    located(multi.impls, ':square', '(defmethod draw :square', 'dispatch-value');
    located(multi.impls, '[:label :text]', '(defmethod draw [:label :text]', 'dispatch-value');
    const point = multi.impls.find(row => row['dispatch-value'] === ':point');
    assert.ok(!point['file-url'] && !point.file && !point.line);
    const draw = names(await deps('s/draw'));
    assert.ok(draw.includes(bump) && draw.includes(ns + '/calls'));

    // An aliased, multiline replacement takes its own opening position.
    // Lowering a later definition in an untaken branch must not move it.
    const replacement = {code: code['replace-method'], file: '/external/src/cider/xref_side.clj',
      line: 29, column: 7};
    await run('eval', replacement);
    const updated = await who('s/draw');
    assert.deepEqual(updated.impls.map(row => row['dispatch-value']), values);
    const method = updated.impls.find(row => row['dispatch-value'] === ':square');
    assert.equal(method['file-url'], replacement.file);
    assert.equal(method.line, replacement.line);
    assert.equal(method.column, replacement.column + replacement.code.indexOf('(defmethod'));
    assert.ok(names(await deps('s/draw')).includes(bump));
    await run('eval', {code: code.methods});
    const changed = await who('s/draw');
    assert.ok(changed['dispatch-values'].includes(':label') && !changed['dispatch-values'].includes(':square'));
    assert.deepEqual(changed.impls.map(row => row['dispatch-value']), changed['dispatch-values']);
    const unlocated = changed.impls.find(row => row['dispatch-value'] === '[:label :text]');
    assert.ok(!unlocated['file-url'] && !unlocated.file && !unlocated.line);
    const remaining = names(await deps('s/draw'));
    assert.ok(!remaining.includes(bump) && remaining.includes(ns + '/calls'));
    await evaluate('clear-methods');
    const cleared = await who('s/draw');
    assert.deepEqual(cleared.impls, []);
    assert.deepEqual(cleared['dispatch-values'], []);

    await evaluate('callers');
    const expanded = await evaluate('expansion');
    assert.ok(Number(expanded) > 0);
    await evaluate('linked');
    assert.deepEqual(await deps('missing'), []);
    assert.deepEqual(await refs('missing'), []);
    assert.equal(located(await deps('through'), bump, '(defn bump').doc, 'Increase once.');
    const callers = await refs('bump');
    assert.equal(located(callers, ns + '/local-bump', '(defn ^:private local-bump').doc, 'Private caller.');
    const referring = names(callers);
    for (const name of ['through', 'inspected', 'higher', 'factory', 'nested', 'saved', 'chosen', 'checked', 'emitted']) {
      assert.ok(referring.includes(side + '/' + name), JSON.stringify(referring));
    }
    for (const name of ['shadow', 'skipped', 'through-other']) assert.ok(!referring.includes(side + '/' + name));
    assert.ok(referring.includes(linked + '/explicit') && !referring.includes(linked + '/frozen'));
    assert.equal(new Set(referring).size, referring.length);
    const higher = names(await deps('higher'));
    for (const name of [bump, live, 'clojure.core/map', 'clojure.core/range']) assert.ok(higher.includes(name));
    assert.deepEqual(await deps('shadow'), []);
    assert.ok(!names(await deps('chosen')).includes(live));
    assert.ok(!names(await deps('checked')).includes(live));
    assert.ok(!names(await deps('emitted')).includes(side + '/emit-bump'));
    const frozen = names(await deps(linked + '/frozen'));
    assert.ok(frozen.includes(live) && frozen.includes(ns + '/*offset*') && !frozen.includes(bump));
    assert.equal(await evaluate('expansions'), expanded);
    assert.equal(await evaluate('calls'), '0');

    // Neither a trace wrapper nor an initializer that exits early
    // changes the code implementing this Var.
    const traced = await run('cider/toggle-trace-var', {ns: side, sym: 'through'});
    assert.equal(traced.at(-1)['var-status'], 'traced');
    const failed = await peer.request({op: 'eval', session, code: code.failed});
    assert.ok(failed.some(r => r.status?.includes('eval-error')), JSON.stringify(failed));
    assert.ok(names(await deps('through')).includes(bump));
    assert.ok(names(await refs('s/bump')).includes(side + '/through'));
    assert.equal(await evaluate('replace'), '[[2 21 7] 11 11 21]');
    const replaced = names(await refs(bump));
    assert.ok(replaced.includes(side + '/saved') && !replaced.includes(side + '/through'));
    assert.ok(names(await deps('through')).includes(live));
    await run('cider/undef', {ns, sym: 'bump'});
    assert.equal(await evaluate('reintern'), '[11 101]');
    assert.ok(!names(await deps('saved')).includes(bump));
    assert.ok(!names(await refs(bump)).includes(side + '/saved'));

    // Replacing a protocol preserves external extensions. It gives
    // direct implementations a new interface only when recompiled.
    await run('eval', {code: code.redefine});
    const current = names((await who(shape)).impls);
    assert.ok(current.includes(square) && current.includes('clojure.lang.String'));
    assert.ok(!current.includes('cider.xref_shapes.Point') && !current.includes('cider.xref_shapes.Label'));
    assert.ok((await type(square)).some(p => p.name === shape && p.doc === 'Measure again.' && !p.file));
    for (const sym of ['s/square', 's/square-class', 's/Label', 'Point']) {
      assert.ok(!names(await type(sym)).includes(shape));
    }
    await run('cider/undef', {ns, sym: 'Square'});
    assert.ok(!names((await who(shape)).impls).includes(square));
    assert.ok(!names(await type(square)).includes(shape));
    await run('cider/undef', {ns, sym: 'Shape'});
    assert.equal((await who('s/Shape')).kind, 'other');
    assert.ok(!names(await type('String')).includes(shape));
    assert.ok(!names(await declaring()).includes(shape));
    for (const namespace of [side, linked, ns]) await run('cider/undef-all', {ns: namespace});
    await run('close');
  } finally {peer.close();}
}
