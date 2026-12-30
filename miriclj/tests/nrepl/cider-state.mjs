import assert from 'node:assert/strict';
import {readForms, connect} from './wire.mjs';

const code = await readForms('cider-state.clj');
const state = messages => messages.find(m => m.status?.includes('state'))?.['changed-namespaces'];
const value = messages => messages.filter(m => 'value' in m).at(-1)?.value;

export async function ciderState(port) {
  const peer = await connect(port);
  const ns = 'cider.origin';
  try {
    const session = (await peer.request({op: 'clone', 'client-name': 'CIDER'}))[0]['new-session'];
    const send = (op, fields = {}) => peer.request({op, session, ...fields});
    const op = async (name, fields) => (await send('cider/' + name, fields)).at(-1);
    const evaluate = name => send('eval', {code: code[name]});
    const first = state(await evaluate('definitions'));
    assert.deepEqual(first[ns].interns.parent.arglists, [['x']]);
    assert.equal(first['cider.consumer'].aliases.origin, ns);
    assert.equal(first['cider.consumer'].refers.child, 'cider.origin/child');
    assert.ok(state(await send('cider/get-state'))[ns].interns.child);
    const unchanged = await evaluate('call');
    assert.equal(value(unchanged), '5');
    assert.equal(state(unchanged), undefined);
    assert.equal((await op('toggle-trace-var', {ns, sym: 'answer'}))['var-status'], 'not-traceable');
    assert.equal((await op('toggle-trace-var', {ns, sym: 'missing'}))['var-status'], 'not-found');
    const stream = peer.send({op: 'cider/trace-subscribe', session});
    const subscription = (await peer.expect(stream))['cider/trace-subscribe'];
    assert.ok(subscription);
    assert.equal((await op('toggle-trace-ns', {ns}))['ns-status'], 'traced');
    assert.deepEqual((await op('list-traced'))['traced-nses'], [ns]);
    assert.equal(value(await evaluate('call')), '5');
    await op('trace-unsubscribe', {subscription});
    const events = (await peer.complete(stream)).map(m => m['cider/trace-event']).filter(Boolean);
    assert.deepEqual(events.map(e => [e.phase, e.name, e.depth]), [
      ['call', ns + '/parent', 0], ['call', ns + '/child', 1],
      ['return', ns + '/child', 1], ['return', ns + '/parent', 0]
    ]);
    assert.deepEqual(events[0].args, ['4']);
    assert.equal(events[3].value, '5');
    assert.equal(events[0].id, events[3].id);
    const printed = await evaluate('call');
    assert.match(printed.map(m => m.out ?? '').join(''), /TRACE .*cider.origin\/parent/u);
    assert.equal(peer.messages.filter(m => m.id === stream).at(-1).status[0], 'done');
    await evaluate('replace');
    assert.deepEqual((await op('list-traced'))['traced-vars'], [ns + '/parent']);
    assert.equal((await op('untrace-all'))['untraced-count'], 1);
    assert.equal(value(await evaluate('restored')), '14');
    assert.ok((await op('undef', {ns})).status.includes('error'));
    assert.ok((await op('undef', {ns, sym: 'other/child'})).status.includes('error'));
    assert.equal(value(await evaluate('restored')), '14');
    const removed = state(await send('cider/undef', {ns, sym: 'child'}));
    assert.equal(removed[ns].interns.child, undefined);
    assert.ok(removed[ns].interns.parent);
    assert.equal(value(await evaluate('missing')), 'nil');
    assert.equal(value(await evaluate('fresh')), '24');
    assert.equal((await op('toggle-trace-var', {ns, sym: 'child'}))['var-status'], 'traced');
    assert.equal((await op('toggle-trace-var', {ns, sym: 'child'}))['var-status'], 'untraced');
    // A freshly resolved Var sees the new definition. Already compiled
    // callers still own the old Var, including its pre-unmap redefinition.
    assert.equal(value(await evaluate('referrals')), '[24 24 14]');
    const withoutRefer = state(await send('cider/undef', {ns: 'cider.consumer', sym: 'child'}));
    assert.deepEqual(withoutRefer['cider.consumer'].refers, {});
    assert.equal(withoutRefer['cider.consumer'].aliases.origin, ns);
    assert.equal(state(await evaluate('refer'))['cider.consumer'].refers.parent, ns + '/parent');
    const unmapped = await evaluate('unmap');
    assert.equal(value(unmapped), '[nil nil]');
    assert.deepEqual(state(unmapped)['cider.consumer'].refers, {});
    assert.ok((await op('resolve-missing', {ns: 'cider.consumer', symbol: 'parent'})).candidates
      .some(candidate => candidate.name === ns));
    assert.ok((await op('resolve-alias', {alias: 'consumer'})).candidates
      .some(candidate => candidate.ns === 'cider.consumer'));
    assert.equal(value(await evaluate('restored')), '24');
    assert.equal(value(await evaluate('validator')), 'true');
    assert.ok((await op('toggle-trace-var', {ns, sym: 'guarded'})).status.includes('error'));
    assert.equal(value(await evaluate('validate')), '[88 false]');
    await evaluate('watcher');
    assert.equal((await op('toggle-trace-var', {ns, sym: 'watched'}))['var-status'], 'untraced');
    assert.equal(value(await evaluate('observe')), '99');
    assert.deepEqual((await op('list-traced'))['traced-vars'], []);
    const cleared = state(await send('cider/undef-all', {ns: 'cider.consumer'}));
    assert.deepEqual(cleared['cider.consumer'], {aliases: {}, interns: {}, refers: {}});
    await op('undef-all', {ns});
    const temporary = state(await evaluate('temporary'));
    assert.ok(temporary['cider.retired'].interns.gone);
    assert.equal(temporary['cider.consumer'].aliases.retired, 'cider.retired');
    assert.equal(temporary['cider.consumer'].refers.gone, 'cider.retired/gone');
    assert.equal((await op('toggle-trace-ns', {ns: 'cider.retired'}))['ns-status'], 'traced');
    assert.deepEqual((await op('list-traced'))['traced-vars'], ['cider.retired/gone']);
    const removal = state(await evaluate('remove'));
    // Stock CIDER decodes [] as nil and merges the entry into its cache.
    assert.deepEqual(removal['cider.retired'], []);
    assert.deepEqual(removal['cider.consumer'], {aliases: {}, interns: {}, refers: {}});
    const traces = await op('list-traced');
    assert.deepEqual(traces['traced-vars'], []);
    assert.deepEqual(traces['traced-nses'], []);
    assert.equal((await op('untrace-all'))['untraced-count'], 0);
    const absent = await evaluate('absent');
    assert.equal(value(absent), 'nil');
    assert.equal(state(absent), undefined);
    assert.deepEqual(state(await evaluate('recreate'))['cider.retired'], {aliases: {}, interns: {}, refers: {}});
    assert.deepEqual(state(await evaluate('remove'))['cider.retired'], []);
    await evaluate('print-settings');
    assert.equal(value(await evaluate('print-value')), '^{:flag true} [# ...]');
    assert.equal(value(await send('eval', {code: code['print-value'],
      'nrepl.middleware.print/print': 'cider.nrepl.pprint/pr',
      'nrepl.middleware.print/options': {level: 2}})), '^{:flag true} [#:item{:key 1} ...]');
    await evaluate('print-duplicate');
    assert.equal(value(await evaluate('print-value')), '^{:flag true} [#:item{:key 1} 2]');
    assert.equal(value(await peer.request({op: 'eval', code: code['print-value']})), '[{:item/key 1} 2]');
    const pending = peer.send({op: 'cider/trace-subscribe', session});
    assert.ok((await peer.expect(pending))['cider/trace-subscribe']);
    await send('close');
    await peer.complete(pending);
  } finally {peer.close();}
}
