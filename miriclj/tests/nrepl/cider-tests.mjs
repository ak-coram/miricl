import assert from 'node:assert/strict';
import {connect, readForms} from './wire.mjs';

export async function ciderTests(port) {
  const {definitions, edited} = await readForms('cider-tests.clj');
  const ns = 'cider.jobs-test', file = '/src/cider/jobs_test.clj';
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const send = (op, fields = {}) => peer.request({session, op: 'cider/' + op, ...fields});
    await peer.request({session, op: 'load-file', 'file-path': file, file: definitions});
    const messages = await send('test', {ns, stream: 'true'});
    const {summary, results, locations} = messages.at(-1);
    assert.deepEqual(summary, {ns: 1, var: 2, test: 3, pass: 1, fail: 1, error: 1});
    const [failure, error] = results[ns].jobs;
    assert.equal(locations[ns].jobs.file, file);
    assert.equal(failure.context, 'order');
    assert.match(definitions.split('\n')[failure.line - 1], /wrong order/u);
    assert.match(failure.actual, /:last :first/u);
    assert.ok(messages.some(r => r['test-event']?.results?.some(x => x.error === error.error && x.type === 'error')));
    const site = {ns, var: 'jobs', index: error.index};
    const [cause] = await send('test-stacktrace', site);
    assert.ok(cause.stacktrace.some(frame => frame.fn === 'check-job' && frame.file === file));
    const [other] = await peer.request({op: 'cider/test-stacktrace', ...site});
    assert.ok(other.status.includes('no-error'));

    const query = {'ns-query': {exactly: [ns]}, 'include-meta-key': ['slow']};
    const [selected] = await send('test-var-query', {'var-query': query});
    assert.deepEqual(Object.keys(selected.results[ns]), ['jobs']);
    await peer.request({session, op: 'eval', ns, code: edited});
    const [retry] = await send('retest');
    assert.deepEqual(retry.summary, {ns: 1, var: 1, test: 1, pass: 1, fail: 0, error: 0});
    assert.ok((await send('test-stacktrace', site))[0].status.includes('no-error'));
    await peer.request({session, op: 'close'});
  } finally {peer.close();}
}
