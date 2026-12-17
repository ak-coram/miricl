import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {connect} from './wire.mjs';

export async function ciderStacktrace(port) {
  const file = new URL('cider-stacktrace.clj', import.meta.url);
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const op = 'cider/analyze-last-stacktrace';
    const result = await peer.request({op: 'load-file', session, 'file-path': file.pathname,
      file: await readFile(file, 'utf8')});
    const error = result.find(r => r.status?.includes('eval-error'));
    assert.equal(error?.ex, 'clojure.lang.RuntimeException', JSON.stringify(result));
    assert.equal(error['root-ex'], 'clojure.lang.Exception');
    const causes = await peer.request({op, session});
    assert.equal(causes.length, 3, JSON.stringify(causes));
    assert.deepEqual(causes[2].status, ['done']);
    assert.equal(causes[0].class, error.ex);
    assert.equal(causes[1].class, error['root-ex']);
    for (const frame of causes[0].stacktrace) assert.doesNotMatch(frame.fn, / /u);
    assert.match(causes[0].message, /outer failure/u);
    assert.match(causes[1].message, /inner failure/u);
    assert.equal(causes[0].phase, 'execution');
    for (const [fn, line] of [['problem', 3], ['caller', 5]]) {
      const frame = causes[0].stacktrace.find(f => f.fn === fn);
      assert.equal(frame?.ns, 'cider.diagnostic', JSON.stringify(causes));
      assert.equal(frame['file-url'], file.pathname);
      assert.equal(frame.line, line);
      assert.ok(frame.flags.includes('clj'));
    }
    assert.deepEqual((await peer.request({op}))[0].status, ['no-error', 'done']);
    await peer.request({op: 'close', session});
  } finally {peer.close();}
}
