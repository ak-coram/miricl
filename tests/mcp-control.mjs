// Exercise transport boundaries without using a real editor or a browser.
import assert from 'node:assert/strict';
import {openControl} from '../mcp/browser-control.mjs';

const origin = 'http://127.0.0.1:8000';
let state;
const control = await openControl({origin, onBrowser: current => {state = current;}});
function post(message, options = {}) {
  return fetch(control.endpoint, {method: 'POST', headers: {origin}, body: JSON.stringify(message), ...options});
}
const hello = {type: 'connect', title: 'Test', path: '/dev.html', language: 'common-lisp'};
async function page(options = {}) {
  const controller = new AbortController();
  const response = await post({...hello, ...options}, {signal: controller.signal});
  assert(response.ok);
  const browserId = response.headers.get('X-Miricl-Browser');
  assert.equal(browserId, state.id);
  assert.equal(state.state, 'connected');
  const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
  let rest = '';
  async function command() {
    while (!rest.includes('\n')) {
      const {done, value} = await reader.read();
      assert(!done);
      rest += value;
    }
    const offset = rest.indexOf('\n');
    const data = JSON.parse(rest.slice(0, offset));
    rest = rest.slice(offset + 1);
    assert.equal(data.browserId, browserId);
    return data;
  }
  return {browserId, command, close: () => controller.abort()};
}

try {
  assert.equal(state.state, 'waiting');
  assert.equal((await post(hello, {headers: {origin: 'http://localhost:9000'}})).status, 403);
  assert.equal((await post(hello, {body: '{'})).status, 400);
  const first = await page();
  assert.equal((await post(hello)).status, 409);
  const {browserId} = first;
  const receipt = control.evaluate('', 'test.lisp', 'original', browserId);
  const {id} = await first.command();
  assert.equal(id, 'original');
  const reply = {type: 'result', browserId, id, result: {output: 'λ\n', id: 'foreign', pending: true}};
  for (const extra of [{browserId: 'stale'}, {id: 'stale'}, {result: {output: []}}])
    assert(!(await post({...reply, ...extra})).ok);
  assert((await post(reply)).ok);
  assert.deepEqual(await receipt, {browserId, output: 'λ\n'});
  assert.equal((await post(reply)).status, 409);

  const lost = control.evaluate('', undefined, 'interrupted', browserId);
  await first.command();
  first.close();
  assert.match((await lost).error, /outcome unknown/i);
  assert.equal(state.state, 'waiting');
  const next = await page();
  assert.notEqual(next.browserId, browserId);
  assert((await control.evaluate('', undefined, 'late', browserId)).error);
  const reload = control.reload('reload', next.browserId);
  const {token} = await next.command();
  assert.equal((await post({...hello, token: 'wrong'})).status, 409);
  const replacement = await page({token});
  assert.equal((await reload).browserId, replacement.browserId);
  const pending = control.reload('final', replacement.browserId);
  await replacement.command();
  control.drain();
  assert.match((await pending).error, /outcome unknown/i);
  console.log('Browser connection, request identity, recovery and draining passed.');
} finally {await control.close();}
