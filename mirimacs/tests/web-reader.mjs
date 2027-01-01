import assert from 'node:assert/strict';
import {webReader, webURL} from '../web-reader.mjs';

const address = 'https://example.org/doc';
const queue = [];
let options, reply, opened, result;
const reader = webReader({
  enqueue: work => queue.push(work),
  external: url => {opened = url;},
  project: (text, url) => ({title: url, tree: ['body', false, text]}),
});
for (const url of ['file:///tmp/test', 'data:,text', 'javascript:void(0)', '//example.org/',
  'https://user@example.org/', 'https://example.org/\n', 'http://example.org\\foo']) {
  assert.throws(() => webURL(url), TypeError);
  assert.throws(() => reader.external(url), TypeError);
}
assert.equal(opened, undefined);
reader.external(address);
assert.equal(opened, address);

const fetch = globalThis.fetch;
globalThis.fetch = async (url, opts) => {
  assert.equal(url, address);
  options = opts;
  return reply;
};
async function load(response) {
  reply = response;
  result = undefined;
  const stop = reader.load(address, (...args) => {result = args;});
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(queue.length, 1);
  assert.equal(result, undefined);
  return stop;
}
try {
  await load(new Response('<p>ok</p>', {headers: {'content-type': 'text/html; charset=UTF-8'}}));
  assert.equal(options.credentials, 'omit');
  assert.equal(options.referrerPolicy, 'no-referrer');
  assert.equal(options.redirect, 'error');
  await queue.shift()();
  assert.deepEqual(result, [address, address, ['body', false, '<p>ok</p>'], false]);
  await load(new Response('λ'));
  await queue.shift()();
  assert.deepEqual(result, [address, '', ['body', false, ['pre', false, 'λ']], false]);
  await load(new Response('error', {status: 404}));
  await queue.shift()();
  assert.equal(result[3], 'HTTP 404');
  await load(new Response('data', {headers: {'content-type': 'application/octet-stream'}}));
  await queue.shift()();
  assert.match(result[3], /HTML or plain text/u);
  for (const close of [false, true]) {
    const cancel = await load(new Response('late'));
    if (close) reader.close();
    else cancel();
    assert.ok(options.signal.aborted);
    await queue.shift()();
    assert.equal(result, undefined);
  }
} finally {
  reader.close();
  globalThis.fetch = fetch;
}
console.log('Reader URL checks, fetch policy, response types and cancellation passed.');
