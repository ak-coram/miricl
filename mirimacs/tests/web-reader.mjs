import assert from 'node:assert/strict';
import {webReader, webURL} from '../web-reader.mjs';
import {webViews} from '../nw/webview.mjs';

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

// Keep identities distinct even for two live pages at the same address.
const guests = new Set(), events = [];
let inspected;
const {webHost, draw} = webViews({
  getElementById() {return {append(guest) {guests.add(guest);}};},
  createElement() {
    const guest = new EventTarget();
    return Object.assign(guest, {
      style: {},
      request: {onBeforeRequest: {addListener(check) {guest.before = check;}}},
      remove() {guests.delete(guest);},
      emit(name, fields) {guest.dispatchEvent(Object.assign(new Event(name), fields));},
      showDevTools(show) {if (show) inspected = guest;},
      find(_query, _options, complete) {guest.complete = complete;},
    });
  },
}, (guest, handle) => {handle.inputState = value => {guest.active = value;};});
const desktop = webHost({enqueue: work => queue.push(work)});
const left = desktop.open((...data) => events.push(data)), right = desktop.open(() => {});
const [a, b] = guests;
assert.throws(() => left.navigate('file:///etc/hosts'), TypeError);
assert.ok(a.before({url: 'file:///etc/hosts'}).cancel);
left.navigate(address);
right.navigate(address);
for (const guest of guests) {
  assert.equal(guest.src, address);
  assert.ok(!guest.allownw);
  guest.emit('loadcommit', {isTopLevel: true, url: address});
}
assert.ok(right.openDevTools());
assert.equal(inspected, b);
assert.ok(left.openDevTools());
assert.equal(inspected, a);
draw({
  frame: {x: 40, y: 0, width: 40, height: 24, webView: right, webInput: true,
    windows: [{x: 0, y: 0, width: 40, height: 24, webView: left}]},
  view: {columns: 80, screen: Array(25)}, cell: {width: 8, height: 16},
});
assert.ok(!a.active && b.active);
assert.equal(a.style.width, 39 * 8 + 'px', 'leave the window divider visible');
assert.equal(b.style.height, 23 * 16 + 'px', 'leave the mode line visible');
assert.equal(b.style.left, 40 * 8 + 'px');
const pending = left.find('example', false, false);
left.close();
assert.ok((await pending).canceled);
a.complete({numberOfMatches: 1});
assert.ok(!guests.has(a) && guests.has(b));
assert.ok(!left.openDevTools());
while (queue.length) await queue.shift()();
assert.deepEqual(events, [], 'queued navigation resurrected a disposed guest');
b.emit('loadstart', {isTopLevel: false, url: 'about:blank'});
assert.ok(guests.has(b));
b.emit('loadstart', {isTopLevel: true, url: 'about:blank'});
assert.ok(!guests.has(b));
desktop.close();
console.log('Live webview target identity, layout, navigation and teardown passed.');
