// Exercise the actual isolated content script, including its private port.
import assert from 'node:assert/strict';
import {runInNewContext} from 'node:vm';
import {webInput} from '../nw/web-input.mjs';

function listeners() {
  const callbacks = new Set();
  return {
    addListener: fn => callbacks.add(fn),
    removeListener: fn => callbacks.delete(fn),
    emit: arg => {for (const fn of callbacks) fn(arg);},
  };
}
const runtime = {id: 'editor', onConnect: listeners()};
globalThis.chrome = {runtime};
const input = {focus() {document.activeElement = input;}};
const document = {getElementById: () => input};
const commands = [];

function createView() {
  let code;
  const guest = {
    ownerDocument: document,
    addContentScripts(scripts) {code = scripts[0].js.code;},
    focus() {document.activeElement = guest;},
  };
  const handle = {};
  const close = webInput(guest, handle, (kind, key) => commands.push([kind, key]),
    url => commands.push(['background', url]));
  handle.inputBindings(['C-q', 'C-x', 'M-x', 'C-s', '<f5>'], true);

  function navigate(sender = {id: runtime.id, frameId: 0}) {
    let port;
    const events = {};
    const window = {addEventListener: (type, fn) => {events[type] = fn;}};
    function connect({name}) {
      const onMessage = listeners();
      port = {name, sender, onMessage: listeners(), onDisconnect: listeners(),
        postMessage: value => onMessage.emit(value), disconnect: () => port.onDisconnect.emit()};
      return {onMessage, postMessage: key => port.onMessage.emit(key)};
    }
    runInNewContext(code, {window, chrome: {runtime: {connect}}});
    runtime.onConnect.emit(port);
    return {
      port,
      click(button, isTrusted, protocol = 'https:') {
        let prevented = false;
        events.auxclick({button, isTrusted, cancelable: true, preventDefault() {prevented = true;},
          composedPath: () => [{}, {matches: () => true, protocol, href: protocol + '//example.org/next'}]});
        return prevented;
      },
      key(key, options) {
        let stopped = false, prevented = false;
        events.keydown({key, isTrusted: true, cancelable: true, ...options,
          preventDefault() {prevented = true;}, stopImmediatePropagation() {stopped = true;}});
        assert.equal(stopped, prevented);
        return stopped;
      },
    };
  }
  return {guest, handle, navigate, close};
}

const first = createView(), second = createView();
const ctrl = {ctrlKey: true};
try {
  first.handle.inputState(true);
  const one = first.navigate(), two = second.navigate();
  assert.equal(document.activeElement, first.guest);
  assert.equal(one.click(0, true), false);
  assert.equal(one.click(1, false), false);
  assert.equal(one.click(1, true, 'file:'), false);
  assert.equal(one.click(1, true), true);
  assert.deepEqual(commands.splice(0), [['background', 'https://example.org/next']]);
  assert.equal(one.key('a'), false);
  assert.equal(one.key('v', ctrl), false);
  assert.equal(one.key('x', {...ctrl, isTrusted: false}), false);
  assert.equal(one.key('x', {...ctrl, isComposing: true}), false);
  assert.equal(one.key('q', ctrl), true);
  assert.equal(one.key('Control'), false);
  assert.equal(one.key('x', ctrl), false);
  assert.deepEqual(commands, []);
  assert.equal(one.key('x', ctrl), true);
  // A fast second stroke can arrive before Chromium has moved focus.
  assert.equal(one.key('o'), true);
  assert.deepEqual(commands.splice(0), [['key', 'C-x'], ['key', 'o']]);
  assert.equal(document.activeElement, input);
  first.handle.inputState(false);
  second.handle.inputState(true);
  assert.equal(document.activeElement, second.guest);
  one.port.onMessage.emit('C-s');
  const other = second.navigate({id: 'other', frameId: 0});
  other.port.onMessage.emit('C-s');
  assert.deepEqual(commands, []);
  assert.equal(two.key('x', {altKey: true}), true);
  assert.deepEqual(commands.splice(0), [['key', 'M-x']]);
  const next = second.navigate();
  two.port.onMessage.emit('C-s');
  assert.equal(next.key('F5'), true);
  assert.deepEqual(commands.splice(0), [['key', '<f5>']]);
  second.handle.inputBindings(['C-g'], false);
  assert.equal(next.key('q', ctrl), false);
  assert.equal(next.key('x', ctrl), false);
  assert.equal(next.key('g', ctrl), true);
  assert.deepEqual(commands.splice(0), [['key', 'C-g']]);
  second.close();
  next.port.onMessage.emit('C-s');
  assert.deepEqual(commands, []);
  assert.equal(document.activeElement, input);
} finally {
  second.close();
  first.close();
  delete globalThis.chrome;
}
console.log('Webview keyboard precedence, quoting, direct input and guest isolation passed.');
