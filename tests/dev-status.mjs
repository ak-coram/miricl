// Exercise two real tabs against the shared relay and the image's embedded adapter.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {gzipSync} from 'node:zlib';
import {openBrowser} from './editor-browser.mjs';
import {connectTerminal, startHost, createWebapp, testPorts, waitFor} from './repl-bridge-fixture.mjs';

const [image = 'miricl.wasm', binary = 'miricl-repl.wasm', runtime = 'node'] = process.argv.slice(2);
const directory = await createWebapp(image);
const origin = 'http://127.0.0.1:' + testPorts.http + '/';
const label = 'document.querySelector("[data-miricl-status]")';
let host, browser, terminal;
try {
  host = await startHost(runtime, binary, 'dev-server+repl-bridge', directory);
  browser = await openBrowser();
  const open = async query => {
    const page = await browser.open(origin + query);
    await page.wait('globalThis.ready');
    return page;
  };
  const ordinary = await open('');
  assert.deepEqual(await ordinary.evaluate('[document.title, !!' + label + ', statuses]'), ['User webapp', false, []]);
  await ordinary.close();
  // Neither terminal interprets input without a browser. Wait for each
  // discard so the two halves of the keyword arrive in separate reads.
  terminal = await connectTerminal();
  for (const [peer, input] of [[host, host.child.stdin], [terminal, terminal.socket]]) {
    for (const fragment of [':qu', 'it\n', '(miricl:quit)\n', '(miricl:exit)\n']) {
      const start = peer.output.length;
      input.write(fragment);
      await waitFor(() => peer.output.slice(start).includes('input discarded'), 'offline input discarded');
    }
  }
  host.child.stdin.end(); // The server and TCP terminal stay available.
  const modules = page => page.evaluate('app.evaluate("(js:modules)").output');
  const live = await open('?dev&modules');
  await live.wait(label + '?.dataset.miriclStatus === "live"');
  await terminal.ready();
  assert.match(await terminal.send(':quit'), /:QUIT/u);
  assert.match(await terminal.send('(eq * :quit)'), /\bT\b/u);
  assert.match(await terminal.send(':exit'), /:EXIT/u);
  assert.equal(await modules(live), 'NIL\n');
  await live.evaluate('document.body.style.backgroundColor = "#17212b"');
  const fill = 'getComputedStyle(' + label + ').backgroundColor';
  assert.equal(await live.evaluate(fill), 'rgb(0, 255, 0)');
  assert.equal(await live.evaluate('document.title'), '● User webapp');
  assert.equal(await live.evaluate(label + '.textContent'), '●');
  await live.evaluate('document.title = "Renamed"');
  await live.wait('document.title === "● Renamed"');
  await live.evaluate(`document.body.style.height = "300vh";
    document.getElementById("counter").style.cssText =
      "position:fixed;bottom:0;left:0;width:120px;height:50px";
    scrollTo(0,200);`);
  const {x, y} = await live.evaluate(`(() => {
    const e=${label}, r=e.getBoundingClientRect();
    if (getComputedStyle(e).position !== 'fixed' || r.x < 0 || r.x > 20 ||
        r.bottom > innerHeight || r.bottom < innerHeight-20 || !scrollY)
      throw Error("Status label must stay in the bottom left after scrolling");
    return {x:r.x+r.width/2,y:r.y+r.height/2};
  })()`);
  const mouse = (type, options = {}) => live.command('Input.dispatchMouseEvent', {type, x, y, ...options});
  await mouse('mouseMoved');
  await live.wait('getComputedStyle(' + label + ').opacity === "0"');
  await mouse('mousePressed', {button: 'left', buttons: 1, clickCount: 1});
  await mouse('mouseReleased', {button: 'left', clickCount: 1});
  await live.wait('document.getElementById("value").value === "42"');
  await mouse('mouseMoved', {x: 240, y: 120});
  await live.wait('getComputedStyle(' + label + ').opacity === "1"');
  // The next tab should see local dependencies prepared while the first
  // one was open. The live VM continues with its original registry.
  const code = await fs.readFile(new URL('./fixtures/js-module-graph.mjs', import.meta.url), 'utf8');
  const output = directory + '/deps';
  await fs.mkdir(output, {recursive: true});
  await fs.writeFile(output + '/@entries-modules.js.gz', gzipSync(JSON.stringify([{code,
    modules: [['clock', ['reading']], ['watch', ['clock']]]}])));
  const waiting = await open('?dev&modules');
  await waiting.wait('statuses.includes("disconnected")');
  assert.equal(await modules(waiting), '("clock" "watch")\n');
  assert.equal(await modules(live), 'NIL\n');
  assert.equal(await waiting.evaluate('document.title'), '○ User webapp');
  assert.equal(await waiting.evaluate(label + '.textContent'), '○');
  assert.equal(await waiting.evaluate(label + '.dataset.miriclStatus'), 'waiting');
  assert.notEqual(await waiting.evaluate(fill), await live.evaluate(fill));
  assert.equal(await live.evaluate('app.dev.state'), 'connected');
  await live.evaluate('app.close()');
  assert.deepEqual(await live.evaluate('[document.title, !!' + label + ']'), ['Renamed', false]);
  await waiting.wait('document.title === "● User webapp"');
  assert.equal(await waiting.evaluate(fill), 'rgb(0, 255, 0)');
  assert.equal(await waiting.evaluate('document.getElementById("value").value'), '41');
  await live.close();
  await waiting.close();
  const checkIndicator = async (mode, title) => {
    const page = await open('?dev&indicator=' + mode);
    await page.wait('statuses.includes("connected")');
    assert.equal(await modules(page), 'NIL\n');
    assert.deepEqual(await page.evaluate('[document.title, !!' + label + ']'), [title, false]);
    return page;
  };
  const hidden = await checkIndicator('off&modules&no-filesystem', 'User webapp');
  await hidden.close();
  const titled = await checkIndicator('title', '● User webapp');
  // The bridge closes successfully. The page retains its Lisp image.
  await terminal.ready();
  terminal.socket.write('(miricl:exit 23)\n');
  await host.waitForExit();
  assert.deepEqual(await titled.evaluate('[statuses.at(-1), document.title]'), ['closed', 'User webapp']);
  assert.equal(await titled.evaluate('app.evaluateAsync("*app-count*").then(r => r.output.trim())'), '41');
  await titled.close();
  assert.deepEqual(browser.errors, []);
  console.log(runtime + ' bridge tab ownership and development indicator passed.');
} finally {
  terminal?.socket.destroy();
  await browser?.close();
  await host?.close();
  await fs.rm(directory, {force: true, recursive: true});
}
