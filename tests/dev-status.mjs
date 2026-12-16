// Exercise two real tabs against the shared relay and the image's embedded adapter.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {openBrowser} from './editor-browser.mjs';
import {startHost, createWebapp, testPorts} from './repl-bridge-fixture.mjs';

const [image = 'miricl.wasm', binary = 'miricl-repl.wasm', runtime = 'node'] = process.argv.slice(2);
const directory = await createWebapp(image);
const origin = 'http://127.0.0.1:' + testPorts.http + '/';
const label = 'document.querySelector("[data-miricl-status]")';
let host, browser;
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
  const live = await open('?dev');
  await live.wait(label + '?.dataset.miriclStatus === "live"');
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
  const waiting = await open('?dev');
  await waiting.wait('statuses.includes("disconnected")');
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
  for (const [mode, title] of [['off', 'User webapp'], ['title', '● User webapp']]) {
    const page = await open('?dev&indicator=' + mode);
    await page.wait('statuses.includes("connected")');
    assert.deepEqual(await page.evaluate('[document.title, !!' + label + ']'), [title, false]);
    await page.close();
  }
  assert.deepEqual(browser.errors, []);
  console.log(runtime + ' bridge tab ownership and development indicator passed.');
} finally {
  await browser?.close();
  await host?.close();
  await fs.rm(directory, {force: true, recursive: true});
}
