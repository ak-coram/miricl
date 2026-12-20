// Exercise the offline worksheet, its real blob worker and CL:INSPECT.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {pathToFileURL} from 'node:url';
import {openBrowser} from './editor-browser.mjs';

const file = pathToFileURL(process.argv[2] ?? 'miricl.html').href;
const parts = (await readFile(new URL('./fixtures/browser-inspector.lisp', import.meta.url), 'utf8'))
  .split(/^;;; ([-a-z]+)\r?\n/mu);
const programs = new Map();
for (let i = 1; i < parts.length; i += 2) programs.set(parts[i], parts[i + 1].trim());
programs.set('debug', await readFile(new URL('./fixtures/js-debugger.lisp', import.meta.url), 'utf8'));
const browser = await openBrowser();
try {
  const page = await browser.open('about:blank');
  await page.command('Network.enable');
  await page.command('Network.emulateNetworkConditions',
    {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
  await page.command('Page.navigate', {url: file});

  const ready = 'document.querySelector("#evaluate:enabled") && !document.getElementById("inspector").open';
  const inspector = 'document.querySelector("#inspector[open]:not([aria-busy])")';
  const click = selector => page.evaluate(`document.querySelector(${JSON.stringify(selector)}).click()`);
  const submit = name => page.evaluate(`document.getElementById("source").value = ${JSON.stringify(programs.get(name))};
    document.getElementById("form").requestSubmit()`);
  const command = name => page.evaluate(`document.getElementById("inspect-command").value = ${JSON.stringify(programs.get(name))};
    document.getElementById("inspect-form").requestSubmit()`);
  const contains = (text, id = 'inspect-header') => page.wait(`${inspector} &&
    document.getElementById("${id}").textContent.includes(${JSON.stringify(text)})`);
  const row = text => `[...document.querySelectorAll('#inspect-rows .part')].find(
    button => button.textContent.includes(${JSON.stringify(text)}))`;
  const select = text => page.evaluate(`${row(text)}.click()`);
  const output = () => page.evaluate(`Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),
    node => node.textContent).join('\\n')`);
  async function key(key, windowsVirtualKeyCode) {
    for (const type of ['keyDown', 'keyUp'])
      await page.command('Input.dispatchKeyEvent', {type, key, windowsVirtualKeyCode,
        ...(type === 'keyDown' && key === 'Enter' ? {text: '\r'} : {})});
  }

  await page.wait(ready);
  await submit('inspect');
  await contains('JS:VALUE Object', 'inspect-rows');
  await key('ArrowDown', 40);
  assert.match(await page.evaluate('document.activeElement.textContent'), /JS:VALUE Object/u);
  await key('Enter', 13);
  await contains('JS Object');
  assert.ok(await page.evaluate(`${row('email')}.disabled`));
  await command('accessor');
  await contains('no readable value', 'inspect-message');
  await command('missing');
  await contains('No such', 'inspect-message');
  await click('#inspect-rows .key');
  await contains('JS Symbol');
  await click('#inspect-up');
  await contains('JS Object');
  await command('nested');
  await contains('nested inspection');
  await key('Escape', 27);
  await contains('JS Object');

  // Select the old array after replacing the live property. Refresh must
  // observe the replacement without having invoked the accessor.
  await command('replace');
  await contains('REPLACED', 'inspect-message');
  await select('names');
  await contains('JS Array(1000)');
  await contains('<em>first</em>', 'inspect-rows');
  assert.equal(await page.evaluate('document.querySelector("#inspect-rows em") === null'), true);
  await click('#inspect-next');
  await page.wait(`${inspector} && !document.getElementById("inspect-prev").disabled`);
  assert.equal(await page.evaluate(`Boolean(${row('first')})`), false);
  await select('later');
  await contains('JS String');
  await contains('later');
  await click('#inspect-up');
  await contains('JS Array(1000)');
  await click('#inspect-prev');
  await contains('<em>first</em>', 'inspect-rows');
  await click('#inspect-up');
  await contains('JS Object');
  await click('#inspect-refresh');
  await contains('Array(1)', 'inspect-rows');
  await select('names');
  await contains('replacement', 'inspect-rows');
  await click('#inspect-up');
  await contains('JS Object');
  await click('#inspect-up');
  await contains('UNTOUCHED', 'inspect-rows');
  await command('edit');
  await contains('EDITED', 'inspect-rows');
  await click('#inspect-quit');
  await page.wait(ready);
  assert.match(await output(), /:INSPECTION-FINISHED/u);
  await submit('after');
  await page.wait(ready);
  assert.match(await output(), /\b42\b/u);

  // Select a binding on the paused thread. Closing the second dialog
  // must return to the same frame and preserve its evaluation history.
  await submit('debug');
  const stopped = 'document.querySelector("#debugger[open] #debug-evaluate:enabled")';
  const local = '[...document.querySelectorAll("#debug-locals button")].find(b => b.title === "Inspect OBJ")';
  await page.wait(`${stopped} && ${local}`);
  const evaluate = async (name, pattern) => {
    await page.evaluate(`document.getElementById("debug-expression").value = ${JSON.stringify(programs.get(name))}`);
    await click('#debug-evaluate');
    await page.wait(`${stopped} && document.getElementById("debug-result").textContent.includes(${JSON.stringify(pattern)})`);
  };
  const frame = await page.evaluate('document.getElementById("debug-frame").value');
  assert.match(await page.evaluate(`${local}.textContent`), /OBJ = #<JS:VALUE Object>/u);
  await evaluate('bare', '#<JS:VALUE Object>');
  assert.doesNotMatch(await page.evaluate('document.getElementById("debug-result").textContent'), /only-on-demand/u);
  await page.evaluate(`${local}.click()`);
  await contains('only-on-demand', 'inspect-rows');
  await select('detail');
  await contains('JS String');
  await click('#inspect-quit');
  await page.wait(`${stopped} && !document.getElementById("inspector").open`);
  assert.equal(await page.evaluate('document.getElementById("debug-frame").value'), frame);
  await evaluate('pretty', 'only-on-demand');
  await evaluate('still-live', ':STILL-LIVE');
  assert.match(await page.evaluate('document.getElementById("debug-result").textContent'), /#<JS:VALUE Object>/u);
  await page.evaluate('[...document.querySelectorAll("#debug-restarts button")].find(b => b.textContent.includes("CONTINUE")).click()');
  await page.wait(ready);
  assert.match(await output(), /\bT\b/u);

  await page.command('Emulation.setDeviceMetricsOverride', {width: 360, height: 640, deviceScaleFactor: 1, mobile: true});
  await click('[data-example="inspection"]');
  await click('#evaluate');
  await contains('Kőbánya-Kispest', 'inspect-rows');
  assert.ok(await page.evaluate(`['inspector', 'inspect-page'].every(id => {
    const node = document.getElementById(id);
    return node.scrollWidth <= node.clientWidth;
  })`));
  await select('departures');
  await contains('JS Array(2)');
  await key('Escape', 27);
  await page.wait(ready);
  await page.command('Emulation.clearDeviceMetricsOverride');
  assert.match(await output(), /#<JS:VALUE Object>.*Kőbánya-Kispest.*Cegléd.*Szolnok/su);
  assert.match(await output(), /Lisp report\n\(:BOARD\n +#<JS:VALUE.*:STATUS :ON-TIME\).*JavaScript graph\n#<JS:VALUE/su);
  assert.doesNotMatch(await output(), /Inspect \(|Inspect>/u);

  await page.close();
  assert.deepEqual(browser.errors, []);
  console.log('Offline worksheet inspector passed.');
} finally { await browser.close(); }
