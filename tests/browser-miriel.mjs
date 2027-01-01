// Check the worksheet distribution and exercise the offline compiler and LSP worker.
import assert from 'node:assert/strict';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {inlineLoaderSource} from '../scripts/build-adapter.mjs';
import {publishedGzip} from '../scripts/wasm-size.mjs';
import {openBrowser} from './editor-browser.mjs';

const file = process.argv[2] ?? 'repl/build/miriel.html';
const site = 'build/miriel/site';
{
  const {assets, assetVersion} = JSON.parse(await readFile(site + '/build.json', 'utf8'));
  const compressed = async name => publishedGzip(site + '/' + name + '.gz',
    await readFile(site + '/' + name)).toString('base64');
  const payloads = async page => {
    const scripts = (await readFile(page, 'utf8'))
      .matchAll(/<script\b[^>]*\bid="miricl-(wasm|lsp)"[^>]*>([^<]*)<\/script>/gu);
    return Object.fromEntries(Array.from(scripts, ([, key, value]) => [key, value]));
  };
  const hosted = await payloads(site + '/index.html'), offline = await payloads(file);
  assert.ok(assets.includes('miriel.wasm.gz') && !assets.includes('miriel.wasm'));
  assert.equal(hosted.wasm, './miriel.wasm.gz?v=' + assetVersion);
  assert.ok(offline.wasm === await compressed('miriel.wasm'), 'Offline worksheet must embed the hosted gzip image');
  const library = await compressed('miriel-lsp.wasm');
  assert.ok(offline.lsp === library && hosted.lsp === library, 'Both worksheets must embed the published gzip LSP');
}
const browser = await openBrowser();
const source = 'document.getElementById("source")';
const ready = source + '?.dataset.lsp === "ready" && !document.getElementById("evaluate").disabled';
try {
  const page = await browser.open('about:blank');
  const {command, evaluate: js, wait} = page;
  // A top-level form runs during the Node build. The function containing
  // the same macro must instead dispatch on the destination VM's host.
  const vm = await loadMiricl(site + '/miriel.wasm', {target: 'browser,node'});
  try {
    await vm.evaluateElisp(await readFile(new URL('../miriel/tests/targets.el', import.meta.url), 'utf8'));
    const processCheck = await readFile(new URL('../miriel/tests/process.unavailable.el', import.meta.url), 'utf8');
    const bytes = Buffer.from(vm.saveImage()).toString('base64');
    const [platform, unavailable] = await js((await inlineLoaderSource()) + `
      (async () => {
        const vm = await loadMiricl(Uint8Array.fromBase64("${bytes}"));
        try {return [(await vm.evaluateElisp('(list (on-load) (dispatch-request "/"))')).value,
          (await vm.evaluateElisp(${JSON.stringify(processCheck)})).value];}
        finally {vm.close();}
      })()`);
    assert.equal(platform, '(server (web "/"))');
    assert.match(unavailable, /Subprocesses/u);
  } finally {vm.close();}
  await command('Network.enable');
  await command('Network.emulateNetworkConditions',
    {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
  await command('Page.navigate', {url: pathToFileURL(path.resolve(file)).href});
  const example = name => js('document.querySelector(\'[data-example="' + name + '"]\').click()');
  const run = async (mode, expected) => {
    await js('document.getElementById("mode").value = ' + JSON.stringify(mode) + '; document.getElementById("evaluate").click()');
    if (mode === 'step') {
      await wait('document.getElementById("debugger").open && !document.getElementById("debug-steps").hidden');
      assert.match(await js('document.querySelector("label[for=debug-expression]").textContent'), /Emacs Lisp/u);
      await js('document.getElementById("debug-expression").value = "(1+ 41)"; document.getElementById("debug-evaluate").click()');
      await wait('document.querySelector("#debug-result pre:last-child")?.textContent === "42"');
      await js('document.querySelector("[data-debug=resume]").click()');
      // The definition and its call each start a new top-level form.
      await wait('document.getElementById("debug-condition").textContent.includes("(seats 8)")');
      await js('document.querySelector("[data-debug=resume]").click()');
    }
    await wait('document.querySelector("#history li:last-child .entry-time") && ' + ready);
    const value = await js('document.querySelector("#history li:last-child .result")?.textContent');
    assert.equal(value, expected, await js('document.querySelector("#history li:last-child").textContent'));
  };
  try {
    await wait(ready);
    assert.equal(await js(source + '.value'), '');
    await example('triangles');
    await wait('document.querySelector("#source .cm-foldGutter [title=\\"Fold line\\"]")');
    await run('native', '36');
    await run('step', '36');
    await example('macro');
    await run('hir', '42');
    for (const [name, mode, expected] of [
      ['symbols', 'native', '(12 8 3 credits)'],
      ['obarray', 'hir', '("Ada" 2 nil)'],
      ['hooks', 'native', '"Draft: NEW ARRIVALS"'],
      ['loop', 'hir', '"BCDFGHJKLMNPQRSTVWXYZ"'],
      ['conditions', 'native', '((remaining 4) (short 3) (remaining 0))'],
      ['matching', 'hir', '15'],
      ['classes', 'native', '(6 11 15)'],
      ['host', 'native', '(:browser worker t)'],
      ['callbacks', 'native', '42'],
      ['response', 'hir', '"Oslo reported 7 °C"'],
      ['urls', 'native', '("example.org" invalid-url "shop.example.net")'],
    ]) {
      await example(name);
      await run(mode, expected);
    }
    await example('scope');
    await run('hir', '(11 11)');
    // Selecting only the body must keep the dialect of its parent file.
    await js('((s) => {s.value = s.value.replace("binding: t", "binding: nil");' +
      's.setSelectionRange(s.value.indexOf("(let"), s.value.length);})(' + source + ')');
    await run('native', '(21 10)');
    await example('arity');
    await wait('document.querySelector("#source .cm-lintRange-error")?.textContent === "tickets"');
    await js(source + '.value = ' + source + '.value.replace("tickets 6)", "tickets 6 7)")');
    await wait('!document.querySelector("#source .cm-lintRange")');
    await run('hir', '42');
    await js(source + '.value = "(ticke"; ' + source + '.focus()');
    await wait('!!document.querySelector("#source .cm-lintRange")');
    for (const type of ['keyDown', 'keyUp'])
      await command('Input.dispatchKeyEvent', {type, key: ' ', code: 'Space', windowsVirtualKeyCode: 32, modifiers: 2});
    await wait('document.querySelector(".cm-tooltip-autocomplete")?.textContent.includes("tickets")');
    assert.deepEqual(browser.errors, []);
    console.log('miriel offline gallery, HIR debugger, native evaluation, JavaScript callbacks, promises, binding modes and LSP passed.');
  } catch (error) {
    console.error(await js('({status: document.querySelector("#status")?.textContent, startup: document.querySelector("#startup-output")?.textContent, history: document.querySelector("#history li:last-child")?.textContent, debugger: document.querySelector("#debug-condition")?.textContent})'));
    throw error;
  }
} finally { await browser.close(); }
