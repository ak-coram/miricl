// Exercise the real blob worker offline and against a local project.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {openBrowser} from './editor-browser.mjs';
import {checkOrangutan} from './helpers/chess-example.mjs';
import {checkProjectWorksheet} from './helpers/worksheet-project.mjs';
import {startHost, testPorts} from './repl-bridge-fixture.mjs';

const file = path.resolve(process.argv[2] ?? 'miricl.html');
const browser = await openBrowser();
try {
  const page = await browser.open('about:blank');
  await page.command('Network.enable');
  await page.command('Network.emulateNetworkConditions',
    {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
  await page.command('Page.navigate', {url: pathToFileURL(file).href});
  const ready = 'document.querySelector("#evaluate:enabled") !== null';
  await page.wait(ready);
  const opening = await page.evaluate(`document.querySelector('[data-example="chess"]').click();
    document.querySelector('#source').value`);
  assert.ok(opening.includes('"Nf6"'));
  for (const move of ['Nf6', 'Nc6']) {
    const source = opening.replace('"Nf6"', JSON.stringify(move));
    await page.evaluate(`document.querySelector('#source').value = ${JSON.stringify(source)};
      document.querySelector('#form').requestSubmit()`);
    await page.wait(ready);
    checkOrangutan(await page.evaluate(`Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),
      node => node.textContent).join('\\n')`), move);
  }
  await page.close();
  console.log('Offline chess.js worksheet and edited opening passed.');
  const project = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-worksheet-'));
  let host;
  try {
    await fs.copyFile(file, path.join(project, 'index.html'));
    host = await startHost('node', path.join(path.dirname(file), 'miricl-repl.wasm'), 'dev-server', project);
    await checkProjectWorksheet(await browser.open('about:blank'), project,
      `http://127.0.0.1:${testPorts.http}/index.html?dev=${testPorts.websocket}`,
      '(js:from-js (js:module-export "chess.js" "projectAnswer"))');
    console.log('Worksheet project dependency failure, restart and override passed.');
  } finally {
    await host?.close();
    await fs.rm(project, {recursive: true, force: true});
  }
  assert.deepEqual(browser.errors, []);
} finally { await browser.close(); }
