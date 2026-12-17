import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {waitFor} from '../repl-bridge-fixture.mjs';

// Use a disposable project on the live development server. Both worksheets
// must prefer the project's chess.js over the bundled example.
export async function checkProjectWorksheet({command, evaluate}, directory, url, form) {
  const cache = path.join(directory, 'node_modules', '.miricl');
  await fs.mkdir(cache, {recursive: true});
  const prepare = code => fs.writeFile(path.join(cache, 'miricl.js.gz'),
    gzipSync(JSON.stringify([{standalone: true, code, modules: [['chess.js', []]]}])));
  await prepare('throw "broken project dependency";');
  await command('Page.navigate', {url});
  await waitFor(() => evaluate('!!document.querySelector("#startup-panel[data-state=error]")'),
    'worksheet initialization failure', 60000);
  assert.match(await evaluate('document.querySelector("#startup-output").textContent'),
    /chess\.js.*broken project dependency/u);
  assert.ok(await evaluate('document.querySelector("#evaluate").disabled && ' +
    '!document.querySelector("[data-miricl-status]") && !/^[●○]/u.test(document.title)'));

  await prepare('export const projectAnswer = "local chess.js";');
  await evaluate('document.querySelector("#restart").click()');
  const ready = 'document.querySelector("#evaluate:enabled") !== null';
  await waitFor(() => evaluate(ready + ' && !!document.querySelector("[data-miricl-status=live]")'),
    'worksheet restart after repairing the project dependency', 60000);
  await evaluate(`document.querySelector("#source").value = ${JSON.stringify(form)};
    document.querySelector("#form").requestSubmit()`);
  await waitFor(() => evaluate(ready), 'reading the project export');
  assert.equal(await evaluate(`Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),
    node => node.textContent).join('').trim()`), '"local chess.js"');
}
