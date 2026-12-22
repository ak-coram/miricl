// CHROMIUM=chromium node tests/browser-quil.mjs [build/quil/site/index.html]
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import http from 'node:http';
import path from 'node:path';
import {openBrowser} from './editor-browser.mjs';

// Serve the published files at the Pages subpath. No API is available.
const html = path.resolve(process.argv[2] ?? 'build/quil/site/index.html');
await fs.access(html);
const root = path.dirname(html);
const prefix = '/miricl/quil/';
const files = new Set(await fs.readdir(root));
const types = {'.html': 'text/html', '.css': 'text/css', '.mjs': 'text/javascript',
  '.js': 'text/javascript', '.wasm': 'application/wasm', '.json': 'application/json'};
const server = http.createServer(async (request, response) => {
  const {pathname} = new URL(request.url, 'http://localhost');
  const name = pathname.slice(prefix.length) || path.basename(html);
  if (request.method !== 'GET' || !pathname.startsWith(prefix) || !files.has(name))
    return response.writeHead(404).end();
  try {
    const bytes = await fs.readFile(path.join(root, name));
    response.writeHead(200, {
      'Content-Type': types[path.extname(name)] ?? 'application/octet-stream',
      'Content-Security-Policy': "connect-src 'self' data: blob:"
    }).end(bytes);
  } catch {response.writeHead(404).end();}
});

async function exercise({evaluate, command, wait}) {
  const inPage = (fn, ...args) => evaluate('(' + fn + ')(...' + JSON.stringify(args) + ')');
  const visible = id => inPage(id => !!document.getElementById(id).getClientRects().length, id);
  async function settled(expectedError) {
    await wait('document.querySelector("#run")?.disabled === false || document.querySelector("#error")?.hidden === false', 180000);
    const error = await visible('error') && await evaluate('document.querySelector("#error").textContent');
    if (expectedError) assert.match(error || '', expectedError);
    else assert.equal(error, false, error || 'Unexpected error panel.');
    assert.ok(await visible('run') && !await visible('retry') &&
      await evaluate('!document.querySelector("#run").disabled'), 'QVM must remain usable.');
  }
  async function click(id, expectedError) {
    assert.ok(await visible(id), 'Missing action ' + id);
    await inPage(id => document.getElementById(id).click(), id);
    await settled(expectedError);
  }
  const select = name => inPage(name => {
    const example = document.getElementById('example');
    example.value = name;
    if (example.value !== name) throw new Error('Missing example ' + name);
    example.dispatchEvent(new Event('change'));
  }, name);
  const chooseTarget = value => inPage(value => {
    const target = document.getElementById('target');
    target.value = value;
    if (target.value !== value) throw new Error('Missing target ' + value);
    target.dispatchEvent(new Event('change'));
  }, value);
  async function edit(text) {
    await evaluate('document.querySelector("#source").select()');
    await command('Input.insertText', {text});
  }
  async function rows(id) {
    assert.ok(await visible(id), 'Expected ' + id + ' to be visible.');
    return inPage(id => Array.from(document.getElementById(id).tBodies[0].rows,
      row => Array.from(row.cells, cell => cell.textContent)), id);
  }
  async function checkShots(pattern, shots) {
    let total = 0;
    for (const cells of await rows('counts')) {
      const count = Number(cells.at(-1));
      assert.ok(Number.isInteger(count) && count >= 0);
      if (count) assert.match(cells[0], pattern);
      total += count;
    }
    assert.equal(total, shots, 'Each shot must contribute one outcome.');
  }
  // Both fixtures have one exit. A later printed block can branch back
  // to it, so read the placement at HALT before sending the text to QVM.
  async function compileAndEdit(width) {
    await click('compile');
    const text = await evaluate('document.getElementById("compiled").textContent');
    assert.match(text, /^CZ\s/mu);
    const halt = text.split('\n').find(line => /^HALT\b/u.test(line));
    const assignment = halt?.match(/.*#\(([\d ]+)\)/u);
    assert.ok(assignment, 'Expected logical-to-physical placement at HALT.');
    const physical = assignment[1].trim().split(/\s+/u).map(Number);
    assert.deepEqual([...physical].sort((a, b) => a - b), Array.from({length: width}, (_, i) => i));
    await edit(text);
    return physical;
  }
  // Compare complex amplitudes up to an overall phase. This establishes
  // both branches of a Bell pair without imposing a random sample split.
  async function checkPair(first, second, quarterTurn = false) {
    await click('state');
    const state = new Map();
    for (const [label, re, im] of await rows('amplitudes'))
      state.set(label.match(/[01]+/u)[0], [Number(re), Number(im)]);
    const [a, b] = state.get(first);
    const [c, d] = state.get(second);
    const near = (x, y) => assert.ok(Math.abs(x - y) < 1e-5, x + ' should approximate ' + y);
    near(Math.hypot(a, b), Math.SQRT1_2);
    near(c, quarterTurn ? -b : a);
    near(d, quarterTurn ? a : b);
    for (const [bits, [re, im]] of state)
      if (bits !== first && bits !== second) near(Math.hypot(re, im), 0);
  }
  async function layout(name, width, height, mobile) {
    await command('Emulation.setDeviceMetricsOverride', {width, height, deviceScaleFactor: 1, mobile});
    assert.ok(await evaluate('document.documentElement.scrollWidth <= innerWidth'), 'Horizontal page overflow');
    assert.ok(await inPage(() => ['source', 'example', 'run', 'shots', 'state', 'target', 'compile', 'counts'].every(id => {
      const box = document.getElementById(id).getBoundingClientRect();
      return box.width > 0 && box.height > 0 && box.left >= 0 && box.right <= innerWidth;
    })), 'The editor, controls and measurements should fit the viewport.');
    const directory = process.env.MIRICL_QUIL_SCREENSHOTS;
    if (directory) {
      await fs.mkdir(directory, {recursive: true});
      const {data} = await command('Page.captureScreenshot', {format: 'png'});
      await fs.writeFile(path.join(directory, name + '.png'), data, 'base64');
    }
  }

  await settled();
  const defaultShots = await evaluate('document.querySelector("#shots").valueAsNumber');
  assert.equal(await evaluate('document.getElementById("target").value'), 'linear');
  // Teleport qubit 2 to the middle bit. The two measured outer bits vary.
  await checkShots(/^[01]0[01]$/u, defaultShots);
  await layout('narrow', 320, 640, true);
  await layout('mobile', 390, 844, true);
  await layout('desktop', 1200, 760, false);
  const teleport = await evaluate('document.querySelector("#source").value');
  const placement = await compileAndEdit(3);
  await click('run');
  const bits = ['[01]', '[01]', '[01]'];
  bits[2 - placement[1]] = '0';
  await checkShots(new RegExp('^' + bits.join('') + '$', 'u'), defaultShots);
  const preparation = /^# *X 2$/mu;
  await edit(teleport.replace(preparation, 'X 2'));
  await click('run');
  await checkShots(/^[01]1[01]$/u, defaultShots);
  // Sending a basis state cannot detect a missing conditional Z. Send
  // |+⟩ and use a final Hadamard to read the relative phase on qubit 1.
  const plus = teleport.replace(preparation, 'H 2') + '\nH 1';
  await edit(plus);
  await click('run');
  await checkShots(/^[01]0[01]$/u, defaultShots);

  await select('Bell pair');
  await click('run');
  await checkShots(/^(00|11)$/u, defaultShots);
  await checkPair('00', '11');
  await select('Your program');
  assert.equal(await evaluate('document.querySelector("#source").value'), plus);

  await select('Phase shift');
  await checkPair('0', '1', true);

  // The measured bit survives RESET in classical memory and controls X 1.
  // The histogram reports the final qubits, with qubit 0 on the right.
  await select('Measure bit');
  await click('run');
  await checkShots(/^10$/u, defaultShots);

  const shots = 17;
  await inPage(shots => {
    document.getElementById('run').click();
    const field = document.getElementById('shots');
    field.value = shots;
    field.dispatchEvent(new Event('input'));
  }, shots);
  await settled();
  assert.ok(!await visible('counts'), 'Changing the shot count must invalidate a pending sample.');
  await edit('H 0\nS 0\nS 0\nH 0');
  for (const type of ['keyDown', 'keyUp']) {
    await command('Input.dispatchKeyEvent', {type, key: 'Enter', code: 'Enter', windowsVirtualKeyCode: 13, modifiers: 2});
  }
  await settled();
  await checkShots(/^1$/u, shots);

  // Observe the same bytes via displaced bit, signed and real regions.
  await edit(`DECLARE mem OCTET[17]
DECLARE n INTEGER SHARING mem OFFSET 1 OCTET
DECLARE r REAL SHARING mem OFFSET 9 OCTET
DECLARE b BIT SHARING mem OFFSET 1 OCTET 1 BIT
MOVE n[0] 2
JUMP-UNLESS @done b[0]
NEG n[0]
CONVERT r[0] n[0]
LT b[0] r[0] 0.0
JUMP-UNLESS @done b[0]
X 0
LABEL @done`);
  await click('run');
  await checkShots(/^1$/u, shots);

  for (const [source, diagnostic] of [
    ['CNOT (', /paren|parameter|syntax|line 1/iu],
    ['X 8', /qubit/iu],
    ['X 0\nJUMP @missing', /jump|label|@missing/iu],
    ['DEFCIRCUIT pair aa bb:\n    CNOT aa bb\npair 0 0', /distinct|duplicate|same qubit/iu],
    ['PRAGMA ADD-KRAUS X 0 "(1 0 0 1)"\nX 0', /noise|ADD-KRAUS/iu],
    ['INCLUDE "missing.quil"', /include/iu]
  ]) {
    await edit(source);
    await click('run', diagnostic);
  }
  await select('Bit flip');
  await click('run');
  await checkShots(/^1$/u, shots);
  // Target selection only affects compilation. A missing target must reach
  // the compiler's input check without constructing a chip.
  await chooseTarget('8q');
  await checkShots(/^1$/u, shots);
  await chooseTarget('');
  await click('compile', /target/iu);
  await chooseTarget('linear');
  assert.ok(!await visible('error'), 'Changing target should clear its diagnostic.');
  await click('compile');
  assert.ok(await visible('compiled'));
  assert.match(await evaluate('document.getElementById("status").textContent'), /Linear/u);
  const compiled = await evaluate('document.querySelector("#compiled").textContent');
  // Of the target's RX, RZ and CZ gates, only RX can flip a bit.
  assert.match(compiled, /\bRX\s*\(/u, 'Expected quilc to translate the bit flip.');
  await chooseTarget('8q');
  assert.ok(!await visible('compiled'), 'Switching targets must hide the previous compilation.');
  await edit('H 0\nCNOT 0 7');
  const ring = await compileAndEdit(8);
  const pair = (1 << ring[0]) | (1 << ring[7]);
  const label = pair.toString(2);
  await checkPair('0'.repeat(label.length), label);
  // Change the target in the click task. Reject the obsolete reply even
  // when it is a diagnostic.
  await inPage(() => {
    const target = document.getElementById('target');
    target.value = '';
    document.getElementById('compile').click();
    target.value = 'linear';
    target.dispatchEvent(new Event('change'));
  });
  await settled();
  assert.ok(!await visible('compiled'));
  await edit(compiled);
  await click('run');
  // The target may assign the logical qubit to another physical index.
  await checkShots(/^0*10*$/u, shots);

  // Change the source within the click task, before the worker can reply.
  await inPage(() => {
    document.getElementById('run').click();
    const source = document.getElementById('source');
    source.value = 'X 0\nX 0';
    source.dispatchEvent(new Event('input'));
  });
  await settled();
  assert.ok(!await visible('counts'), 'The edited program must not show stale results.');
  await click('run');
  await checkShots(/^0$/u, shots);

  // Stop in the same task as Run so a fast worker cannot win the race.
  assert.ok(await inPage(() => {
    document.getElementById('run').click();
    const stop = document.getElementById('stop');
    if (!stop.getClientRects().length || stop.disabled) return false;
    stop.click();
    return stop.hidden && document.getElementById('run').disabled;
  }), 'Stop must cancel the pending request and restart the worker.');
  await settled();
  assert.ok(!await visible('counts'), 'The stopped request must not publish results.');
  assert.equal(await evaluate('document.getElementById("source").value'), 'X 0\nX 0');
  await click('run');
  await checkShots(/^0$/u, shots);
}

const browser = await openBrowser();
try {
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  const page = await browser.open('http://127.0.0.1:' + server.address().port + prefix);
  try {await exercise(page);}
  catch (error) {
    console.error(await page.evaluate('document.body?.innerText').catch(() => ''));
    throw error;
  }
  assert.deepEqual(browser.errors, []);
  console.log('Quil browser checks passed for teleportation, sampling, phase, measurement, compilation, target selection, recovery and responsive layout.');
} finally {
  server.closeAllConnections();
  await new Promise(resolve => server.close(resolve));
  await browser.close();
}
