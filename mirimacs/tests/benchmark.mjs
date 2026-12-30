// Retain raw dispatch latency samples. The browser test measures the
// separate navigation-to-ready interval, including layout and paint setup.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {gzipSync} from 'node:zlib';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const report = {node: process.version, sizes: {}, samples: {}};
const image = path.join(site, 'mirimacs-node.wasm');
const start = performance.now();
const editor = await openEditor({target: 'node', image, directory: site, rows: 32, columns: 100});
report.readyMs = performance.now() - start;

async function measure(name, actions, rounds, width = 100, height = 32) {
  const ticks = [];
  let frame;
  for (let i = 0; i < rounds; ++i) {
    for (const [kind, value] of actions) {
      const t = performance.now();
      frame = await editor.dispatch(kind, value, width, height);
      ticks.push(performance.now() - t);
      assert.equal(frame.echo, '', name);
      assert.ok(frame.lines.length <= height && frame.lines.every(line => [...line].length <= width));
    }
  }
  const sorted = ticks.slice().sort((a, b) => a - b);
  report.samples[name] = {median: sorted[Math.floor(ticks.length / 2)],
    p95: sorted[Math.floor(ticks.length * .95)], ticks};
  return frame;
}

try {
  assert.match(editor.frame.mode, /\*scratch\*/u);
  const typing = [['key', 'a']];
  const motion = [['key', 'C-b'], ['key', 'C-f']];
  const vertical = [['key', 'C-p'], ['key', 'C-n']];
  await measure('firstEdit', typing, 1);
  // Keep the synthetic long-line workload in a plain text buffer.
  await editor.dispatch('key', 'M-x');
  await editor.dispatch('text', 'fundamental-mode');
  assert.match((await editor.dispatch('key', 'RET')).mode, /Fundamental/u);
  await measure('warmup', [...typing, ...motion], 64);
  await measure('typing', typing, 256);
  await measure('horizontalMotion', motion, 128);
  const text = 'λ foo bar\n'.repeat(10000);
  await measure('paste100k', [['text', text]], 1);
  await measure('warmVertical', vertical, 32);
  await measure('verticalMotion', vertical, 128);
  const line = 'a'.repeat(100000);
  await measure('longLinePaste', [['text', line]], 1);
  await measure('warmLongLine', [...typing, ...motion], 32);
  const last = await measure('longLineTyping', typing, 256);
  assert.ok(last.lines[last.row].endsWith('a'));
  assert.ok((await editor.dispatch('export')).text.includes(text + line));

  // Hold point near EOB and vary only the number of visible lines.
  // Include a second ordinary viewport after warming the taller cases.
  await editor.dispatch('text', '\n' + '0123456789abcdefghijk\n'.repeat(10000) + 'end');
  for (const [label, height] of [['ordinary', 32], ['tall', 160], ['dense', 640], ['ordinaryAgain', 32]]) {
    for (const [kind, actions] of [['Motion', motion], ['Editing', [...typing, ['key', 'DEL']]]]) {
      await measure('warm' + label + kind, actions, 32, 128, height);
      const frame = await measure(label + kind, actions, 96, 128, height);
      assert.equal(frame.lines.length, height);
      assert.equal(frame.lines.at(-1), 'end');
    }
  }
} finally {await editor.close();}

for (const target of ['node', 'browser']) {
  const bytes = await readFile(path.join(site, 'mirimacs-' + target + '.wasm'));
  report.sizes[target] = {bytes: bytes.length, gzip: gzipSync(bytes, {level: 9}).length};
}
console.log(JSON.stringify(report));
