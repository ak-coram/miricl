// Run the trusted desktop host on the packaged image without downloading NW.js.
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {desktop} = await import(pathToFileURL(path.join(site, 'desktop.mjs')));
const cwd = process.cwd();
const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs display '));
try {
  const file = path.join(directory, 'notes.txt');
  await writeFile(file, 'original');
  const attach = desktop({args: ['--chdir', directory, 'notes.txt'], program: path.join(site, 'node.mjs')});
  let frame, error;
  const send = attach({receive(data) {
    if (data.error) error = data.error;
    if (data.frame) frame = data.frame;
  }});
  async function input(kind, value = '') {
    await send({kind, value, columns: 84, rows: 24});
    assert.ifError(error);
  }
  await input('start');
  assert.match(frame.mode, /notes\.txt/u);
  assert.equal(frame.lines[0], 'original');
  await input('key', 'C-s');
  await input('text', 'gin');
  assert.deepEqual(frame.faces[0].slice(0, 2), [3, 6]);
  assert.match(frame.faces[0][2][1], /^#[a-f0-9]{6}$/iu);
  await input('key', 'C-g');
  assert.equal(frame.column, 0);
  assert.ok(!frame.faces?.[0]?.length);
  await input('key', 'C-x');
  await input('key', 'b');
  await input('text', '*scratch*');
  await input('key', 'RET');
  assert.equal(frame.lines.join('\n'), ';; Die Grenzen meiner Sprache bedeuten die Grenzen meiner Welt.\n\n');
  assert.equal(frame.row, 2);
  await input('key', 'C-x');
  await input('key', 'b');
  await input('text', 'notes.txt');
  await input('key', 'RET');
  await input('key', 'x');
  assert.equal(frame.lines[0], 'xoriginal');
  await input('close');
  assert.match(frame.echo, /unsaved/iu);
  await input('text', 'yes');
  await input('key', 'RET');
  assert.equal(frame.quit, true);
  assert.equal(await readFile(file, 'utf8'), 'original');
  console.log('Desktop file visit, scratch, input and close confirmation passed.');
} finally {
  process.chdir(cwd);
  await rm(directory, {recursive: true, force: true});
}
