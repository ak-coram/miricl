// The catalog stays byte-identical. The host decoder supplies a scalar
// offset and the original code for each exceptional character.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {pinnedLispFiles, upstream} from './history.mjs';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {decodeSource} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const header = ';;; -*- coding: utf-8-emacs; lexical-binding: t -*-\n';
const prefix = header + '😀�';
const length = [...prefix].length;
const bytes = (...tail) => Buffer.concat([Buffer.from(prefix), Buffer.from(tail)]);
assert.equal(decodeSource(Buffer.from(prefix), 'test.el'), prefix);
assert.deepEqual(decodeSource(bytes(0xf4, 0x90, 0x80, 0x80, 65, 0xf8, 0x88, 0x80, 0x80, 0x80,
  0xc0, 0x80, 0xc1, 0xbf), 'test.el'), {
  text: prefix + '�A���', codes: [length, 0x110000, length + 2, 0x200000,
    length + 3, 0x3fff80, length + 4, 0x3fffff],
});
for (const invalid of [[0x80], [0xc1], [0xf8, 0x84, 0x80, 0x80, 0x80], [0xf8, 0x8f, 0xbf, 0xbf, 0xbf],
  [0xf5, 0x80, 0x80], [0xf7, 0x82, 0x33, 0xaf], [0xed, 0xa0, 0x80], [0xff]])
  assert.throws(() => decodeSource(bytes(...invalid), 'test.el'), /invalid source encoding/u);
assert.throws(() => decodeSource(Buffer.from([0xf6, 0xa0, 0x87, 0x8a]), 'test.el'), /invalid source encoding/u);
assert.throws(() => decodeSource(bytes(0xc0, 0x80), 'data.map'), /invalid source encoding/u);

for (const file of ['ethiopic', 'tibetan']) {
  const name = 'lisp/language/' + file + '.el';
  const data = await readFile(path.join(site, name));
  const {codes, text} = decodeSource(data, name);
  // Count non-Unicode leading sequences independently of the decoder.
  const starts = data.toString('latin1').match(/[\xc0\xc1\xf5-\xf8]|\xf4[\x90-\xbf]/gu);
  assert.ok(starts?.length);
  assert.equal(codes.length, starts.length * 2);
  const chars = [...text];
  for (let i = 0; i < codes.length; i += 2) {
    assert.equal(chars[codes[i]], '�');
    assert.ok(codes[i + 1] > 0x10ffff);
  }
  if (file === 'ethiopic') assert.equal(codes[1], 0x1a01ca);
}
const modules = await readFile(path.join(site, 'lisp/eshell/esh-module-loaddefs.el'), 'utf8');
const groups = [...modules.matchAll(/\(defgroup (eshell-[a-z-]+) nil/gu)].map(match => match[1]);
const expected = [];
const files = pinnedLispFiles();
assert.ok(files.length);
for (const name of files) {
  const original = await readFile(new URL(name, upstream));
  assert.ok(original.equals(await readFile(path.join(site, name))), name);
  if (!name.startsWith('lisp/eshell/em-')) continue;
  const file = path.posix.basename(name);
  const source = original.toString('utf8');
  const marker = source.indexOf(';;;###esh-module-autoload\n');
  if (marker === -1) continue;
  const group = 'eshell-' + file.slice(3, -3);
  expected.push(group);
  const start = source.indexOf('(progn', marker);
  const end = source.indexOf('\n', source.indexOf(":group 'eshell-module))", start));
  assert.ok(start >= 0 && end > start && modules.includes(source.slice(start, end)), name);
}
assert.deepEqual(groups.sort(), expected.sort());
console.log('mirimacs source decoding, Eshell modules and malformed-input recovery passed.');
