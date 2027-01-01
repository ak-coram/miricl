// The catalog stays byte-identical. The host decoder supplies a scalar
// offset and the original code for each exceptional character.
import assert from 'node:assert/strict';
import {readFile, readdir} from 'node:fs/promises';
import {createServer} from 'node:http';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {pinnedLispFiles, upstream} from './history.mjs';
import {serve} from '../serve.mjs';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {decodeSource, libraryReader} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const library = libraryReader();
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
  const data = Buffer.from(await library(name.slice('lisp/'.length)));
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
const modules = new TextDecoder().decode(await library('eshell/esh-module-loaddefs.el'));
const groups = [...modules.matchAll(/\(defgroup (eshell-[a-z-]+) nil/gu)].map(match => match[1]);
const expected = [];
const files = pinnedLispFiles();
assert.ok(files.length);
for (const name of files) {
  const original = await readFile(new URL(name, upstream));
  assert.ok(original.equals(await library(name.slice('lisp/'.length))), name);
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
for (const name of ['sesman.el', 'sesman-browser.el']) {
  const original = await readFile(new URL('../../vendor/sesman/' + name, import.meta.url));
  assert.ok(original.equals(await library(name)), name);
}
await assert.rejects(library('sesman-test.el'), /No such library/u);
await assert.rejects(library('../host.mjs'), /No such library/u);

// Discover the feature names independently of the packaging manifest.
for (const name of await readdir(new URL('admin/grammars/', upstream))) {
  if (!/\.(?:by|wy)$/u.test(name)) continue;
  const input = 'admin/grammars/' + name;
  const grammar = await readFile(new URL(input, upstream), 'utf8');
  const feature = /^%provide\s+([^\s]+)$/mu.exec(grammar)[1];
  const prefix = /^%package\s+([^\s]+)$/mu.exec(grammar)[1];
  const text = new TextDecoder().decode(await library('cedet/' + feature + '.el'));
  assert.ok(text.includes(';; This file was generated from ' + input + '.'), name);
  assert.ok(text.includes(/^;; Copyright \(C\) .+$/mu.exec(grammar)[0]), name);
  assert.ok(text.includes(`(defconst ${prefix}--parse-table`), name);
  assert.ok(text.includes(`(defun ${prefix}--install-parser ()`), name);
  assert.ok(text.includes(`(provide '${feature})`), name);
  assert.match(text, /^;; no-update-autoloads: t$/mu);
  assert.doesNotMatch(text, /^(?:;;;###|;; Author:|;; Created:)/mu);
}

// Exercise the real static server, including index reuse and seeking past
// the start of the archive. Keep one complete-response fallback per reader.
const url = server => new URL('http://127.0.0.1:' + server.address().port + '/lisp.tar');
const server = await serve(site);
const ranges = [];
server.on('request', request => ranges.push(request.headers.range));
try {
  const remote = libraryReader(url(server));
  assert.equal(ranges.length, 0);
  assert.deepEqual(await remote('view.el'), await library('view.el'));
  const n = ranges.length;
  assert.deepEqual(await remote('emacs-lisp/radix-tree.el'), await library('emacs-lisp/radix-tree.el'));
  assert.equal(ranges.length, n + 1);
  for (const range of ranges) assert.match(range, /^bytes=\d+-\d+$/u);
  const response = await fetch(url(server), {headers: {Range: 'bytes=-1024'}});
  assert.equal(response.status, 206);
  assert.deepEqual(new Uint8Array(await response.arrayBuffer()), new Uint8Array(1024));
  const pastEnd = Number(response.headers.get('Content-Range').split('/')[1]);
  assert.equal((await fetch(url(server), {headers: {Range: 'bytes=' + pastEnd + '-'}})).status, 416);
} finally {server.close();}

let requests = 0;
const fallback = createServer(async (_, response) => {
  ++requests;
  if (requests === 1) response.writeHead(404).end();
  else if (requests === 2) response.writeHead(206, {'Content-Range': 'bytes 1-512/2048'}).end();
  else if (requests === 3) response.writeHead(206).end('truncated');
  else response.end(await readFile(path.join(site, 'lisp.tar')));
});
await new Promise(resolve => fallback.listen(0, '127.0.0.1', resolve));
try {
  const remote = libraryReader(url(fallback));
  await assert.rejects(remote('view.el'), /404/u);
  await assert.rejects(remote('view.el'), /Content-Range/u);
  await assert.rejects(remote('view.el'), /Truncated/u);
  assert.deepEqual(await remote('view.el'), await library('view.el'));
  assert.deepEqual(await remote('ielm.el'), await library('ielm.el'));
  assert.equal(requests, 4);
} finally {fallback.close();}
console.log('mirimacs source decoding, Eshell modules and malformed-input recovery passed.');
