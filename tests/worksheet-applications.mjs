// Package each ASDF application outside the checkout. The browser suites
// separately exercise the real prover, language and algebra images.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {pathToFileURL} from 'node:url';
import {gzipSync} from 'node:zlib';
import {buildWorksheet} from '../scripts/stage-worksheet.mjs';

const root = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-worksheet-apps-'));
const image = gzipSync(Uint8Array.of(0, 97, 115, 109, 1, 0, 0, 0));
const archive = gzipSync('worksheet packaging fixture');
const revision = '0123456789'.repeat(4);
const books = {
  revision, books: [{path: 'arithmetic/factorial.lisp', bytes: 42}],
  selection: {mathDirectories: ['arithmetic']},
  archive: {bytes: archive.length, sha256: createHash('sha256').update(archive).digest('hex')},
};
const fixtures = [
  ['maxima', {'miricl.wasm.gz': image, 'maxima.core.gz': image, COPYING: 'LICENSE'}],
  ['fricas', {'miricl.wasm.gz': image, 'fricas.wasm.gz': image, 'filesystem.bin.gz': archive,
    'LICENSE.txt': 'LICENSE', 'LICENSE.AXIOM': 'LICENSE'}],
  ['acl2', {'acl2-image.wasm.gz': image, LICENSE: 'LICENSE',
    'books/manifest.json': Buffer.from(JSON.stringify(books)), 'books/filesystem.bin.gz': archive},
    {coreAvailable: true, initializedWorld: true}],
  ['coalton', {'coalton-image.wasm.gz': image, 'tour.md': Buffer.from('Examples'),
    'LICENSE.txt': 'LICENSE', 'DEPENDENCY-LICENSES.txt': 'LICENSE'}, {initializedImage: true}],
];

try {
  for (const [app, files, info] of fixtures) {
    const site = path.join(root, app);
    await buildWorksheet(app, site, 'miricl.wasm', files, {revision, ...info});
    const read = name => fs.readFile(path.join(site, name), 'utf8');
    const build = JSON.parse(await read('build.json'));
    const page = await read('index.html');
    assert.ok(page.includes('.mjs?v=' + build.assetVersion));
    for (const name of Object.keys(files)) {
      const bytes = await fs.readFile(path.join(site, name));
      assert.equal(createHash('sha256').update(bytes).digest('hex'), build.runtime[name]);
    }
    if (app === 'acl2') assert.ok(page.includes(books.books[0].path));
    if (app === 'coalton') {
      const {examples} = await import(pathToFileURL(path.join(site, 'examples.mjs')));
      assert.equal(build.examples, examples.length);
      assert.doesNotMatch(await read('worker.mjs'), /@@STARTUP@@/u);
    }
  }

  // Use the local distribution for the explicit download path. Subsequent
  // builds must work with only the inputs cached by that command.
  const mock = path.join(root, 'fetch.mjs');
  await fs.writeFile(mock, `import fs from 'node:fs/promises';
    globalThis.fetch = async url => {
      const prefix = 'https://ak-coram.github.io/miricl/maxima/';
      if (!url.href.startsWith(prefix)) throw Error('Unexpected URL ' + url);
      return new Response(await fs.readFile(new URL('./maxima/' + url.href.slice(prefix.length), import.meta.url)));
    };`);
  const cwd = path.join(root, 'maxima-app');
  const launch = (...args) => execFileSync('miricl', args, {cwd, stdio: 'pipe',
    env: {...process.env, NODE: process.execPath,
      PATH: path.resolve('build/launchers') + path.delimiter + process.env.PATH}});
  const command = ['--script', 'support/build.lisp', 'maxima-repl'];
  await fs.writeFile(path.join(cwd, 'runtime/maxima.core.gz'), 'unmatched core');
  assert.throws(() => launch(...command), /Mismatched maxima asset/u);
  launch('--node-arg=--import=' + pathToFileURL(mock), ...command, '--download');
  await fs.appendFile(path.join(cwd, 'index.html'), '\n<!-- local page change -->');
  launch(...command);
  assert.match(await fs.readFile(path.join(cwd, 'build/index.html'), 'utf8'), /local page change/u);
  console.log('Standalone ASDF worksheets, asset validation, download and local rebuild passed.');
} finally {
  await fs.rm(root, {recursive: true, force: true});
}
