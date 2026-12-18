// Exercise the shipped client without relying on the network or a particular
// Quicklisp release. Install with a writable terminal, then change mounts.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {spawnSync} from 'node:child_process';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {HostFilesystem} from '../scripts/host-filesystem.mjs';
import {quicklispDist} from './quicklisp-fixture.mjs';

const root = path.resolve(process.argv[2] ?? '.');
const fixture = name => fs.readFileSync(new URL('./fixtures/quicklisp/' + name, import.meta.url));
const input = fixture('load.lisp').toString();
const offline = input + '(assert (ql-example::updated-p))\n';
const writes = fixture('files.lisp').toString();
function checkFiles() {
  const folder = path.join(directory, 'writes');
  assert.deepEqual(fs.readdirSync(folder), ['result']);
  assert.equal(fs.readFileSync(path.join(folder, 'result'), 'utf8'), 'saved');
  fs.rmSync(folder, {recursive: true});
}
const success = /Quicklisp loaded both systems\./;
const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'miricl-quicklisp-'));

const projects = [
  {name: 'ql-example', sources: ['example.lisp'], dependencies: ['ql-support']},
  {name: 'ql-support', sources: ['support.lisp']}
];
let files = quicklispDist(fixture, projects);

const original = globalThis.fetch;
const requests = [];
try {
  fs.copyFileSync(path.join(root, 'miricl-asdf.wasm'), path.join(directory, 'miricl-asdf.wasm'));
  fs.writeFileSync(path.join(directory, 'local-example.asd'), fixture('local-example.asd'));
  const image = fs.readFileSync(path.join(root, 'miricl.wasm'));
  for (const writable of [true, false]) {
    const prepared = [];
    const vm = await loadMiricl(image, {imports: {miriclCommand: {
      dependencyMode: () => 'interactive',
      prepareProject(...args) {
        prepared.push(args);
        return {done: true};
      }
    }}});
    const mount = new HostFilesystem(vm, directory, writable);
    requests.length = 0;
    let interrupt = writable;
    globalThis.fetch = async url => {
      requests.push(url.href);
      if (!writable || url.protocol !== 'https:' || !files.has(url.pathname)) throw new Error('Offline');
      if (interrupt && url.pathname === '/systems.txt') {
        interrupt = false;
        return new Response('unavailable', {status: 503});
      }
      return new Response(files.get(url.pathname));
    };
    try {
      if (writable) {
        await vm.evaluateAsync(writes, {eof: true});
        checkFiles();
      }
      let output = '';
      for (const form of (writable ? input : offline).trim().split('\n')) {
        if (interrupt && form.startsWith('(ql:quickload ')) {
          await assert.rejects(vm.evaluateAsync(form, {eof: true}), /download failed.*systems.txt/);
          assert.equal(interrupt, false);
        }
        output += (await vm.evaluateAsync(form, {eof: true})).output;
        if (form.startsWith('(load ')) assert.deepEqual(requests, []);
      }
      assert.match(output, success);
      assert.equal(interrupt, false);
      const paths = requests.map(url => new URL(url).pathname);
      assert.deepEqual([...new Set(paths)].sort(), writable ? [...files.keys()].sort() : []);
      assert.equal(paths.filter(name => name === '/systems.txt').length, writable ? 2 : 0);
      if (writable) {
        requests.length = 0;
        const revised = name => fixture(name === 'support.lisp' ? 'support-v2.lisp' : name);
        files = quicklispDist(revised, [projects[0], {...projects[1], prefix: 'ql-support-v2'}], 'updated');
        await vm.evaluateAsync('(miricl-asdf:update-deps "local-example")', {eof: true});
        assert.deepEqual(prepared, [[[], '', true, 'local-example', 'local-example']]);
        assert.ok(requests.some(url => url.endsWith('/ql-support-v2.tgz')));
        const dist = path.join(directory, 'deps/quicklisp/dists/quicklisp');
        assert.match(fs.readFileSync(path.join(dist, 'distinfo.txt'), 'utf8'), /version: updated/);
        assert.match(fs.readFileSync(path.join(dist, 'installed/systems/ql-support.txt'), 'utf8'), /ql-support-v2/);
      }
    } finally { mount.close(); vm.close(); }
  }
  assert.equal(fs.statSync(path.join(directory, 'deps/quicklisp/dists/quicklisp/enabled.txt')).size, 0);
  const wasi = spawnSync(process.env.WASMTIME ?? 'wasmtime', ['run', '-W', 'stack-switching=y',
    '-S', 'p3=y', '-S', 'http=y', '--dir', '.::.', path.join(root, 'miricl-repl.wasm')],
    {cwd: directory, input: writes + offline + ':quit\n', encoding: 'utf8', timeout: 240000});
  if (wasi.error) throw wasi.error;
  assert.equal(wasi.status, 0, wasi.stderr);
  assert.doesNotMatch(wasi.stdout + wasi.stderr, /Fetching |error \[/);
  assert.match(wasi.stdout, success);
  checkFiles();
  console.log('Quicklisp installation, updates and offline reuse passed.');
} finally {
  globalThis.fetch = original;
  fs.rmSync(directory, {recursive: true, force: true});
}
