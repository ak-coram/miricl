// Exercise the shipped client without relying on the network or a particular
// Quicklisp release. Install with a writable terminal, then change mounts.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {spawnSync} from 'node:child_process';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {HostFilesystem} from '../scripts/host-filesystem.mjs';

const root = path.resolve(process.argv[2] ?? '.');
const fixture = name => fs.readFileSync(new URL('./fixtures/quicklisp/' + name, import.meta.url));
const input = fixture('load.lisp').toString();
const writes = fixture('files.lisp').toString();
function checkFiles() {
  const folder = path.join(directory, 'writes');
  assert.deepEqual(fs.readdirSync(folder), ['result']);
  assert.equal(fs.readFileSync(path.join(folder, 'result'), 'utf8'), 'saved');
  fs.rmSync(folder, {recursive: true});
}
const success = /Quicklisp loaded both systems\./;
const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'miricl-quicklisp-'));

// Minimal regular-file tar records for the client's own gunzip and minitar.
function archive(project, source) {
  const blocks = [];
  for (const name of [project + '.asd', source]) {
    const data = fixture(name);
    assert.ok(data.length <= 512);
    const record = Buffer.alloc(1024);
    record.write(project + '/' + name);
    record.write(data.length.toString(8).padStart(11, '0'), 124);
    record.fill(32, 148, 156);
    record.write('0', 156);
    record.write(record.reduce((a, b) => a + b).toString(8).padStart(6, '0') + '\0 ', 148);
    data.copy(record, 512);
    blocks.push(record);
  }
  return gzipSync(Buffer.concat([...blocks, Buffer.alloc(1024)]));
}

const files = new Map([
  ['/dist/quicklisp.txt', 'name: quicklisp\nversion: fixture\nsystem-index-url: http://example.org/systems.txt\nrelease-index-url: http://example.org/releases.txt\n'],
  ['/systems.txt', '# project system-file system-name [dependency1..dependencyN]\nql-example ql-example ql-example ql-support\nql-support ql-support ql-support\n'],
]);
let releases = '# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]\n';
for (const project of ['ql-example', 'ql-support']) {
  const bytes = archive(project, project.slice(3) + '.lisp');
  files.set('/' + project + '.tgz', bytes);
  releases += `${project} http://example.org/${project}.tgz ${bytes.length} md5 sha1 ${project} ${project}.asd\n`;
}
files.set('/releases.txt', releases);

const original = globalThis.fetch;
const requests = [];
try {
  fs.copyFileSync(path.join(root, 'miricl-asdf.wasm'), path.join(directory, 'miricl-asdf.wasm'));
  fs.writeFileSync(path.join(directory, 'local-example.asd'), fixture('local-example.asd'));
  const image = fs.readFileSync(path.join(root, 'miricl.wasm'));
  for (const writable of [true, false]) {
    const vm = await loadMiricl(image);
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
      for (const form of input.trim().split('\n')) {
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
    } finally { mount.close(); vm.close(); }
  }
  assert.equal(fs.statSync(path.join(directory, 'quicklisp/dists/quicklisp/enabled.txt')).size, 0);
  const wasi = spawnSync(process.env.WASMTIME ?? 'wasmtime', ['run', '-W', 'stack-switching=y',
    '-S', 'p3=y', '-S', 'http=y', '--dir', '.::.', path.join(root, 'miricl-repl.wasm')],
    {cwd: directory, input: writes + input + ':quit\n', encoding: 'utf8', timeout: 240000});
  if (wasi.error) throw wasi.error;
  assert.equal(wasi.status, 0, wasi.stderr);
  assert.doesNotMatch(wasi.stdout + wasi.stderr, /Fetching |error \[/);
  assert.match(wasi.stdout, success);
  checkFiles();
  console.log('Quicklisp installation, dependencies and offline reuse passed.');
} finally {
  globalThis.fetch = original;
  fs.rmSync(directory, {recursive: true, force: true});
}
