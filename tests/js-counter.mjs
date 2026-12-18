// Exercise fresh installs using the distributed commands, then take the
// application away from its source directory and from npm completely.
import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {parseArgs, promisify} from 'node:util';
import {openBrowser} from './editor-browser.mjs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {HostLoopback} from '../scripts/host-loopback.mjs';
import {connect, readForms} from '../miriclj/tests/nrepl/wire.mjs';
import {editorPort} from '../miriclj/tests/nrepl/application.mjs';

const {positionals: [shell = 'sh'], values: {'prepare-only': prepareOnly, language}} = parseArgs({
  allowPositionals: true, options: {'prepare-only': {type: 'boolean'}, language: {type: 'string'}}
});
const languages = ['miricl', 'miriclj'];
if (language !== undefined) assert.ok(languages.includes(language), 'Expected --language miricl or miriclj');
const read = file => fs.readFile(file, 'utf8');
const run = promisify(execFile);
const temp = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl counter ő '));
const release = new Set();

async function prepare(language) {
  const clj = language === 'miriclj';
  const cwd = path.join(temp, language + ' project');
  await fs.cp(clj ? 'miriclj/tests/counter' : 'tests/fixtures/js-counter', cwd, {recursive: true});
  const file = path.join(temp, language + (shell === 'sh' ? '' : '.ps1'));
  await fs.copyFile(path.resolve('build/launchers', language), file);
  const launch = (...args) => {
    const result = run(shell, [...(shell === 'sh' ? [] : ['-NoProfile', '-File']), file, ...args],
      {cwd, env: {...process.env, NODE: process.execPath}, timeout: 180000});
    // These are batch commands. PowerShell can wait for EOF even after the launcher exits.
    result.child.stdin.end();
    return result;
  };
  const bundle = () => launch('--bundle', clj ? 'counter.clj' : 'counter', '--output', 'counter.wasm');
  await assert.rejects(bundle(), e => e.code === 1 && /react.*--prepare-deps/isu.test(e.stderr + e.stdout),
    'Missing preparation');
  await launch('--prepare-deps', ...(clj ? [] : ['counter']));
  const key = clj ? '@entries' : 'counter';
  for (const name of ['react', 'react-dom']) {
    const {version} = JSON.parse(await read(path.join(cwd, 'deps', key + '-npm-modules', 'node_modules', name, 'package.json')));
    assert.match(version, /^19\./u);
    release.add(version);
  }
  await bundle();
  const jsBundle = await fs.readFile(path.join(cwd, 'deps', key + '-modules.js.gz'));
  const library = await fs.readFile(path.join(cwd, 'counter.wasm'));
  const jsPath = '/deps/' + key + '-modules.js.gz';
  await fs.rm(path.join(cwd, 'deps'), {recursive: true});
  return {clj, library, jsBundle, jsPath};
}

async function editors(vm, clj) {
  if (clj) {
    const forms = await readForms('../js-modules.clj');
    vm.mountFile('/nrepl.wasm', await fs.readFile('miriclj-nrepl.wasm'));
    const sockets = new HostLoopback(vm, [editorPort]);
    let peer;
    try {
      await vm.evaluateClojure(forms.start.replace('@PORT@', String(editorPort)));
      peer = await connect(editorPort);
      const query = async (op, params) => (await peer.request({op, ns: 'counter', ...params})).at(-1);
      const {completions} = await query('cider/complete', {prefix: 'r/use'});
      assert.ok(completions.some(row => row.candidate === 'r/useState'));
      const info = await query('cider/info', {sym: 'r/useState'});
      assert.equal(info.ns, 'react');
      assert.equal(info.name, 'useState');
      await vm.evaluateClojure(forms.stop);
    } finally {peer?.close(); sockets.close();}
  } else {
    for (const server of ['swank', 'slynk']) {
      const file = 'miricl-' + server + '.wasm';
      vm.mountFile('/' + file, await fs.readFile(file));
      await vm.evaluateAsync(`(load "/${file}")`, {eof: true});
    }
    await vm.evaluateAsync(await read('tests/fixtures/js-counter/editor.lisp'), {eof: true});
  }
}

async function check({clj, library, jsBundle, jsPath}) {
  const image = await fs.readFile(clj ? 'build/miriclj/site/miriclj-image.wasm.gz' : 'miricl.wasm');
  const vm = await loadMiricl(image);
  try {
    vm.mountFile('/counter.wasm', library);
    await vm.evaluateAsync('(progn (load "/counter.wasm") (delete-file "/counter.wasm") (values))', {eof: true});
    assert.deepEqual(Buffer.from(await vm.readFile(jsPath)), jsBundle);
    await vm.evaluateAsync(await read('tests/fixtures/js-counter/reflect.lisp'), {eof: true});
    await editors(vm, clj);
  } finally {vm.close();}

  const loader = 'data:text/javascript;base64,' + (await fs.readFile('miricl-loader.mjs')).toString('base64');
  const browser = await openBrowser();
  try {
    const page = await browser.open('about:blank');
    await page.command('Network.enable');
    await page.command('Network.emulateNetworkConditions',
      {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
    const bytes = data => 'Uint8Array.fromBase64(' + JSON.stringify(data.toString('base64')) + ')';
    await page.evaluate(`(async () => {
      document.body.innerHTML = '<div id="app"></div>';
      const {loadMiricl} = await import(${JSON.stringify(loader)});
      const app = document.querySelector('#app');
      let vm = await loadMiricl(${bytes(image)});
      vm.mountFile('/counter.wasm', ${bytes(library)});
      await vm.evaluateAsync('(progn (load "/counter.wasm") (delete-file "/counter.wasm") (values))', {eof:true});
      const mount = () => ${clj ? "vm.clojureFunction('counter/mount!')(app)" : "vm.evaluateAsync('(counter:mount)')"};
      const unmount = () => ${clj ? "vm.clojureFunction('counter/unmount!')()" : "vm.evaluateAsync('(counter:unmount)')"};
      globalThis.restore = async () => {
        await unmount();
        if (app.childNodes.length) throw Error('Counter still mounted.');
        const saved = vm.saveImage();
        if (WebAssembly.Module.customSections(new WebAssembly.Module(saved), 'miricl.js.gz').length)
          throw Error('Snapshot stored the application bundle twice.');
        vm.close();
        vm = await loadMiricl(saved);
        await mount();
      };
      await mount();
    })()`);
    const count = value => page.wait(`document.querySelector('button')?.textContent === '${value}'`);
    await count(0);
    await page.evaluate("document.querySelector('button').click()");
    await count(1);
    await page.evaluate('restore()');
    await count(1);
    await page.evaluate("document.querySelector('button').click()");
    await count(2);
    assert.deepEqual(browser.errors, []);
  } finally {await browser.close();}
}

try {
  for (const name of language ? [language] : languages) {
    const app = await prepare(name);
    if (!prepareOnly) await check(app);
    console.log(name + (prepareOnly ? ' prepared the counter.' : ' counter, editor queries and offline restore passed.'));
  }
  assert.equal(release.size, 1, 'The counters and renderer must use the same React release.');
  const [version] = release;
  console.log('React ' + version);
  if (language && process.env.GITHUB_OUTPUT)
    await fs.appendFile(process.env.GITHUB_OUTPUT, 'react=' + JSON.stringify(version) + '\n');
} finally {await fs.rm(temp, {recursive: true, force: true});}
