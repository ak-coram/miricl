// Run after building both projects. gocl starts with an ASDF system
// alone, so its manifest and lock here are both outputs of preparation.
import assert from 'node:assert/strict';
import {readFile, readdir} from 'node:fs/promises';
import {gunzipSync} from 'node:zlib';
import {readPreparedJs} from '../scripts/js-project.mjs';

const releases = new Set();
for (const app of ['gocl', 'goclj']) {
  const json = async file => JSON.parse(await readFile(app + '/' + file, 'utf8'));
  const key = app === 'gocl' ? 'gocl' : undefined;
  const deps = 'deps/' + (key ?? '@entries') + '-npm-modules/';
  const project = await json(deps + 'package.json');
  const lock = await json(deps + 'package-lock.json');
  const versions = {};
  for (const name of ['react', 'react-dom', 'rolldown']) {
    const group = name === 'rolldown' ? 'devDependencies' : 'dependencies';
    const location = 'node_modules/' + name;
    const installed = await json(deps + location + '/package.json');
    assert.equal(installed.name, name);
    assert.ok(project[group][name]);
    assert.equal(lock.packages[''][group][name], project[group][name]);
    assert.equal(lock.packages[location].version, installed.version, `${app} lock for ${name}`);
    versions[name] = installed.version;
    if (name !== 'rolldown') releases.add(installed.version);
  }
  const graphs = JSON.parse(gunzipSync(await readPreparedJs(app, key)));
  assert.equal(graphs.length, 1);
  // The Common Lisp class comes from JS:SUBCLASS. Neither demo needs a bridge entry.
  assert.deepEqual(graphs[0].modules.map(([name]) => name), ['react', 'react-dom/client']);
  const source = Buffer.from(graphs[0].code).toString('base64');
  const [react, renderer] = (await import('data:text/javascript;base64,' + source)).default;
  assert.equal(react.version, versions.react);
  assert.equal(renderer.version, versions['react-dom']);
  assert.match(react.version, /^19\./u);
  console.log(`${app} uses React ${react.version} and Rolldown ${versions.rolldown} (npm lock v${lock.lockfileVersion}).`);
}
assert.equal(releases.size, 1, 'Both applications and renderers must share one React release.');

// Keep editor source locations and the Git checkout out of both editions
// of goclj. The public notice links to the exact source that was bundled.
const output = 'build/goclj/';
for (const file of await readdir(output, {recursive: true}))
  assert.doesNotMatch(file, /(?:^|[\\/])(?:deps|.*-sources\.json|@classpath\.edn)$/u);
const sidecar = await readFile('goclj/deps/@entries-sources.json', 'utf8');
const modules = JSON.parse(sidecar).modules;
const prepared = gunzipSync(await readPreparedJs('goclj'));
const study = await readFile(output + 'site/study.wasm');
for (const name of ['react', 'react-dom/client']) {
  const entry = modules.find(([specifier]) => specifier === name);
  assert.ok(entry?.[1], 'Missing development location for ' + name);
  for (const payload of [prepared, study])
    assert.ok(!payload.includes(entry[1]), 'Bundled a development path for ' + name);
}
const pin = (await readFile('goclj/deps.edn', 'utf8')).match(/:git\/sha\s+"([a-f0-9]{40})"/u)[1];
const source = 'src/main/clojure/clojure/data/zip.clj';
const original = await readFile('goclj/deps/git/' + pin + '/' + source, 'utf8');
for (const file of ['index.html', 'site/LICENSES.txt']) {
  const text = await readFile(output + file, 'utf8');
  assert.ok(text.includes('https://github.com/clojure/data.zip/blob/' + pin + '/' + source));
  assert.ok(text.includes('Copyright (c) Chris Houser'));
  assert.ok(text.includes('Eclipse Public License - v 1.0'));
  assert.ok(!text.includes(original) && !text.includes(sidecar));
}
