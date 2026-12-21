// Run after preparing both projects. gocl starts with an ASDF system
// alone, so its manifest and lock here are both outputs of preparation.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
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
