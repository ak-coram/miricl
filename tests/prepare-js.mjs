// Real project-local installs. Run on each supported Node platform.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import fs from 'node:fs/promises';
import {createRequire} from 'node:module';
import os from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';
import {clojureEntries, prepareClojureProject, runPreparation, readPreparedJs} from '../scripts/js-project.mjs';
import {npmWorker} from '../scripts/build-launcher.mjs';
import {windowsRolldownBindings} from '../scripts/prepare-js.mjs';

const worker = await npmWorker();
const prepareJs = (root, entries = [], update = false) => runPreparation(() => worker, root, entries, {update});

const save = (dir, file, text) => fs.writeFile(path.join(dir, file), text);
const json = async (dir, file) => JSON.parse(await fs.readFile(path.join(dir, file), 'utf8'));
const manifest = async dir => {
  const bundles = JSON.parse(gunzipSync(await readPreparedJs(dir)));
  assert.ok(Array.isArray(bundles) && bundles.length === 1);
  return bundles[0];
};
const entry = (specifier, version) => ({specifier, version, source: 'ASDF system example'});
const tools = version => ({...entry('rolldown', version), tool: true});
// Exercise alternative ranges without any CLI parsing.
const react = [entry('react', '>=19 <20 || 19.x'), entry('react-dom/client', '^19')];
const absent = async file => assert.rejects(fs.stat(file), {code: 'ENOENT'});

// Exercise the Windows resolver on every platform. Only map the real native
// binary after checking replacement and rejection with disposable bytes.
async function checkBinding(root, deps) {
  const modules = path.join(deps, 'node_modules'), cache = path.join(root, 'cache');
  await fs.mkdir(cache);
  await save(root, 'outside.node', 'outside');
  await save(modules, 'binding.node', 'first');
  const project = createRequire(path.join(deps, 'package.json'));
  const resolve = () => project.resolve('./node_modules/binding.node');
  const hook = windowsRolldownBindings(modules, cache);
  try {
    const first = resolve();
    assert.equal(path.dirname(first), cache);
    assert.equal(await fs.readFile(first, 'utf8'), 'first');
    assert.equal(resolve(), first);
    await save(modules, 'binding.node', 'second');
    const second = resolve();
    assert.notEqual(second, first);
    assert.equal(await fs.readFile(second, 'utf8'), 'second');
    await fs.writeFile(second, 'forged');
    assert.throws(resolve, /Invalid cached Rolldown binding/u);
    assert.throws(() => project.resolve(path.join(root, 'outside.node')), /must be inside/u);
  } finally { hook.deregister(); }

  const directory = process.platform === 'win32' ? await fs.realpath(os.tmpdir()) : cache;
  const native = windowsRolldownBindings(modules, directory);
  try {
    const {parseSync} = await import(pathToFileURL(project.resolve('rolldown/utils')));
    assert.ok(Object.keys(project.cache).some(file => file.endsWith('.node') && path.dirname(file) === directory));
    await fs.rm(modules, {recursive: true});
    assert.deepEqual(parseSync('example.js', 'export const n = 1;').errors, []);
  } finally { native.deregister(); }
}

async function check(root) {
  const project = name => fs.mkdir(path.join(root, name)).then(() => path.join(root, name));
  const plain = await project('offline');
  process.env.PATH = '';
  assert.equal(await prepareJs(plain), undefined);
  assert.deepEqual(await fs.readdir(plain), []);
  const local = entry('./données partagées.mjs');
  // Namespace discovery links the module without running browser code.
  await save(plain, local.specifier, 'export let n = window.counter; export function then(){} export default "import";');
  await prepareJs(plain, [local]);
  const direct = await manifest(plain);
  assert.ok(direct.standalone);
  assert.deepEqual(direct.modules, [[local.specifier, ['default', 'n', 'then']]]);
  const index = 'deps/@entries-sources.json';
  const directSources = await json(plain, index);
  assert.equal(directSources.system, null);
  assert.deepEqual(directSources.modules, [[local.specifier, local.specifier.slice(2), false, [], null]]);
  const scopedLocal = entries => runPreparation(() => worker, plain, entries,
    {key: 'local@widget', system: 'local/widget', definition: true});
  await scopedLocal([{...local, private: true}]);
  const privateSources = await json(plain, 'deps/local@widget-sources.json');
  assert.equal(privateSources.system, 'local/widget');
  assert.equal(privateSources.modules[0][2], true);
  await scopedLocal([{...local, private: true}, local]);
  assert.equal((await json(plain, 'deps/local@widget-sources.json')).modules[0][2], false);
  await scopedLocal([]);
  await absent(path.join(plain, 'deps/local@widget-sources.json'));
  await absent(path.join(plain, 'package.json'));
  await absent(path.join(plain, 'package-lock.json'));
  await absent(path.join(plain, 'build'));
  await save(plain, local.specifier, 'export const bad = ;');
  await assert.rejects(prepareJs(plain, [local]), /Cannot prepare.*données/u);
  assert.deepEqual(await manifest(plain), direct);
  assert.deepEqual(await json(plain, index), directSources);
  await prepareJs(plain);
  assert.equal(await readPreparedJs(plain), undefined);
  await absent(path.join(plain, index));

  for (const specifier of ['@scope', '--global', '../outside', './a/../outside', 'x;exec', 'foo@1', 'node:fs', 'x\0y'])
    await assert.rejects(prepareJs(plain, [entry(specifier, '^1')]), /specifier/u);
  await assert.rejects(prepareJs(plain, [entry('@scope/widget/client')]), /Missing version for @scope\/widget from/u);
  await assert.rejects(prepareJs(plain, [entry('react', '^19 || $(false)')]), /invalid npm version/u);
  if (process.platform !== 'win32') {
    const linked = await project('linked');
    await fs.symlink(path.join(plain, 'deps'), path.join(linked, 'deps'));
    await assert.rejects(prepareJs(linked, []), /symlink/u);
  }

  const app = await project('app & data');
  await save(app, 'miricl-entry.mjs', 'export const message = "local file";');
  await save(app, 'bridge.mjs', `
    // UTF-16 offsets after 😀
    import React, {useState} from 'react';
    export {message} from './miricl-entry.mjs';
    export function require() { return 7; }
    export {React as shared, useState as hook};
    export let tick = 0;
    export function increment() { ++tick; }
    export default function view() { return window.document; }
  `);
  const entries = [...react, entry('./bridge.mjs')];
  await save(app, '.npmrc', 'registry=http://127.0.0.1:1/\noffline=true\n');
  const file = await prepareJs(app, entries);
  assert.equal(file, path.join(await fs.realpath(app), 'deps/@entries-modules.js.gz'));
  await absent(path.join(app, 'package.json'));
  await absent(path.join(app, 'node_modules'));
  const pkg = await json(app, 'deps/@entries-npm-modules/package.json');
  assert.ok(pkg.devDependencies.rolldown);
  assert.ok(pkg.dependencies.react && pkg.dependencies['react-dom']);
  const initial = await manifest(app);
  const sourceIndex = await json(app, index);
  const sources = new Map(sourceIndex.modules.map(([name, ...info]) => [name, info]));
  const [filename, hidden, locations, digest] = sources.get('./bridge.mjs');
  assert.equal(filename, 'bridge.mjs');
  assert.equal(hidden, false);
  const source = await fs.readFile(path.join(app, filename), 'utf8');
  assert.equal(createHash('sha256').update(source).digest('hex'), digest);
  for (const name of ['message', 'increment', 'default', 'tick', 'hook']) {
    const [, start, end] = locations.find(row => row[0] === name);
    assert.equal(source.slice(start, end), name);
  }
  const client = sources.get('react-dom/client')[0];
  assert.ok(client.startsWith('deps/@entries-npm-modules/node_modules/react-dom/'));
  assert.ok((await fs.stat(path.join(app, client))).isFile());
  assert.ok(!JSON.stringify(initial).includes(digest));
  assert.match(initial.code, /@license/u);
  assert.match(initial.code, /Permission is hereby granted/u);
  const namespaces = (await import('data:text/javascript;base64,' + Buffer.from(initial.code).toString('base64'))).default;
  const byName = new Map(initial.modules.map(([name], index) => [name, namespaces[index]]));
  const bridge = byName.get('./bridge.mjs');
  assert.equal(bridge.require(), 7);
  assert.equal(bridge.message, 'local file');
  assert.equal(bridge.shared, byName.get('react').default);
  assert.equal(bridge.hook, byName.get('react').useState);
  assert.equal(typeof byName.get('react-dom/client').createRoot, 'function');
  assert.equal(byName.get('react').version, byName.get('react-dom/client').version);
  bridge.increment();
  assert.equal(bridge.tick, 1);
  assert.ok(initial.modules.find(([name]) => name === './bridge.mjs')[1].includes('tick'));

  const version = (await json(app, 'deps/@entries-npm-modules/node_modules/rolldown/package.json')).version;
  const versions = [tools(pkg.devDependencies.rolldown), ...entries];
  const locked = await fs.readFile(path.join(app, 'deps/@entries-npm-modules/package-lock.json'));
  const previous = await readPreparedJs(app);
  // Two systems share a directory but have independent manifests, locks and graphs.
  const scoped = (system, range, update = false) => runPreparation(() => worker, app,
    [entry('react', range)], {key: system.replace('/', '@'), system, update});
  const installedReact = async key =>
    (await json(app, 'deps/' + key + '-npm-modules/node_modules/react/package.json')).version;
  await scoped('app', '18.3.1');
  await scoped('app/demo', '19.0.0');
  await scoped('app/demo', '^19');
  assert.equal(await installedReact('app@demo'), '19.0.0');
  await scoped('app/demo', '^19', true);
  assert.equal(await installedReact('app@demo'), byName.get('react').version);
  assert.equal(await installedReact('app'), '18.3.1');
  for (const [key, name] of [['app', 'app'], ['app@demo', 'app/demo']])
    assert.equal(JSON.parse(gunzipSync(await readPreparedJs(app, key)))[0].system, name);
  assert.deepEqual(await readPreparedJs(app), previous);
  // Existing projects, including their scripts, remain untouched.
  await save(app, 'package.json', JSON.stringify({...pkg, scripts: {preinstall: 'node -e "process.exit(1)"'}}));
  process.env.npm_config_offline = 'true';
  await save(app, 'deps/@entries-npm-modules/package.json', '{"devDependencies":');
  await prepareJs(app, versions);
  assert.deepEqual(await json(app, 'deps/@entries-npm-modules/package.json'), pkg);
  assert.deepEqual(await json(app, index), sourceIndex);
  assert.deepEqual(await readPreparedJs(app), previous);
  assert.deepEqual(await fs.readFile(path.join(app, 'deps/@entries-npm-modules/package-lock.json')), locked);
  // Only an imported local file changes. It is not a declared entry.
  await save(app, 'miricl-entry.mjs', 'export const message = "revised";');
  await prepareJs(app, versions);
  assert.notDeepEqual(await readPreparedJs(app), previous);
  assert.match((await manifest(app)).code, /revised/u);
  await save(app, 'package.json', JSON.stringify({...pkg, devDependencies: {rolldown: version}}));
  await assert.rejects(prepareJs(app, [...entries, tools('0.0.0')]), /rolldown.*package\.json.*ASDF system example/u);
  await assert.rejects(prepareJs(app, [entry('react', '^18')]), /react.*package\.json.*ASDF system example/u);
  await assert.rejects(prepareJs(app, [entry('react', '^19'), {...entry('react', '^20'), source: 'ASDF other'}]),
    /ASDF system example.*ASDF other/u);
  assert.deepEqual(await fs.readFile(path.join(app, 'deps/@entries-npm-modules/package-lock.json')), locked);
  // Matching installed and locked versions are insufficient if they
  // violate both the lock's own declarations and the current project.
  const stale = JSON.parse(locked);
  stale.packages[''].dependencies.react = '^18';
  await save(app, 'package.json', JSON.stringify({...pkg, dependencies: stale.packages[''].dependencies}));
  await save(app, 'deps/@entries-npm-modules/package-lock.json', JSON.stringify(stale));
  await assert.rejects(prepareJs(app, [entry('react', '^18')]), /react.*package-lock\.json.*19\..*package\.json.*ASDF system/u);
  await save(app, 'package.json', JSON.stringify(pkg));
  await save(app, 'deps/@entries-npm-modules/package-lock.json', locked);

  // Change a declared tool constraint and select another entry dynamically.
  pkg.devDependencies.rolldown = version;
  pkg.miricl = {entries: ['./bridge.mjs']};
  pkg.scripts = {check: 'node --version'};
  pkg.description = 'user fields survive';
  await save(app, 'package.json', JSON.stringify(pkg));
  await prepareJs(app, react);
  assert.deepEqual(await json(app, 'package.json'), pkg);
  assert.equal((await json(app, 'deps/@entries-npm-modules/package-lock.json')).packages[''].devDependencies.rolldown, version);
  assert.ok((await manifest(app)).modules.some(([name]) => name === './bridge.mjs'));
  // Simulate an interrupted installation with a missing package and no
  // dependency source available except the original lock and npm's cache.
  await fs.rename(path.join(app, 'deps/@entries-npm-modules/node_modules/react-dom'), path.join(app, 'missing'));
  await prepareJs(app, react);
  assert.equal((await json(app, 'deps/@entries-npm-modules/node_modules/react-dom/package.json')).version, byName.get('react').version);
  await save(app, 'deps/@entries-npm-modules/node_modules/react/package.json', '{"version":');
  await prepareJs(app, react);
  assert.equal((await json(app, 'deps/@entries-npm-modules/node_modules/react/package.json')).version, byName.get('react').version);
  await save(app, 'deps/@entries-npm-modules/node_modules/.package-lock.json', '{"packages":');
  await prepareJs(app, react);
  assert.ok((await json(app, 'deps/@entries-npm-modules/node_modules/.package-lock.json')).packages['node_modules/react']);

  await prepareJs(app, react, true);
  assert.deepEqual(await json(app, 'package.json'), pkg);
  assert.equal((await json(app, 'deps/@entries-npm-modules/package-lock.json')).packages['node_modules/rolldown'].version, version);

  const good = await readPreparedJs(app);
  await fs.mkdir(path.join(app, 'node_modules', 'unrelated'), {recursive: true});
  await save(app, 'node_modules/unrelated/index.js', 'export const found = true;');
  await save(app, 'style.css', 'p {color: red}');
  for (const [source, expected] of [
    ['import "unrelated";', /must be inside|resolve.*unrelated/iu],
    ['import "missing-package";', /resolve.*missing-package/iu],
    ['import "node:fs";', /Unsupported browser dependency/iu],
    ['import "./native.node";', /Unsupported browser dependency/iu],
    ['import "./style.css";', /assets|css/iu],
    ['export const load = path => import(path);', /dynamic import/iu],
    ['export const load = path => require(path);', /require/iu],
    ['export const asset = new URL("file", import.meta.url);', /import\.meta/iu]
  ]) {
    await save(app, 'bad.mjs', source);
    await assert.rejects(prepareJs(app, [...react, entry('./bad.mjs')]), expected);
    assert.deepEqual(await readPreparedJs(app), good);
  }
  await save(app, 'bad.mjs', 'export const fixed = true;');
  await prepareJs(app, [...react, entry('./bad.mjs')]);
  assert.notDeepEqual(await readPreparedJs(app), good);

  const overridden = await project('tool constraint');
  await prepareJs(overridden, [...react, tools(version)]);
  assert.equal((await json(overridden, 'deps/@entries-npm-modules/node_modules/rolldown/package.json')).version, version);
  await save(overridden, 'test.clj', '(ns test)');
  for (const folder of ['build', '.git', '.git-cache', 'node_modules', 'deps', 'deps/git', 'src']) {
    await fs.mkdir(path.join(overridden, folder), {recursive: true});
    await save(overridden, folder + '/source.cljc', '(ns source)');
  }
  const found = await clojureEntries({clojureFunction: () => (text, source) => [source]}, overridden);
  assert.deepEqual(found.map(row => row.specifier).sort(), ['src/source.cljc', 'test.clj']);
  const projectSettings = {paths: ['src/', 'src/nested/', 'optional/'], git: [],
    packages: [['react', '^19'], ['react-dom', '^19']]};
  const vm = {clojureFunction(name) {
    if (name === 'miriclj.internal/project-module-settings') return JSON.parse;
    return (_text, file) => file.endsWith('.cljs') ? ['react-dom/client'] : [];
  }};
  await save(overridden, 'deps.edn', JSON.stringify(projectSettings));
  await fs.mkdir(path.join(overridden, 'src/nested'));
  await save(overridden, 'src/nested/main.cljs', '(ns example)');
  const plan = await prepareClojureProject(vm, overridden);
  assert.deepEqual(plan.entries.filter(row => row.source.endsWith('.cljs')).map(row => row.specifier),
    ['react-dom/client']);
  await prepareJs(overridden, [...plan.entries, tools(version)]);
  await plan.commit();
  const bundled = new Set((await manifest(overridden)).modules.map(([name]) => name));
  assert.ok(bundled.has('react') && bundled.has('react-dom/client') && !bundled.has('react-dom'));
  await assert.rejects(prepareJs(overridden, [...plan.entries, entry('react-dom/client', '^18')]),
    /react-dom.*deps\.edn.*ASDF system example/u);
  await assert.rejects(prepareJs(overridden, [{...entry('react-dom/client', '^19'), constraint: true}]),
    /package name for :npm\/version/u);
  await absent(path.join(overridden, 'deps/@classpath.edn'));
  await checkBinding(await fs.realpath(root), await fs.realpath(path.join(overridden, 'deps/@entries-npm-modules')));
  console.log(`Verified local and npm module preparation, conflicts, restoration and offline bundling on ${process.platform}/${process.arch}.`);
}

const root = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl modules ü '));
try { await check(root); }
finally { await fs.rm(root, {recursive: true, force: true}); }
