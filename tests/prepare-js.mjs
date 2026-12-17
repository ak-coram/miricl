// Real project-local installs. Run on each supported npm/Node platform.
import assert from 'node:assert/strict';
import {fork} from 'node:child_process';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {gunzipSync} from 'node:zlib';
import {clojureEntries, prepareJs, readPreparedJs} from '../scripts/prepare-js.mjs';

const save = (dir, file, text) => fs.writeFile(path.join(dir, file), text);
const json = async (dir, file) => JSON.parse(await fs.readFile(path.join(dir, file), 'utf8'));
const manifest = async dir => {
  const bundles = JSON.parse(gunzipSync(await readPreparedJs(dir)));
  assert.ok(Array.isArray(bundles) && bundles.length === 1);
  return bundles[0];
};
const entry = (specifier, version) => ({specifier, version, source: 'ASDF system example'});
const tools = version => ({...entry('rolldown', version), tool: true});
// The range must reach npm as one argument even with shell metacharacters.
const react = [entry('react', '>=19 <20 || 19.x'), entry('react-dom/client', '^19')];
const absent = async file => assert.rejects(fs.stat(file), {code: 'ENOENT'});

async function check(root) {
  const project = name => fs.mkdir(path.join(root, name)).then(() => path.join(root, name));
  const plain = await project('offline');
  const pathBefore = process.env.PATH;
  try {
    process.env.PATH = '';
    assert.equal(await prepareJs(plain), undefined);
    await assert.rejects(prepareJs(plain, react), /npm on PATH/u);
    assert.deepEqual(await fs.readdir(plain), []);
    const local = entry('./données partagées.mjs');
    // Namespace discovery links the module without running browser code.
    await save(plain, local.specifier, 'export let n = window.counter; export function then(){} export default "import";');
    await prepareJs(plain, [local]);
    const direct = await manifest(plain);
    assert.ok(direct.standalone);
    assert.deepEqual(direct.modules, [[local.specifier, ['default', 'n', 'then']]]);
    await absent(path.join(plain, 'package.json'));
    await absent(path.join(plain, 'package-lock.json'));
    await absent(path.join(plain, 'build'));
    await save(plain, local.specifier, 'export const bad = ;');
    await assert.rejects(prepareJs(plain, [local]), /Cannot prepare.*données/u);
    assert.deepEqual(await manifest(plain), direct);
    await prepareJs(plain);
    assert.equal(await readPreparedJs(plain), undefined);
  } finally { process.env.PATH = pathBefore; }

  // A package-local npm.cmd uses ../npm, and a Unix version manager can
  // put an executable wrapper outside of npm's own installation. Verify
  // that both find an incomplete installation and diagnose it before use.
  const windows = process.platform === 'win32';
  const shim = await project('tools & npm');
  const bin = path.join(shim, windows ? 'node_modules/.bin' : 'bin');
  const npm = path.join(shim, 'node_modules/npm');
  const semver = path.join(npm, 'node_modules/semver');
  for (const dir of [bin, path.join(npm, 'bin'), semver]) await fs.mkdir(dir, {recursive: true});
  await save(npm, 'bin/npm-cli.js', 'process.exit(1);');
  await save(semver, 'index.js', 'require("node:fs").writeFileSync(__dirname + "/checked", "yes");');
  if (windows) await save(bin, 'npm.cmd', '@exit /b 1\r\n');
  else await fs.writeFile(path.join(bin, 'npm'),
    '#!/bin/sh\n[ "$1" = root ] && [ "$2" = --global ] || exit 1\necho "${0%/*}/../node_modules"\n', {mode: 0o755});
  try {
    process.env.PATH = windows ? '"' + bin + '"' : bin;
    await assert.rejects(prepareJs(plain, react), /npm's semver implementation/u);
    assert.equal(await fs.readFile(path.join(semver, 'checked'), 'utf8'), 'yes');
  } finally { process.env.PATH = pathBefore; }

  for (const specifier of ['@scope', '--global', '../outside', './a/../outside', 'x;exec', 'foo@1', 'node:fs', 'x\0y'])
    await assert.rejects(prepareJs(plain, [entry(specifier, '^1')]), /specifier/u);
  await assert.rejects(prepareJs(plain, [entry('@scope/widget/client')]), /Missing version for @scope\/widget from/u);
  await assert.rejects(prepareJs(plain, [entry('react', '^19 || $(false)')]), /invalid npm version/u);

  const app = await project('app & data');
  await save(app, 'miricl-entry.mjs', 'export const message = "local file";');
  await save(app, 'bridge.mjs', `
    import React, {useState} from 'react';
    export {message} from './miricl-entry.mjs';
    export function require() { return 7; }
    export {React as shared, useState as hook};
    export let tick = 0;
    export function increment() { ++tick; }
    export default function view() { return window.document; }
  `);
  const entries = [...react, entry('./bridge.mjs')];
  const file = await prepareJs(app, entries);
  assert.equal(file, path.join(await fs.realpath(app), 'node_modules/.miricl/miricl.js.gz'));
  const pkg = await json(app, 'package.json');
  assert.ok(pkg.devDependencies.rolldown);
  assert.ok(pkg.dependencies.react && pkg.dependencies['react-dom']);
  const initial = await manifest(app);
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

  const version = (await json(app, 'node_modules/rolldown/package.json')).version;
  const versions = [tools(version), ...entries];
  const locked = await fs.readFile(path.join(app, 'package-lock.json'));
  const previous = await readPreparedJs(app);
  // Fail any unnecessary installation, even if npm would use its cache.
  await save(app, 'package.json', JSON.stringify({...pkg, scripts: {preinstall: 'node -e "process.exit(1)"'}}));
  process.env.npm_config_offline = 'true';
  await prepareJs(app, versions);
  assert.deepEqual(await readPreparedJs(app), previous);
  assert.deepEqual(await fs.readFile(path.join(app, 'package-lock.json')), locked);
  // Only an imported local file changes. It is not a declared entry.
  await save(app, 'miricl-entry.mjs', 'export const message = "revised";');
  await prepareJs(app, versions);
  assert.notDeepEqual(await readPreparedJs(app), previous);
  assert.match((await manifest(app)).code, /revised/u);
  await assert.rejects(prepareJs(app, [...entries, tools('0.0.0')]), /rolldown.*package\.json.*ASDF system example/u);
  await assert.rejects(prepareJs(app, [entry('react', '^18')]), /react.*package\.json.*ASDF system example/u);
  await assert.rejects(prepareJs(app, [entry('react', '^19'), {...entry('react', '^20'), source: 'ASDF other'}]),
    /ASDF system example.*ASDF other/u);
  assert.deepEqual(await fs.readFile(path.join(app, 'package-lock.json')), locked);
  // Matching installed and locked versions are insufficient if they
  // violate both the lock's own declarations and the current project.
  const stale = JSON.parse(locked);
  stale.packages[''].dependencies.react = '^18';
  await save(app, 'package.json', JSON.stringify({...pkg, dependencies: stale.packages[''].dependencies}));
  await save(app, 'package-lock.json', JSON.stringify(stale));
  await assert.rejects(prepareJs(app, [entry('react', '^18')]), /react.*package-lock\.json.*19\..*package\.json.*ASDF system/u);
  await save(app, 'package.json', JSON.stringify(pkg));
  await save(app, 'package-lock.json', locked);

  // Change a declared tool constraint and select another entry dynamically.
  pkg.devDependencies.rolldown = version;
  pkg.miricl = {entries: ['./bridge.mjs']};
  pkg.scripts = {check: 'node --version'};
  pkg.description = 'user fields survive';
  await save(app, 'package.json', JSON.stringify(pkg));
  await prepareJs(app, react);
  assert.deepEqual(await json(app, 'package.json'), pkg);
  assert.equal((await json(app, 'package-lock.json')).packages[''].devDependencies.rolldown, version);
  assert.ok((await manifest(app)).modules.some(([name]) => name === './bridge.mjs'));
  // Simulate an interrupted installation with a missing package and no
  // dependency source available except the original lock and npm's cache.
  await fs.rename(path.join(app, 'node_modules/react-dom'), path.join(app, 'missing'));
  await prepareJs(app, react);
  assert.equal((await json(app, 'node_modules/react-dom/package.json')).version, byName.get('react').version);
  await save(app, 'node_modules/react/package.json', '{"version":');
  await prepareJs(app, react);
  assert.equal((await json(app, 'node_modules/react/package.json')).version, byName.get('react').version);
  await save(app, 'node_modules/.package-lock.json', '{"packages":');
  await prepareJs(app, react);
  assert.ok((await json(app, 'node_modules/.package-lock.json')).packages['node_modules/react']);

  const good = await readPreparedJs(app);
  await save(app, 'style.css', 'p {color: red}');
  for (const [source, expected] of [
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
  assert.equal((await json(overridden, 'node_modules/rolldown/package.json')).version, version);
  await save(overridden, 'test.clj', '(ns test)');
  for (const folder of ['build', '.git', 'node_modules', 'src']) {
    await fs.mkdir(path.join(overridden, folder), {recursive: true});
    await save(overridden, folder + '/source.cljc', '(ns source)');
  }
  const found = await clojureEntries({clojureFunction: () => (text, source) => [source]}, overridden);
  assert.deepEqual(found.map(row => row.specifier).sort(), ['src/source.cljc', 'test.clj']);
  console.log(`Verified local and npm module preparation, conflicts, restoration and offline bundling on ${process.platform}/${process.arch}.`);
}

// Windows keeps Rolldown's native binary locked until its process exits.
if (process.send && process.argv[2] === '--child') {
  await check(process.argv[3]);
} else {
  const root = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl modules ü '));
  try {
    const child = fork(new URL(import.meta.url), ['--child', root]);
    const [status] = await once(child, 'exit');
    assert.equal(status, 0);
  } finally { await fs.rm(root, {recursive: true, force: true}); }
}
