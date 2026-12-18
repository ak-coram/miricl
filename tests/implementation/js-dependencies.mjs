// Real ASDF selection, Quicklisp installation and incremental loading.
// Only the dist and the JavaScript packages are supplied by the test.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {HostFilesystem} from '../../scripts/host-filesystem.mjs';
import {runPreparation, projectPreparation} from '../../scripts/js-project.mjs';
import {gzipSync} from 'node:zlib';
import {quicklispDist} from '../quicklisp-fixture.mjs';

const root = path.resolve(process.argv[2] ?? '.');
const fixture = file => readFileSync(new URL('../fixtures/js-dependencies/' + file, import.meta.url));
const dist = quicklispDist(file => fixture('dist/' + file), [
  {name: 'js-definitions', sources: ['feature.lisp']}, {name: 'js-selected'}, {name: 'js-remote'}
]);
const image = await fs.readFile(path.join(root, 'miricl.wasm'));
const library = await fs.readFile(path.join(root, 'miricl-asdf.wasm'));
const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-js-asdf-'));
const original = globalThis.fetch;
const requests = [];

async function prepare(revision) {
  const file = path.join(directory, 'deps/js-study-modules.js.gz');
  const modules = ['widget/client', './widget.mjs', '@scope/ticks/MixedCase', 'tick-source'];
  const graph = {system: 'js-study', modules: modules.map(name => name === 'widget/client' ? [name, [], true] : [name, []]),
    code: `export default [{}, {revision: ${revision}}, {}, {}];`};
  await fs.writeFile(file, gzipSync(JSON.stringify([graph])));
  return file;
}

async function check(prepared) {
  const rows = [];
  const started = Promise.withResolvers(), release = Promise.withResolvers(), finished = Promise.withResolvers();
  let blocked = false, failure;
  const submit = projectPreparation(async entries => {
    if (failure) throw failure;
    if (blocked) {
      started.resolve();
      await release.promise;
    }
    rows.push(...entries);
  }, () => {
    if (blocked) finished.resolve();
  });
  const vm = await loadMiricl(image, {
    imports: {miriclCommand: {
      dependencyMode: () => 'interactive',
      started: () => started.promise,
      prepareProject(entries, missing, update, key, system) {
        assert.equal(missing, '');
        assert.equal(update, false);
        assert.equal(key, 'js-study');
        assert.equal(system, 'js-study');
        return submit(entries);
      }
    }}
  });
  const mount = new HostFilesystem(vm, directory, true);
  const run = text => vm.evaluateAsync(text, {eof: true});
  async function discover() {
    rows.length = 0;
    await run('(discover-study)');
    for (const [name, version, system, kind = 'module'] of [
      ['widget/client', '^4', 'js-study'], ['./widget.mjs', '', 'js-study'],
      ['rolldown', '^1', 'js-study', 'tool'], ['rolldown', '>=1.0.0', 'js-remote', 'tool'],
      ['@scope/ticks/MixedCase', '~2.3', 'js-selected'], ['tick-source', '', 'js-remote']
    ]) assert.ok(rows.some(row => row[0] === name && row[1] === version && row[2] === system && row[3] === kind),
      `Missing ${name} from ${system} in ${JSON.stringify(rows)}`);
    assert.deepEqual(rows.filter(row => row[4] === 'private').map(row => row[0]), ['widget/client']);
    assert.ok(!rows.some(([name]) => ['excluded', 'wrong-project'].includes(name)));
  }
  try {
    vm.mountFile('/miricl-asdf.wasm', library);
    await run(fixture('test.lisp').toString());
    assert.equal(vm.evaluate('(handler-case (discover-study) (js:cannot-await () t))').output, 'T\n');
    await assert.rejects(run('(miricl-asdf:prepare-deps :js-study/bad)'), /Invalid .*NPM-DEPENDS-ON.*js-study\/bad/iu);
    assert.deepEqual(rows, []);
    await discover();
    await run('(check-no-app-load)');
    if (!prepared) {
      blocked = true;
      await run('(interrupt-install)');
      await assert.rejects(run('(discover-study)'), /Another preparation is running/u);
      release.resolve();
      await finished.promise;
      blocked = false;
      failure = Error('cannot fetch @scope/ticks');
      await assert.rejects(run('(discover-study)'), /cannot fetch @scope\/ticks/u);
      failure = undefined;
      await discover();
      await assert.rejects(run('(load-study)'), /widget\/client.*--prepare-deps/u);
      await run('(check-no-app-load)');
      await discover();
    } else {
      await run('(load-study)');
      await discover(); // Include systems even after ordinary load actions have been satisfied.
      await run('(check-up-to-date)');
      const file = await prepare(2);
      // ASDF compares whole seconds. Make the dependency unambiguously newer.
      const newer = new Date(Date.now() + 2000);
      await fs.utimes(file, newer, newer);
      mount.refresh();
      await run('(check-dependency-change)');
    }
    await mount.publish();
  } finally { mount.close(); vm.close(); }
}

try {
  await assert.rejects(runPreparation(() => 'throw Error("worker startup failed")', directory, []),
    /worker startup failed/u);
  const local = path.join(directory, 'deps/quicklisp/local-projects/js-selected');
  await fs.mkdir(local, {recursive: true});
  await fs.writeFile(path.join(local, 'js-selected.asd'), fixture('js-selected.asd'));
  for (const file of ['js-study.asd', 'app.lisp']) await fs.writeFile(path.join(directory, file), fixture(file));
  globalThis.fetch = async url => {
    requests.push(url.pathname);
    if (url.protocol !== 'https:' || !dist.has(url.pathname)) throw Error('Offline');
    return new Response(dist.get(url.pathname));
  };
  await check(false);
  assert.ok(requests.includes('/js-definitions.tgz') && requests.includes('/js-remote.tgz'));
  assert.ok(!requests.includes('/js-selected.tgz'), 'Quicklisp must prefer the local project.');
  await prepare(1);
  requests.length = 0;
  await check(true);
  assert.deepEqual(requests, []);
  console.log('Verified ASDF JavaScript selection, local projects, transitive installation and changed inputs.');
} finally {
  globalThis.fetch = original;
  await fs.rm(directory, {recursive: true, force: true});
}
