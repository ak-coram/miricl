import assert from 'node:assert/strict';
import {execFile} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {promisify} from 'node:util';
import {prepareGitDependencies} from '../scripts/git-dependencies.mjs';
import {prepareClojureProject} from '../scripts/js-project.mjs';
import {withGitFixture} from './git-fixture.mjs';

const project = (...git) => ({paths: ['src/'], packages: [], unsupported: [], git});
const manifest = text => text == null ? project() : JSON.parse(text);

// Keep tag and host-inference tests offline. Intercept Git's fetch argv,
// forwarding only the known local fixture and its exact commit to Git.
async function tagFixture(root, url, sha) {
  const run = promisify(execFile);
  const fetches = [];
  const config = path.join(root, 'user config');
  function execute(executable, args, options) {
    assert.equal(options.shell, false);
    if (args.includes('fetch')) {
      assert.equal(options.env.GIT_CONFIG_GLOBAL, config);
      fetches.push(args.splice(-2, 2, url, sha));
      options.env.GIT_ALLOW_PROTOCOL = 'file';
    } else {
      assert.equal(options.env.GIT_CONFIG_GLOBAL, '/dev/null');
      assert.equal(options.env.GIT_CONFIG_NOSYSTEM, '1');
    }
    return run(executable, args, options);
  }
  const prepareTag = dep => prepareGitDependencies(root, project(dep), manifest, {execute});
  const dep = {name: 'io.github.demo/thing', sha: sha.slice(0, 7), tag: 'release/v1'};
  const previous = process.env.GIT_CONFIG_GLOBAL;
  process.env.GIT_CONFIG_GLOBAL = config;
  try {
    const [library] = await prepareTag(dep);
    assert.ok(library.root.endsWith(sha));
    assert.deepEqual(fetches.shift(), ['https://github.com/demo/thing.git', 'refs/tags/release/v1']);
    const ssh = 'git@example.org:demo/thing.git';
    await assert.rejects(prepareTag({...dep, url: ssh, sha: sha[0] === 'a' ? 'b' : 'a'}), /does not match pinned/);
    assert.deepEqual(fetches.shift(), [ssh, 'refs/tags/release/v1']);
  } finally {
    if (previous == null) delete process.env.GIT_CONFIG_GLOBAL;
    else process.env.GIT_CONFIG_GLOBAL = previous;
  }
}

await withGitFixture(async ({root, upstream, url, commit}) => {
  const prepare = (dependencies, update = false) => prepareGitDependencies(root, dependencies, manifest, {update});
  const sha = await commit('original', {'src/original.cljc': '(ns original)\n'});
  const leaf = {name: 'example/leaf', url, sha};
  const child = project(leaf);
  child.packages.push(['react', '^19']);
  child.unsupported.push('org.clojure/clojure');
  const branch = {name: 'example/branch', url, root: 'packages/one',
    sha: await commit('two projects', {
      'packages/one/deps.edn': JSON.stringify(child),
      'packages/one/src/example/main.clj': '(ns example.main)\n',
      'packages/two/src/example/extra.cljc': '(ns example.extra)\n',
      'src/original.cljc': '(ns changed)\n'
    })};
  const extra = {...branch, root: './packages/two/', name: 'example/extra'};
  const dependencies = project(branch, extra);
  const results = await prepare(dependencies);
  const source = (dep, file) => path.join(root, 'deps/git', dep.sha, dep.root ?? '', file);
  assert.deepEqual(results.find(item => item.root.endsWith('packages/one')).project, child);
  assert.ok(results.some(item => item.root.endsWith('packages/two')));
  assert.ok(results.some(item => item.root.endsWith(sha)));
  assert.equal(await fs.readFile(source(leaf, 'src/original.cljc'), 'utf8'), '(ns original)\n');
  assert.equal(await fs.readFile(source(branch, 'src/example/main.clj'), 'utf8'), '(ns example.main)\n');
  await assert.rejects(fs.stat(source(leaf, '.git')), {code: 'ENOENT'});
  assert.deepEqual(await prepare(project(branch, extra, leaf)), results);
  assert.deepEqual(await prepare(dependencies, true), results);
  await assert.rejects(prepare(project(leaf, {...branch, name: leaf.name})), /Conflicting Git dependencies/);
  await assert.rejects(prepare(project({...leaf, root: 'missing'})), /directory/);
  await tagFixture(root, url, sha);

  const vm = {clojureFunction(name) {
    if (name === 'miriclj.internal/project-module-settings') return manifest;
    return (_text, file) => [file];
  }};
  const configured = JSON.stringify({...dependencies, unsupported: ['mixed/project']}, null, 2);
  const file = path.join(root, 'deps.edn'), classpath = path.join(root, 'deps/@classpath.edn');
  await fs.writeFile(file, configured);
  const plan = await prepareClojureProject(vm, root);
  await assert.rejects(fs.stat(classpath), {code: 'ENOENT'});
  const entry = plan.entries.find(row => row.specifier === 'react');
  assert.equal(entry.version, '^19');
  assert.ok(entry.source.endsWith('/packages/one/deps.edn'));
  for (const {root: base} of results)
    assert.ok(plan.entries.some(row => row.source.startsWith(base + '/src/')));
  await plan.commit();
  const previous = await fs.readFile(classpath, 'utf8');
  assert.ok(previous.includes(JSON.stringify(configured)));
  for (const {root: base} of results) assert.ok(previous.includes(JSON.stringify(base + '/src')));
  const unsupported = {clojureFunction(name) {
    if (name === 'miriclj.internal/project-module-settings')
      return text => text === configured ? dependencies : {...manifest(text), unsupported: ['missing/library']};
    return () => [];
  }};
  await assert.rejects(prepareClojureProject(unsupported, root), /missing\/library/);
  assert.equal(await fs.readFile(classpath, 'utf8'), previous);
  await fs.writeFile(file, JSON.stringify(project()));
  await (await prepareClojureProject(vm, root)).commit();
  await assert.rejects(fs.stat(classpath), {code: 'ENOENT'});

  for (const root of ['../other', 'x/../../other', 'C:/abs', '/abs', 'a\\b', 'name:stream',
                      'lib/NUL', 'LPT1.txt', 'con.txt', 'COM²', '.GiT', 'trailing.', 'trailing '])
    await assert.rejects(prepare(project({...leaf, root})), /path component|project directory/);
  for (const fields of [{sha: null}, {sha: sha.slice(0, 7)}, {sha: '--help'}, {url: null},
                        {url: 'C:\\repo'}, {url: 'ext::bad'}, {url: '--upload-pack=bad'},
                        {url: 'file://example.org/repo'}, {url: 'https://user:secret@example.com/repo'},
                        {url: 'https://user@example.com/repo'}, {url: 'ssh://git@example.org/repo%0A'},
                        {url: 'ssh://-option/repo'}, {tag: 'bad..tag'}, {tag: 'v1:'}, {tag: '-x'}])
    await assert.rejects(prepare(project({...leaf, ...fields})), /:git\/|Invalid URL/);

  // An offline preparation still works after a failed explicit refresh.
  await fs.rename(upstream, upstream + '-offline');
  await assert.rejects(prepare(dependencies, true), /fetch/);
  const offline = {execute: () => assert.fail('cached preparation started Git')};
  assert.deepEqual(await prepareGitDependencies(root, dependencies, manifest, offline), results);
  await fs.writeFile(source(leaf, 'src/original.cljc'), '(ns edited)');
  await assert.rejects(prepare(dependencies), /Modified Git dependency/);
  console.log('Git dependencies passed');
});
