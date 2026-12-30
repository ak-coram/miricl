import {randomUUID} from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import {Worker} from 'node:worker_threads';
import {prepareGitDependencies, projectDirectory} from './git-dependencies.mjs';

// ASDF supplies a single encoded filename component for the full system
// name. Explicit JS entries and guest projects have no associated ASDF system.
export function prepared(key) {
  if (key === undefined) return 'deps/@entries-modules.js.gz';
  const name = typeof key === 'string' && key.replace(/~(?:browser\+node|browser\+wasi|node\+wasi|node|browser|wasi|all)$/u, '');
  if (!(name === '@entries' && key !== name) &&
      (!name || !/^[a-z0-9_+~-][a-z0-9_+.@~-]{0,199}$/u.test(name) || name.endsWith('.') ||
       /^(?:con|prn|aux|nul|com[0-9]|lpt[0-9])(?:\.|$)/iu.test(name)))
    throw Error('Invalid ASDF dependency directory name.');
  return 'deps/' + key + '-modules.js.gz';
}
const utf8 = new TextDecoder('utf-8', {fatal: true});

export async function readPreparedJs(root = '.', key) {
  try { return await fs.readFile(path.join(root, prepared(key))); }
  catch (error) { if (error.code !== 'ENOENT') throw error; }
}

const ignored = new Set(['build', 'deps', 'node_modules', '.git', '.git-cache']);

async function sourceDirectory(root, relative) {
  let directory = root;
  for (const part of relative.split('/')) {
    if (!part) continue;
    directory = path.join(directory, part);
    try {
      if (!(await fs.lstat(directory)).isDirectory())
        throw Error('Expected a project source directory at ' + directory);
    } catch (error) { if (error.code === 'ENOENT') return false; throw error; }
  }
  return true;
}

// Keep the previous classpath in effect until npm preparation succeeds too.
// The guest compares the embedded manifest with the project's current text.
async function publishClasspath(root, manifest, paths) {
  if (!await sourceDirectory(root, 'deps')) {
    if (paths) throw Error('Missing prepared Git dependencies under ' + root);
    return;
  }
  const file = path.join(root, 'deps', '@classpath.edn');
  if (!paths) return fs.rm(file, {force: true});
  const next = file + '.' + randomUUID();
  try {
    const text = '{:manifest ' + JSON.stringify(manifest) + ' :paths ' + JSON.stringify([...paths]) + '}\n';
    await fs.writeFile(next, text, {flag: 'wx'});
    await fs.rename(next, file);
  } finally { await fs.rm(next, {force: true}); }
}

// Keep directory traversal here and source syntax in the language's reader.
// Do not follow symlinks or scan generated dependency trees.
export async function scanModuleEntries(root, directories, extension, discover) {
  const entries = [], visited = new Set();
  async function visit(relative) {
    if (visited.has(relative)) return;
    visited.add(relative);
    for (const file of await fs.readdir(path.join(root, relative), {withFileTypes: true})) {
      const source = relative ? relative + '/' + file.name : file.name;
      if (file.isDirectory() && !ignored.has(file.name.toLowerCase())) await visit(source);
      if (file.isFile() && extension.test(source)) {
        try {
          const contents = utf8.decode(await fs.readFile(path.join(root, source)));
          for (const specifier of discover(contents, source)) entries.push({specifier, source});
        } catch (error) { throw Error(source + ': ' + error.message, {cause: error}); }
      }
    }
  }
  for (const relative of directories)
    if (await sourceDirectory(root, relative)) await visit(relative);
  return entries;
}

export async function prepareClojureProject(vm, root = '.', options) {
  root = await fs.realpath(root);
  let text;
  try { text = utf8.decode(await fs.readFile(path.join(root, 'deps.edn'))); }
  catch (error) { if (error.code !== 'ENOENT') throw error; }
  const settings = vm.clojureFunction('miriclj.internal/project-module-settings');
  const project = text === undefined ? {paths: [''], packages: [], git: []} : settings(text);
  const libraries = await prepareGitDependencies(root, project, settings, options);
  const discover = vm.clojureFunction('miriclj.internal/javascript-modules');
  const entries = [], directories = [], paths = new Set();
  for (const {root: base, project: config} of [{root: '', project}, ...libraries]) {
    const source = path.posix.join(base, 'deps.edn');
    if (base) {
      const missing = config.unsupported.filter(name => name !== 'org.clojure/clojure');
      if (missing.length) throw Error(source + ' requires unsupported dependencies ' + missing.join(', '));
    }
    for (const [specifier, version] of config.packages)
      entries.push({specifier, version, source, constraint: true});
    for (const value of config.paths) {
      const dir = projectDirectory(value);
      const relative = base && dir ? base + '/' + dir : base || dir;
      if (base) paths.add(relative);
      // An explicit :paths entry can select generated application sources.
      // Keep package installations out of the application's own scan.
      if (!base && /^(?:deps|node_modules|\.git-cache)(?:\/|$)/iu.test(dir)) continue;
      directories.push(relative);
    }
  }
  const imports = await scanModuleEntries(root, directories, /\.clj[cs]?$/iu, discover);
  return {entries: entries.concat(imports), commit: () => publishClasspath(root, text, libraries.length ? paths : null)};
}

export async function clojureEntries(vm, root, options) {
  return (await prepareClojureProject(vm, root, options)).entries;
}

// Each preparation gets its own JS module cache. On Windows prepare-js
// also accounts for native bindings that outlive the worker.
export async function runPreparation(asset, directory, declarations, {definition = false, update = false, key, system} = {}) {
  const worker = new Worker(asset('npm').toString(), {
    eval: true, execArgv: [], workerData: {directory, declarations, definition, update, key, system}
  });
  return new Promise((resolve, reject) => {
    let reply, failure;
    worker.once('message', value => { reply = value; });
    worker.once('error', error => { failure = error; });
    worker.once('exit', code => {
      if (failure) reject(failure);
      else if (code || !reply) reject(Error('JavaScript preparation worker stopped (' + code + ').'));
      else if (reply.error) reject(Error(reply.error));
      else resolve(reply.result);
    });
  });
}

// An interrupt detaches the Lisp waiter. The worker still owns the project
// until it exits, even when it fails after writing part of the installation.
export function projectPreparation(prepare, refresh) {
  let busy = false;
  return async function (...args) {
    if (busy) throw Error('Another preparation is running.');
    busy = true;
    try { return await prepare(...args); }
    finally {
      busy = false;
      refresh();
    }
  };
}
