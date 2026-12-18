import fs from 'node:fs/promises';
import path from 'node:path';
import {Worker} from 'node:worker_threads';

// ASDF supplies a single encoded filename component for the full system
// name. Explicit JS entries and miriclj have no associated ASDF system.
export function prepared(key) {
  if (key === undefined) return 'deps/@entries-modules.js.gz';
  if (typeof key !== 'string' || !/^[a-z0-9_+~-][a-z0-9_+.@~-]{0,199}$/u.test(key) || key.endsWith('.') ||
      /^(?:con|prn|aux|nul|com[0-9]|lpt[0-9])(?:\.|$)/iu.test(key))
    throw Error('Invalid ASDF dependency directory name.');
  return 'deps/' + key + '-modules.js.gz';
}
const utf8 = new TextDecoder('utf-8', {fatal: true});

export async function readPreparedJs(root = '.', key) {
  try { return await fs.readFile(path.join(root, prepared(key))); }
  catch (error) { if (error.code !== 'ENOENT') throw error; }
}

export async function clojureEntries(vm, root = '.') {
  const discover = vm.clojureFunction('miriclj.internal/javascript-modules');
  const entries = [];
  async function visit(relative) {
    for (const file of await fs.readdir(path.join(root, relative), {withFileTypes: true})) {
      const source = relative + file.name;
      if (file.isDirectory() && !['build', 'deps', 'node_modules', '.git'].includes(file.name))
        await visit(source + '/');
      if (file.isFile() && /\.cljc?$/iu.test(source)) {
        const text = utf8.decode(await fs.readFile(path.join(root, source)));
        for (const specifier of discover(text, source)) entries.push({specifier, source});
      }
    }
  }
  await visit('');
  return entries;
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
