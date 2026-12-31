#!/usr/bin/env node
// The protocol runs in its own miricl instance. Tool-started REPLs run
// independently of this stdio connection, including across client restarts.
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import path from 'node:path';
import {createInterface} from 'node:readline';
import {loadMiricl, readMiriclFile} from '../scripts/miricl-loader.mjs';
import {measureWasm} from '../scripts/wasm-size.mjs';
import {active, result, sessions, stop, submit} from '../scripts/kernel-queue.mjs';
import {changes, digest, kinds, start} from '../scripts/kernel-repl.mjs';
import {miricljKinds} from '../miriclj/kernel-repl.mjs';
import {mirielKinds} from '../miriel/kernel-repl.mjs';
import {connectInspector} from './inspect.mjs';

const guests = {miriclj: miricljKinds, miriel: mirielKinds};
let catalog = {...kinds, ...miricljKinds, ...mirielKinds,
  native: {...kinds.native, inspector: connectInspector},
  wasm: {...kinds.wasm, inspector: connectInspector}};
const entry = path.resolve(process.argv[1]);
let root, launcher, defaultKind;

async function localFile(file, image = false) {
  if (!file || path.isAbsolute(file) || (image && !/\.wasm(?:\.gz)?$/.test(file)))
    throw Error('Expected a project-relative ' + (image ? '.wasm or .wasm.gz path.' : 'file path.'));
  const resolved = path.resolve(file);
  if (!resolved.startsWith(root + path.sep) || !(await fs.realpath(resolved)).startsWith(root + path.sep))
    throw Error('File is outside the project.');
  if (!(await fs.stat(resolved)).isFile()) throw Error('Expected a regular file.');
  return path.relative(root, resolved);
}

async function launch({waitMs = 5000, ...options}) {
  const {name} = options;
  if (options.image !== undefined) options.image = await localFile(options.image, true);
  // Re-enter the same executable for the checkout, shell bootstrap or npm
  // installation. Keep bootstrap text and flags in their original argv slots.
  const argv = [...process.execArgv, '--', entry, ...(launcher ? ['--mcp'] : [])];
  const child = spawn(process.execPath, argv, {
    env: {...process.env, MIRICL_MCP_WORKER: JSON.stringify(options)},
    stdio: ['ignore', 'ignore', 'ignore', 'ipc'], detached: true, windowsHide: true,
  });
  const started = await new Promise((resolve, reject) => {
    child.once('error', reject);
    child.once('exit', code => reject(Error('REPL exited before startup: ' + code)));
    child.once('message', message => {
      if (child.connected) child.disconnect();
      child.unref();
      resolve(message);
    });
  });
  if (started.error) return started;
  return {...started, ...await retrieve({name, id: started.id, waitMs})};
}

// Only project a window in the response. The persisted result remains intact
// for clients using a different filter, a different field or no limit at all.
function windowed(reply, {field, contains, offset, limit}) {
  if (reply.pending || [field, contains, offset, limit].every(v => v === undefined)) return reply;
  field ??= 'output';
  offset ??= 0;
  const {output, value, backtrace, diagnostic, ...rest} = reply;
  const text = reply[field] ?? '';
  const window = {field, offset, totalLines: 0, matches: 0};
  if (contains !== undefined) window.lineNumbers = [];
  const selected = [];
  for (let start = 0; start < text.length;) {
    const end = text.indexOf('\n', start);
    const next = end < 0 ? text.length : end + 1;
    const line = text.slice(start, next);
    start = next;
    window.totalLines++;
    if (contains !== undefined && !line.includes(contains)) continue;
    if (window.matches++ < offset || selected.length === limit) continue;
    selected.push(line);
    window.lineNumbers?.push(window.totalLines);
  }
  if (offset + selected.length < window.matches) window.nextOffset = offset + selected.length;
  const excerpt = selected.join('');
  if (field !== 'error' || reply.error) rest[field] = field === 'error' && !excerpt.trim() ?
    'Request failed. Read the full result for details.' : excerpt;
  return {...rest, window};
}

async function retrieve({name, id, waitMs, ...options}) {
  try { return windowed(await result(name, id, waitMs), options); }
  catch (e) { return {name, id, error: e.message}; }
}

async function target(name, {instance, browserId}) {
  const session = await active(name, instance);
  if (!session) throw Error('No running REPL named ' + name);
  if (!['ready', 'busy'].includes(session.state)) throw Error(name + ' is ' + session.state + '.');
  if (session.kind === 'browser' && session.browser?.state !== 'connected')
    throw Error('No browser connected. Open ' + session.url + ' and wait for the page to mount.');
  if (browserId !== undefined && browserId !== session.browser?.id)
    throw Error('Browser connection has changed. Check repl_sessions.');
  return session;
}

async function execute(operation, args) {
  const {key, instance} = args;
  if (key !== undefined && (!instance || !key)) throw Error('Supply a nonempty key and an instance.');
  const names = args.names ?? [args.name];
  const targets = await Promise.all(names.map(name => target(name, args)));
  if (new Set(targets.map(s => s.browser?.language ?? s.language)).size !== 1)
    throw Error('Compare sessions of the same language.');
  const file = args.file === undefined ? undefined : await localFile(args.file);
  const source = file === undefined ? args.code :
    new TextDecoder('utf-8', {fatal: true}).decode(await fs.readFile(file));
  let inspect;
  if (operation === 'repl_inspect') {
    if (!targets[0].inspection) throw Error('Inspection requires a miricl compiler session started by miricl-mcp.');
    inspect = {package: args.package ?? 'CL-USER', symbol: args.symbol, view: args.view ?? 'summary'};
  }
  const results = [], cache = new Map();
  for (const session of targets) {
    const {name, instance} = session;
    try {
      const changed = await changes(session, catalog, cache);
      const id = await submit(session, source, file, {key, inspect, reload: operation === 'dev_reload'});
      const reply = await retrieve({...args, name, id, waitMs: args.waitMs ?? 5000});
      results.push({...reply, changed});
      if (reply.pending || reply.pending === undefined) break;
    } catch (e) {
      results.push({name, instance, error: e.message});
      break;
    }
  }
  return args.names ? {results, notStarted: names.slice(results.length)} : results[0];
}

async function measure({file, baseline}) {
  const image = measureWasm(await localFile(file, true));
  if (baseline === undefined) return {image};
  const before = measureWasm(await localFile(baseline, true));
  const delta = {rawBytes: image.rawBytes - before.rawBytes,
    downloadBytes: image.downloadBytes - before.downloadBytes};
  if (image.gzipBytes !== undefined && before.gzipBytes !== undefined)
    delta.gzipBytes = image.gzipBytes - before.gzipBytes;
  const sizes = new Map(before.sections.map(({name, bytes}) => [name, -bytes]));
  for (const {name, bytes} of image.sections) sizes.set(name, (sizes.get(name) ?? 0) + bytes);
  delta.sections = Object.fromEntries(sizes);
  return {image, baseline: before, delta};
}

async function controller() {
  if (launcher) {
    const image = launcher('image'), library = launcher('mcpProtocol');
    // The single-file bootstrap keeps its original assets in memory. Check
    // the file on disk too, so replacing a live launcher is observable.
    const version = digest([digest(image), digest(library), digest(launcher('mcp')),
      digest(await fs.readFile(entry))].join(''));
    return {image, library, version};
  }
  const image = await readMiriclFile(path.resolve(process.env.MIRICL_BUILD_DIR ?? '.', 'miricl-interpreter.wasm'));
  const source = await fs.readFile(new URL('protocol.lisp', import.meta.url), 'utf8');
  const files = ['server.mjs', 'inspect.mjs', 'inspect.lisp', 'browser-loader.mjs', '../miriclj/browser-mcp.mjs',
    '../miriel/kernel-repl.mjs', '../miriel/browser-mcp.mjs',
    'development.mjs', 'browser-control.mjs', 'browser-client.mjs',
    '../scripts/repl-bridge.mjs', '../scripts/kernel-repl.mjs', '../scripts/kernel-queue.mjs',
    '../scripts/kernel-host.mjs', '../scripts/kernel-host.lisp', '../scripts/kernel-miricl.lisp',
    '../scripts/kernel-version.lisp', '../scripts/kernel-native.lisp', '../scripts/kernel-wasm.lisp',
    '../scripts/miricl-loader.mjs', '../scripts/wasm-size.mjs', '../miriclj/kernel-repl.mjs'];
  const hashes = await Promise.all(files.map(async file => digest(await fs.readFile(new URL(file, import.meta.url)))));
  return {image, source, version: digest([digest(image), digest(source), ...hashes].join(''))};
}

async function tool(name, args, version) {
  switch (name) {
    case 'repl_sessions': {
      const current = await controller().then(c => c.version, () => null);
      const list = args.name === undefined ? await sessions() : [await active(args.name)].filter(Boolean);
      const cache = new Map();
      for (const session of list) session.changed = await changes(session, catalog, cache);
      return {server: {version, project: root, defaultKind, restartRequired: current !== version}, sessions: list};
    }
    case 'repl_start': return launch({kind: defaultKind, ...args});
    case 'dev_start': {
      const {developmentOptions} = await import('./development.mjs');
      return launch(await developmentOptions(root, args));
    }
    case 'dev_reload':
    case 'repl_compare':
    case 'repl_inspect':
    case 'repl_eval': return execute(name, args);
    case 'repl_result': return retrieve(args);
    case 'repl_stop': return stop(args.name, args.instance, args.waitMs);
    case 'image_size': return measure(args);
    default: throw Error('Unknown operation.');
  }
}

async function serve() {
  const {image, library, source, version} = await controller();
  let dispatch;
  const platform = {
    version, kinds: Object.keys(catalog),
    ...(defaultKind ? {defaultKind} : {}),
    kindDescription: defaultKind ? 'Defaults to ' + defaultKind + ' with the launcher image. Supply image to load a different project snapshot.' :
      'Use host for SBCL with miricl loaded, sbcl/ecl/ccl/miser for plain Common Lisp, native for a precompiled Wasm compiler, wasm for the source compiler or interpreter for an image as loaded. Use miriclj or miriclj-hir for Clojure and miriel or miriel-hir for Emacs Lisp.',
    listen(fn) {dispatch = fn;},
    async run(name, args) {
      try { return await tool(name, args, version); }
      catch (error) { return {error: error.message}; }
    },
  };
  const vm = await loadMiricl(image, {modules: {'miricl-mcp': platform}});
  try {
    if (launcher) {
      vm.mountFile('/launcher-library.wasm', library);
      await vm.evaluateAsync(launcher('libraryLoader').toString(), {eof: true});
    } else await vm.evaluateAsync(source, {source: '/mcp/protocol.lisp', eof: true});
    const lines = createInterface({input: process.stdin, crlfDelay: Infinity});
    for await (const line of lines) {
      const reply = await dispatch(line);
      if (reply !== undefined && !process.stdout.write(JSON.stringify(reply) + '\n'))
        await once(process.stdout, 'drain');
    }
  } finally {vm.close();}
}

async function worker(options) {
  try {
    const ready = session => { if (process.connected) process.send(session); };
    if (options.kind === 'browser') {
      const {startDevelopment} = await import('./development.mjs');
      await startDevelopment({...options, asset: launcher}, ready);
    } else await start(options, catalog, ready);
  } catch (e) {
    if (process.connected) process.send({error: e.message});
    else console.error(e.message);
    process.exitCode = 1;
  }
}

// The launcher already contains a complete image. Restore it independently
// for the controller and each REPL, without unpacking a runtime on disk.
export async function runMcp(asset, options = {}) {
  launcher = asset;
  root = process.cwd();
  if (asset) {
    const language = asset('language').toString();
    const cl = language === 'miricl';
    defaultKind = cl ? 'native' : language;
    const available = cl ? ['native', 'interpreter'] : Object.keys(guests[language]);
    catalog = Object.fromEntries(available.map(kind => [kind,
      {...catalog[kind], asset, launcher: options.launcher ?? language, open: options.open,
        startup: cl, sources: undefined}]));
  }
  if (process.send && process.env.MIRICL_MCP_WORKER) {
    const config = JSON.parse(process.env.MIRICL_MCP_WORKER);
    delete process.env.MIRICL_MCP_WORKER;
    return worker({...config, managed: true});
  }
  let dev;
  const closeInput = () => process.stdin.destroy();
  try {
    if (options.devServer) {
      for (const signal of ['SIGINT', 'SIGTERM']) process.on(signal, closeInput);
      const {developmentOptions} = await import('./development.mjs');
      const config = await developmentOptions(root, {...options, directory: '.'});
      dev = await launch(config);
      while (dev.pending) dev = await result(dev.name, dev.id, 5000);
      if (dev.error) throw Error(dev.error);
      console.error('Development session ' + dev.name + ' at ' + dev.url);
    }
    await serve();
  } finally {
    for (const signal of ['SIGINT', 'SIGTERM']) process.off(signal, closeInput);
    if (dev?.instance && (await active(dev.name))?.instance === dev.instance)
      await stop(dev.name, dev.instance);
  }
}

if (import.meta.main) {
  process.chdir(path.resolve(import.meta.dirname, '..'));
  const [action, name, kind, image] = process.argv.slice(2);
  if (action === 'start') {
    await start({name, kind, image}, catalog, session => console.log(JSON.stringify(session)));
  } else if (!action) await runMcp();
  else throw Error('Usage: node mcp/server.mjs [start NAME KIND [IMAGE]]');
}
