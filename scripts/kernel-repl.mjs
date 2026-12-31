// Platform adapters for the command-line and MCP clients of the same queue.
import fs from 'node:fs/promises';
import {createWriteStream} from 'node:fs';
import {createHash} from 'node:crypto';
import path from 'node:path';
import {HostFilesystem} from './host-filesystem.mjs';
import {loadMiricl, readMiriclFile} from './miricl-loader.mjs';
import {active, result, serve, submit} from './kernel-queue.mjs';
import {readPreparedJs} from './js-project.mjs';

export const kinds = {
  host: {sources: '.'}, sbcl: {}, ecl: {}, ccl: {}, miser: {},
  interpreter: {image: 'miricl-interpreter.wasm'},
  wasm: {image: 'miricl-cold.wasm', setup: 'kernel-wasm.lisp', sources: '.'},
  native: {image: 'miricl.wasm', setup: 'kernel-native.lisp', sources: '.'},
};

const script = file => fs.readFile(new URL(file, import.meta.url), 'utf8');
export const digest = bytes => createHash('sha256').update(bytes).digest('hex');

// A source fingerprint detects edits since launch. It does not assert which
// sources an existing image contains, or what was subsequently redefined.
async function sources(project, extra) {
  const hash = createHash('sha256');
  for (const dir of new Set(['.', extra])) {
    const base = path.join(project, dir);
    for (const file of (await fs.readdir(base)).sort()) {
      if (!/\.(?:lisp|asd|clj|cljc|el)$/.test(file)) continue;
      hash.update(file).update(digest(await fs.readFile(path.join(base, file))));
    }
  }
  return hash.digest('hex');
}

export async function changes(session, catalog, cache = new Map()) {
  const cached = async (key, read) => {
    if (!cache.has(key)) cache.set(key, read());
    return cache.get(key);
  };
  const changed = [];
  const config = catalog[session.kind];
  if (session.launcher && config?.launcher === session.launcher) {
    const current = await cached('launcher', () => digest(config.asset('image')));
    if (current !== session.imageId) changed.push('launcher image');
  }
  if (session.image) {
    try {
      const current = await cached(session.image, async () => digest(await readMiriclFile(session.image)));
      if (current !== session.imageId) changed.push('image');
    } catch { changed.push('image unavailable'); }
  }
  if (session.sourceId) {
    try {
      const extra = session.sourceDirectory;
      const current = await cached(session.project + '\0' + extra, () => sources(session.project, extra));
      if (current !== session.sourceId) changed.push('sources');
    } catch { changed.push('sources unavailable'); }
  }
  return changed;
}

async function open({kind, directory, project, image, config}) {
  const info = {project, language: config.language ?? 'common-lisp'};
  if (config.sources) {
    info.sourceDirectory = config.sources;
    info.sourceId = await sources(project, config.sources);
  }
  if (!config.image) {
    const {openHost} = await import('./kernel-host.mjs');
    const log = createWriteStream(path.join(directory, 'server.log'));
    try {
      const host = await openHost({kind, project, directory, report: chunk => log.write(chunk)});
      return {...host, info: {...info, implementation: host.implementation, version: host.version},
        async close() {try { await host.close(); } finally { log.end(); }}};
    } catch (e) {
      log.end();
      throw Error(e.message + ' (see ' + log.path + ')');
    }
  }

  const embedded = config.asset && image === undefined;
  if (embedded) info.launcher = config.launcher;
  else info.image = image !== undefined ? path.resolve(image) :
    path.resolve(config.connect ? '.' : process.env.MIRICL_BUILD_DIR ?? '.', config.image);
  // Identify exactly the bytes being instantiated, including for gzip files.
  const bytes = embedded ? config.asset('image') : await readMiriclFile(info.image);
  info.imageId = digest(bytes);
  const bridge = {};
  const options = {
    modules: config.inspector ? {'miricl-inspect': bridge} : undefined,
    jsBundle: embedded ? await readPreparedJs() : undefined,
    moduleDirectory: process.cwd(),
  };
  // An application can restore its own VM and project mount. Installing
  // another filesystem would replace the application's file services.
  const opened = config.open && await config.open(bytes, options);
  const vm = opened?.vm ?? await loadMiricl(bytes, options);
  let filesystem = opened?.filesystem;
  try {
    info.implementation = 'miricl';
    const version = config.asset ? config.asset('mcpVersion').toString() : await script('kernel-version.lisp');
    info.version = (await vm.evaluateAsync(version, {eof: true})).output.trim() || null;
    // The launcher loader deletes its temporary file. Complete that work
    // before installing the project's filesystem mutation service.
    let inspect;
    if (config.asset && config.setup) {
      await vm.evaluateAsync(config.asset('mcpNative').toString(), {eof: true});
      inspect = await config.inspector(vm, bridge, config.asset);
    }
    filesystem ??= new HostFilesystem(vm, process.cwd(), Boolean(config.asset));
    if (embedded && config.startup) await vm.evaluateAsync(config.asset('startup').toString(), {eof: true});
    let guest;
    if (config.connect) {
      guest = config.connect(vm, kind);
      Object.assign(info, guest.info);
    }
    if (!config.asset && config.setup) {
      const setup = await script(config.setup);
      const {output} = await vm.evaluateAsync(setup, {eof: true});
      if (kind === 'wasm') {
        // Feed the source reader directly. LOAD through the development
        // filesystem would read the compiler through interpreted stream I/O.
        const files = output.trim() === 'T' ? ['wasm-compiler'] : [
          'whole-program', 'hir-reconstruction', 'compiler-statistics', 'standard-contracts', 'hir-types',
          'hir-optimize', 'wasm-compiler', 'wasm-optimizer', 'wasm-disassembly',
        ];
        for (const file of files) {
          const text = await fs.readFile(path.join(project, file + '.lisp'), 'utf8');
          await vm.evaluateAsync(text, {source: '/' + file + '.lisp', eof: true});
        }
        await vm.evaluateAsync(await script('kernel-package.lisp'), {eof: true});
      }
    }
    if (!config.asset) inspect = await config.inspector?.(vm, bridge);
    return {
      info: {...info, inspection: Boolean(inspect)}, inspect,
      async evaluate(source, file, id) {
        filesystem.refresh();
        try {
          if (guest) return await guest.evaluate(source, file, id);
          return await vm.evaluateAsync(source, {source: file && '/' + file, eof: true});
        }
        finally { await filesystem.publish(); }
      },
      close() {filesystem.close(); vm.close();},
    };
  } catch (e) {filesystem?.close(); vm.close(); throw e;}
}

export function start({name, kind, image, managed = false}, catalog = kinds, ready) {
  if (!Object.hasOwn(catalog, kind)) throw Error('Unknown REPL kind: ' + kind);
  const config = catalog[kind];
  if (!config.image && image !== undefined) throw Error(kind + ' does not accept a Wasm image.');
  const project = path.resolve(config.asset ? '.' : process.env.MIRICL_PROJECT_DIRECTORY ?? '.');
  return serve({name, kind, image, project, config, managed}, open, ready);
}

if (import.meta.main) {
  const [action, name, arg, image] = process.argv.slice(2);
  if (action === 'submit') {
    const session = await active(name);
    if (!session) throw Error('No running queue REPL named ' + name);
    console.log(await submit(session, await fs.readFile(arg, 'utf8'), arg));
  } else if (action === 'result') {
    const reply = await result(name, arg);
    if (reply.pending && !reply.error) console.log('Request is pending.');
    if (reply.output) process.stdout.write(reply.output);
    if (reply.value !== undefined) console.log(reply.value);
    if (reply.error) console.log('REQUEST ERROR:', reply.error, reply.backtrace ?? '');
  } else if (action === 'start') {
    await start({name, kind: arg, image}, kinds, () => console.log('Queue REPL ready:', name, arg));
  } else throw Error('Usage: kernel-repl.mjs start NAME KIND [IMAGE], submit NAME FILE, result NAME REQUEST');
}
