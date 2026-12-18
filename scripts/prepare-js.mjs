// The Node launcher plans one browser-compatible dependency graph in the
// application directory. Neither the loader nor the VM needs npm or Rolldown.
import {randomUUID} from 'node:crypto';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import {createRequire, isBuiltin} from 'node:module';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {Worker} from 'node:worker_threads';
import {gzipSync} from 'node:zlib';
import {installPackages, readProject} from './npm-install.mjs';

import {prepared, readPreparedJs} from './js-project.mjs';
export {readPreparedJs, clojureEntries} from './js-project.mjs';
const utf8 = new TextDecoder('utf-8', {fatal: true});

function packageName(specifier) {
  const invalid = () => Error(`Invalid JavaScript module specifier ${JSON.stringify(specifier)}.`);
  if (typeof specifier !== 'string' || !specifier.isWellFormed() || specifier.length > 4096 ||
      /[\x00-\x1f\x7f\\:?#]/u.test(specifier)) throw invalid();
  const local = specifier.startsWith('./');
  const parts = (local ? specifier.slice(2) : specifier).split('/');
  if (parts.some(word => !word || word === '.' || word === '..' || word === 'node_modules')) throw invalid();
  if (local) return;
  const name = parts.slice(0, specifier.startsWith('@') ? 2 : 1).join('/');
  if (name.length > 214 || !/^(?:@[a-z0-9][a-z0-9_.-]*\/)?[a-z0-9][a-z0-9_.-]*$/iu.test(name) ||
      ['favicon.ico', 'rolldown'].includes(name) || isBuiltin(name)) throw invalid();
  return name;
}

function requireUnder(root, file) {
  const relative = path.relative(root, file);
  if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative))
    throw Error(`JavaScript dependency ${file} must be inside ${root}.`);
}

// For one independent local ESM entry, Node can link the namespace without
// evaluating user code. The Node 26 VM module API needs its flag only in this
// short-lived worker. Send source as data, never as script or command text.
async function standalone(root, name) {
  if (!/\.(?:mjs|js)$/iu.test(name)) return;
  const code = utf8.decode(await fs.readFile(path.join(root, name)));
  // Let the bundler check any possible dynamic imports and CommonJS calls.
  if (/\bimport\s*(?:[.(]|\/[*/])|\brequire\b|\b(?:module|exports)\s*[.[]/u.test(code)) return;
  const worker = new Worker(`
    const {SourceTextModule} = require('node:vm');
    const {parentPort, workerData} = require('node:worker_threads');
    const entry = new SourceTextModule(workerData);
    if (entry.moduleRequests.length) parentPort.postMessage(null);
    else {
      entry.linkRequests([]);
      entry.instantiate();
      parentPort.postMessage(Object.getOwnPropertyNames(entry.namespace));
    }
  `, {eval: true, workerData: code, execArgv: ['--experimental-vm-modules', '--disable-warning=ExperimentalWarning']});
  try {
    const [names] = await once(worker, 'message');
    if (names) return {standalone: true, code: code || '\n', modules: [[name, names]]};
  } catch (error) { throw Error(`Cannot prepare ${name}: ${error.message}`); }
  finally { await worker.terminate(); }
}

// Inline package notices alongside the legal comments retained by Rolldown.
// Consider only the packages that actually contributed code to this chunk.
export async function notices(root, files) {
  const packages = new Set();
  for (const file of files) {
    const parts = path.relative(root, file).split(path.sep);
    const index = parts.lastIndexOf('node_modules');
    if (index >= 0) packages.add(parts.slice(0, index + (parts[index + 1].startsWith('@') ? 3 : 2)).join('/'));
  }
  let text = '';
  for (const dir of [...packages].sort()) {
    const folder = path.join(root, dir);
    for (const file of (await fs.readdir(folder)).sort()) {
      if (!/^(?:licen[cs]e|copying|notice)(?:\.md|\.txt)?$/iu.test(file)) continue;
      const license = await fs.readFile(path.join(folder, file), 'utf8');
      text += `\n/*! ${dir}/${file}\n${license.replaceAll('*/', '* /')}\n*/\n`;
    }
  }
  return text;
}

export async function bundleJs(root, deps, specifiers, packages) {
  const project = createRequire(path.join(deps, 'package.json'));
  const local = async name => {
    const file = project.resolve(name);
    requireUnder(path.join(deps, 'node_modules', 'rolldown'), file);
    return import(pathToFileURL(file));
  };
  const {rolldown} = await local('rolldown');
  const {parseSync, Visitor} = await local('rolldown/utils');
  // Keep the synthetic entry out of the application's filename space.
  const entry = '\0miricl-entry.mjs';
  const ids = new Map(), exports = new Map();
  const input = specifiers.map((name, i) => `import * as m${i} from ${JSON.stringify(name)};\n`).join('') +
    `export default [${specifiers.map((_, i) => 'm' + i).join(',')}];`;
  const build = await rolldown({
    cwd: root, input: entry, platform: 'browser', transform: {define: {'process.env.NODE_ENV': '"production"'}},
    onwarn(warning, next) {
      if (warning.code === 'UNRESOLVED_IMPORT') throw Error(warning.message);
      next(warning);
    },
    plugins: [{
      name: 'miricl',
      async resolveId(id, importer, options) {
        if (!importer && id === entry) return entry;
        if (isBuiltin(id) || /\.node$/iu.test(id)) throw Error(`Unsupported browser dependency ${id} in ${importer}.`);
        const selected = id.split('/').slice(0, id.startsWith('@') ? 2 : 1).join('/');
        const bare = !id.startsWith('.') && !path.isAbsolute(id) && !id.startsWith('\0');
        const local = importer === entry || (importer && path.isAbsolute(importer) && !importer.startsWith(deps + path.sep));
        if (importer !== entry && !bare) return;
        const from = bare && local ? path.join(deps, 'package.json')
          : importer === entry ? path.join(root, 'package.json') : importer;
        const resolved = await this.resolve(id, from, {...options, skipSelf: true});
        if (!resolved || resolved.external) throw Error(`Cannot resolve ${id} in ${importer}.`);
        // A selected peer must have one project-local identity throughout
        // the graph, including importers with nested node_modules directories.
        if (bare) requireUnder(path.join(deps, 'node_modules', packages.has(selected) ? selected : ''), resolved.id);
        if (importer === entry) ids.set(id, resolved.id);
        return resolved;
      },
      load(id) {
        if (id === entry) return input;
        if (path.isAbsolute(id)) requireUnder(root, id);
      },
      moduleParsed(info) {
        // CommonJS and export-star can add keys only known at initialization.
        // The loader supplements these names from the actual namespace.
        if (info.inputFormat === 'es') exports.set(info.id, info.exports.filter(key => key !== '*').sort());
      }
    }]
  });
  try {
    const {output} = await build.generate({format: 'esm', codeSplitting: false, minify: true});
    const [chunk] = output;
    if (output.length !== 1 || chunk.type !== 'chunk' || !chunk.isEntry)
      throw Error(`Expected one JavaScript entry without additional assets: ${output.map(o => o.fileName).join(', ')}.`);
    const external = [...chunk.imports, ...chunk.dynamicImports];
    if (external.length) throw Error(`Unresolved JavaScript dependencies: ${external.join(', ')}.`);
    // Computed import() and require() paths need not appear in the chunk's
    // import lists. Check the final code after inlining and dead code removal.
    const parsed = parseSync('miricl-entry.mjs', chunk.code);
    if (parsed.errors.length) throw Error(parsed.errors[0].message);
    if (parsed.module.dynamicImports.length || parsed.module.importMetas.length)
      throw Error('Unsupported dynamic import or import.meta path in offline JavaScript bundle.');
    // Namespace keys can legitimately be named "require". Reject references
    // to the CommonJS loader, including the fallback used by dynamic calls.
    const keys = new WeakSet();
    new Visitor({
      Property(node) { if (!node.computed && !node.shorthand) keys.add(node.key); },
      Identifier(node) {
        if (node.name === 'require' && !keys.has(node))
          throw Error('Unsupported require in offline JavaScript bundle.');
      }
    }).visit(parsed.program);
    const code = chunk.code + await notices(root, Object.keys(chunk.modules));
    return {code, modules: specifiers.map(name => [name, exports.get(ids.get(name)) ?? []])};
  } finally { await build.close(); }
}

async function buildBundle(root, key, declarations, projectEntries, update, system) {
  if (system !== undefined && (typeof system !== 'string' || !system.length || !system.isWellFormed() ||
      system.length > 4096 || /[\x00-\x1f\x7f]/u.test(system)))
    throw Error('Invalid ASDF system name.');
  const folder = path.join(root, 'deps');
  const deps = path.join(folder, (key ?? '@entries') + '-npm-modules');
  // Don't install into another project's tree through a redirected output.
  for (const target of [folder, deps, ...['package.json', 'package-lock.json', 'node_modules',
      'node_modules/.package-lock.json'].map(file => path.join(deps, file))]) {
    try {
      if ((await fs.lstat(target)).isSymbolicLink())
        throw Error('Unexpected symlink in generated dependency path: ' + target);
    } catch (error) { if (error.code !== 'ENOENT') throw error; }
  }
  const project = await readProject(root);
  const extra = projectEntries ? project?.miricl?.entries ?? [] : [];
  if (!Array.isArray(extra)) throw Error('Expected an array in package.json miricl.entries.');
  const entries = new Set(), packages = new Map(), tools = [];
  for (const row of [...declarations, ...extra.map(specifier => ({specifier, source: 'package.json miricl.entries'}))]) {
    const {specifier, tool, version} = row;
    if (tool) {
      if (specifier !== 'rolldown') throw Error(`Unknown JavaScript build tool ${specifier}.`);
      tools.push(row);
      continue;
    }
    const name = packageName(specifier);
    entries.add(specifier);
    if (!name) {
      if (version) throw Error(`Local module ${specifier} cannot have an npm version.`);
      requireUnder(root, await fs.realpath(path.join(root, specifier)));
    } else {
      if (!packages.has(name)) packages.set(name, []);
      packages.get(name).push(row);
    }
  }
  if (!entries.size) return;
  const specifiers = [...entries].sort();
  let manifest;
  if (specifiers.length === 1 && !packages.size && !tools.length) manifest = await standalone(root, specifiers[0]);
  if (!manifest) {
    packages.set('rolldown', tools);
    await installPackages(deps, project, packages, update);
    manifest = await bundleJs(root, deps, specifiers, packages);
  }
  if (system !== undefined) {
    manifest.system = system;
    const hidden = new Set(declarations.filter(row => row.private).map(row => row.specifier));
    // A public declaration anywhere in the selected graph exposes the entry.
    for (const row of declarations) if (!row.private) hidden.delete(row.specifier);
    for (const name of extra) hidden.delete(name);
    for (const row of manifest.modules) if (hidden.has(row[0])) row.push(true);
  }
  const bytes = Buffer.from(JSON.stringify([manifest]));
  if (bytes.length > 32 * 1024 * 1024) throw Error('JavaScript bundle exceeds 32 MiB.');
  return gzipSync(bytes, {level: 9});
}

export async function prepareJs(directory = '.', declarations = [], update = false, key, system = key, definition = false) {
  const root = await fs.realpath(directory), file = path.join(root, prepared(key));
  const compressed = await buildBundle(root, key, declarations, !definition, update, system);
  if (!compressed) {
    // Selecting no modules on a later run must not preload a stale bundle.
    await fs.rm(file, {force: true});
    return;
  }
  if (!(await readPreparedJs(root, key))?.equals(compressed)) {
    await fs.mkdir(path.dirname(file), {recursive: true});
    const temp = file + '.' + randomUUID();
    try {
      await fs.writeFile(temp, compressed, {flag: 'wx'});
      await fs.rename(temp, file);
    } finally { await fs.rm(temp, {force: true}); }
  }
  return file;
}
