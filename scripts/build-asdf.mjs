// Prepare the optional guest library without modifying the upstream submodule.
// node scripts/build-asdf.mjs [output-directory]
import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {execFileSync} from 'node:child_process';

const root = fileURLToPath(new URL('../', import.meta.url));
const upstream = path.join(root, 'vendor/asdf');
const patches = path.join(root, 'patches/asdf');
const client = path.join(root, 'vendor/quicklisp-client');

function quicklispSource(work) {
  if (!fs.existsSync(path.join(client, '.git')))
    throw new Error('Quicklisp client submodule is not initialized. Run just asdf-init.');
  execFileSync('git', ['-C', client, 'diff', '--quiet', 'HEAD', '--']);
  const directory = path.join(work, 'quicklisp');
  fs.mkdirSync(directory);
  const files = ['package', 'utils', 'config', 'deflate', 'minitar', 'cdb', 'dist', 'setup',
    'client', 'dist-update', 'misc', 'local-projects'];
  for (const file of files)
    fs.copyFileSync(path.join(client, 'quicklisp', file + '.lisp'), path.join(directory, file + '.lisp'));
  execFileSync('git', ['apply', '--whitespace=error-all', path.join(root, 'patches/quicklisp.patch')],
    {cwd: work, stdio: 'inherit'});
  const read = file => fs.readFileSync(file, 'utf8');
  const host = read(path.join(root, 'compatibility/quicklisp-host.lisp'));
  // Compare the Lisp string with the patched client's notices. Ship the
  // checked-in source unchanged, including in a source-only build.
  const notices = [read(path.join(client, 'LICENSE.txt')),
    read(path.join(directory, 'deflate.lisp')).split('(cl:in-package')[0]].join('\n');
  const literal = host.match(/\(defparameter\s+\*client-notices\*\s+"((?:[^"\\]|\\.)*)"\s*\)/s);
  if (literal?.[1].replace(/\\(.)/gs, '$1') !== notices)
    throw new Error('Update *client-notices* in compatibility/quicklisp-host.lisp to match Quicklisp.');
  return [read(path.join(directory, 'package.lisp')), host,
    ...files.slice(1).map(file => read(path.join(directory, file + '.lisp'))),
    read(path.join(root, 'compatibility/quicklisp.lisp'))].join('\n');
}

export function buildAsdf(output = path.join(root, 'build/asdf')) {
  if (!fs.existsSync(path.join(upstream, '.git')))
    throw new Error('ASDF submodule is not initialized; run just asdf-init.');
  output = path.resolve(output);
  // Never allow a destination inside the submodule, even through a symlink.
  const checkOutput = directory => {
    for (const source of [upstream, client])
      if (directory === source || directory.startsWith(source + path.sep))
        throw new Error('ASDF output must be outside ' + path.relative(root, source) + '.');
  };
  checkOutput(output);
  let parent = output;
  while (!fs.existsSync(parent)) parent = path.dirname(parent);
  checkOutput(fs.realpathSync(parent));
  fs.mkdirSync(output, {recursive: true});
  output = fs.realpathSync(output);
  checkOutput(output);
  const git = (...args) => execFileSync('git', ['-C', upstream, ...args], {encoding: 'utf8'});
  const revision = git('rev-parse', 'HEAD').trim();
  // Refuse local edits rather than silently ignoring them when copying sources.
  git('diff', '--quiet', 'HEAD', '--');
  const series = fs.readFileSync(path.join(patches, 'series'), 'utf8')
    .split(/\r?\n/).map(line => line.trim()).filter(line => line && !line.startsWith('#'));
  for (const patch of series) {
    if (path.basename(patch) !== patch || !patch.endsWith('.patch'))
      throw new Error(`Invalid ASDF patch name: ${patch}`);
  }
  const work = fs.mkdtempSync(path.join(output, '.source-'));
  try {
    for (const name of git('ls-files', '-z').split('\0').filter(Boolean)) {
      const source = path.join(upstream, name);
      const stat = fs.lstatSync(source, {throwIfNoEntry: false});
      // ASDF's own optional development submodules are not needed to assemble it.
      if (!stat || stat.isDirectory()) continue;
      const destination = path.join(work, name);
      fs.mkdirSync(path.dirname(destination), {recursive: true});
      if (stat.isSymbolicLink()) fs.symlinkSync(fs.readlinkSync(source), destination);
      else { fs.copyFileSync(source, destination); fs.chmodSync(destination, stat.mode); }
    }
    for (const patch of series) {
      execFileSync('git', ['apply', '--whitespace=error-all', path.join(patches, patch)],
        {cwd: work, stdio: 'inherit'});
    }
    execFileSync('sh', ['make-asdf.sh', 'build_asdf'], {cwd: work, stdio: 'inherit'});
    fs.writeFileSync(path.join(work, 'miricl-build.json'),
      JSON.stringify({revision, patches: series}, null, 2) + '\n');
    // Publish only a complete, successfully patched source tree and library.
    const quicklisp = quicklispSource(work);
    const source = path.join(output, 'source');
    fs.rmSync(source, {recursive: true, force: true});
    fs.renameSync(work, source);
    const temporary = path.join(output, 'asdf.lisp.tmp');
    // The genuine optional package API must be installed before READ selects
    // UIOP's feature-dependent package imports and nickname installers.
    fs.writeFileSync(temporary,
      fs.readFileSync(path.join(root, 'compatibility/package-local-nicknames.lisp'), 'utf8') + '\n' +
      fs.readFileSync(path.join(source, 'build/asdf.lisp'), 'utf8') + '\n' + quicklisp + '\n' +
      fs.readFileSync(path.join(root, 'compatibility/js-modules.lisp'), 'utf8') + '\n' +
      fs.readFileSync(path.join(root, 'compatibility/js-bindings.lisp'), 'utf8'));
    fs.renameSync(temporary, path.join(output, 'asdf.lisp'));
    return path.join(output, 'asdf.lisp');
  } finally {
    fs.rmSync(work, {recursive: true, force: true});
  }
}

export async function compileAsdf(source, image, output) {
  const {loadMiricl} = await import('./miricl-loader.mjs');
  const lisp = await loadMiricl(fs.readFileSync(image));
  try {
    lisp.mountFile('/asdf.lisp', fs.readFileSync(source, 'utf8'));
    // The standalone interpreter loads this same installer without a module loader.
    await lisp.evaluateAsync(`(let ((miricl-compiler:*compile-fasl-initializers* nil))
      (compile-file "/asdf.lisp" :output-file "/miricl-asdf.wasm" :compact t))`,
      {eof: true});
    const bytes = await lisp.readFile('/miricl-asdf.wasm');
    const filename = path.resolve(output);
    fs.mkdirSync(path.dirname(filename), {recursive: true});
    fs.writeFileSync(filename + '.tmp', bytes);
    fs.renameSync(filename + '.tmp', filename);
    console.log(`Wrote ${filename} (${bytes.length} bytes)`);
    return filename;
  } finally { lisp.close(); }
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    const source = buildAsdf(process.argv[2]);
    console.log(`Wrote ${source}`);
    if (process.argv[3]) await compileAsdf(source, process.argv[3], process.argv[4] ?? 'miricl-asdf.wasm');
  } catch (error) {
    if (error.output) console.error(error.output);
    console.error(`ASDF build failed: ${error.message}`);
    if (error.backtrace) console.error(error.backtrace);
    process.exitCode = 1;
  }
}
