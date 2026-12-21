// Setup follows the discovered dependency graph; build must not require extras.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {execFileSync} from 'node:child_process';
import {fileURLToPath} from 'node:url';
import {createHash} from 'node:crypto';
import {gzipSync} from 'node:zlib';

const root = fileURLToPath(new URL('../', import.meta.url));
const temporary = await fs.mkdtemp(path.join(os.tmpdir(), "miricl application ' "));
try {
  const app = path.join(temporary, 'app');
  const output = path.join(temporary, 'distribution');
  const dependency = path.join(temporary, 'fset sources');
  await Promise.all([fs.mkdir(app), fs.mkdir(path.join(output, 'runtime'), {recursive: true}), fs.mkdir(dependency)]);
  for (const name of ['miricl-cold.wasm', 'miricl.wasm', 'miricl-repl.wasm', 'miricl-asdf.wasm'])
    await fs.writeFile(path.join(output, name), new Uint8Array());
  // The host-side miriclj bootstrap still links the discovered source graph.
  execFileSync(process.execPath, [path.join(root, 'scripts/setup-application.mjs'),
    app, 'miriclj', root, output, 'fset', dependency]);
  assert.deepEqual(await fs.readdir(path.join(app, 'quicklisp')), ['fset']);
  const registry = await fs.readFile(path.join(app, 'systems.lisp'), 'utf8');
  assert.match(registry, /\/quicklisp\/fset\//);
  assert.doesNotMatch(registry, /alexandria/);
  // The app uses only files in its own directory, including in the WASI relay.
  const life = path.join(temporary, 'life');
  await fs.mkdir(life);
  const justfile = path.join(life, 'justfile');
  await fs.copyFile(path.join(root, 'game-of-life/justfile'), justfile);
  execFileSync('just', ['--justfile', justfile, '--dry-run', 'build'], {stdio: 'pipe'});
  const executable = path.join(temporary, 'miricl');
  const record = path.join(temporary, 'arguments.json');
  await fs.writeFile(executable, `#!/usr/bin/env node\nrequire('node:fs').writeFileSync(process.env.MIRICL_TEST_ARGUMENTS, JSON.stringify(process.argv.slice(2)));\n`, {mode: 0o755});
  const extra = ['--repl-bridge', '--directory=app sources', '--literal=$(exit 1)'];
  for (const mode of ['dev', 'dev-wasi']) {
    execFileSync('just', ['--justfile', justfile, `wasmtime=${executable}`, mode, '18080', '14060', ...extra],
      {env: {...process.env, PATH: temporary + path.delimiter + process.env.PATH, MIRICL_TEST_ARGUMENTS: record}});
    const args = JSON.parse(await fs.readFile(record, 'utf8'));
    if (mode === 'dev-wasi')
      assert.deepEqual(args.flatMap((arg, i) => arg === '--dir' ? [args[i + 1]] : []), ['.::.']);
    assert.ok(args.includes('--dev-server') && args.includes('--http-port=18080') && args.includes('--websocket-port=14060'));
    assert.deepEqual(args.slice(-extra.length), extra);
  }

  // Snapshots can live beside their runtime distribution or in a separate
  // build directory. Check what actually ships after asset versioning.
  const loader = 'miricl-loader.mjs';
  const local = Buffer.from('export function loadMiricl() {}');
  await fs.writeFile(path.join(output, loader), local);
  const fallback = await fs.readFile(path.join(root, loader)).catch(error => {
    if (error.code !== 'ENOENT') throw error;
    return fs.readFile(path.join(root, 'scripts', loader));
  });
  await fs.copyFile(path.join(output, 'miricl.wasm'), path.join(temporary, 'miricl.wasm'));
  // Only the web directory and the published distribution files are present.
  // Invoking the public launcher here catches accidental checkout dependencies.
  const built = path.join(root, 'build/launchers/miricl');
  const launcher = await fs.access(built).then(() => built, () => 'miricl');
  const packageWeb = async (name, inputs) => {
    const cwd = path.join(temporary, name + ' standalone');
    await fs.cp(path.join(root, name, 'web'), cwd, {
      recursive: true, filter: file => !['.cache', 'build', 'support'].includes(path.basename(file)),
    });
    await fs.mkdir(path.join(cwd, 'support'));
    await fs.copyFile(path.join(root, 'scripts/version-assets.mjs'), path.join(cwd, 'support/version-assets.mjs'));
    for (const [file, bytes] of Object.entries(inputs)) await fs.writeFile(path.join(cwd, file), bytes);
    execFileSync(launcher, ['--script', 'build.lisp'], {cwd});
    return path.join(cwd, 'build/site');
  };
  for (const [name, directory, expected] of [['lem', output, local], ['mcclim', temporary, fallback]]) {
    const site = path.join(temporary, name);
    execFileSync(process.execPath, [path.join(root, name, 'page.mjs'), path.join(directory, 'miricl.wasm'), site]);
    assert.deepEqual(await fs.readFile(path.join(site, loader)), expected);
    assert.match(await fs.readFile(path.join(site, 'app.mjs'), 'utf8'), /miricl-loader\.mjs\?v=/u);
    const image = 'miricl-' + name + '.wasm.gz';
    const standalone = await packageWeb(name, {[loader]: expected, [image]: await fs.readFile(path.join(site, image))});
    for (const file of await fs.readdir(site))
      assert.deepEqual(await fs.readFile(path.join(standalone, file)), await fs.readFile(path.join(site, file)),
        name + ' serves the same ' + file + ' from an isolated build');
  }
  const digest = value => createHash('sha256').update(value).digest('hex');
  const inputs = {[loader]: local, 'miricl.wasm.gz': gzipSync('runtime'), 'ironclad.wasm.gz': gzipSync('library'),
    'IRONCLAD-LICENSE': 'fixture', 'upstream-benchmarks.lisp': '(values)',
    'build.json': JSON.stringify({backend: 'native-wasm', imageSha256: digest('runtime'), coreSha256: digest('library')})};
  const ironclad = await packageWeb('ironclad', inputs);
  for (const [file, bytes] of Object.entries(inputs))
    assert.deepEqual(await fs.readFile(path.join(ironclad, file)), Buffer.from(bytes));
  const worker = await fs.readFile(path.join(ironclad, 'worker.mjs'), 'utf8');
  const version = /miricl-loader\.mjs(\?v=[0-9a-f]+)/u.exec(worker)?.[1];
  assert.ok(version);
  for (const name of ['runner.lisp', 'upstream-benchmarks.lisp', 'build.json', 'miricl.wasm.gz', 'ironclad.wasm.gz'])
    assert.ok(worker.includes(name + version), 'Load matching ' + name);
  const benchmark = path.resolve(ironclad, '../..');
  await fs.writeFile(path.join(benchmark, 'ironclad.wasm.gz'), gzipSync('other build'));
  assert.throws(() => execFileSync(launcher, ['--script', 'build.lisp'], {cwd: benchmark, stdio: 'pipe'}),
    /does not match build\.json/);
  assert.deepEqual(await fs.readFile(path.join(ironclad, 'ironclad.wasm.gz')), inputs['ironclad.wasm.gz']);
  await fs.writeFile(path.join(benchmark, 'ironclad.wasm.gz'), inputs['ironclad.wasm.gz']);
  execFileSync(launcher, ['--script', 'build.lisp'], {cwd: benchmark});
  console.log('Application setup, WASI preopens and independent LEM, McCLIM and Ironclad page builds pass.');
} finally {
  await fs.rm(temporary, {recursive: true, force: true});
}
