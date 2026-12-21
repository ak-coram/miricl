// Distribution preparation. Published worksheets only need the resulting
// support/ directory, the app's own source and its precompiled runtime files.
import fs from 'node:fs/promises';
import path from 'node:path';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {applicationLoaderPath} from './application-loader.mjs';

const root = path.dirname(import.meta.dirname);

export async function stageWorksheet(directory, image = 'miricl.wasm') {
  await fs.mkdir(directory, {recursive: true});
  const files = ['repl/build/app.mjs', 'repl/session-store.mjs', 'repl/repl-debugger.mjs',
    'scripts/worksheet/build.lisp', 'scripts/worksheet/package.mjs', 'scripts/version-assets.mjs',
    'scripts/app-assets.mjs', 'scripts/maxima.mjs', 'scripts/fricas.mjs', 'scripts/coalton.mjs',
    'scripts/acl2.mjs', 'scripts/acl2-books.mjs', 'scripts/dev-filesystem.mjs',
    'scripts/filesystem-archive.mjs', 'scripts/mounted-filesystem.mjs'];
  for (const file of files)
    await fs.copyFile(path.join(root, file), path.join(directory, path.basename(file)));
  await fs.copyFile(applicationLoaderPath(image), path.join(directory, 'miricl-loader.mjs'));
  await fs.copyFile(path.join(root, 'LICENSE'), path.join(directory, 'MIRICL-LICENSE'));
}

// Keep preview builds and restored images separate. Each staged application
// is also a complete working directory for editing and rebuilding the page.
export async function buildWorksheet(application, output, image, inputs, metadata) {
  const directory = path.resolve(output) + '-app';
  await stageWorksheet(path.join(directory, 'support'), image);
  const source = path.join(root, application);
  const system = application + '-repl';
  for (const file of await fs.readdir(source)) {
    if ([system + '.asd', 'index.html', 'worker.mjs', 'examples.mjs', 'client.mjs', 'package.mjs', 'startup.lisp'].includes(file))
      await fs.copyFile(path.join(source, file), path.join(directory, file));
  }
  const runtime = {};
  for (const [file, input] of Object.entries(inputs)) {
    const bytes = typeof input === 'string' ? await fs.readFile(input) : input;
    const dest = path.join(directory, 'runtime', file);
    await fs.mkdir(path.dirname(dest), {recursive: true});
    await fs.writeFile(dest, bytes);
    runtime[file] = createHash('sha256').update(bytes).digest('hex');
  }
  await fs.writeFile(path.join(directory, 'runtime/build.json'),
    JSON.stringify({application, runtime, ...metadata}, null, 2) + '\n');
  const bin = path.join(root, 'build/launchers');
  execFileSync('miricl', ['--script', 'support/build.lisp', system], {cwd: directory, stdio: 'inherit',
    env: {...process.env, NODE: process.execPath, PATH: bin + path.delimiter + process.env.PATH}});
  const built = path.join(directory, 'build');
  // A restored image supersedes the separate core and runtime. Repackaging
  // a development build must also drop any previous restored image.
  for (const name of ['miricl.js', 'miricl.mjs', 'miricl.wasm', application + '.wasm',
    'miricl.wasm.gz', application + '.wasm.gz', application + '-image.wasm.gz', 'filesystem.bin.gz']) {
    if (Object.hasOwn(inputs, name)) continue;
    for (const dir of [built, output]) await fs.rm(path.join(dir, name), {force: true});
  }
  await fs.cp(built, output, {recursive: true});
  console.log(`Built ${application} browser distribution in ${output}`);
}

if (process.argv[1] && path.resolve(process.argv[1]) === import.meta.filename) {
  if (process.argv.length !== 3) throw Error('Usage: node scripts/stage-worksheet.mjs DIRECTORY');
  await stageWorksheet(process.argv[2]);
}
