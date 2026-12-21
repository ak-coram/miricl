// The ASDF system lists the page, its own modules and its guest adapters.
// The runtime manifest pairs their precompiled inputs with the original build.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {pathToFileURL} from 'node:url';
import {versionAssets} from './version-assets.mjs';

const root = path.dirname(import.meta.dirname);
const runtime = path.join(root, 'runtime');
const output = path.join(root, 'build');
const shared = ['app.mjs', 'session-store.mjs', 'app-assets.mjs', 'miricl-loader.mjs', 'MIRICL-LICENSE'];
const notices = ['LICENSE', 'LICENSE.txt', 'LICENSE.AXIOM', 'COPYING', 'DEPENDENCY-LICENSES.txt'];
const documents = ['tour.md', 'books/manifest.json', 'books/filesystem.bin.gz'];

async function copy(from, name) {
  const file = path.join(output, name);
  await fs.mkdir(path.dirname(file), {recursive: true});
  await fs.copyFile(from, file);
}

async function inputs(app, download) {
  const read = async name => {
    if (!download) {
      try {return await fs.readFile(path.join(runtime, name));}
      catch (error) {
        if (error.code !== 'ENOENT') throw error;
        throw Error(`Missing runtime/${name}. Run with --download to fetch the ${app} distribution.`);
      }
    }
    const url = new URL(name, `https://ak-coram.github.io/miricl/${app}/`);
    const response = await fetch(url);
    if (!response.ok) throw Error(`Cannot fetch ${url} (HTTP ${response.status}).`);
    return Buffer.from(await response.arrayBuffer());
  };
  const manifest = await read('build.json');
  const info = JSON.parse(manifest);
  if (info.application !== app || !info.runtime || !Object.keys(info.runtime).length)
    throw Error(`Expected the precompiled ${app} distribution.`);
  const pending = [];
  for (const [name, digest] of Object.entries(info.runtime)) {
    // Only the data and notices come from the network. All executable
    // host code, including the packager, comes from the local application.
    if (!notices.includes(name) && !documents.includes(name) && !/^[a-z0-9-]+\.(?:wasm|bin|core)\.gz$/u.test(name))
      throw Error(`Unexpected runtime asset ${name}.`);
    const bytes = await read(name);
    if (createHash('sha256').update(bytes).digest('hex') !== digest)
      throw Error(`Mismatched ${app} asset ${name}. Use files from the same distribution.`);
    if (download) pending.push([path.join(runtime, name), bytes]);
  }
  // Keep the installed set usable if a download fails partway through.
  for (const [file, bytes] of pending) {
    await fs.mkdir(path.dirname(file), {recursive: true});
    await fs.writeFile(file, bytes);
  }
  if (download) await fs.writeFile(path.join(runtime, 'build.json'), manifest);
  return info;
}

export async function build(app, files, download) {
  const info = await inputs(app, download);
  const assets = [];
  for (const file of [...files, ...shared.map(name => 'support/' + name)]) {
    if (file === 'package.mjs' || file.endsWith('.lisp')) continue;
    const name = path.basename(file);
    await copy(path.join(root, file), name);
    if (file !== 'support/MIRICL-LICENSE') assets.push(name);
  }
  for (const name of Object.keys(info.runtime)) {
    await copy(path.join(runtime, name), name);
    if (name.endsWith('.gz') && !name.includes('/')) assets.push(name);
  }
  if (files.includes('package.mjs')) {
    const {prepare} = await import(pathToFileURL(path.join(root, 'package.mjs')));
    await prepare(output, info);
  }
  info.assetVersion = await versionAssets(output, assets);
  await fs.writeFile(path.join(output, 'build.json'), JSON.stringify(info, null, 2) + '\n');
  console.log(`Built ${app} in ${output}`);
}
