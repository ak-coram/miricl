// node scripts/editor-images.mjs miricl [runtime-directory]
// A portable library is an ordered sequence of FASLs, one per source unit.
import fs from 'node:fs/promises';
import path from 'node:path';
import {isDeepStrictEqual} from 'node:util';
import {editorDependencies, manifest} from './build-editor.mjs';
import {wasmSections} from './wasm-size.mjs';

const header = Buffer.from([0, 97, 115, 109, 1, 0, 0, 0]);

export function editorLayout(kinds, dependencies, units) {
  const editors = {};
  for (const kind of kinds) {
    const keys = [...Object.keys(dependencies(kind)), kind];
    editors[kind] = {keys, count: units(kind).length};
  }
  return editors;
}

function layout(language) {
  if (language !== 'miricl') throw Error('Specify miricl.');
  return editorLayout(['swank', 'slynk', 'lsp'], editorDependencies, manifest);
}

function sections(bytes, file) {
  const units = [...wasmSections(bytes, file)];
  if (!bytes.subarray(0, header.length).equals(header) || !units.length ||
      units.some(unit => unit.name !== 'custom:miricl.fasl' || !unit.payload.length))
    throw Error(`${file}: expected a portable miricl library.`);
  return units;
}

async function split(runtime, language, plan) {
  const images = {};
  for (const [kind, {keys, count}] of Object.entries(plan)) {
    const file = path.join(runtime, language + '-' + kind + '.wasm');
    const bytes = await fs.readFile(file);
    const units = sections(bytes, file);
    if (units.length !== count || units.length < keys.length)
      throw Error(`${file}: compiled units differ from the editor manifest. Rebuild the library.`);
    // Each dependency is one FASL. The frontend owns all remaining units.
    for (const [i, key] of keys.entries()) {
      const {start, end} = units[i];
      const image = Buffer.concat([header, bytes.subarray(start, key === kind ? bytes.length : end)]);
      if (images[key] && !images[key].equals(image))
        throw Error(`${file}: inconsistent shared image ${key}.wasm. Rebuild matching libraries.`);
      images[key] = image;
    }
  }
  return images;
}

function names(plan, suffix = '') {
  return Object.fromEntries(Object.entries(plan).map(([kind, {keys}]) =>
    [kind, keys.map(key => key + suffix)]));
}

export async function editorAssets(runtime, language, plan = layout(language)) {
  const dir = path.join(runtime, 'editor-images', language);
  const keys = names(plan);
  const editors = Buffer.from(JSON.stringify(keys));
  try { await fs.stat(dir); }
  catch (error) {
    if (error.code !== 'ENOENT') throw error;
    return {editors, ...await split(runtime, language, plan)};
  }
  // Never mix a partial set of replacements with newly compiled defaults.
  const files = JSON.parse(await fs.readFile(path.join(dir, 'editors.json'), 'utf8'));
  if (!isDeepStrictEqual(files, names(plan, '.wasm')))
    throw Error(`${dir}/editors.json: unexpected editor images or load order.`);
  const images = {};
  for (const key of new Set(Object.values(keys).flat())) {
    const file = path.join(dir, key + '.wasm');
    images[key] = await fs.readFile(file);
    sections(images[key], file);
  }
  console.log(`Packaging editor images from ${dir}.`);
  return {editors, ...images};
}

export function combineImages(assets, ...kinds) {
  // Loading two frontends must initialize their shared units only once.
  const manifest = JSON.parse(assets.editors);
  const keys = new Set(kinds.flatMap(kind => manifest[kind]));
  return Buffer.concat([header, ...Array.from(keys, key => assets[key].subarray(header.length))]);
}

export async function splitEditors(runtime, language, plan) {
  const images = await split(runtime, language, plan);
  const dir = path.join(runtime, 'editor-images', language);
  await fs.mkdir(dir, {recursive: true});
  // Replace files by name so a locally linked replacement cannot cause a
  // refresh to overwrite its target. Publish the load order last so a
  // failed refresh cannot leave a mixed set ready for packaging.
  const temp = await fs.mkdtemp(path.join(dir, '.split-'));
  try {
    for (const [key, bytes] of Object.entries(images))
      await fs.writeFile(path.join(temp, key + '.wasm'), bytes);
    await fs.writeFile(path.join(temp, 'editors.json'), JSON.stringify(names(plan, '.wasm'), null, 2) + '\n');
    await fs.rm(path.join(dir, 'editors.json'), {force: true});
    for (const key of Object.keys(images))
      await fs.rename(path.join(temp, key + '.wasm'), path.join(dir, key + '.wasm'));
    await fs.rename(path.join(temp, 'editors.json'), path.join(dir, 'editors.json'));
  } finally { await fs.rm(temp, {recursive: true, force: true}); }
  console.log(`Wrote ${Object.keys(images).length} editor images to ${dir}.`);
}

if (import.meta.main) {
  const [language, runtime = '.'] = process.argv.slice(2);
  await splitEditors(runtime, language, layout(language));
}
