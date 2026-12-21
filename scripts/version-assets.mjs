// Keep a published application's runtime, native bundle and adapter in sync.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';

// A standalone page supplies an ASDF inventory of local files. Distribution
// builds can supply the generated files in memory from the image build.
export async function stageAssets(source, directory, filenames, generated = {}) {
  const assets = [...filenames, ...Object.keys(generated)];
  if (!assets.length || new Set(assets).size !== assets.length
      || assets.some(name => typeof name !== 'string' || !/^[\w-][\w.-]*$/u.test(name)))
    throw new Error('Expected distinct application asset filenames.');
  // Read every input first. A missing download must leave a prior build intact.
  const files = await Promise.all(assets.sort().map(async name => [name,
    Object.hasOwn(generated, name) ? generated[name] : await fs.readFile(path.join(source, name))]));
  await fs.mkdir(directory, {recursive: true});
  return publish(directory, files, true);
}

export async function versionAssets(directory, filenames) {
  const files = await Promise.all([...filenames].sort().map(async name => [name, await fs.readFile(path.join(directory, name))]));
  return publish(directory, files, false);
}

async function publish(directory, files, writeAll) {
  const hash = createHash('sha256');
  for (const [name, bytes] of files) hash.update(name).update('\0').update(bytes);
  const version = hash.digest('hex').slice(0, 16);
  const names = files.map(([name]) => name).filter(name => /\.(?:css|m?js|wasm|core|gz|lisp|json)$/.test(name))
    .map(name => name.replaceAll('.', '\\.'));
  const references = new RegExp(`(["'])((?:\\./)?(?:${names.join('|')}))\\1`, 'g');
  await Promise.all(files.map(async ([name, bytes]) => {
    // The adapter also serves as a Node CLI; its default disk paths stay literal.
    if (/\.(?:html|mjs)$/.test(name) && name !== 'miricl.mjs') {
      const source = bytes.toString('utf8');
      const next = source.replace(references, (_, quote, filename) => `${quote}${filename}?v=${version}${quote}`);
      if (next !== source) return fs.writeFile(path.join(directory, name), next);
    }
    if (writeAll) await fs.writeFile(path.join(directory, name), bytes);
  }));
  return version;
}

// Keep this module loadable by JS:REQUIRE-MODULE in the miricl launcher.
if (import.meta.main) {
  const [directory, ...filenames] = process.argv.slice(2);
  if (!directory || !filenames.length) throw new Error('Usage: version-assets.mjs DIRECTORY FILE...');
  versionAssets(directory, filenames).then(version => console.log(`Versioned application assets: ${version}`));
}
