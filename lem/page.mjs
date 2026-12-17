// Package a matching frontend-ready guest-compiled image as a separate application.
import fs from 'node:fs/promises';
import path from 'node:path';
import {versionAssets} from '../scripts/version-assets.mjs';
import {applicationLoaderPath} from '../scripts/application-loader.mjs';
import {gzipSnapshot} from '../scripts/wasm-size.mjs';
const [image = 'build/lem/miricl-lem.wasm', output = 'build/lem/site', ...extra] = process.argv.slice(2);
if (extra.length) throw new Error('Usage: node lem/page.mjs [IMAGE.wasm] [OUTPUT-DIRECTORY]');
await fs.mkdir(output, {recursive: true});
// Remove the former separate adapter when repackaging an existing site.
await Promise.all(['miricl.js', 'miricl.mjs'].map(name => fs.rm(path.join(output, name), {force: true})));
for (const name of ['index.html', 'app.mjs'])
  await fs.copyFile(new URL(name, import.meta.url), path.join(output, name));
await fs.copyFile(applicationLoaderPath(image), path.join(output, 'miricl-loader.mjs'));
await fs.writeFile(path.join(output, 'miricl-lem.wasm.gz'), gzipSnapshot(await fs.readFile(image)));
await fs.rm(path.join(output, 'miricl-lem.wasm'), {force: true});
await versionAssets(output, ['index.html', 'app.mjs', 'miricl-loader.mjs', 'miricl-lem.wasm.gz']);
console.log(`Wrote LEM application page ${path.resolve(output)}`);
