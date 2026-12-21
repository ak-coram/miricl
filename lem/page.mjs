// Package a matching frontend-ready guest-compiled image as a separate application.
import fs from 'node:fs/promises';
import path from 'node:path';
import {stageAssets} from '../scripts/version-assets.mjs';
import {applicationLoaderPath} from '../scripts/application-loader.mjs';
import {gzipImage} from '../scripts/image-gzip.mjs';
const [image = 'build/lem/miricl-lem.wasm', output = 'build/lem/site', ...extra] = process.argv.slice(2);
if (extra.length) throw new Error('Usage: node lem/page.mjs [IMAGE.wasm] [OUTPUT-DIRECTORY]');
await fs.mkdir(output, {recursive: true});
// Remove the former separate adapter when repackaging an existing site.
await Promise.all(['miricl.js', 'miricl.mjs'].map(name => fs.rm(path.join(output, name), {force: true})));
await stageAssets(path.join(import.meta.dirname, 'web'), output, ['index.html', 'app.mjs', 'LICENSE'], {
  'miricl-loader.mjs': await fs.readFile(applicationLoaderPath(image)),
  'miricl-lem.wasm.gz': gzipImage(await fs.readFile(image)),
});
await fs.rm(path.join(output, 'miricl-lem.wasm'), {force: true});
console.log(`Wrote LEM application page ${path.resolve(output)}`);
