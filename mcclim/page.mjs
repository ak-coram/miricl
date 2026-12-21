// Package the browser page and its reusable Lisp image for GitHub Pages.
import fs from 'node:fs/promises';
import path from 'node:path';
import {stageAssets} from '../scripts/version-assets.mjs';
import {applicationLoaderPath} from '../scripts/application-loader.mjs';
import {gzipImage} from '../scripts/image-gzip.mjs';
const [image = 'mcclim/build/miricl-mcclim.wasm', output = 'build/mcclim/site'] = process.argv.slice(2);
await fs.mkdir(output, {recursive:true});
// Remove the former separate adapter when repackaging an existing site.
await Promise.all(['miricl.js', 'miricl.mjs'].map(name => fs.rm(path.join(output, name), {force: true})));
await stageAssets(path.join(import.meta.dirname, 'web'), output, ['index.html', 'app.mjs', 'startup.lisp', 'LICENSE'], {
  'miricl-loader.mjs': await fs.readFile(applicationLoaderPath(image)),
  'miricl-mcclim.wasm.gz': gzipImage(await fs.readFile(image)),
});
await fs.rm(path.join(output, 'miricl-mcclim.wasm'), {force: true});
console.log(`Wrote McCLIM page ${path.resolve(output)}`);
