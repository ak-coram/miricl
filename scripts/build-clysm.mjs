// Feed the distribution build's local runtime to the standalone Clysm package.
import fs from 'node:fs/promises';
import {execFileSync} from 'node:child_process';
import {applicationLoaderPath} from './application-loader.mjs';
import {gzipImage} from './image-gzip.mjs';
import {build} from '../clysm/package.mjs';

const [image = 'miricl.wasm', output = 'build/clysm/site', ...options] = process.argv.slice(2);
if (options.length) throw new Error('Usage: node scripts/build-clysm.mjs [MIRICL.wasm] [OUTPUT-DIRECTORY]');
const revision = execFileSync('git', ['rev-parse', 'HEAD'],
  {cwd: new URL('../clysm/upstream/', import.meta.url), encoding: 'utf8'}).trim();
await build({output, revision, compressedImage: gzipImage(await fs.readFile(image)),
  loaderFile: applicationLoaderPath(image), archiveModule: new URL('./filesystem-archive.mjs', import.meta.url)});
