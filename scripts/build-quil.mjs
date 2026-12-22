// Build the static Quil site with an existing miricl runtime and matching ASDF.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {loadMiricl} from './miricl-loader.mjs';
import {applicationLoaderPath} from './application-loader.mjs';
import {stageAssets} from './version-assets.mjs';
import {collectCompilationStatistics} from './compilation-statistics.mjs';
import {quilFiles, root} from '../quil/files.mjs';
import {notices} from '../quil/notices.mjs';

const [runtime, asdf, output] = process.argv.slice(2);
if (!runtime || !asdf || !output)
  throw Error('Usage: node scripts/build-quil.mjs RUNTIME.wasm ASDF.wasm OUTPUT-DIRECTORY');

const source = name => path.join(root, 'quil', name);
const onOutput = message => process.stdout.write(message);

async function buildImage() {
  const files = await quilFiles();
  const vm = await loadMiricl(await fs.readFile(runtime), {onOutput});
  try {
    let image;
    vm.writeImage = (filename, bytes) => {
      if (filename !== '/quil.wasm' || image) throw Error('Unexpected image name ' + filename);
      image = bytes;
    };
    for (const [file, bytes] of files) vm.mountFile(file, bytes);
    vm.mountFile('/miricl-asdf.wasm', await fs.readFile(asdf));
    async function run(name) {
      const result = await vm.evaluateAsync(await fs.readFile(source(name), 'utf8'),
        {source: '/quil/' + name, eof: true});
      if (result.output) onOutput(result.output);
      if (result.incomplete || result.quit || result.aborted)
        throw Error('Quil image build stopped in ' + name);
    }
    await run('startup.lisp');
    console.log('Loading cl-quil and QVM with guest ASDF');
    await collectCompilationStatistics(vm, {
      workload: 'quil', phase: 'guest ASDF compilation and native installation',
      workloadScope: 'application', compilationMode: 'mixed'
    }, () => run('load.lisp'));
    console.log('Saving the Quil image');
    await run('save.lisp');
    if (!image) throw Error('The guest did not save its image.');
    return image;
  } finally {vm.close();}
}

const licenses = await notices();
const image = await buildImage();
// Allow scheduler callbacks from the compiler instance to finish before
// checking the isolated, restored browser image.
await new Promise(resolve => setImmediate(resolve));
let execute;
const restored = await loadMiricl(image, {imports: {quil: {publish(callback) {execute = callback;}}}});
try {
  if (typeof execute !== 'function') throw Error('Quil failed to initialize after restore.');
  const result = await restored.evaluateAsync(await fs.readFile(source('check.lisp'), 'utf8'),
    {source: '/quil/check.lisp', eof: true});
  if (result.incomplete || result.quit || result.aborted || result.error)
    throw Error('Could not verify native Quil entries. ' + result.output);
} finally {restored.close();}

const compressed = gzipSync(image, {level: 9});
await stageAssets(source('.'), output, ['index.html', 'style.css', 'ui.mjs', 'worker.mjs'], {
  'miricl-loader.mjs': await fs.readFile(applicationLoaderPath(runtime)),
  'NOTICES.txt': licenses,
  'quil.wasm.gz': compressed,
});
console.log('Quil saved to ' + output + ' (' + image.length + ' bytes, ' + compressed.length + ' gzip).');
