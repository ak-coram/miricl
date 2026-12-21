// Package the optimized interpreter and the complete on-demand algebra library.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {gzipImage} from './image-gzip.mjs';
import {createHash} from 'node:crypto';
import {fricasFiles, fricasRevision} from './fricas-files.mjs';
import {buildWorksheet} from './stage-worksheet.mjs';
import {encodeFilesystem} from './filesystem-archive.mjs';
import {prepareFriCASLibraries} from './prepare-fricas-libraries.mjs';
import {copyCompressedVariants} from './wasm-size.mjs';
const root = path.resolve(import.meta.dirname, '..');
const [imagePath = 'miricl.wasm', corePath = 'build/fricas/fricas-optimized.wasm',
  native = 'build/fricas/native', output = 'build/fricas/site'] = process.argv.slice(2);
const [image, core] = await Promise.all([fs.readFile(imagePath), fs.readFile(corePath)]);
const {files} = fricasFiles(path.resolve(native));
const libraries = await prepareFriCASLibraries(image, core, native, path.join(path.dirname(corePath), 'algebra'));
const shipped = [...files.filter(([name]) => (name.startsWith('/fricas/algebra/') && !name.endsWith('.lsp'))
  || name.startsWith('/fricas/share/') || name === '/fricas/lisp/fricas-package.lisp' || name === '/fricas-port.lisp'),
  ...libraries];
await fs.mkdir(output, {recursive: true});
const publishCompressed = process.env.MIRICL_PUBLISH_COMPRESSED === 'true';
if (publishCompressed) {
  copyCompressedVariants(imagePath, path.join(output, 'miricl.wasm'));
  copyCompressedVariants(corePath, path.join(output, 'fricas.wasm'));
}
await buildWorksheet('fricas', output, imagePath, {
  'miricl.wasm.gz': publishCompressed ? path.join(output, 'miricl.wasm.gz') : gzipImage(image),
  'fricas.wasm.gz': publishCompressed ? path.join(output, 'fricas.wasm.gz') : gzipImage(core),
  'filesystem.bin.gz': gzipSync(encodeFilesystem(shipped), {level: 9}),
  'LICENSE.txt': path.join(root, 'vendor/fricas/LICENSE.txt'),
  'LICENSE.AXIOM': path.join(root, 'vendor/fricas/license/LICENSE.AXIOM'),
}, {
  revision: fricasRevision(),
  imageSha256: createHash('sha256').update(image).digest('hex'),
  coreSha256: createHash('sha256').update(core).digest('hex'),
  algebraFiles: libraries.length, algebraFormat: 'native-wasm', algebraOptimizer: 'compile-file :compact t + compile-native-bundle',
});
