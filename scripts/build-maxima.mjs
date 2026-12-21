// Assemble a static browser distribution from the compiled core; validation belongs to CI.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipImage} from './image-gzip.mjs';
import {fileURLToPath} from 'node:url';
import {createHash} from 'node:crypto';
import {maximaProbeRevision} from './probe-maxima.mjs';
import {buildWorksheet} from './stage-worksheet.mjs';
import {copyCompressedVariants} from './wasm-size.mjs';

const root = fileURLToPath(new URL('../', import.meta.url));
const imagePath = path.resolve(process.argv[2] ?? 'miricl.wasm');
const corePath = path.resolve(process.argv[3] ?? 'build/maxima/maxima-optimized.wasm');
const output = path.resolve(process.argv[4] ?? 'build/maxima/site');
const [image, core] = await Promise.all([fs.readFile(imagePath), fs.readFile(corePath)]);
const report = {revision: maximaProbeRevision(),
  imageSha256: createHash('sha256').update(image).digest('hex'),
  coreSha256: createHash('sha256').update(core).digest('hex'), coreBytes: core.length};
await fs.mkdir(output, {recursive: true});
const publishCompressed = process.env.MIRICL_PUBLISH_COMPRESSED === 'true';
if (publishCompressed) {
  copyCompressedVariants(imagePath, path.join(output, 'miricl.wasm'));
  copyCompressedVariants(corePath, path.join(output, 'maxima.core'));
}
await buildWorksheet('maxima', output, imagePath, {
  'miricl.wasm.gz': publishCompressed ? path.join(output, 'miricl.wasm.gz') : gzipImage(image),
  'maxima.core.gz': publishCompressed ? path.join(output, 'maxima.core.gz') : gzipImage(core),
  'COPYING': path.join(root, 'vendor/maxima/COPYING'),
}, report);
for (const name of ['maxima.core', 'files.json', 'files.json.gz', 'filesystem-archive.mjs',
  'preview-desktop.png', 'preview-mobile.png'])
  await fs.rm(path.join(output, name), {force: true});
