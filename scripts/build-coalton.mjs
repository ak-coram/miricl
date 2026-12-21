// Assemble the Lisp/Coalton REPL with the shared application session UI.
import fs from 'node:fs/promises';
import path from 'node:path';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {documentationSource} from '../coalton/examples.mjs';
import {buildWorksheet} from './stage-worksheet.mjs';
import {gzipImage} from './image-gzip.mjs';
const root = path.resolve(import.meta.dirname, '..');
const [imagePath = 'miricl.wasm', corePath = 'build/coalton/coalton.wasm',
  output = 'build/coalton/site', ...options] = process.argv.slice(2);
const initialized = options.length === 3 && options[0] === '--initialized-image';
if (options.length && !initialized) throw new Error('Expected --initialized-image IMAGE TEST-REPORT.');
const [image, core, markdown] = await Promise.all([
  fs.readFile(imagePath), fs.readFile(corePath),
  fs.readFile(path.join(root, 'vendor/coalton', documentationSource))
]);
new WebAssembly.Module(image); new WebAssembly.Module(core);
const revision = execFileSync('git', ['-C', path.join(root, 'vendor/coalton'), 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');
const optimization = JSON.parse(await fs.readFile(path.join(path.dirname(corePath), 'optimization.json'), 'utf8'));
if (optimization.backend !== 'native-wasm' || optimization.scope !== 'full' || optimization.coreSha256 !== sha256(core)
    || optimization.imageSha256 !== sha256(image) || optimization.revision !== revision)
  throw new Error('Expected a native Coalton core built for this runtime and source revision.');
let checkpoint;
if (initialized) {
  let snapshotReport;
  [checkpoint, snapshotReport] = await Promise.all([
    fs.readFile(options[1]), fs.readFile(options[2], 'utf8').then(JSON.parse)]);
  if (!snapshotReport.passed || snapshotReport.revision !== revision
      || snapshotReport.runtimeSha256 !== sha256(image) || snapshotReport.coreSha256 !== sha256(core)
      || snapshotReport.snapshotSha256 !== sha256(checkpoint))
    throw new Error('Expected a Coalton image that passed restored-session validation.');
}
const dependencies = JSON.parse(await fs.readFile(path.join(root, 'coalton/dependencies.json'), 'utf8'));
const notices = [];
for (const dependency of dependencies) {
  const directory = path.join(root, 'build/coalton/deps', dependency.name);
  const names = (await fs.readdir(directory)).filter(name => /^(?:licen[cs]e|copying|copyright)(?:\.|$)/iu.test(name));
  // Trivial-garbage carries its license in its README and source headers.
  if (!names.length) names.push(...(await fs.readdir(directory)).filter(name => /^readme/iu.test(name)));
  notices.push(`${dependency.name}\n${dependency.url}\nRevision ${dependency.revision}\n`);
  for (const name of names) notices.push(`${name}\n${await fs.readFile(path.join(directory, name), 'utf8')}`);
}
const compressedCheckpoint = checkpoint && gzipImage(checkpoint);
await buildWorksheet('coalton', output, imagePath, {
  ...(checkpoint ? {'coalton-image.wasm.gz': compressedCheckpoint}
                 : {'miricl.wasm.gz': gzipImage(image), 'coalton.wasm.gz': gzipImage(core)}),
  'tour.md': markdown,
  'LICENSE.txt': path.join(root, 'vendor/coalton/LICENSE.txt'),
  'DEPENDENCY-LICENSES.txt': Buffer.from(notices.join('\n\n')),
}, {
  revision, dependencies,
  imageSha256: sha256(image), coreSha256: sha256(core), coreBytes: core.length,
  backend: 'native-wasm', initializedImage: Boolean(checkpoint),
  ...(checkpoint ? {snapshotSha256: sha256(checkpoint), snapshotBytes: checkpoint.length,
    snapshotDownloadBytes: compressedCheckpoint.length} : {}),
  documentationSha256: sha256(markdown),
});
