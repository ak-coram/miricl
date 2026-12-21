// Package the ACL2 browser frontend, runtime, native core and guest sources.
import fs from 'node:fs/promises';
import path from 'node:path';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {gzipSync} from 'node:zlib';
import {portAcl2Source, acl2Adaptations} from '../acl2/host.mjs';
import {buildWorksheet} from './stage-worksheet.mjs';
import {encodeFilesystem} from './filesystem-archive.mjs';
import {gzipImage} from './image-gzip.mjs';

const root = path.resolve(import.meta.dirname, '..');
const [imagePath = 'miricl.wasm', corePath = 'build/acl2/acl2-native.wasm',
  output = 'build/acl2/site', ...options] = process.argv.slice(2);
const preview = options.length === 1 && options[0] === '--frontend-only';
const initialized = options.length === 3 && options[0] === '--initialized-image';
if (options.length && !preview && !initialized) throw new Error('Expected --frontend-only or --initialized-image IMAGE TEST-REPORT.');
const booksDirectory = path.join(path.dirname(path.resolve(output)), 'books');
const books = JSON.parse(await fs.readFile(path.join(booksDirectory, 'manifest.json'), 'utf8'));
const upstream = path.join(root, 'vendor/acl2');
const revision = execFileSync('git', ['-C', upstream, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
if (books.revision !== revision) throw new Error('The math books and ACL2 core sources must use the same revision.');
const image = await fs.readFile(imagePath), core = preview ? null : await fs.readFile(corePath);
const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');
let optimization;
if (core) {
  new WebAssembly.Module(core);
  optimization = JSON.parse(await fs.readFile(path.join(path.dirname(corePath), 'optimization.json'), 'utf8'));
  if (optimization.backend !== 'native-wasm' || optimization.coreSha256 !== sha256(core)
      || optimization.imageSha256 !== sha256(image) || optimization.revision !== revision)
    throw new Error('Expected a native ACL2 core built for this runtime and source revision.');
}
let checkpoint;
if (initialized) {
  const [saved, report] = await Promise.all([fs.readFile(options[1]), fs.readFile(options[2], 'utf8').then(JSON.parse)]);
  if (!report.passed || report.revision !== revision || report.imageSha256 !== sha256(image)
      || report.coreSha256 !== sha256(core) || report.checkpoint?.sha256 !== sha256(saved))
    throw new Error('Expected an ACL2 image that passed the restored prover tests.');
  checkpoint = saved;
}
const files = [];
if (!checkpoint) {
  for (const entry of await fs.readdir(upstream, {withFileTypes: true})) {
    if (!entry.isFile() || entry.name === '.git') continue;
    files.push([`/acl2/${entry.name}`, Buffer.from(portAcl2Source(entry.name,
      await fs.readFile(path.join(upstream, entry.name)), {revision}))]);
  }
  files.push(['/acl2/miricl-host.lisp', await fs.readFile(path.join(root, 'acl2/miricl-host.lisp'))]);
}
const data = checkpoint ? {'acl2-image.wasm.gz': gzipImage(checkpoint)} : {
  'miricl.wasm.gz': gzipImage(image), 'filesystem.bin.gz': gzipSync(encodeFilesystem(files), {level: 9}),
  ...(core ? {'acl2.wasm.gz': gzipImage(core)} : {}),
};
await buildWorksheet('acl2', output, imagePath, {
  ...data,
  'books/manifest.json': path.join(booksDirectory, 'manifest.json'),
  'books/filesystem.bin.gz': path.join(booksDirectory, 'filesystem.bin.gz'),
  'LICENSE': path.join(upstream, 'LICENSE'),
}, {
  revision,
  coreAvailable: Boolean(core), validation: checkpoint ? 'restored-native-prover' : preview ? 'frontend-only' : 'bootstrap-unverified',
  imageSha256: sha256(checkpoint ?? image), coreSha256: core ? sha256(core) : null,
  backend: optimization?.backend ?? null, initializedWorld: Boolean(checkpoint),
  ...(checkpoint ? {imageBytes: checkpoint.length, imageDownloadBytes: data['acl2-image.wasm.gz'].length} : {}),
  coreBytes: core?.length ?? null, adaptations: acl2Adaptations,
  books: {count: books.books.length, archiveBytes: books.archive.bytes,
    sha256: books.archive.sha256, maxFileBytes: books.selection.maxFileBytes, loading: 'on-demand'},
});
