// Build the browser page and its source filesystem. The browser does the
// Clysm compilation after the user starts the bootstrap.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {gzipSync, gunzipSync} from 'node:zlib';
import {clysmFiles} from './files.mjs';

const root = import.meta.dirname;
const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');
const moduleURL = source => 'data:text/javascript;base64,' + Buffer.from(source).toString('base64');
const replaceOnce = (source, marker, replacement) => {
  if (source.split(marker).length !== 2) throw new Error(`Expected exactly one ${marker} marker.`);
  return source.replace(marker, () => replacement);
};

export async function build({output = path.join(root, 'build/site'), revision = null,
  loaderFile = path.join(root, 'miricl-loader.mjs'),
  archiveModule = new URL('./support/filesystem-archive.mjs', import.meta.url),
  compressedImage} = {}) {
  compressedImage ??= await fs.readFile(path.join(root, 'miricl.wasm.gz'));
  const image = gunzipSync(compressedImage, {maxOutputLength: 512 * 1024 * 1024});
  const [inventory, template, workerSource, loader, filesystem, jsffi, common, host, license, upstreamLicense,
    {encodeFilesystem}] = await Promise.all([
    clysmFiles(root),
    fs.readFile(path.join(root, 'index.html'), 'utf8'),
    fs.readFile(path.join(root, 'worker.mjs'), 'utf8'),
    fs.readFile(loaderFile, 'utf8'),
    fs.readFile(archiveModule, 'utf8'),
    fs.readFile(path.join(root, 'upstream/host/jsffi.mjs'), 'utf8'),
    fs.readFile(path.join(root, 'upstream/host/common.mjs'), 'utf8'),
    fs.readFile(path.join(root, 'upstream/host/web/clysm.mjs'), 'utf8'),
    fs.readFile(path.join(root, 'LICENSE'), 'utf8'),
    fs.readFile(path.join(root, 'upstream/LICENSE'), 'utf8'),
    import(archiveModule.href),
  ]);
  const module = new WebAssembly.Module(image);
  const adapters = WebAssembly.Module.customSections(module, 'miricl.adapter.gz');
  if (adapters.length !== 1) throw new Error('Expected a MIRICL image carrying its matching compressed JavaScript adapter.');
  const bundledCommon = replaceOnce(common, "from './jsffi.mjs'", `from '${moduleURL(jsffi)}'`);
  const bundledHost = replaceOnce(host, "from '../common.mjs'", `from '${moduleURL(bundledCommon)}'`);
  // Refuse newly introduced static dependencies rather than publishing a page
  // that only works beside the source checkout. Dynamic JS interop is intentional.
  for (const [name, text] of [['jsffi', jsffi], ['common', bundledCommon], ['browser host', bundledHost]]) {
    for (const match of text.matchAll(/^\s*import\s+(?:[\s\S]*?\sfrom\s*)?['"]([^'"]+)['"]\s*;/gmu)) {
      if (!match[1].startsWith('data:text/javascript;base64,'))
        throw new Error(`Unbundled Clysm ${name} import: ${match[1]}`);
    }
  }
  let worker = replaceOnce(workerSource, '@@MIRICL_LOADER_URL@@', moduleURL(loader));
  worker = replaceOnce(worker, '@@FILESYSTEM_URL@@', moduleURL(filesystem));
  worker = replaceOnce(worker, '@@CLYSM_HOST_URL@@', moduleURL(bundledHost));
  const archive = encodeFilesystem(inventory.files);
  const compressedArchive = gzipSync(archive, {level: 9});
  const metadata = {
    upstream: 'https://github.com/cxxxr/clysm', revision,
    bootstrap: 'browser-miricl-source',
    imageSha256: sha256(image), imageBytes: image.length, imageGzipBytes: compressedImage.length,
    adapterBytes: gunzipSync(new Uint8Array(adapters[0]), {maxOutputLength: 512 * 1024 * 1024}).length,
    adapterGzipBytes: adapters[0].byteLength,
    sourcesSha256: sha256(archive), sourceBytes: archive.length, sourceGzipBytes: compressedArchive.length,
    sourceGzipSha256: sha256(compressedArchive),
    sourceFiles: inventory.files.map(([name]) => name),
    hostJavaScriptBytes: Buffer.byteLength(jsffi + common + host),
  };
  const payload = JSON.stringify({metadata, image: compressedImage.toString('base64'),
    filesystem: 'filesystem.bin.gz', worker: Buffer.from(worker).toString('base64'),
    notices: {'miricl license': license, 'Clysm license': upstreamLicense}}).replaceAll('<', '\\u003c');
  const html = replaceOnce(template, '@@CLYSM_PAYLOAD@@', payload);
  if (/@@[A-Z_]+@@/u.test(html)) throw new Error('Unresolved Clysm page marker.');
  await fs.mkdir(output, {recursive: true});
  await fs.writeFile(path.join(output, 'index.html'), html);
  await fs.writeFile(path.join(output, 'filesystem.bin.gz'), compressedArchive);
  await fs.writeFile(path.join(output, 'build.json'), JSON.stringify({...metadata,
    filesystem: 'filesystem.bin.gz', pageBytes: Buffer.byteLength(html),
    pageGzipBytes: gzipSync(html, {level: 9}).length}, null, 2) + '\n');
  console.log(`Packaged Clysm browser bootstrap: ${path.join(output, 'index.html')} (${Buffer.byteLength(html)} bytes).`);
  console.log(`MIRICL image ${image.length} raw / ${compressedImage.length} gzip bytes; sources ${archive.length} raw / ${compressedArchive.length} gzip bytes; adapter ${adapters[0].byteLength} gzip bytes.`);
}
