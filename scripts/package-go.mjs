// Distribution only. The launcher-built site already runs on its own.
// Both Pages and the offline download use the compressed payloads.
import fs from 'node:fs/promises';
import path from 'node:path';
import {versionAssets} from './version-assets.mjs';
import {writeCompressedVariants} from './wasm-size.mjs';

const [site, runtime] = process.argv.slice(2);
const read = file => fs.readFile(path.join(site, file));
let page = (await read('index.html')).toString();
const payloads = [];
for (const file of [runtime, 'study.wasm']) {
  writeCompressedVariants(path.join(site, file));
  const download = file.endsWith('.gz') ? file : file + '.gz';
  page = page.replace('./' + file, './' + download);
  payloads.push(download);
}
await fs.writeFile(path.join(site, 'index.html'), page);

for (const [file, type] of [['go.css', 'text/css'], ['miricl-loader.mjs', 'text/javascript'],
  ...payloads.map(file => [file, 'application/octet-stream'])]) {
  const bytes = await read(file);
  page = page.replaceAll('./' + file, `data:${type};base64,${bytes.toString('base64')}`);
}
const notices = (await read('LICENSES.txt')).toString().replaceAll('--', '- -');
await fs.writeFile(path.join(site, '../index.html'), page + '\n<!--\n' + notices + '\n-->\n');
await versionAssets(site, ['index.html', 'go.css', 'miricl-loader.mjs', ...payloads]);
