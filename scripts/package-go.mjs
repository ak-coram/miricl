// Distribution only. The launcher-built site already runs on its own.
// Keep its HTML for Pages and embed the same assets in the offline download.
import fs from 'node:fs/promises';
import path from 'node:path';
import {versionAssets} from './version-assets.mjs';
import {writeCompressedVariants} from './wasm-size.mjs';

const [site, runtime] = process.argv.slice(2);
const payloads = [runtime, 'miricl.js.gz', 'study.wasm'];
for (const file of payloads) writeCompressedVariants(path.join(site, file));

const read = file => fs.readFile(path.join(site, file));
// Pages serves the React bundle at the site root, outside node_modules.
let page = (await read('index.html')).toString()
  .replace('./node_modules/.miricl/miricl.js.gz', './miricl.js.gz');
await fs.writeFile(path.join(site, 'index.html'), page);
for (const [file, type] of [['go.css', 'text/css'], ['miricl-loader.mjs', 'text/javascript'],
  ...payloads.map(file => [file, 'application/octet-stream'])]) {
  const bytes = await read(file === 'miricl.wasm' ? file + '.gz' : file);
  page = page.replaceAll('./' + file, `data:${type};base64,${bytes.toString('base64')}`);
}
const notices = (await read('LICENSES.txt')).toString().replaceAll('--', '- -');
await fs.writeFile(path.join(site, '../index.html'), page + '\n<!--\n' + notices + '\n-->\n');
await versionAssets(site, ['index.html', 'go.css', 'miricl-loader.mjs', ...payloads]);
