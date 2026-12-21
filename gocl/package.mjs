// Run in the application directory after preparing and bundling gocl.
import {createHash} from 'node:crypto';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {brotliCompressSync, gzipSync} from 'node:zlib';

const output = path.resolve(process.argv[2] ?? 'build');
const site = path.join(output, 'site');
await mkdir(site, {recursive: true});
const write = (name, bytes) => writeFile(path.join(site, name), bytes);
const modules = 'deps/gocl-npm-modules/node_modules/';
const notices = [await readFile('LICENSE', 'utf8')];
for (const name of ['react', 'react-dom', 'scheduler'])
  notices.push(name + '\n' + await readFile(modules + name + '/LICENSE', 'utf8'));
const licenses = notices.join('\n\n');
await write('LICENSES.txt', licenses);

let page = await readFile('index.html', 'utf8');
let offline = page;
const hash = createHash('sha256').update(page);
for (const name of ['go.css', 'miricl-loader.mjs', 'miricl.wasm', 'study.wasm']) {
  const bytes = await readFile(name);
  const wasm = name.endsWith('.wasm');
  const file = wasm ? name + '.gz' : name;
  const download = wasm ? gzipSync(bytes, {level: 9}) : bytes;
  if (wasm) {
    await write(name, bytes);
    await write(name + '.br', brotliCompressSync(bytes));
  }
  await write(file, download);
  hash.update(download);
  const type = wasm ? 'application/octet-stream' : name.endsWith('.css') ? 'text/css' : 'text/javascript';
  offline = offline.replace('./' + name, 'data:' + type + ';base64,' + download.toString('base64'));
  page = page.replace('./' + name, './' + file + '?v=@@VERSION@@');
}
await write('index.html', page.replaceAll('@@VERSION@@', hash.digest('hex').slice(0, 16)));
await writeFile(path.join(output, 'index.html'), offline + '\n<!--\n' + licenses.replaceAll('--', '- -') + '\n-->\n');
