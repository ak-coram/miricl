// Run in the application directory after preparing and bundling goclj.
import {createHash} from 'node:crypto';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {brotliCompressSync, gunzipSync, gzipSync} from 'node:zlib';

const output = path.resolve(process.argv[2] ?? 'build');
const site = path.join(output, 'site');
await mkdir(site, {recursive: true});
const write = (name, bytes) => writeFile(path.join(site, name), bytes);
const modules = 'deps/@entries-npm-modules/node_modules/';
const notices = [await readFile('LICENSE', 'utf8'), await readFile('DEPENDENCY-LICENSES.txt', 'utf8')];
for (const name of ['react', 'react-dom', 'scheduler'])
  notices.push(name + '\n' + await readFile(modules + name + '/LICENSE', 'utf8'));
// Both editions identify the exact upstream source and retain its notice.
const classpath = await readFile('deps/@classpath.edn', 'utf8');
const pin = classpath.match(/"deps\/git\/([a-f0-9]{40})\/src\/main\/clojure"/u)?.[1];
if (!pin) throw Error('Run miriclj --prepare-deps to prepare clojure.data.zip.');
const dataZip = 'deps/git/' + pin + '/';
const source = 'src/main/clojure/clojure/data/zip.clj';
const notice = (await readFile(dataZip + source, 'utf8')).match(/^(?:;[^\n]*\n)+/u)?.[0];
if (!notice) throw Error('Missing clojure.data.zip copyright notice.');
notices.push('clojure.data.zip\nhttps://github.com/clojure/data.zip/blob/' + pin + '/' + source,
  notice, await readFile(dataZip + 'LICENSE', 'utf8'));
const licenses = notices.join('\n\n');
await write('LICENSES.txt', licenses);

let page = await readFile('index.html', 'utf8');
let offline = page;
const hash = createHash('sha256').update(page);
for (const name of ['go.css', 'miricl-loader.mjs', 'miriclj-image.wasm.gz', 'study.wasm']) {
  const bytes = await readFile(name);
  const wasm = name.endsWith('.wasm') || name.endsWith('.wasm.gz');
  const file = name.endsWith('.wasm') ? name + '.gz' : name;
  const download = file === name ? bytes : gzipSync(bytes, {level: 9});
  if (wasm) {
    if (file !== name) await write(name, bytes);
    await write(file.slice(0, -3) + '.br', brotliCompressSync(file === name ? gunzipSync(bytes) : bytes));
  }
  await write(file, download);
  hash.update(download);
  const type = wasm ? 'application/octet-stream' : name.endsWith('.css') ? 'text/css' : 'text/javascript';
  offline = offline.replace('./' + name, 'data:' + type + ';base64,' + download.toString('base64'));
  page = page.replace('./' + name, './' + file + '?v=@@VERSION@@');
}
await write('index.html', page.replaceAll('@@VERSION@@', hash.digest('hex').slice(0, 16)));
await writeFile(path.join(output, 'index.html'), offline + '\n<!--\n' + licenses.replaceAll('--', '- -') + '\n-->\n');
