// Run from the standalone application directory after miriclj --bundle.
import {createHash} from 'node:crypto';
import {mkdir, readFile, readdir, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {brotliCompressSync, gunzipSync, gzipSync} from 'node:zlib';

const output = path.resolve(process.argv[2] ?? 'build');
const site = path.join(output, 'site');
await mkdir(site, {recursive: true});
const write = (name, bytes) => writeFile(path.join(site, name), bytes);

const notices = [await readFile('LICENSE', 'utf8'), await readFile('DEPENDENCY-LICENSES.txt', 'utf8')];
const project = 'deps/@entries-npm-modules/';
const {packages} = JSON.parse(await readFile(project + 'package-lock.json', 'utf8'));
for (const [dir, pkg] of Object.entries(packages)) {
  if (!dir || pkg.dev) continue;
  const name = dir.split('node_modules/').at(-1);
  const title = name + ' ' + pkg.version + '\n';
  const file = (await readdir(project + dir)).find(f => /^licen[cs]e(\.(txt|md))?$/i.test(f));
  if (file) notices.push(title + await readFile(project + dir + '/' + file, 'utf8'));
  else if (name === '@pixi/colord' && pkg.license === 'MIT') {
    // The npm tarball omits https://github.com/omgovich/colord/blob/master/LICENSE.md.
    notices.push(title + 'Copyright (c) 2020 Vlad Shilov omgovich@ya.ru\n' +
      'MIT license, with the same terms as pixi.js below.');
  } else throw Error('Missing license for ' + name);
}
const licenses = notices.join('\n\n');
await write('LICENSES.txt', licenses);

let page = await readFile('index.html', 'utf8');
let offline = page;
const hash = createHash('sha256').update(page);
for (const name of ['style.css', 'miricl-loader.mjs', 'miriclj-image.wasm.gz', 'raftclj.wasm']) {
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
