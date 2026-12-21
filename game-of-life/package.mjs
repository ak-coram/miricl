import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {gzipSync} from 'node:zlib';

const notices = (await readFile('LICENSE', 'utf8')) + '\n' + await readFile('deps/LICENSES.txt', 'utf8');
const template = await readFile('index.html', 'utf8');
const hash = createHash('sha256').update(template);
// Version the complete set together so a cached page always requests matching files.
for (const name of ['miricl-loader.mjs', 'miricl.wasm', 'game-of-life.wasm']) {
  const file = 'build/' + name;
  const bytes = await readFile(name === 'game-of-life.wasm' ? file : name);
  hash.update(bytes);
  if (name !== 'game-of-life.wasm') await writeFile(file, bytes);
  if (name.endsWith('.wasm')) await writeFile(file + '.gz', gzipSync(bytes, {level: 9}));
}
const version = hash.digest('hex').slice(0, 16);
const page = template.replace(/"\.\/[^"]+\.(?:mjs|wasm\.gz)"/gu,
  url => url.slice(0, -1) + '?v=' + version + '"');
await writeFile('build/index.html', page + '\n<!--\n' + notices.replaceAll('--', '- -') + '\n-->\n');
