import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {gunzipSync} from 'node:zlib';

const notices = (await readFile('LICENSE', 'utf8')) + '\n' + await readFile('deps/LICENSES.txt', 'utf8');
const template = await readFile('index.html', 'utf8');
const hash = createHash('sha256').update(template);
// Version the complete set together so a cached page always requests matching files.
for (const name of ['miricl-loader.mjs', 'miricl.wasm.gz', 'game-of-life.wasm.gz']) {
  const file = 'build/' + name;
  const bundle = name === 'game-of-life.wasm.gz';
  const bytes = await readFile(bundle ? file : name);
  hash.update(bytes);
  if (!bundle) await writeFile(file, bytes);
  // Keep the raw artifacts for benchmarking while shipping the original gzip files.
  if (name.endsWith('.wasm.gz')) await writeFile(file.slice(0, -3), gunzipSync(bytes));
}
const version = hash.digest('hex').slice(0, 16);
const page = template.replace(/"\.\/[^"]+\.(?:mjs|wasm\.gz)"/gu,
  url => url.slice(0, -1) + '?v=' + version + '"');
await writeFile('build/index.html', page + '\n<!--\n' + notices.replaceAll('--', '- -') + '\n-->\n');
