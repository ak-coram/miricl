import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import http from 'node:http';
import os from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

// Serve only the packaged site; the standalone page gets an otherwise
// empty directory, with network access disabled before navigation.
export async function checkBundle(app, assets, production) {
  const output = path.join('build', app);
  const prefix = '/miricl/' + app + '/';
  const root = path.join(output, 'site');
  const files = new Set(await fs.readdir(root));
  const versions = new Map();
  const server = http.createServer(async (request, response) => {
    const url = new URL(request.url, 'http://localhost');
    if (!url.pathname.startsWith(prefix)) return response.writeHead(404).end();
    const name = url.pathname.slice(prefix.length) || 'index.html';
    if (!files.has(name)) return response.writeHead(404).end();
    versions.set(name, url.searchParams.get('v'));
    try {
      const bytes = await fs.readFile(path.join(root, name));
      const type = {'.html': 'text/html', '.css': 'text/css', '.mjs': 'text/javascript', '.wasm': 'application/wasm'};
      response.writeHead(200, {'Content-Type': type[path.extname(name)] ?? 'application/octet-stream'}).end(bytes);
    } catch {response.writeHead(404).end();}
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  try {
    await production('http://127.0.0.1:' + server.address().port + prefix, false);
    const version = versions.get('miricl-loader.mjs');
    assert.match(version, /^[0-9a-f]{16}$/u);
    for (const file of assets)
      assert.equal(versions.get(file), version, 'Expected a matching ' + file);
  } finally {await new Promise(resolve => server.close(resolve));}
  const directory = await fs.mkdtemp(path.join(os.tmpdir(), app + '-offline-'));
  try {
    const file = path.join(directory, 'index.html');
    await fs.copyFile(path.join(output, 'index.html'), file);
    await production(pathToFileURL(file).href, true);
  } finally {await fs.rm(directory, {force: true, recursive: true});}
}
