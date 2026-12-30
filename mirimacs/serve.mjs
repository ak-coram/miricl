// Local static server for the packaged browser application.
import {createServer} from 'node:http';
import {readFile, realpath} from 'node:fs/promises';
import path from 'node:path';

const mime = {'.mjs': 'text/javascript', '.css': 'text/css', '.html': 'text/html',
  '.el': 'text/plain', '.map': 'text/plain', '.txt': 'text/plain', '.wasm': 'application/wasm'};

export async function serve(directory, port = 0) {
  const root = await realpath(directory);
  const server = createServer(async (request, response) => {
    try {
      const url = new URL(request.url, 'http://localhost');
      const name = decodeURIComponent(url.pathname.slice(1)) || 'index.html';
      const ext = path.extname(name), type = mime[ext];
      if (!type || (name !== path.basename(name) && !(name.startsWith('lisp/') && ext === '.el') &&
          !/^charsets\/[a-z0-9_-]+\.map$/iu.test(name)))
        throw Error('Unknown asset');
      const file = await realpath(path.join(root, name));
      if (!file.startsWith(root + path.sep)) throw Error('Outside application');
      const bytes = await readFile(file);
      response.writeHead(200, {'Content-Type': type, 'X-Content-Type-Options': 'nosniff'}).end(bytes);
    } catch {response.writeHead(404).end();}
  });
  await new Promise((resolve, reject) => {
    server.once('error', reject);
    server.listen(port, '127.0.0.1', resolve);
  });
  return server;
}

if (import.meta.main) {
  const server = await serve(process.argv[2] ?? 'build/mirimacs', Number(process.env.PORT ?? 8080));
  const url = 'http://127.0.0.1:' + server.address().port + '/';
  console.log('mirimacs is ready at', url);
  console.log('For Emacs shortcuts in Chrome, run google-chrome --app=' + url);
  console.log('In Firefox, rebind conflicts in about:keyboard. In any tab, F2 acts as Ctrl for one key.');
}
