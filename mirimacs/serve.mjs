// Local static server for the packaged browser application.
import {createServer} from 'node:http';
import {createReadStream} from 'node:fs';
import {realpath, stat} from 'node:fs/promises';
import {pipeline} from 'node:stream/promises';
import path from 'node:path';

const mime = {'.mjs': 'text/javascript', '.css': 'text/css', '.html': 'text/html',
  '.tar': 'application/x-tar', '.txt': 'text/plain', '.wasm': 'application/wasm', '.gz': 'application/gzip'};

export async function serve(directory, port = 0) {
  const root = await realpath(directory);
  const server = createServer(async (request, response) => {
    try {
      const url = new URL(request.url, 'http://localhost');
      const name = decodeURIComponent(url.pathname.slice(1)) || 'index.html';
      const ext = path.extname(name), type = mime[ext];
      if (!type || name !== path.basename(name)) throw Error('Unknown asset');
      const file = await realpath(path.join(root, name));
      if (!file.startsWith(root + path.sep)) throw Error('Outside application');
      const {size} = await stat(file);
      const headers = {'Content-Type': type, 'X-Content-Type-Options': 'nosniff', 'Accept-Ranges': 'bytes'};
      const range = /^bytes=(\d*)-(\d*)$/u.exec(request.headers.range);
      let start = 0, end = size - 1;
      if (range) {
        if (!range[1]) start = Math.max(0, size - Number(range[2]));
        else {
          start = Number(range[1]);
          if (range[2]) end = Math.min(end, Number(range[2]));
        }
        if (start > end) {
          response.writeHead(416, {'Content-Range': 'bytes */' + size}).end();
          return;
        }
        headers['Content-Range'] = 'bytes ' + start + '-' + end + '/' + size;
      }
      headers['Content-Length'] = end - start + 1;
      response.writeHead(range ? 206 : 200, headers);
      if (request.method === 'HEAD' || !size) response.end();
      else await pipeline(createReadStream(file, {start, end}), response);
    } catch (error) {
      if (response.headersSent) response.destroy(error);
      else response.writeHead(404).end();
    }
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
  console.log('In Firefox, rebind conflicts in about:keyboard. In any tab, <f2> applies C- to the next key.');
}
