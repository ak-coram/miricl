import assert from 'node:assert/strict';
import {gzipSync} from 'node:zlib';

// Minimal regular-file tar records for the client's own gunzip and minitar.
function archive(fixture, name, files) {
  const blocks = [];
  for (const file of [name + '.asd', ...files]) {
    const data = fixture(file);
    assert.ok(data.length <= 512);
    const record = Buffer.alloc(1024);
    record.write(name + '/' + file);
    record.write(data.length.toString(8).padStart(11, '0'), 124);
    record.fill(32, 148, 156);
    record.write('0', 156);
    record.write(record.reduce((a, b) => a + b).toString(8).padStart(6, '0') + '\0 ', 148);
    data.copy(record, 512);
    blocks.push(record);
  }
  return gzipSync(Buffer.concat([...blocks, Buffer.alloc(1024)]));
}

export function quicklispDist(fixture, projects) {
  const files = new Map([
    ['/dist/quicklisp.txt', 'name: quicklisp\nversion: fixture\nsystem-index-url: http://example.org/systems.txt\nrelease-index-url: http://example.org/releases.txt\n']
  ]);
  let systems = '# project system-file system-name [dependency1..dependencyN]\n';
  let releases = '# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]\n';
  for (const {name, sources = [], dependencies = []} of projects) {
    const bytes = archive(fixture, name, sources);
    files.set('/' + name + '.tgz', bytes);
    systems += [name, name, name, ...dependencies].join(' ') + '\n';
    releases += `${name} http://example.org/${name}.tgz ${bytes.length} md5 sha1 ${name} ${name}.asd\n`;
  }
  files.set('/systems.txt', systems);
  files.set('/releases.txt', releases);
  return files;
}
