import assert from 'node:assert/strict';
import {gzipSync} from 'node:zlib';

// Minimal regular-file tar records for the client's own gunzip and minitar.
function archive(fixture, name, files, prefix) {
  const blocks = [];
  for (const file of [name + '.asd', ...files]) {
    const data = fixture(file);
    assert.ok(data.length <= 512);
    const record = Buffer.alloc(1024);
    record.write(prefix + '/' + file);
    record.write(data.length.toString(8).padStart(11, '0'), 124);
    record.fill(32, 148, 156);
    record.write('0', 156);
    record.write(record.reduce((a, b) => a + b).toString(8).padStart(6, '0') + '\0 ', 148);
    data.copy(record, 512);
    blocks.push(record);
  }
  return gzipSync(Buffer.concat([...blocks, Buffer.alloc(1024)]));
}

export function quicklispDist(fixture, projects, version = 'fixture') {
  const files = new Map([
    ['/dist/quicklisp.txt', `name: quicklisp
version: ${version}
distinfo-subscription-url: http://example.org/dist/quicklisp.txt
system-index-url: http://example.org/systems.txt
release-index-url: http://example.org/releases.txt
`]
  ]);
  let systems = '# project system-file system-name [dependency1..dependencyN]\n';
  let releases = '# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]\n';
  for (const {name, sources = [], dependencies = [], prefix = name} of projects) {
    const bytes = archive(fixture, name, sources, prefix);
    files.set('/' + prefix + '.tgz', bytes);
    systems += [name, name, name, ...dependencies].join(' ') + '\n';
    releases += `${name} http://example.org/${prefix}.tgz ${bytes.length} md5 ${prefix} ${prefix} ${name}.asd\n`;
  }
  files.set('/systems.txt', systems);
  files.set('/releases.txt', releases);
  return files;
}
