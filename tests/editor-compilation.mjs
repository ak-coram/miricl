// Exercise both backends in one running image. Later LOAD and redefinition
// must replace only the occurrences of the definition actually installed.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

const [runtime = '.', libraries = runtime] = process.argv.slice(2);
const guest = await loadMiricl(path.join(runtime, 'miricl.wasm'));
try {
  for (const server of ['swank', 'slynk', 'asdf']) {
    const file = 'miricl-' + server + '.wasm';
    guest.mountFile('/' + file, await readFile(path.join(server === 'asdf' ? runtime : libraries, file)));
  }
  const fixture = await readFile(new URL('./fixtures/editor-compilation.lisp', import.meta.url), 'utf8');
  const [main, system, source] = fixture.split(/^;;; project .*\r?\n/mu);
  guest.mountFile('/project/editor-demo.asd', system);
  guest.mountFile('/project/demo.lisp', source);
  const {output} = await guest.evaluateAsync(main, {source: '/test.lisp', eof: true});
  assert.equal(output.trimEnd().split('\n').at(-1), ':OK', output);
  console.log('Both editor backends passed compilation, source, notes and cross-reference checks.');
} catch (error) {
  console.error(error.output, error.diagnostic?.text ?? error.message, error.backtrace);
  process.exitCode = 1;
} finally {guest.close();}
