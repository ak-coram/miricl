import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';

export const portable = ['collections', 'arrays', 'regex', 'zip', 'format', 'utilities', 'text', 'stream',
  'info', 'bindings', 'structs', 'printers', 'protocols', 'vectors'];

export async function checkPortable(session, mode) {
  async function check(file, name) {
    const source = await fs.readFile(new URL(file, import.meta.url), 'utf8');
    const result = await session.evaluate(source, {file, mode});
    assert.equal(result.value, ':' + name + '-passed', mode + ' ' + file + '\n' + result.output);
  }
  for (const name of portable) await check('core-' + name + '.clj', name);
  const root = path.join(import.meta.dirname, 'project');
  for (const entry of await fs.readdir(root, {withFileTypes: true, recursive: true})) {
    if (!entry.isFile()) continue;
    const file = path.join(entry.parentPath, entry.name);
    session.vm.mountFile('/' + path.relative(root, file).split(path.sep).join('/'), await fs.readFile(file));
  }
  await check('project/main.clj', 'project');
  await check('repl-bindings.clj', 'repl-bindings');
}
