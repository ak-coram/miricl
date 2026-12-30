import assert from 'node:assert/strict';
import {withProjectFiles} from './lsp-session.mjs';
import {body, entry, files, javascriptCaller, privateFile, row, sidecar} from './lsp/js-definition.mjs';

const [language, image, library] = process.argv.slice(2);
const clj = language === 'miriclj', extension = clj ? '.clj' : '.lisp';
const caller = await javascriptCaller(extension);
const lines = caller.split(/\r?\n/u);

await withProjectFiles(image, library, [extension], files, async (client, url, write, units, read) => {
  const uri = url('use' + extension);
  client.open(uri, caller);
  async function definition(lineText, token) {
    const line = lines.findIndex(text => text.includes(lineText) && (!lineText.startsWith('"') || text === lineText));
    assert.ok(line >= 0);
    const start = lines[line].lastIndexOf(token);
    assert.ok(start >= 0);
    const position = {line, character: units(lines[line].slice(0, start + 1))};
    const result = await client.request('textDocument/definition', {textDocument: {uri}, position});
    return Array.isArray(result) ? result[0] : result ?? undefined;
  }
  const top = {line: 0, character: 0};
  const atTop = {uri: url(entry), range: {start: top, end: top}};
  const character = units(body.split('\r\n')[1].split('render')[0]);
  const member = {start: {line: 1, character}, end: {line: 1, character: character + 'render'.length}};
  const moduleName = () => definition(clj ? ':as w' : 'module "widget', 'widget/client');
  const exported = () => definition(clj ? 'w/render' : 'export "widget', 'render');
  assert.deepEqual(await moduleName(), atTop);
  assert.deepEqual(await exported(), {uri: url(entry), range: member});
  if (read) assert.equal(await read(atTop.uri), body);
  assert.equal(await definition('"widget/client"', 'widget/client'), undefined);
  assert.equal(await definition('outside', 'outside"'), undefined);
  assert.equal(await definition('private-kit"', 'private-kit'), undefined);
  if (clj) {
    assert.deepEqual(await definition('(render 2)', 'render'), {uri: url(entry), range: member});
    assert.equal((await definition('(render 3)', 'render')).uri, uri);
  } else {
    assert.deepEqual(await definition(':system "tools"', 'render'), {uri: url(privateFile), range: member});
    assert.equal(await definition(':system "other"', 'private-kit'), undefined);
  }
  await write(entry, '// shifted\n' + body);
  assert.deepEqual(await exported(), atTop);
  await write(entry, body);
  assert.deepEqual(await exported(), {uri: url(entry), range: member});
  await write('deps/other-sources.json', JSON.stringify({system: 'other', modules: [row('widget/client', privateFile)]}));
  assert.equal(await moduleName(), undefined);
  await write('deps/other-sources.json', '{');
  assert.deepEqual(await moduleName(), atTop);
  await write(sidecar, '{');
  assert.equal(await exported(), undefined);
});
console.log(language + ' prepared JavaScript definitions passed on Node and browser mounts');
