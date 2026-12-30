// Follow the open buffer's requires using the active prepared paths.
// Multiple pins and unrelated files deliberately declare the same Vars.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {withProjectFiles} from '../../tests/lsp-session.mjs';

const [image, library] = process.argv.slice(2);
const extensions = ['.clj', '.cljc', '.cljs'];
const caller = await fs.readFile('miriclj/tests/lint-caller.clj', 'utf8');
const using = await fs.readFile('miriclj/tests/lint-use.clj', 'utf8');
const saved = await fs.readFile('miriclj/tests/lint-provider.clj', 'utf8');
const evaluate = await fs.readFile('miriclj/tests/kondo/fixtures/install-macro.lisp', 'utf8');
const liveFile = 'value-macro.clj'; // guest file evaluated by the fixture
const liveText = saved.replace('lint.provider', 'lint.live');
const override = 'unlisted/lint/live.clj';
const before = 'a'.repeat(40), after = 'b'.repeat(40);
const sources = 'source λ', secondary = 'shared';
const project = pin => '{:paths ' + JSON.stringify([sources, secondary]) + '\n :deps {example/lib {:git/sha "' +
  pin + '" :git/url "file:///unavailable/lib" :deps/root "packages/one"}}}\n';
const folder = pin => 'deps/git/' + pin + '/packages/one';
const transitive = 'deps/git/' + 'c'.repeat(40) + '/src';
const helper = 'lint.git-tool', helperFile = transitive + '/lint/git_tool.cljs';
const bridge = caller.replace('lint.provider', helper).replace('lint.caller', 'lint.provider') +
  '\n' + saved.slice(saved.indexOf('\n') + 1);
const provider = pin => folder(pin) + '/src/lint/provider.clj';
const index = pin => '{:manifest ' + JSON.stringify(project(pin)) +
  ' :paths ' + JSON.stringify([folder(pin) + '/src', transitive]) + '}\n';
const files = {
  'deps.edn': project(before),
  'deps/@classpath.edn': index(before),
  [liveFile]: liveText,
  'lint/live.clj': liveText, // the project root is absent from :paths
  [override]: liveText.replace('[value] value', '[] 0'),
  [sources + '/lint/caller.clj']: caller,
  [sources + '/lint/other.cljc']: caller.replace('lint.caller', 'lint.other'),
  [sources + '/blocked']: 'This regular file precedes the namespace directory.\n',
  [transitive + '/lint/consumer.cljs']: caller.replace('lint.caller', 'lint.consumer'),
  [helperFile]: saved.replace('lint.provider', helper),
  'unlisted/lint/provider.clj': saved,
  'deps/.git-cache/lint/provider.clj': saved,
  [folder(before) + '/test/lint/provider.clj']: saved,
  [folder(after) + '/test/lint/provider.clj']: saved,
  [provider(before)]: bridge,
  [provider(after)]: saved.replace('[value] value', '[] 0'),
};
// In each row the first pathname should win. Exact spelling takes priority
// over munging, then extensions, then path order for a given filename.
const choices = [
  ['lint.order', sources + '/lint/order.clj', secondary + '/lint/order.clj'],
  ['lint.extension', secondary + '/lint/extension.clj', sources + '/lint/extension.cljc'],
  ['lint.common', secondary + '/lint/common.cljc', sources + '/lint/common.cljs'],
  ['lint.literal-name', secondary + '/lint/literal-name.cljs', sources + '/lint/literal_name.clj'],
  ['blocked.provider', secondary + '/blocked/provider.clj'],
];
for (const [ns, ...paths] of choices)
  for (const path of paths) files[path] = saved.replace('lint.provider', ns);

await withProjectFiles(image, library, extensions, files, async (client, url, write, units, read) => {
  const position = {line: 1, character: units(caller.split('\n')[1].split('transform')[0])};
  const uri = url(sources + '/lint/caller.clj');
  const declarations = async ns => (await client.request('workspace/symbol', {query: ns + '/transform'}))
    .map(row => row.location.uri);
  assert.deepEqual(await declarations('lint.provider'), []);
  let version = 1;
  const use = ns => client.change(uri, caller.replace('lint.provider', ns), ++version);
  client.open(uri, caller, version);
  const query = (name, more) => client.request('textDocument/' + name,
    {textDocument: {uri}, position, ...more});
  const definition = async (at = position) => {
    const result = await query('definition', {position: at});
    return (Array.isArray(result) ? result[0] : result)?.uri;
  };
  const arity = async () => (await client.pull(uri)).some(item => item.code === 'invalid-arity');
  const change = async (file, text) => {
    await write(file, text);
    client.send('workspace/didChangeWatchedFiles', {changes: [{uri: url(file), type: 2}]});
  };
  assert.equal(await definition(), url(provider(before)));
  if (read) assert.equal(await read(url(provider(before))), bridge);
  assert.ok(await arity());
  const refs = await query('references', {context: {includeDeclaration: false}});
  assert.deepEqual(refs.map(row => row.uri), [uri], 'Unopened callers are outside the require graph');
  assert.deepEqual(await declarations(helper), [url(helperFile)]);
  assert.deepEqual(await declarations('lint.order'), []);
  await change('deps.edn', project(after));
  assert.equal(await definition(), undefined);
  assert.deepEqual(await declarations(helper), []);
  await change('deps/@classpath.edn', index(after));
  assert.equal(await definition(), url(provider(after)));
  assert.ok(!await arity());
  assert.deepEqual(await declarations('lint.provider'), [url(provider(after))]);
  assert.deepEqual(await declarations(helper), [], 'The second pin has no transitive require');
  // An editor need not watch generated files. The next query must still
  // pick up both a manifest edit and its newly prepared classpath.
  await write('deps.edn', project(before));
  await write('deps/@classpath.edn', index(before));
  assert.equal(await definition(), url(provider(before)));
  assert.ok(await arity());
  assert.deepEqual(await declarations(helper), [url(helperFile)]);
  for (const [ns, expected] of choices) {
    use(ns);
    assert.equal(await definition(), url(expected), ns);
    assert.deepEqual(await declarations(ns), [url(expected)]);
    assert.deepEqual(await declarations('lint.provider'), []);
    assert.deepEqual(await declarations(helper), []);
  }

  // Both :use and a quoted top-level use select the original Var.
  // Renamed sites retain their own spelling and source width.
  const runtime = using.replace(/\r?\n  \(:use \[/u, ")\n(use '[").replace('}]))', '}])');
  const wildcard = runtime.replace(' :only [transform]', '');
  const calls = using.split('\n')[2];
  const at = word => ({line: 2, character: units(calls.split(word)[0])});
  const renamed = at('tx'), bare = {line: 2, character: units(calls.slice(0, calls.lastIndexOf('transform')))};
  const edit = text => client.change(uri, text, ++version);
  for (const text of [using, runtime, wildcard]) {
    edit(text);
    assert.equal(await definition(renamed), url(provider(before)));
    assert.equal(await definition(at('p/')), url(provider(before)));
    assert.equal(await definition(bare), undefined);
    const diagnostics = await client.pull(uri);
    assert.equal(diagnostics.filter(d => d.code === 'invalid-arity').length, 2);
    assert.ok(diagnostics.some(d => d.code === 'unresolved-symbol' && d.range.start.character === bare.character));
    const matches = await query('references', {position: renamed, context: {includeDeclaration: false}});
    const ranges = matches.filter(row => row.uri === uri && row.range.start.line === 2).map(row => row.range);
    assert.deepEqual(ranges.sort((a, b) => a.start.character - b.start.character),
      ['transform', 'tx'].map(name => {
        const start = at(name);
        return {start, end: {...start, character: start.character + name.length}};
      }));
    const items = (await query('completion', {position: {...renamed, character: renamed.character + 1}})).items;
    assert.ok(items.some(item => item.label === 'tx' && item.detail.includes('lint.provider/transform')));
  }
  await write(provider(before), bridge.replace('[value] value', '[] 0'));
  assert.ok(!await arity());
  await write(provider(before), bridge.replace(':require', ':use').replace(':as p]', ':as p :exclude [transform]]'));
  assert.ok(await arity());
  assert.deepEqual(await declarations(helper), [url(helperFile)], 'Transitive :use in a closed source');
  edit(wildcard.replace(':rename {transform tx}', ':exclude #{transform}'));
  assert.equal(await definition(at('p/')), url(provider(before)));
  assert.equal(await definition(bare), undefined);
  edit(runtime.replace(/'\[.*\]/u, "'lint.provider"));
  assert.equal(await definition(bare), url(provider(before)));
  for (const computed of ['lint.provider', "'[\"lint.provider\"]", "'[lint.provider :only :all]"]) {
    edit(runtime.replace(/'\[.*\]/u, computed));
    assert.deepEqual(await declarations('lint.provider'), []);
    assert.deepEqual(await declarations(helper), []);
  }
  await write(provider(before), bridge);

  // A file outside :paths can still be evaluated explicitly in this VM.
  // Its recorded path is a hint, never a trusted position or a new root.
  const liveUri = url(liveFile);
  const mount = async text => {
    await write(liveFile, text);
    if (!read) client.vm.mountFile('/' + liveFile, new TextEncoder().encode(text));
  };
  await mount(liveText);
  use('lint.live');
  assert.equal(await definition(), undefined);
  assert.ok(!await arity());
  await client.vm.evaluateAsync(evaluate, {source: '/install-macro.lisp', eof: true});
  assert.equal(await definition(), liveUri);
  assert.ok(await arity());
  assert.deepEqual(await declarations('lint.live'), []);
  edit(wildcard.replace('lint.provider', 'lint.live'));
  assert.equal(await definition(renamed), liveUri);
  assert.match((await query('hover', {position: renamed})).contents.value, /^tx \[.*\]\nfunction in lint\.live/u);
  use('lint.live');
  // The declared path wins over the recorded live source. Removing it
  // restores both the live location and the one-argument signature.
  await change('deps.edn', '{:paths ' + JSON.stringify([sources, 'unlisted']) + '}\n');
  assert.equal(await definition(), url(override));
  assert.ok(!await arity());
  assert.deepEqual(await declarations('lint.live'), [url(override)]);
  await change('deps.edn', project(before));
  assert.equal(await definition(), liveUri);
  assert.ok(await arity());
  assert.deepEqual(await declarations('lint.live'), []);
  const moved = '\n' + liveText;
  await mount(moved);
  const lines = moved.split('\n'), line = lines.findIndex(row => row.includes('transform'));
  const start = units(lines[line].split('transform')[0]);
  assert.deepEqual(await query('definition'), [{uri: liveUri, range: {
    start: {line, character: start}, end: {line, character: start + 'transform'.length},
  }}]);
  const liveHover = await query('hover'), liveSignature = await query('signatureHelp');
  assert.ok(liveHover && liveSignature);
  // A live definition cannot conceal edits, even a complete replacement
  // of the provider's namespace while the buffer is open.
  client.open(liveUri, liveText.replace('[value] value', '[] 0'));
  assert.equal(await definition(), liveUri);
  assert.ok(!await arity());
  assert.ok((await query('signatureHelp')).signatures[0].label.includes('[]'));
  client.change(liveUri, liveText.replace('lint.live', 'lint.renamed'), 2);
  assert.equal(await definition(), undefined);
  assert.equal(await query('hover'), null);
  assert.equal(await query('signatureHelp'), null);
  assert.ok(!await arity());
  client.close(liveUri);
  assert.equal(await definition(), liveUri);
  assert.deepEqual(await query('hover'), liveHover);
  assert.deepEqual(await query('signatureHelp'), liveSignature);
  assert.ok(await arity());
  const removed = liveText.replace('transform', 'unrelated');
  for (const text of [removed, liveText + liveText, liveText.replace('defn ', 'defn- '), liveText + '(']) {
    await mount(text);
    assert.equal(await definition(), undefined);
  }
  await mount(liveText);
  assert.equal(await definition(), liveUri);
});
console.log('Clojure require/use, active pins and verified live definitions passed for Node and browser mounts');
