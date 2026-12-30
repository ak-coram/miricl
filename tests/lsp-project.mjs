import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {withSession} from './lsp-session.mjs';
import {nodeProject} from '../scripts/lsp-project.mjs';
import {browserProject} from '../repl/project.mjs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

const [language, image, library] = process.argv.slice(2);
const clj = language === 'miriclj', ext = clj ? '.clj' : '.lisp';
const read = file => fs.readFile((clj ? 'miriclj/' : '') + 'tests/lint-' + file + ext, 'utf8');
const caller = await read('caller'), saved = await read('provider');
const fixture = await fs.mkdtemp('build/lsp project-');
const root = path.join(fixture, 'project #λ');
await fs.mkdir(root);
const url = file => pathToFileURL(path.resolve(root, file)).href;
const provider = clj ? 'lint/provider.clj' : 'math #λ.lisp';
const file = path.join(root, provider);
const project = nodeProject(root, [ext]);
for (const name of [provider, path.resolve(file), pathToFileURL(path.resolve(file)).href])
  assert.equal(project.sourcePath(name), '/' + provider);
assert.equal(project.sourcePath(path.resolve(fixture, provider)), undefined);
assert.equal(project.sourcePath('/' + provider), undefined);
const terminal = nodeProject(undefined, [ext]);
assert.equal(terminal.uri(terminal.sourcePath(file)), pathToFileURL(path.resolve(file)).href);
const browser = browserProject({}, 'file:///work/project/', [ext]);
for (const name of [provider, '/work/project/' + provider])
  assert.equal(browser.sourcePath(name), '/' + provider);
assert.equal(browser.sourcePath('/' + provider), undefined);
const encoded = provider.split('/').map(encodeURIComponent).join('/');
for (const prefix of ['file:///C:/work/project/', 'file:///c%3A/work/project/']) {
  const drive = browserProject({}, prefix, [ext]);
  assert.equal(drive.sourcePath('c:\\work\\project\\' + provider), '/' + provider);
  for (const letter of ['c:', 'C:', 'c%3A', 'C%3a']) {
    const alias = 'file:///' + letter + '/work/project/' + encoded;
    assert.equal(drive.sourcePath(alias), '/' + provider);
    assert.equal(drive.key(alias), prefix + encoded);
  }
  assert.equal(drive.sourcePath('D:\\work\\project\\' + provider), undefined);
  assert.equal(drive.key('file:///D%3A/work/project/' + encoded), undefined);
}
const escaped = 'file:///c%3a/work/project%20%ce%bb/';
const unicode = browserProject({}, escaped, [ext]);
assert.equal(unicode.sourcePath('C:\\work\\project λ\\' + provider), '/' + provider);
assert.equal(unicode.key('file:///C:/work/project%20%CE%BB/' + encoded), escaped + encoded);
assert.equal(unicode.key('file:///C:/work/project%20%CE%9B/' + encoded), undefined);
// Pair UNC names with the explicitly mounted host and subtree. These
// checks only convert names and never open a network path.
const unc = '\\\\lsp-host\\share\\project', share = 'file://lsp-host/share/project/';
const remote = share + encoded;
assert.equal(project.key(remote), undefined);
assert.equal(browser.key(remote), undefined);
const shares = [browserProject({}, share, [ext])];
if (process.platform === 'win32') shares.push(nodeProject(unc, [ext]));
for (const mounted of shares) {
  assert.equal(mounted.sourcePath(path.win32.join(unc, provider)), '/' + provider);
  assert.equal(mounted.sourcePath(remote), '/' + provider);
  assert.equal(mounted.uri('/' + provider), remote);
  assert.equal(mounted.sourceUri(provider), remote);
  assert.equal(mounted.key(remote), remote);
  for (const other of ['file://other/share/project/', 'file://lsp-host/other/project/',
                       'file://lsp-host/share/elsewhere/', 'file:///share/project/']) {
    assert.equal(mounted.key(other + encoded), undefined);
    assert.equal(mounted.sourcePath(other + encoded), undefined);
  }
  assert.equal(mounted.sourcePath(path.win32.join('\\\\other\\share\\project', provider)), undefined);
}
const zeroArity = text => text.replace(clj ? '[value] value' : '(value) value', clj ? '[] 0' : '() 0');
const edits = zeroArity(saved);
const connect = await fs.readFile('repl/connect.lisp', 'utf8');
const args = [loadMiricl, await fs.readFile(image), await fs.readFile(library), connect, 'utf-16', false];
function queries(client, uri, text = caller, token = 'transform') {
  const point = {line: 1, character: text.split('\n')[1].indexOf(token) + 1};
  const request = (name, more) => client.request('textDocument/' + name,
    {textDocument: {uri}, position: point, ...more});
  return {
    definition: async () => {
      const result = await request('definition');
      return Array.isArray(result) ? result[0] : result;
    },
    hover: () => request('hover'),
    references: includeDeclaration => request('references', {context: {includeDeclaration}}),
    symbols: (query = token) => client.request('workspace/symbol', {query}),
    arity: async () => (await client.pull(uri)).some(item => item.code === 'invalid-arity'),
  };
}

const owner = clj ? 'lint.provider' : 'lint-provider';
const external = clj ? 'foreign.external' : 'lint-external';
const provided = saved.replaceAll(owner, external).replaceAll('transform', 'translate');
const outsideText = caller.replace('lint.caller', external) + '\n' +
  (clj ? provided.slice(provided.indexOf('\n') + 1) : provided);
const insideText = caller.replace('lint.caller', 'lint.consumer').replace(owner, external)
  .replace('transform', 'translate');

async function outsideBuffer(client, inside, outside, target) {
  // This single open buffer is both a caller and a provider. Neither
  // opening it nor an editor's file notification adds its directory.
  client.open(inside, insideText);
  const local = queries(client, inside, insideText, 'translate');
  assert.ok(!await local.definition());
  client.open(outside, outsideText);
  const other = queries(client, outside, outsideText);
  assert.equal((await other.definition())?.uri, target);
  assert.ok(await other.arity(), 'External caller sees the project signature');
  assert.equal((await local.definition())?.uri, outside);
  assert.ok(await local.arity(), 'Project caller sees the external signature');
  assert.deepEqual(await local.symbols('unlisted-marker'), []);
  client.change(outside, zeroArity(outsideText), 2);
  assert.ok(!await local.arity());
  assert.equal((await local.definition())?.uri, outside);
  client.change(outside, outsideText, 3);
  assert.ok(await local.arity());
  client.close(outside);
  client.send('workspace/didChangeWatchedFiles', {changes: [{uri: outside, type: 2}]});
  assert.ok(!await local.definition());
  assert.ok(!await local.arity());
  assert.deepEqual(await local.symbols(), []);
  assert.deepEqual(await local.symbols('unlisted-marker'), []);
  client.close(inside);
}

async function openCaller(client, uri, target) {
  const calls = queries(client, uri);
  assert.deepEqual(await calls.symbols(), []);
  client.open(uri, caller);
  if (!clj) {
    // Common Lisp uses the live image and explicitly opened buffers.
    // The presence of a readable file on disk grants no declaration.
    assert.ok(!await calls.definition());
    assert.ok(!await calls.arity());
    assert.deepEqual(await calls.symbols(), []);
    client.open(target, saved);
  }
  assert.equal((await calls.definition())?.uri, target);
  assert.ok(await calls.arity());
  return calls;
}

async function editProvider(client, target, {definition, arity}) {
  if (!clj) {
    client.change(target, edits, 2);
    assert.ok(!await arity());
    client.close(target);
    client.send('workspace/didChangeWatchedFiles', {changes: [{uri: target, type: 2}]});
    assert.ok(!await definition());
    client.open(target, saved);
    return;
  }
  const alias = target.replace('provider.clj', '%70rovider.clj');
  client.open(alias, edits);
  assert.equal((await definition())?.uri, alias);
  assert.ok(!await arity());
  client.send('workspace/didChangeWatchedFiles', {changes: [{uri: target, type: 2}]});
  client.change(alias, '', 2);
  assert.ok(!await definition());
  client.close(alias);
  assert.equal(decodeURI((await definition())?.uri), decodeURI(target));
  assert.ok(await arity());
  const time = (await fs.stat(file)).mtime;
  await fs.writeFile(file, edits);
  await fs.utimes(file, time, time);
  assert.ok(!await arity());
  await fs.writeFile(file, Uint8Array.of(255));
  assert.ok(!await definition());
  await fs.writeFile(file, saved);
  assert.ok(await arity());
  await fs.unlink(file);
  assert.ok(!await definition());
  await fs.writeFile(file, saved);
}

try {
  assert.equal(project.key(url('..')), undefined);
  assert.equal(project.key('file:///'), undefined);
  assert.equal(project.key('https://localhost/a'), undefined);
  if (clj) await fs.mkdir(path.dirname(file));
  await fs.writeFile(file, saved);
  const uses = 'other' + ext;
  await fs.writeFile(path.join(root, uses), caller.replace('lint.caller', 'lint.other'));
  const elsewhere = {uri: url('../other'), name: 'editor folder'};
  const other = path.join(fixture, 'other');
  await fs.mkdir(other);
  await fs.writeFile(path.join(other, 'external' + ext), outsideText);
  await fs.writeFile(path.join(other, 'sibling' + ext),
    saved.replaceAll(owner, clj ? 'lint.unlisted' : 'lint-unlisted').replaceAll('transform', 'unlisted-marker'));
  // An external source stays external even if a link offers a matching
  // require path inside the launcher's directory.
  if (clj) await fs.symlink(path.resolve(other), path.join(root, 'foreign'), 'junction');
  await withSession(...args, async client => {
    const {send, receive, capabilities} = client;
    const uri = url('caller' + ext), target = url(provider);
    assert.equal(capabilities.workspace?.workspaceFolders, undefined);
    assert.ok(capabilities.workspaceSymbolProvider);
    const calls = await openCaller(client, uri, target);
    const {definition, references, symbols, hover} = calls;
    assert.ok(await hover());
    assert.ok((await symbols()).some(item => item.location.uri === target));
    const refs = await references(false);
    assert.ok(!refs.some(item => item.uri === url(uses)), JSON.stringify(refs));
    assert.ok(!refs.some(item => item.uri === target));
    assert.ok((await references(true)).some(item => item.uri === target));
    if (clj) {
      client.close(uri);
      assert.deepEqual(await symbols(), []);
    }
    await outsideBuffer(client, url('consumer' + ext), url('../other/external' + ext), target);
    if (clj) {
      assert.deepEqual(await symbols(), []);
      client.open(uri, caller);
    }
    await editProvider(client, target, calls);
    assert.equal((await definition())?.uri, target);
    // Neither the editor's initial folder nor a subsequent folder change
    // may replace the project selected by the host.
    send('workspace/didChangeWorkspaceFolders', {event: {
      added: [elsewhere], removed: [{uri: url('.'), name: 'project'}],
    }});
    assert.equal((await definition())?.uri, target);
    send('workspace/symbol', {query: 'transform'}, 'cancel');
    send('$/cancelRequest', {id: 'cancel'});
    assert.equal((await receive()).error?.code, -32800);
    assert.equal((await definition())?.uri, target);
  }, {project: () => project, initialize: {workspaceFolders: [elsewhere], rootUri: elsewhere.uri},
    capabilities: {workspace: {workspaceFolders: true, didChangeWatchedFiles: {dynamicRegistration: true}}}});
  const prefix = 'file:///project/';
  const guest = '/' + provider;
  await withSession(...args, async client => {
    const uri = prefix + 'scratch' + ext, target = prefix + encoded;
    const {definition} = await openCaller(client, uri, target);
    await outsideBuffer(client, prefix + 'consumer' + ext, 'file:///other/external' + ext, target);
    if (!clj) client.close(target);
    client.vm.mountFile(guest, new Uint8Array());
    assert.ok(!await definition());
    client.vm.mountFile(guest, new TextEncoder().encode(saved));
    if (clj) assert.equal((await definition())?.uri, target);
    else assert.ok(!await definition());
  }, {project(vm) {
    vm.mountFile(guest, new TextEncoder().encode(saved));
    return browserProject(vm, prefix, [ext], [guest]);
  }});
  console.log(language + ' project selection, outside buffers, source edits, references and browser mounts passed');
} finally {await fs.rm(fixture, {recursive: true, force: true});}
