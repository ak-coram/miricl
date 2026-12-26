import assert from 'node:assert/strict';
import {gzipSync, gunzipSync} from 'node:zlib';
import {newSession, sessionStore, sharedSessionURL, sessionFromURL} from '../repl/session-store.mjs';

const application = 'miricl.coalton.sessions.v1';
const modes = ['lisp', 'expression', 'definitions'];
const session = {...newSession(), name: 'Notebook λ 🙂 <script>literal</script>', entries: [
  {source: '(define greeting "世界")', mode: 'definitions', answers: '', replies: [],
    outputs: [{text: '世界\n', className: 'result'}], state: 'complete', milliseconds: 12, recorded: false},
  {source: 'prompt', mode: 'lisp', answers: 'positive;', replies: ['λ🙂'],
    outputs: [{text: 'A question?'}], state: 'error'},
  {source: '(loop)', mode: 'expression', outputs: [], state: 'running'},
]};
const href = 'https://ak-coram.github.io/miricl/coalton/?view=worksheet#old';
const url = await sharedSessionURL(session, href, application, {modes});
assert.match(url, /\/miricl\/coalton\/\?view=worksheet#session=[A-Za-z0-9_-]+$/u);
const compressed = Buffer.from(new URL(url).hash.slice('#session='.length), 'base64url');
assert.deepEqual([...compressed.subarray(0, 3)], [31, 139, 8], 'New links contain native gzip data.');
assert.equal(JSON.parse(gunzipSync(compressed)).application, application);
const restored = await sessionFromURL(url, application, modes);
assert.equal(restored.name, session.name);
assert.equal(restored.created, session.created);
assert.equal(restored.updated, session.updated);
assert.notEqual(restored.id, session.id);
assert.notEqual((await sessionFromURL(url, application, modes)).id, restored.id);
const {recorded, ...first} = session.entries[0];
assert.deepEqual(restored.entries[0], first);
assert.deepEqual(restored.entries[1].replies, ['λ🙂']);
assert.equal(restored.entries[1].answers, 'positive;');
assert.equal(restored.entries[1].outputs[0].className, '');
assert.equal(restored.entries[2].state, 'cancelled');
assert.equal(session.entries[2].state, 'running');
assert.equal(await sessionFromURL(href, application, modes), null);
await assert.rejects(sessionFromURL(url, 'miricl.maxima.sessions.v1'), /another application/u);
await assert.rejects(sessionFromURL(url, application), /Invalid shared session/u);

const payloadURL = value => new URL('#session=' + Buffer.from(JSON.stringify(value)).toString('base64url'), href).href;
const bytesURL = bytes => new URL('#session=' + Buffer.from(bytes).toString('base64url'), href).href;
const compressedURL = value => bytesURL(gzipSync(JSON.stringify(value)));
const payload = {version: 1, application, session};
await assert.rejects(sessionFromURL(compressedURL({...payload, draft: []}), application, modes), /Invalid shared session/u);
const draft = '(unfinished λ 🙂\n';
const clj = 'miricl.miriclj.sessions.v1';
const cljModes = ['hir', 'native'];
const transcript = {...newSession(), entries: cljModes.map(mode => ({...first, mode}))};
const withDraft = await sharedSessionURL(transcript, href, clj, {modes: cljModes, draft});
const imported = await sessionFromURL(withDraft, clj, cljModes);
assert.equal(imported.draft, draft);
assert.deepEqual(imported.entries, transcript.entries);
await assert.rejects(sharedSessionURL(transcript, href, application, {modes}), /Invalid shared session/u);
await assert.rejects(sessionFromURL(compressedURL({...payload, version: 2}), application, modes), /version/u);
for (const name of [null, 42, {}])
  await assert.rejects(sessionFromURL(compressedURL({...payload, session: {...session, name}}), application, modes), /Invalid shared session/u);
for (const entry of [null, {}, {...first, source: []}, {...first, replies: [42]}, {...first, answers: {}},
  {...first, outputs: [{text: {}}]}, {...first, state: 'unknown'}, {...first, mode: 'unknown'}])
  await assert.rejects(sessionFromURL(compressedURL({...payload, session: {...session, entries: [entry]}}), application, modes), /Invalid shared session/u);
for (const encoded of ['', '!!!', 'A', '____', Buffer.from('{').toString('base64url')])
  await assert.rejects(sessionFromURL(new URL('#session=' + encoded, href).href, application, modes), /encoding/u);
const corrupt = Buffer.from(compressed); corrupt[corrupt.length - 5] ^= 1;
for (const bytes of [compressed.subarray(0, compressed.length - 1), corrupt,
  Buffer.concat([compressed, Buffer.of(0)]), Buffer.from(JSON.stringify(payload)), gzipSync('not JSON'), gzipSync(Buffer.of(255))])
  await assert.rejects(sessionFromURL(bytesURL(bytes), application, modes), /encoding/u);
// Limit expanded data while streaming, before constructing an unbounded JSON
// string or importing the transcript. A failed decode must not poison reuse.
const oversized = 'x'.repeat(16 * 1024 * 1024 + 1);
await assert.rejects(sessionFromURL(bytesURL(gzipSync(oversized)), application, modes), /16 MiB/u);
await assert.rejects(sharedSessionURL({...newSession(), entries: [
  {source: oversized, outputs: [], state: 'complete'}]}, href, application), /16 MiB/u);
assert.equal((await sessionFromURL(url, application, modes)).name, session.name);
const large = {...newSession(), name: 'Large notebook', entries: [{source: 'λ🙂'.repeat(100000),
  outputs: [{text: '世界'.repeat(100000)}], state: 'complete'}]};
const largeURL = await sharedSessionURL(large, href, application);
const largePlainURL = payloadURL({version: 1, application, session: large});
assert.ok(largeURL.length < largePlainURL.length / 100, 'Repetitive large transcripts should produce much shorter URLs.');
assert.equal((await sessionFromURL(largeURL, application)).entries[0].source, large.entries[0].source);

let stored;
const store = sessionStore({getItem: () => stored, setItem: (_, value) => {stored = value;}}, assert.fail);
store.save(session); store.save(restored);
assert.equal(store.list().length, 2, 'Import preserves the original session, even when its name matches.');
assert.equal(store.current().id, restored.id);
assert.equal(sessionStore({getItem: () => stored}, assert.fail).current().name, session.name);
console.log(`Session sharing: native gzip, Unicode, transcript metadata, modes, prompts, new IDs, persistence, corrupt/oversized input and recovery pass; large URL ${largePlainURL.length} -> ${largeURL.length} characters.`);
