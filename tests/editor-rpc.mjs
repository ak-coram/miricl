// node tests/editor-rpc.mjs [images] [libraries] [node|wasmtime] [local|browser] [swank|slynk|both]
import assert from 'node:assert/strict';
import {setTimeout as delay} from 'node:timers/promises';
import {mode, ports, runtime, servers, withEditorGuest} from './editor-server.mjs';
import {connectEditor, packet} from './editor-wire.mjs';

const clients = new Set();
async function connect(name) {
  const peer = await connectEditor(ports[name]);
  clients.add(peer);
  peer.socket.on('close', () => clients.delete(peer));
  return peer;
}

async function ping(client, server, id = 1) {
  client.send(`(:emacs-rex (${server}:ping ${id * 3}) nil t ${id})`);
  assert.equal(await client.read(/\(:return /u), `(:return (:ok ${id * 3}) ${id})`);
}

async function dialogue(client, server) {
  client.send(`(:emacs-rex (${server}:connection-info) nil t 1)`);
  const info = await client.read(/\(:return /u);
  assert.match(info, /:pid nil :style :spawn/u);
  assert.match(info, /"utf-8-unix"/u);
  assert.match(info, /:type "miricl"/u);
  assert.match(info, /:machine \([^)]*:type "WebAssembly"/u);
  assert.ok(info.includes(server === 'swank' ? '"2.32.git"' : '"1.0.43"'));
  for (let split = 1; split <= 6; split++) {
    const id = split + 1;
    const frame = packet(`(:emacs-rex (${server}:ping "árvíz λ ${id}") "CL-USER" t ${id})\n`);
    client.socket.write(frame.subarray(0, split));
    await delay(12);
    client.socket.write(frame.subarray(split));
    assert.equal(await client.read(/\(:return /u), `(:return (:ok "árvíz λ ${id}") ${id})`);
  }
  // The distinctive trailing Unicode must survive multiple relay buffers.
  const text = 'λ漢🟢'.repeat(4096);
  const a = packet(`(:emacs-rex (${server}:ping "${text}") nil t 11)`);
  const b = packet(`(:emacs-rex (${server}:ping "later") nil t 12)`);
  client.socket.write(Buffer.concat([a, b]));
  assert.equal(await client.read(/ 11\)$/u), `(:return (:ok "${text}") 11)`);
  assert.equal(await client.read(/ 12\)$/u), '(:return (:ok "later") 12)');
  // Eldoc requests can overlap each other and ordinary evaluations. Check
  // both literal calls and a computed argument using the live connection.
  for (const [id, name] of [[15, 'mapcar'], [16, 'list']])
    client.send(`(:emacs-rex (${server}:autodoc '("${name}" "" ${server}::%cursor-marker%) :print-right-margin 80) "CL-USER" t ${id})`);
  client.send(`(:emacs-rex (${server}:ping (cl:if cl:t (cl:+ 19 23) 0)) "CL-USER" t 17)`);
  assert.equal(await client.read(/ 17\)$/u), '(:return (:ok 42) 17)');
  assert.match(await client.read(/ 15\)$/u), /:ok .*mapcar .*function/iu);
  assert.match(await client.read(/ 16\)$/u), /:ok .*list .*objects/iu);
  // The envelope reader cannot execute macros, but explicitly submitted
  // source strings keep the guest Lisp reader's ordinary settings.
  client.send(`(:emacs-rex (${server}:eval-and-grab-output "#.(+ 19 23)") nil t 13)`);
  assert.match(await client.read(/ 13\)$/u), /\(:ok \("" "42\b/u);
  client.send(`(:emacs-rex (${server}::ping-pong) nil t 14)`);
  const [, thread, tag] = (await client.read(/^\(:ping /u)).match(/^\(:ping (\d+) (\d+)\)$/u);
  client.send(`(:emacs-pong ${thread} ${tag})`);
  assert.equal(await client.read(/ 14\)$/u), `(:return (:ok (:emacs-pong ${tag})) 14)`);
}

async function callback(client, server) {
  client.send(`(:emacs-rex (${server}:y-or-n-p-in-emacs "Proceed?") "CL-USER" t 20)`);
  const [, thread, tag] = (await client.read(/^\(:y-or-n-p /u))
    .match(/^\(:y-or-n-p (\d+) (\d+) "Proceed\?"\)$/u);
  const other = await connect(server);
  other.send(`(:emacs-rex (${server}:ping 77) nil ${thread} 21)`);
  assert.match(await other.read(/^\(:invalid-rpc /u), /^\(:invalid-rpc 21 /u);
  other.send(`(:emacs-return ${thread} ${tag} nil)`);
  await ping(other, server, 22);
  await other.close();
  client.send(`(:emacs-rex (${server}:ping 40) nil t 23)`);
  assert.equal(await client.read(/ 23\)$/u), '(:return (:ok 40) 23)');
  // The nested request targets the same waiting worker. Deliver the
  // outer reply first and verify the tag determines which call resumes.
  client.send(`(:emacs-rex (${server}:y-or-n-p-in-emacs "Inner?") nil ${thread} 24)`);
  const [, innerThread, innerTag] = (await client.read(/^\(:y-or-n-p /u))
    .match(/^\(:y-or-n-p (\d+) (\d+) "Inner\?"\)$/u);
  assert.equal(innerThread, thread);
  assert.notEqual(innerTag, tag);
  client.send(`(:emacs-return ${thread} ${tag} t)`);
  client.send(`(:emacs-return ${thread} ${innerTag} nil)`);
  assert.equal(await client.read(/^\(:return /u), '(:return (:ok nil) 24)');
  assert.equal(await client.read(/ 20\)$/u), '(:return (:ok t) 20)');
  return thread;
}

async function handles(client, server) {
  const other = await connect(server);
  let serial = 100;
  async function rpc(peer, form) {
    const id = serial++;
    peer.send(`(:emacs-rex ${form} "CL-USER" t ${id})`);
    const response = await peer.read(/^\(:(?:return|debug|invalid-rpc) /u);
    const result = response.match(/^\(:return \(:ok (.*)\) (\d+)\)$/su);
    assert.ok(result && Number(result[2]) === id, response.slice(-1500));
    return result[1];
  }
  async function inspect(peer, title) {
    const reply = await rpc(peer, `(${server}::init-inspector "'(:${title})")`);
    assert.ok(reply.includes(title.toUpperCase()), reply);
    return reply.match(/:id (\d+)/u)[1];
  }
  function part(peer, id) {
    return rpc(peer, `(cl:nth-value 1 (${server}::inspector-nth-part ${id}))`);
  }
  const left = await inspect(client, 'first');
  const right = await inspect(other, 'second');
  assert.notEqual(left, right);
  assert.equal(await part(client, left), 't');
  assert.equal(await part(other, left), 'nil');
  assert.equal(await part(client, right), 'nil');
  await rpc(client, `(${server}::inspector-reinspect)`);
  assert.equal(await part(client, left), 'nil');
  if (await rpc(client, '(js:available-p)') === 't') {
    const array = await rpc(client, `(${server}::init-inspector "(js:array (js:object))")`);
    const child = array.match(/\(:value "Object" (\d+)\)/u)?.[1];
    assert.ok(child, array);
    assert.equal(await rpc(client, `(js:valuep (${server}::inspector-nth-part ${child}))`), 't');
    assert.equal(await part(other, child), 'nil');
    await rpc(client, `(${server}::inspector-reinspect)`);
    assert.equal(await part(client, child), 'nil');
    await rpc(client, `(${server}::quit-inspector)`);
  }
  assert.equal(await part(other, right), 't');
  await rpc(other, `(${server}::quit-inspector)`);
  assert.equal(await part(other, right), 'nil');
  if (server === 'swank') {
    const id = await rpc(client, '(swank::save-presented-object nil)');
    assert.equal(await rpc(client, '(swank::save-presented-object nil)'), id);
    const present = `(cl:nth-value 1 (swank::lookup-presented-object ${id}))`;
    assert.equal(await rpc(client, present), 't');
    assert.equal(await rpc(other, present), 'nil');
    await rpc(client, '(cl:loop for n below 257 do (swank::save-presented-object n))');
    assert.equal(await rpc(client, present), 'nil');
    assert.notEqual(await rpc(client, '(swank::save-presented-object nil)'), id);
    await rpc(client, '(swank::clear-repl-results)');
  } else {
    const named = (name, fun, args = '') =>
      `(slynk::eval-for-inspector "${name}" "${name}" 'slynk::${fun} ${args})`;
    const reply = await rpc(client, named('left', 'init-inspector', `"'(:left)"`));
    const id = reply.match(/:id (\d+)/u)[1];
    await rpc(client, named('right', 'init-inspector', `"'(:right)"`));
    assert.equal(await rpc(client, named('left', 'inspector-nth-part', id)), '(:left)');
    assert.equal(await rpc(client, named('right', 'inspector-nth-part', id)), 'nil');
    assert.equal(await rpc(other, named('left', 'inspector-nth-part', id)), 'nil');
    await rpc(client, named('left', 'quit-inspector'));
    await rpc(client, named('right', 'quit-inspector'));
  }
  await other.close();
}

async function disconnectAtStop(client, server, submit) {
  const stopped = await connect(server);
  stopped.send(`(:emacs-rex (cl-user::editor-stop-in-debugger :${server}) "CL-USER" t 34)`);
  const condition = await stopped.read(/^\(:debug /u);
  assert.match(condition, /Editor disconnect at a live stop/u);
  const [, thread, level] = condition.match(/^\(:debug (\d+) (\d+) /u);
  await stopped.read(/^\(:debug-activate /u);
  stopped.send(`(:emacs-rex (${server}:inspect-current-condition) nil ${thread} 40)`);
  const inspection = await stopped.read(/^\(:return /u);
  assert.match(inspection, /SIMPLE-ERROR/u);
  const handle = inspection.match(/:id (\d+)/u)[1];
  client.send(`(:emacs-rex (${server}:inspector-nth-part ${handle}) nil t 41)`);
  assert.equal(await client.read(/^\(:return /u), '(:return (:ok nil) 41)');
  client.send(`(:emacs-rex (${server}:invoke-nth-restart-for-emacs ${level} 0) nil ${thread} 35)`);
  assert.match(await client.read(/^\(:invalid-rpc /u), /^\(:invalid-rpc 35 /u);
  await ping(client, server, 36);
  await submit('*app-count*', /\b41\b/u);
  await stopped.close();
  await submit(`(editor-exited :${server})`, /:EDITOR-CLEANED/u);
  await ping(client, server, 37);
}

async function malformed(server, survivor) {
  // A complete packet with invalid Lisp syntax is a recoverable reader
  // error. The same socket must still deliver the next result.
  const invalid = '(:emacs-rex (cl:list . 1 2) nil t 43)';
  survivor.send(invalid);
  const readerError = await survivor.read(/^\(:reader-error /u);
  assert.ok(readerError.includes(invalid), readerError);
  // An RPC can return a Lisp object that the Emacs reader cannot read.
  // Aborting that request must leave the same editor connection usable.
  survivor.send('(:emacs-rex (cl:find-package :cl) nil t 42)');
  assert.match(await survivor.read(/^\(:return /u), /^\(:return \(:abort ".*"\) 42\)$/u);
  for (const bad of [Buffer.from('000000'), Buffer.from('+00001'), Buffer.from('100001'),
    Buffer.from('0000zz'), packet(Buffer.from([0xc3, 0x28])),
    packet('(:return (:ok nil) 0)'), packet('(:emacs-interrupt :other)'),
    packet('(:emacs-pong -1 3)'), packet('(:emacs-return-string 1 3 (bad))'),
    packet('(:emacs-channel-send 3 (:process . broken))'),
    packet('(:emacs-rex #.(setq cl-user::*app-count* 0) nil t 1)'),
    packet('(:emacs-rex #1=(#1#) nil t 1)'),
    packet('(:emacs-rex 5 nil t 2) x'),
    packet('('.repeat(70) + 'nil' + ')'.repeat(70))]) {
    const badClient = await connect(server);
    badClient.socket.write(bad);
    await badClient.ended();
    assert.deepEqual(badClient.messages, []);
  }
  const short = await connect(server);
  short.socket.end('000013(');
  await short.ended();
  await ping(survivor, server, 30);
}

async function authenticate(server, {submit, listen, stop}) {
  await submit(`(editor-authentication :${server} t)`, /:EDITOR-CONFIGURED/u);
  const pending = await connect(server);
  pending.socket.write('00002');
  const rejected = await connect(server);
  rejected.send('not the configured value');
  await rejected.ended();
  assert.deepEqual(rejected.messages, []);
  const accepted = await connect(server);
  accepted.send('editor fixture λ');
  await ping(accepted, server, 38);
  // Stop revokes logins still waiting for the secret. An established
  // connection stays usable until its editor chooses to detach.
  await stop(server);
  await pending.ended();
  await ping(accepted, server, 39);
  await accepted.close();
  await submit(`(editor-authentication :${server} nil)`, /:EDITOR-CONFIGURED/u);
  await listen(server);
}

async function exercise(guest) {
  const {load, listen, stop, submit} = guest;
  const sessions = new Map();
  for (const name of servers) {
    await load(name);
    await listen(name);
    const client = await connect(name);
    sessions.set(name, client);
    await dialogue(client, name);
  }
  for (const [server, client] of sessions) {
    if (sessions.size > 1) {
      // Reading a packet must preserve the actual package of each name,
      // including when Swank and Slynk share an application.
      client.send("(:emacs-rex (cl:eq 'swank:ping 'slynk:ping) nil t 18)");
      assert.equal(await client.read(/ 18\)$/u), '(:return (:ok nil) 18)');
    }
    const stale = await callback(client, server);
    await handles(client, server);
    await disconnectAtStop(client, server, submit);
    await malformed(server, client);
    await authenticate(server, guest);
    await client.close();
    const peer = await connect(server);
    peer.send(`(:emacs-rex (${server}:ping 77) nil ${stale} 31)`);
    assert.match(await peer.read(/^\(:invalid-rpc /u), /^\(:invalid-rpc 31 /u);
    await ping(peer, server, 32);
    await peer.close();
    await stop(server);
    await listen(server, false);
    const one = await connect(server);
    await ping(one, server, 33);
    await one.close();
  }
  await submit('*app-count*', /\b41\b/u);
}

try {
  await withEditorGuest(exercise);
  console.log(runtime, mode, servers.join(' and '), 'RPC framing, callbacks, isolation and reconnect passed.');
}
finally { for (const {socket} of clients) socket.destroy(); }
