// Named REPLs share the workspace with clients even across private /tmp mounts.
// Every boot gets its own inbox. An old request can never run in a new image.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash, randomUUID} from 'node:crypto';
import {setTimeout as delay} from 'node:timers/promises';

// A bundled launcher runs from a data URL with the project as its cwd.
const root = path.resolve(import.meta.dirname ? path.join(import.meta.dirname, '..') : '.', 'build/kernel-repl');
const token = () => randomUUID().replaceAll('-', '');
const validName = name => typeof name === 'string' && /^[a-z0-9-]+$/.test(name);
const validToken = value => typeof value === 'string' && /^[a-f0-9]{32}$/.test(value);
const read = file => fs.readFile(file, 'utf8');
async function exists(file) {
  try { await fs.access(file); return true; }
  catch (e) { if (e.code === 'ENOENT') return false; throw e; }
}
const readJSON = async file => JSON.parse(await read(file));

async function publish(file, record) {
  const temp = file + '.tmp';
  await fs.writeFile(temp, JSON.stringify(record), {flag: 'wx', mode: 0o600});
  await fs.rename(temp, file);
}

async function folder(name, create = false) {
  if (!validName(name)) throw Error('Use lowercase letters, digits and hyphens for the session name.');
  const dir = path.join(root, name);
  for (const part of create ? [path.dirname(root), root, dir] : [dir]) {
    if (create) {
      try { await fs.mkdir(part, {mode: 0o700}); }
      catch (e) { if (e.code !== 'EEXIST') throw e; }
    }
    if (await fs.realpath(part) !== part) throw Error('REPL queue must not be a symbolic link.');
  }
  return dir;
}

export async function active(name, expected) {
  try {
    const dir = await folder(name);
    const lock = path.join(dir, 'server.lock');
    const instance = await read(lock);
    if (!validToken(instance)) return null;
    if (expected !== undefined && expected !== instance) throw Error('REPL instance has changed.');
    const directory = path.join(dir, instance);
    const status = await readJSON(path.join(directory, 'status.json'));
    if (status.instance !== instance || status.name !== name || !Number.isSafeInteger(status.pid) ||
        status.pid <= 0) throw Error('Invalid REPL status.');
    const heartbeat = (await fs.stat(lock)).mtimeMs;
    // A slow evaluator can occupy the event loop, and a sandbox can hide
    // the pid. Neither alone is evidence of completion or safe reuse.
    try { process.kill(status.pid, 0); }
    catch {
      await delay(550);
      if ((await fs.stat(lock)).mtimeMs === heartbeat) status.state = 'unconfirmed';
    }
    if (await read(lock) !== instance) return null;
    if (await exists(path.join(directory, 'draining'))) status.state = 'draining';
    if (status.kind === 'browser' && status.url) status.browser = await readJSON(path.join(directory, 'browser.json'));
    return {...status, heartbeat};
  } catch (e) {
    if (e.code === 'ENOENT') return null;
    throw e;
  }
}

export async function sessions() {
  let dirs;
  try { dirs = await fs.readdir(root, {withFileTypes: true}); }
  catch (e) { if (e.code === 'ENOENT') return []; throw e; }
  const names = dirs.filter(d => d.isDirectory() && validName(d.name)).map(d => d.name);
  return (await Promise.all(names.map(name => active(name)))).filter(Boolean);
}

export async function submit({name, instance, browser}, source, file, {key, inspect, reload} = {}) {
  if (!validToken(instance)) throw Error('Invalid session instance.');
  const directory = path.join(await folder(name), instance);
  const number = Date.now() + '-' + token(), id = instance + '-' + number;
  const request = path.join(directory, number + '.json');
  const browserId = browser?.id;
  await publish(request, {id, source, file, inspect, key, browserId, reload});
  // A retry can recover the original receipt even if the first client
  // disconnected between acceptance and observing the answer.
  if (key !== undefined) {
    const index = path.join(directory, 'key-' + createHash('sha256').update(key).digest('hex'));
    try { await fs.link(request, index); }
    catch (e) {
      await fs.unlink(request);
      if (e.code !== 'EEXIST') throw e;
      const previous = await readJSON(index);
      if (previous.key !== key || previous.source !== source || previous.file !== file ||
          previous.browserId !== browserId)
        throw Error('This request key already identifies different input.');
      return previous.id;
    }
  }
  // Closing a session renames the entire inbox. Publication either wins
  // that race (and will drain), or fails without ever being accepted.
  try { await fs.link(request, path.join(directory, 'inbox', number)); }
  catch (e) {
    const error = e.code === 'ENOENT' ? 'Session is no longer accepting requests.' : e.message;
    await publish(path.join(directory, number + '.result'), {error});
    throw Error(error);
  }
  return id;
}

export async function result(name, id, waitMs = 0) {
  if (!/^[a-f0-9]{32}-[0-9]+-[a-f0-9]{32}$/.test(id)) throw Error('Invalid request id.');
  const [instance, ...parts] = id.split('-'), number = parts.join('-');
  const dir = await folder(name);
  const directory = path.join(dir, instance);
  if (!await exists(path.join(directory, number === '0-' + instance ? 'status.json' : number + '.json')))
    throw Error('Unknown REPL request.');
  const answer = path.join(directory, number + '.result');
  const deadline = performance.now() + waitMs;
  const receipt = {name, instance, id, pending: false};
  for (;;) {
    const running = await read(path.join(dir, 'server.lock')).catch(e => {
      if (e.code !== 'ENOENT') throw e;
    });
    try { return {...receipt, ...await readJSON(answer)}; }
    catch (e) { if (e.code !== 'ENOENT') throw e; }
    if (running !== instance)
      return {...receipt, error: 'Session ended before publishing a result. Do not retry automatically.'};
    const left = deadline - performance.now();
    if (left <= 0) return {...receipt, pending: true};
    await delay(Math.min(50, left));
  }
}

export async function stop(name, instance, waitMs = 5000) {
  if (!validToken(instance)) throw Error('Invalid session instance.');
  const session = await active(name, instance);
  if (!session?.managed) throw Error('Only a running MCP-started REPL can be stopped.');
  const dir = path.join(await folder(name), instance);
  const draining = path.join(dir, 'draining');
  try { await fs.rename(path.join(dir, 'inbox'), draining); }
  catch (e) { if (e.code !== 'ENOENT' || !await exists(draining)) throw e; }
  const deadline = performance.now() + waitMs;
  while ((await active(name))?.instance === instance) {
    const left = deadline - performance.now();
    if (left <= 0) return {name, instance, stopped: false, state: 'draining'};
    await delay(Math.min(50, left));
  }
  return {name, instance, stopped: true};
}

export async function serve({name, kind, managed, ...options}, open, notify) {
  const dir = await folder(name, true);
  const lock = path.join(dir, 'server.lock'), instance = token();
  const directory = path.join(dir, instance);
  const status = {name, kind, instance, managed, pid: process.pid, started: new Date().toISOString()};
  const update = (state, request) => publish(path.join(directory, 'status.json'), {...status, state, request});
  let engine, timer, handle;
  const drain = () => fs.rename(path.join(directory, 'inbox'), path.join(directory, 'draining'))
    .catch(e => { if (e.code !== 'ENOENT') console.error(e); });
  try {
    try { handle = await fs.open(lock, 'wx', 0o600); }
    catch (e) {
      if (e.code !== 'EEXIST') throw e;
      throw Error('Session name is already in use or locked. Use a fresh name.');
    }
    await fs.mkdir(path.join(directory, 'inbox'), {recursive: true, mode: 0o700});
    const startup = instance + '-0-' + instance;
    await update('starting', managed ? startup : undefined);
    await handle.writeFile(instance);
    for (const signal of ['SIGINT', 'SIGTERM']) process.on(signal, drain);
    timer = setInterval(() => {
      const now = new Date();
      handle.utimes(now, now).catch(() => {});
      if (engine?.drain) exists(path.join(directory, 'draining')).then(done => {
        if (done) engine.drain();
      });
    }, 500);
    const receipt = path.join(directory, '0-' + instance + '.result');
    if (managed) notify({...status, state: 'starting', id: startup});
    try { engine = await open({...options, kind, directory}); }
    catch (e) {
      if (managed) await publish(receipt, {error: e.message, state: 'failed'});
      throw e;
    }
    Object.assign(status, engine.info);
    await update('ready');
    if (managed) await publish(receipt, {...status, state: 'ready'});
    else notify?.({...status, state: 'ready'});
    let inbox = path.join(directory, 'inbox'), draining = false;
    for (;;) {
      let files;
      try { files = await fs.readdir(inbox); }
      catch (e) {
        if (e.code !== 'ENOENT' || draining) throw e;
        draining = true;
        inbox = path.join(directory, 'draining');
        continue;
      }
      for (const number of files.sort()) {
        if (!/^[0-9]+-[a-f0-9]{32}$/.test(number)) continue;
        const request = path.join(directory, number + '.json');
        try { await fs.unlink(path.join(inbox, number)); }
        catch (e) { if (e.code === 'ENOENT' && !draining) break; throw e; }
        await update('busy', instance + '-' + number);
        let reply;
        try {
          const {source, file, inspect, browserId, reload} = await readJSON(request);
          const id = instance + '-' + number;
          if (inspect) reply = await engine.inspect(inspect);
          else if (reload) reply = await engine.reload(id, browserId);
          else reply = await engine.evaluate(source, file, id, browserId);
        } catch (e) {
          reply = {error: e.message, output: e.output, backtrace: e.backtrace,
            diagnostic: e.diagnostic, namespace: e.namespace};
        }
        await publish(path.join(directory, number + '.result'), reply);
        status.lastId = instance + '-' + number;
        await update('ready');
        if (engine.exited?.()) return;
      }
      if (draining || engine.exited?.()) return;
      await delay(50);
    }
  } finally {
    clearInterval(timer);
    for (const signal of ['SIGINT', 'SIGTERM']) process.off(signal, drain);
    try { await engine?.close(); }
    finally {
      if (handle) {
        await handle.close();
        await fs.unlink(lock);
      }
    }
  }
}
