import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import {homedir} from 'node:os';
import path from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {fileURLToPath} from 'node:url';

function command(kind) {
  const script = fileURLToPath(new URL(kind === 'host' ? './kernel-miricl.lisp' : './kernel-host.lisp', import.meta.url));
  switch (kind) {
    case 'host':
    case 'sbcl': {
      const heap = process.env.MIRICL_SBCL_DYNAMIC_SPACE_SIZE ?? '8192';
      if (!/^[1-9][0-9]*$/.test(heap)) throw Error('MIRICL_SBCL_DYNAMIC_SPACE_SIZE must be a positive number of MiB.');
      return [process.env.SBCL ?? 'sbcl', '--dynamic-space-size', heap, '--noinform', '--script', script];
    }
    case 'ecl': return [process.env.ECL ?? 'ecl', '--norc', '--nodebug', '--shell', script];
    case 'ccl': return [process.env.CCL ?? 'ccl', '--no-init', '--batch', '--quiet', '--terminal-encoding', 'utf-8', '--load', script];
    case 'miser': return [process.env.MISER ?? 'miser', script];
    default: throw Error(`Unknown host kind ${kind}`);
  }
}

export async function openHost({kind, project, directory, report}) {
  const [executable, ...args] = command(kind);
  const queue = path.join(directory, 'host');
  const startup = kind === 'host'
    ? [process.env.QUICKLISP_SETUP ?? path.join(homedir(), 'quicklisp', 'setup.lisp'), project] : [];
  startup.push(kind, queue + path.sep);
  if (startup.some(file => /[\r\n]/.test(file))) throw Error('Host startup paths must each fit on one line.');
  await fs.mkdir(queue, {mode: 0o700});
  const child = spawn(executable, args, {windowsHide: true});
  child.stdout.on('data', report);
  child.stderr.on('data', report);
  let failure, closing = false;
  const closed = new Promise(resolve => {
    child.on('error', error => { failure ??= error; });
    child.stdin.on('error', error => { failure ??= error; });
    child.once('close', (code, signal) => {
      failure ??= Error(`${executable} exited (${signal ?? code})`);
      resolve();
    });
  });

  // The host atomically publishes each response after closing the error
  // and output streams. Program output cannot impersonate a control message.
  async function receive(base) {
    for (;;) {
      try { return await fs.readFile(base + '.out', 'utf8'); }
      catch (error) {
        if (error.code !== 'ENOENT') throw error;
        if (failure) throw failure;
        await delay(20);
      }
    }
  }
  async function evaluate(source, file, id) {
    if (failure) throw failure;
    if (closing) throw Error('Host session is closing');
    const base = path.join(queue, id);
    const origin = file && kind !== 'host' ? path.resolve(file) : '';
    if (/[\r\n]/.test(origin)) throw Error('A source path must fit on one line.');
    await fs.writeFile(base + '.lisp', source, {flag: 'wx'});
    child.stdin.write(id + '\n' + origin + '\n');
    const output = await receive(base);
    let message;
    try { message = await fs.readFile(base + '.error', 'utf8'); }
    catch (error) { if (error.code !== 'ENOENT') throw error; }
    await fs.unlink(base + '.lisp');
    await fs.unlink(base + '.out');
    if (message === undefined) return {output};
    await fs.unlink(base + '.error');
    return {output, error: (file ? file + ': ' : '') + (message || 'Lisp error')};
  }
  async function close() {
    if (!closing) {
      closing = true;
      child.stdin.end();
      child.kill();
    }
    await closed;
  }
  try {
    child.stdin.write(startup.join('\n') + '\n');
    const [implementation, version] = (await receive(path.join(queue, 'server'))).split(/\r?\n/);
    if (!implementation || !version) throw Error(`Missing host identity from ${executable}`);
    return {implementation, version, evaluate, close, exited: () => Boolean(failure)};
  } catch (error) {
    await close();
    throw error;
  }
}
