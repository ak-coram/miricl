// The shared npm shim has already consumed the Node prefix. The guest
// handles Emacs options and determines whether to enter the terminal.
import path from 'node:path';
import {readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import {openEditor} from './host.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {geometry, terminal} from './terminal.mjs';
import {launchDesktop} from './desktop-launch.mjs';
import {serverServices} from './servers.mjs';

const image = path.join(import.meta.dirname, 'mirimacs-node.wasm');
if (process.argv[2] === '--mcp') {
  if (process.argv.length !== 3) throw Error('Run mirimacs --mcp in the project directory.');
  // Workers re-enter this module directly. As in the single-file launchers,
  // load the controller from a data URL so its queue belongs to the project.
  process.argv[1] = fileURLToPath(import.meta.url);
  const asset = key => readFileSync(key === 'image' ? image : new URL('./mcp/' + key, import.meta.url));
  const {runMcp} = await import('data:text/javascript;base64,' + asset('mcp').toString('base64'));
  await runMcp(asset, {
    launcher: 'mirimacs',
    open: (bytes, options) => openEditor({...options, target: 'node', image: bytes, directory: process.cwd()}),
  });
} else if (!await launchDesktop(process.argv.slice(2))) {
  const servers = serverServices(loadMiricl);
  const editor = await openEditor({target: 'node', image, ...geometry(process.stdout), servers});
  // Keep the terminal and MCP streams untouched unless the batch
  // minibuffer requests input. One chunk can contain several replies.
  let input, pending = Buffer.alloc(0);
  async function readLine(prompt, mask) {
    // The VM flushes preceding Lisp output when it suspends to await
    // this read. Write the prompt after that flush, even for buffered input.
    await Promise.resolve();
    const raw = mask && process.stdin.isTTY && !process.stdin.isRaw;
    if (raw) process.stdin.setRawMode(true);
    try {
      process.stdout.write(prompt);
      input ??= process.stdin[Symbol.asyncIterator]();
      const parts = [];
      while (true) {
        if (!pending.length) {
          const chunk = await input.next();
          if (chunk.done) return parts.length ? Buffer.concat(parts).toString() : false;
          pending = chunk.value;
        }
        // minibuf.c stops at either CR or LF and masks each input byte.
        const end = pending.findIndex(byte => byte === 10 || byte === 13);
        const part = end < 0 ? pending : pending.subarray(0, end);
        pending = pending.subarray(part.length + 1);
        if (raw && part.includes(3)) throw Error('Quit');
        if (mask) process.stdout.write(mask.repeat(part.length));
        parts.push(part);
        if (end >= 0) return Buffer.concat(parts).toString();
      }
    } finally {
      if (raw) process.stdin.setRawMode(false);
      if (mask) process.stdout.write('\n');
    }
  }
  try {
    const exited = Promise.withResolvers();
    function exit(status) {
      // Suspend the guest until the finally block closes its VM. Let Node
      // drain output normally, even when stdout is a pipe.
      exited.resolve({status});
      return new Promise(() => {});
    }
    const tty = !!(process.stdin.isTTY && process.stdout.isTTY);
    const result = await Promise.race([servers.launch(editor, process.argv.slice(2), tty, exit, readLine), exited.promise]);
    if (result.error) throw Error(result.error.replace(/[\x00-\x1f\x7f-\x9f]/gu, '?'));
    if (result.terminal) {
      editor.frame = await editor.dispatch('resize');
      await terminal(editor);
    } else process.exitCode = result.status;
  } finally {
    try {await input?.return();}
    finally {await editor.close();}
  }
}
