// Requires Emacs with the pinned SLIME and SLY sources. Each uses its own
// clean process and home directory, as when attaching from separate editors.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {mode, ports, runtime, servers} from './editor-server.mjs';

export async function runClient(server, signal, file = 'tests/editor-client.el', onLog) {
  const client = server === 'swank' ? 'slime' : 'sly';
  const home = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-emacs-'));
  try {
    // Batch Emacs reads interactive prompts from stdin, in suite order.
    const answers = (process.env.MIRICL_EDITOR_CHECK ?? '').split(',').flatMap(suite => {
      if (suite === 'debugger') return ['173'];
      if (suite === 'instrumentation') return [
        'editor-instrumentation:calculate', 'editor-instrumentation:delegate',
        'editor-instrumentation:disconnect-target',
      ];
      return [];
    });
    const child = spawn('emacs', ['-Q', '--batch', '-L', 'vendor/' + client, '-l', client,
      '-l', file], {
      env: {...process.env, HOME: home, MIRICL_EDITOR_PORT: String(ports[server]),
        MIRICL_EDITOR_PAIRED: String(servers.length > 1)},
      stdio: [answers.length ? 'pipe' : 'ignore', 'pipe', 'pipe'], signal, timeout: 180000,
    });
    if (answers.length) child.stdin.end(answers.join('\n') + '\n');
    let log = '';
    for (const stream of [child.stdout, child.stderr])
      stream.on('data', data => {log = (log + data).slice(-18000); onLog?.(log);});
    const code = await new Promise((resolve, reject) => {
      child.on('error', reject);
      child.on('close', resolve);
    });
    assert.equal(code, 0, log);
    assert.match(log, /Guest editor interaction passed\./u);
    console.log(runtime, mode, client, 'REPL and reconnect passed.');
  } finally { await fs.rm(home, {recursive: true, force: true}); }
}
