#!/usr/bin/env node
// npm supplies the platform-specific executable shim. Restart Node only
// when the launcher prefix requests different flags or an executable.
import {spawnSync} from 'node:child_process';
import {fileURLToPath} from 'node:url';

try {
  const args = process.argv.slice(2), options = [];
  while (args[0] === '--node-arg' || args[0]?.startsWith('--node-arg=')) {
    const option = args.shift();
    const flag = option === '--node-arg' ? args.shift() : option.slice('--node-arg='.length);
    if (!flag?.startsWith('-') || flag.length < 2 || flag === '--')
      throw Error('Expected a Node flag after --node-arg.');
    options.push(flag);
  }
  const node = process.env.NODE || process.execPath;
  if (options.length || node !== process.execPath) {
    const run = fileURLToPath(new URL('./npm-run.mjs', import.meta.url));
    const child = spawnSync(node, [...options, '--', run, ...args], {stdio: 'inherit'});
    if (child.error) throw child.error;
    if (child.signal) process.kill(process.pid, child.signal);
    process.exitCode = child.status ?? 1;
  } else {
    await import('./npm-run.mjs');
  }
} catch (error) {
  console.error(error.message);
  process.exitCode = 1;
}
