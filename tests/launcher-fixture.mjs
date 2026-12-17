import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {connectTerminal, testPorts, waitFor} from './repl-bridge-fixture.mjs';

// Install a single download, with no sibling runtime or application files.
export async function withLauncher(name, exercise) {
  const [directory = 'build/launchers', shell = 'sh'] = process.argv.slice(2);
  const cwd = await fs.mkdtemp(path.join(os.tmpdir(), name + ' launcher '));
  const file = shell === 'sh' ? name : name + '.ps1';
  const args = shell === 'sh' ? [file] : ['-NoProfile', '-File', file];
  const env = {...process.env, NODE: process.execPath};
  async function launch(flags, check = () => {}, status = 0) {
    const child = spawn(shell, [...args, ...flags], {cwd, env, timeout: 90000});
    const exit = once(child, 'close');
    let output = '', errors = '';
    child.stdout.on('data', chunk => {output += chunk;});
    child.stderr.on('data', chunk => {errors += chunk;});
    const ready = text => waitFor(() => {
      assert.equal(child.exitCode, null, output + errors);
      return output.includes(text);
    }, text, 60000);
    try {
      await check(child.stdin, ready);
      child.stdin.end();
      assert.deepEqual(await exit, [status, null], output + errors);
      return status ? errors : output;
    } finally {child.kill();}
  }
  try {
    await fs.copyFile(path.join(directory, name), path.join(cwd, file));
    const help = await launch(['--help']);
    assert.ok(help.includes('Usage: ' + name + ' '));
    for (const flag of ['--browser-repl', '--dev-server', '--repl-bridge', '--directory',
      '--http-port', '--websocket-port', '--tcp-port', '--editor-port']) assert.ok(help.includes(flag), flag);
    assert.ok(help.includes('[image.wasm]'));
    assert.match(await launch(['missing.wasm', '--version'], undefined, 1), /ENOENT/u);
    assert.match(await launch(['--version']), /^(?:miriclj on )?miricl (?:[0-9a-f]{40}|unknown)\s*$/u);
    assert.match(await launch(['--unknown'], undefined, 1), /Unknown option/u);
    await exercise(launch, cwd, help);
    await fs.writeFile(path.join(cwd, 'hello.txt'), name);
    const tcp = testPorts.tcp + 17;
    await launch(['--dev-server', '--directory', cwd, '--http-port', String(testPorts.http),
      '--repl-bridge', '--tcp-port', String(tcp),
      '--websocket-port', String(testPorts.websocket)], async (input, ready) => {
      await ready('Waiting for the browser interpreter.');
      const response = await fetch(`http://127.0.0.1:${testPorts.http}/hello.txt`);
      assert.equal(response.status, 200);
      assert.equal(await response.text(), name);
      assert.equal(await (await fetch(`http://localhost:${testPorts.http}/hello.txt`)).text(), name);
      const browser = new WebSocket(`ws://localhost:${testPorts.websocket}/repl`);
      browser.binaryType = 'arraybuffer';
      let terminal;
      try {
        await once(browser, 'open', {signal: AbortSignal.timeout(10000)});
        terminal = await connectTerminal(tcp);
        await waitFor(() => terminal.output.endsWith(name === 'miricl' ? 'miricl> ' : 'user=> '), 'TCP prompt');
        const message = once(browser, 'message', {signal: AbortSignal.timeout(10000)});
        terminal.socket.write('hello\n');
        assert.equal(Buffer.from((await message)[0].data).toString(), 'hello\n');
        browser.send(Buffer.from('reply\n'));
        await waitFor(() => terminal.output.includes('reply\n'), 'TCP reply');
      } finally {
        terminal?.socket.destroy();
        browser.close();
      }
      input.write(':quit\n');
    });
    console.log(`Verified ${file} terminal, editor integration and development server under ${shell}.`);
  } finally {await fs.rm(cwd, {force: true, recursive: true});}
}
