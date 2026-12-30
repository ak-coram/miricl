import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {gunzipSync} from 'node:zlib';
import {readMiriclFile} from '../scripts/miricl-loader.mjs';
import {testLauncherLsp} from './launcher-lsp.mjs';
import {connectTerminal, testPorts, waitFor} from './repl-bridge-fixture.mjs';

export const launcherTimeouts = {ready: 60000, exit: 90000};

export async function readGzipOutput(filename) {
  const packed = await fs.readFile(filename);
  const bytes = await readMiriclFile(packed);
  // The loader also accepts raw Wasm. Require a real, standard gzip file.
  assert.deepEqual(Buffer.from(bytes), gunzipSync(packed));
  return bytes;
}

export async function testLint(launch, cwd, help, module, suffix, {status, column}) {
  assert.match(help, /--lint PATH/u);
  for (const flags of [['--lint'], ['--version', '--lint', '.'], ['--lint', '.', '--lsp'],
    ['--lint', '.', '--directory', '.'], ['--lint', '.', '--node-arg=--no-warnings']])
    assert.match(await launch(flags, undefined, 1), /--lint/u);
  const dir = 'lint sources', nested = path.join(dir, 'sub');
  await fs.mkdir(path.join(cwd, nested), {recursive: true});
  const provider = path.join(dir, 'provider' + suffix);
  const caller = path.join(nested, 'caller' + suffix);
  for (const [file, name] of [[provider, 'provider'], [caller, 'caller']])
    await fs.copyFile(new URL('lint-' + name + suffix, module), path.join(cwd, file));
  await fs.writeFile(path.join(cwd, dir, 'ignored.txt'), ')');
  assert.match(await launch(['--node-arg=--no-warnings', '--lint', provider]), /errors: 0, warnings: 0/u);
  const output = await launch(['--lint', dir, caller], undefined, status, {stdout: true});
  const level = status === 2 ? 'warning' : 'error';
  assert(output.startsWith(`${caller}:2:${column}: ${level}: `), output);
  assert.match(output, /\[invalid-arity\]\r?\nlinting took \d+ms, /u);
  assert(output.includes(status === 2 ? 'errors: 0, warnings: 1' : 'errors: 1, warnings: 0'), output);
  const malformed = path.join(cwd, dir, 'broken' + suffix);
  await fs.writeFile(malformed, ')');
  assert.match(await launch(['--lint', malformed], undefined, 3, {stdout: true}), /:1:1: error:/u);
  await fs.unlink(malformed);
  await testLauncherLsp(launch, path.join(cwd, dir), suffix);
  // Later dependency discovery walks this same temporary project.
  await fs.rm(path.join(cwd, dir), {recursive: true});
}

// Exercise either a single download or the command installed by npm.
export async function withLauncher(name, exercise) {
  const [directory = 'build/launchers', shell = 'sh'] = process.argv.slice(2);
  // Windows can return an 8.3 alias for TEMP. Match the directory
  // spelling the launcher sees in process.cwd() and its source URIs.
  const cwd = await fs.mkdtemp(path.join(await fs.realpath(os.tmpdir()), name + ' launcher '));
  const file = shell === 'pwsh' ? name + '.ps1' : name;
  const command = shell === 'npm' ? path.resolve(directory, name) : shell;
  const args = shell === 'npm' ? [] : shell === 'sh' ? [file] : ['-NoProfile', '-File', file];
  const env = {...process.env, NODE: process.execPath};
  async function launch(flags, check = () => {}, status = 0, {stdout = false} = {}) {
    const child = spawn(command, [...args, ...flags], {cwd, env, timeout: launcherTimeouts.exit});
    const exit = once(child, 'close');
    let output = '', errors = '';
    child.stdout.on('data', chunk => {output += chunk;});
    child.stderr.on('data', chunk => {errors += chunk;});
    async function ready(text, diagnostic) {
      await waitFor(() => {
        assert.equal(child.exitCode, null, output + errors);
        return output.includes(text) && (!diagnostic || diagnostic.test(errors));
      }, text, launcherTimeouts.ready);
      return errors;
    }
    let result;
    try {
      await check(child.stdin, ready, child.stdout);
    } finally {
      // On a failed request, give Node EOF and wait for its shell to
      // release the working directory before removing the fixture.
      child.stdin.end();
      result = await exit;
    }
    assert.deepEqual(result, [status, null], output + errors);
    return status && !stdout ? errors : output;
  }
  let failure;
  try {
    if (shell !== 'npm') await fs.copyFile(path.join(directory, name), path.join(cwd, file));
    const help = await launch(['--help']);
    assert.ok(help.includes('Usage: ' + name + ' '));
    for (const flag of ['--browser-repl', '--dev-server', '--repl-bridge', '--directory',
      '--http-port', '--websocket-port', '--tcp-port', '--editor-port', '--node-arg']) assert.ok(help.includes(flag), flag);
    assert.ok(help.includes('[image.wasm]'));
    assert.ok(help.includes('.wasm.gz'));
    assert.match(await launch(['missing.wasm', '--version'], undefined, 1), /ENOENT/u);
    assert.match(await launch(['--version']), /^(?:miriclj on )?miricl (?:[0-9a-f]{40}|unknown)\s*$/u);
    assert.match(await launch(['--unknown'], undefined, 1), /Unknown option/u);
    // Observe the arguments on the Node process that actually runs the image.
    // Loading a path with spaces also checks that the shell preserves one word.
    const flags = ['--stack-size=1024', '--wasm-stack-switching-stack-size=1024',
      '--require=./node options.cjs'];
    await fs.writeFile(path.join(cwd, 'node options.cjs'),
      'console.log(JSON.stringify(process.execArgv.filter(arg => arg.startsWith("--"))));\n');
    const output = await launch(['--node-arg', flags[0], '--node-arg=' + flags[1],
      '--node-arg', flags[2], '--version']);
    const [seen, version] = output.trim().split(/\r?\n/u);
    assert.deepEqual(JSON.parse(seen), flags);
    assert.match(version, /miricl /u);
    for (const invalid of [['--node-arg'], ['--node-arg='], ['--node-arg', '--'],
      ['--node-arg', 'file.js'], ['--node-arg', '--no-warnings', '--node-arg'],
      ['--version', '--node-arg=--help']])
      assert.match(await launch(invalid, undefined, 1), /--node-arg/u);
    await exercise(launch, cwd, help);
    await fs.writeFile(path.join(cwd, 'hello.txt'), name);
    const tcp = testPorts.tcp + 17;
    await launch(['--dev-server', '--directory', cwd, '--http-port', String(testPorts.http),
      '--repl-bridge', '--tcp-port', String(tcp),
      '--websocket-port', String(testPorts.websocket)], async (_, ready) => {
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
        terminal.socket.write(':quit\n');
        assert.equal(Buffer.from((await message)[0].data).toString(), ':quit\n');
        browser.send(Buffer.from('reply\n'));
        await waitFor(() => terminal.output.includes('reply\n'), 'TCP reply');
        // The guest requests shutdown after evaluating an explicit exit.
        const closed = once(browser, 'close', {signal: AbortSignal.timeout(10000)});
        browser.close(4000);
        await closed;
      } finally {
        terminal?.socket.destroy();
        browser.close();
      }
    });
    console.log(`Verified ${file} terminal, editor integration and development server under ${shell}.`);
  } catch (error) {
    failure = error;
    throw error;
  } finally {
    try { await fs.rm(cwd, {force: true, recursive: true, maxRetries: 3}); }
    catch (error) {
      if (failure) throw new AggregateError([failure, error], 'Launcher test and cleanup both failed');
      throw error;
    }
  }
}
