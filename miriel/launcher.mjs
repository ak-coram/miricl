// Node owns terminal editing and files. The guest owns reading, dialect
// selection, completion candidates, evaluation and result history.
import fs from 'node:fs/promises';
import {text} from 'node:stream/consumers';
import path from 'node:path';
import readline from 'node:readline';
import {parseArgs} from 'node:util';
import {gzipSync} from 'node:zlib';
import {entriesKey, loadMiricl} from '../scripts/miricl-loader.mjs';
import {launchMcp, launcherServices} from '../scripts/launcher-services.mjs';
import {HostLoopback} from '../scripts/host-loopback.mjs';
import {readPreparedJs, runPreparation, scanModuleEntries} from '../scripts/js-project.mjs';
import {lintPaths} from '../scripts/launcher-lint.mjs';
import {startReplBridge} from '../scripts/repl-bridge.mjs';

const usage = `Usage: miriel [options] [file.el]
  Start a lexical Elisp REPL. Enter one form at a time. Use *, ** and ***
  for the three latest results, Tab for completion and (miriel-quit) to exit.
  -e, --eval EXPR       Evaluate Elisp and print the final result
  -l, --load FILE       Load an Elisp file in argument order
  -r, --repl            Enter the REPL after the requested actions
  --script FILE         Run an Elisp script (use - for standard input)
  --hir                 Use the portable HIR evaluator
  --native              Compile HIR to Wasm (default)
  --target LIST         portable (default), all, or one or more of browser,node,wasi
  --image FILE          Restore a saved miriel image
  --save-image FILE     Save the resulting image
  --directory PATH      Select a project directory
  --prepare-deps        Prepare JavaScript modules from .el files and package.json
  --update-deps         Update packages within the declared version ranges
  --js-entry NAME       Add a module to either dependency command (repeatable)
  --lint PATH...        Analyze Elisp sources and report diagnostics
  --lsp [--stdio]       Run the Elisp language server
  --lsp-port PORT       Attach a live loopback language server to the REPL
  --mcp                 Serve miriel and miriel-hir sessions over stdio
  --dev-server          Serve a browser project, optionally with --mcp
  --version             Show the compiler version`;

function number(value, name) {
  if (!/^[0-9]+$/u.test(value) || !Number.isSafeInteger(Number(value)) || Number(value) < 1)
    throw Error('Expected a positive integer for ' + name);
  return Number(value);
}

async function prepareModules(asset, opts) {
  const root = await fs.realpath(opts.directory ?? '.');
  const key = entriesKey(opts.target);
  const entries = (opts['js-entry'] ?? []).map(specifier => ({specifier, source: '--js-entry'}));
  // Use only the bundled reader. Existing project modules must not run while
  // the user is replacing them, even if the previous bundle is broken.
  const vm = await loadMiricl(asset('image'), {target: opts.target});
  try {
    await vm.evaluateAsync(asset('project').toString(), {source: '/miriel/project.lisp', eof: true});
    const discover = vm.elispFunction('miriel--project-js-modules');
    for (const row of await scanModuleEntries(root, [''], /\.el$/iu, source => discover(source)))
      entries.push(row);
  } finally {vm.close();}
  const file = await runPreparation(asset, root, entries, {key, update: !!opts['update-deps']});
  console.log(file ?? 'No JavaScript modules selected.');
}

async function terminal(vm, filesystem) {
  const tty = !!(process.stdin.isTTY && process.stdout.isTTY);
  const input = readline.createInterface({input: process.stdin, output: process.stdout, terminal: tty,
    completer(line) {
      const prefix = line.match(/[^\s()[\]"';,]+$/u)?.[0] ?? '';
      return [prefix ? vm.elispCompletions(prefix) : [], prefix];
    }});
  function prompt(continuation) {
    if (tty) {input.setPrompt(continuation ? '  ...> ' : 'ELISP> '); input.prompt();}
  }
  let reset = false;
  input.on('SIGINT', () => {
    reset = true;
    readline.clearLine(process.stdout, 0);
    input.write(null, {ctrl: true, name: 'u'});
    process.stdout.write('\n');
    prompt(false);
  });
  const consume = async result => {
    if (result.output) process.stdout.write(result.output);
    await filesystem.publish();
    if (result.quit) process.exitCode = result.exitCode;
    return result;
  };
  try {
    await vm.terminal.start();
    prompt(false);
    for await (const line of input) {
      const first = reset;
      reset = false;
      try {
        const result = await consume(await vm.terminal.readLine(line, first));
        if (result.quit) return;
        prompt(result.incomplete);
      } catch (error) {
        if (error.output) process.stdout.write(error.output);
        process.stderr.write('*** Eval error ***  ' + error.message + '\n');
        prompt(false);
      }
    }
    if (!reset) await consume(await vm.terminal.end());
  } finally {input.close();}
}

export async function runMiricl(asset) {
  const string = {type: 'string'}, bool = {type: 'boolean'};
  const {values: opts, tokens, positionals} = parseArgs({args: process.argv.slice(2), tokens: true,
    allowPositionals: true, options: {
      help: {...bool, short: 'h'}, version: bool, directory: string, image: string, 'save-image': string, target: string,
      eval: {...string, short: 'e', multiple: true}, load: {...string, short: 'l', multiple: true},
      repl: {...bool, short: 'r'}, script: string, batch: bool, hir: bool, native: bool,
      mcp: bool, 'dev-server': bool, 'http-port': string, 'websocket-port': string,
      lint: bool, lsp: bool, stdio: bool, clientProcessId: string, 'lsp-port': string,
      'prepare-deps': bool, 'update-deps': bool, 'js-entry': {...string, multiple: true},
    }});
  if (opts.help) {console.log(usage); return;}
  const options = {directory: opts.directory, devServer: !!opts['dev-server']};
  if (opts['http-port']) options.httpPort = number(opts['http-port'], '--http-port');
  if (opts['websocket-port']) options.websocketPort = number(opts['websocket-port'], '--websocket-port');
  if (opts.hir && opts.native) throw Error('Choose --hir or --native.');
  if (tokens.filter(t => t.name === 'target').length > 1) throw Error('Specify --target only once.');
  if (opts.stdio && !opts.lsp) throw Error('Use --stdio with --lsp.');
  if (opts.clientProcessId && !opts.lsp) throw Error('Use --clientProcessId with --lsp.');
  if ((options.httpPort || options.websocketPort) && !options.devServer)
    throw Error('HTTP and WebSocket ports require --dev-server.');
  const exclusive = (...allowed) => {
    const unexpected = Object.keys(opts).find(name => !allowed.includes(name));
    if (unexpected || (positionals.length && !opts.lint)) throw Error('Incompatible launcher options.');
  };
  const services = launcherServices(asset, 'miriel', options,
    opts.clientProcessId && number(opts.clientProcessId, '--clientProcessId'));
  if (opts.lint) {
    exclusive('lint');
    if (!positionals.length) throw Error('Use --lint PATH...');
    process.exitCode = await lintPaths(asset, services.loadEditor, positionals);
    return;
  }
  if (opts.lsp) {
    exclusive('lsp', 'stdio', 'directory', 'clientProcessId');
    return services.languageServer();
  }
  if (opts.mcp || options.devServer) {
    exclusive('mcp', 'dev-server', 'directory', 'http-port', 'websocket-port');
    if (opts.mcp) return launchMcp(asset, options);
    const bridge = await startReplBridge(asset('bridge'), options);
    for (const signal of ['SIGINT', 'SIGTERM']) process.once(signal, () => bridge.close());
    return;
  }
  if (opts['prepare-deps'] || opts['update-deps']) {
    if (tokens.filter(t => t.name === 'prepare-deps' || t.name === 'update-deps').length > 1)
      throw Error('Specify only one of --prepare-deps or --update-deps.');
    exclusive('prepare-deps', 'update-deps', 'directory', 'js-entry', 'target');
    return prepareModules(asset, opts);
  }
  if (opts['js-entry']) throw Error('Use --js-entry with --prepare-deps or --update-deps.');
  const mode = opts.hir ? 'hir' : 'native';
  const actions = tokens.filter(t => t.kind === 'positional' || ['eval', 'load', 'script'].includes(t.name));
  const interactive = opts.repl || (!opts.batch && !actions.length && !opts['save-image']);
  const port = opts['lsp-port'] && number(opts['lsp-port'], '--lsp-port');
  if (port && !interactive) throw Error('A live LSP port requires a REPL.');
  const vm = await loadMiricl(opts.image ?? asset('image'), {
    target: opts.target,
    imports: {miriclLsp: {project: services.project}},
    jsBundle: await readPreparedJs(options.directory, entriesKey(opts.target)), moduleDirectory: options.directory,
    onThreadError: error => console.error(error.message),
  });
  let filesystem, sockets;
  try {
    if (!vm.evaluateElisp) throw Error('Expected a miriel image.');
    if (opts.version) {
      const version = await vm.evaluateAsync(asset('mcpVersion').toString(), {eof: true});
      console.log('miriel on miricl ' + (version.output.trim() || 'development'));
      return;
    }
    if (port) await services.loadEditor(vm, 'lsp');
    filesystem = await services.mountFilesystem(vm, true, true);
    if (port) {
      sockets = new HostLoopback(vm, [port]);
      await vm.evaluateAsync('(miricl-lsp:start-server :port ' + port + ')', {eof: true});
      console.error('lsp listening on 127.0.0.1:' + port);
    }
    vm.terminal.mode = mode;
    for (const action of actions) {
      let source = action.value, file;
      if (action.name !== 'eval') {
        file = action.value;
        if (file === '-') source = await text(process.stdin);
        else {
          const base = path.resolve(options.directory ?? '.');
          const target = path.resolve(base, file);
          if (options.directory !== undefined) {
            const rel = path.relative(await fs.realpath(base), await fs.realpath(target));
            if (path.isAbsolute(rel) || rel.split(path.sep)[0] === '..') throw Error('File outside --directory.');
          }
          source = new TextDecoder('utf-8', {fatal: true}).decode(await fs.readFile(target));
        }
      }
      const result = await vm.evaluateElisp(source, {mode, file, load: file !== undefined});
      if (result.output) process.stdout.write(result.output);
      await filesystem.publish();
      if (result.quit) {process.exitCode = result.exitCode; return;}
      if (action.name === 'eval') console.log(result.value);
    }
    if (opts['save-image']) {
      const file = opts['save-image'], image = vm.saveImage();
      await fs.writeFile(file, file.endsWith('.gz') ? gzipSync(image) : image);
    }
    if (interactive) await terminal(vm, filesystem);
  } catch (error) {
    if (error.output) process.stdout.write(error.output);
    throw error;
  } finally {sockets?.close(); filesystem?.close(); vm.close();}
}
