#!/usr/bin/env node
import fs from 'node:fs/promises';
import readline from 'node:readline';
import path from 'node:path';
import {loadMiricl} from './miricl-loader.mjs';
import {prepareClojureProject, runPreparation, projectPreparation, readPreparedJs} from './js-project.mjs';
import {nodeProject} from './lsp-project.mjs';
import {HostLoopback, checkPorts} from './host-loopback.mjs';
import {diagnosticUI} from '../repl/repl-diagnostics.mjs';
import {collectCompilationStatistics, writeCompilationStatistics} from './compilation-statistics.mjs';

export {Miricl, MiriclError} from './miricl.mjs';

if (import.meta.main) await runMiricl();

// The generated Node module accepts an asset reader from single-file launchers.
export async function runMiricl(asset) {
  const language = asset?.('language').toString();
  const clojure = language === 'miriclj';
  const servers = new Map();
  const loaded = new Set();
  const serverFlags = new Map(!asset ? [] : clojure ? [['--nrepl-port', 'nrepl']] :
    [['--swank-port', 'swank'], ['--slynk-port', 'slynk']]);
  if (asset) serverFlags.set('--lsp-port', 'lsp');
  let lsp = false, stdio = false, clientPid, lspArgs = 0, directoryArgs = 0;
  let mcp = false, mcpArgs = 0;
  const options = {devServer: false, tcpBridge: false, entryPoints: [], keep: [], editorPorts: []};
  let automatic = 0;
  function addServer(kind, port) {
    if (servers.has(kind)) throw new Error(`Specify only one server option for ${kind}.`);
    servers.set(kind, port);
    if (port) options.editorPorts.push(port);
    else automatic++;
  }
  let image;
  let commandArgs;
  const actions = [];
  let programArgs = [], main;
  let quitAfterInit = false, disableDebugger = false;
  const actionFlags = new Map(!asset ? [] : clojure
    ? [['-e', 'eval'], ['--eval', 'eval'], ['-i', 'init'], ['--init', 'init'], ['-m', 'main'], ['--main', 'main']]
    : [['--eval', 'eval'], ['--load', 'load']]);
  let sources, directLinking, lint;
  let prepareDeps = false, updateDeps = false, dependencySystem;
  const dependencies = [];
  async function prepareModules() {
    const file = await runPreparation(asset, options.directory, dependencies, {update: updateDeps});
    console.log(file ?? 'No JavaScript modules selected.');
  }
  const linkingModes = new Map([['core', ':core'], ['all', 't'], ['off', 'nil']]);
  let help = false;
  let version = false;
  let browserRepl = false;
  const args = process.argv.slice(2);
  const lispString = value => '"' + value.replace(/["\\]/g, '\\$&') + '"';
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (arg === '--') {
      commandArgs = args.slice(i + 1);
      break;
    }
    if (arg === '--browser-repl') { browserRepl = true; continue; }
    if (arg === '--repl-bridge') { options.tcpBridge = true; continue; }
    if (asset && arg === '--mcp' && !mcp) { mcp = true; mcpArgs++; continue; }
    if (arg === '--dev-server') { options.devServer = true; mcpArgs++; continue; }
    if (arg === '--native') { options.native = true; continue; }
    if (arg === '--full-trace') { options.fullTrace = true; continue; }
    if (arg === '--no-strip') { options.noStrip = true; continue; }
    if (arg === '--version') { version = true; continue; }
    if (arg === '--help' || arg === '-h') { help = true; continue; }
    const name = arg.split('=', 1)[0];
    if (asset && name === '--lint') {
      lint = args.slice(i + 1);
      if (arg !== name) lint.unshift(arg.slice(name.length + 1));
      if (i || lint.some(file => file.startsWith('-')))
        throw Error('Use --lint PATH... without other launcher options.');
      if (!lint.length || lint.includes('')) throw Error('--lint requires a file or directory.');
      break;
    }
    if (asset && (arg === '--lsp' || arg === '--stdio' || name === '--clientProcessId')) {
      lspArgs++;
      if (arg === '--lsp' && !lsp) lsp = true;
      else if (arg === '--stdio' && !stdio) stdio = true;
      else if (name === '--clientProcessId' && !clientPid) {
        const pid = arg === name ? args[++i] : arg.slice(name.length + 1);
        if (arg === name) lspArgs++;
        if (!/^[1-9]\d{0,9}$/.test(pid) || Number(pid) > 2147483647)
          throw Error('Expected a positive --clientProcessId.');
        clientPid = Number(pid);
      } else throw Error('Duplicate ' + name + '.');
      continue;
    }
    if (asset && name === '--node-arg')
      throw new Error('Place all --node-arg flags before the image and launcher options.');
    if (asset && (name === '--prepare-deps' || name === '--update-deps')) {
      if (prepareDeps) throw new Error('Specify only one of --prepare-deps or --update-deps.');
      updateDeps = name === '--update-deps';
      prepareDeps = true;
      if (clojure) {
        if (arg !== name) throw new Error(`miriclj ${name} takes no system name.`);
      } else if (arg !== name || (args[i + 1] !== undefined && !args[i + 1].startsWith('-'))) {
        dependencySystem = arg !== name ? arg.slice(name.length + 1) : args[++i];
        if (!dependencySystem || dependencySystem.startsWith('-')) throw new Error('Expected an ASDF system name.');
      }
      continue;
    }
    if (asset && name === '--js-entry') {
      const specifier = arg.includes('=') ? arg.slice(name.length + 1) : args[++i];
      if (!specifier || specifier.startsWith('-')) throw new Error('--js-entry requires a module specifier.');
      dependencies.push({specifier, source: name});
      continue;
    }
    if (asset && !clojure) {
      if (arg === '--quit') { quitAfterInit = true; continue; }
      if (arg === '--disable-debugger') { disableDebugger = true; continue; }
      if (arg === '--non-interactive') { quitAfterInit = disableDebugger = true; continue; }
      if (name === '--script') {
        const file = arg.includes('=') ? arg.slice(name.length + 1) : args[++i];
        main = file === undefined ? 'stdin' : 'script';
        actions.push({kind: main, value: file});
        programArgs = args.slice(i + 1);
        disableDebugger = true;
        break;
      }
    }
    if (clojure && (arg === '-r' || arg === '--repl' || arg === '-' ||
        (!arg.startsWith('-') && !/\.wasm(?:\.gz)?$/iu.test(arg)))) {
      main = arg === '-' ? 'stdin' : arg.startsWith('-') ? 'repl' : 'script';
      if (main !== 'repl') actions.push({kind: main, value: arg});
      programArgs = args.slice(i + 1);
      break;
    }
    const action = actionFlags.get(name);
    if (action) {
      const value = arg.includes('=') ? arg.slice(name.length + 1) : args[++i];
      if (value === undefined) throw new Error(`Missing value for ${name}.`);
      actions.push({kind: action, value});
      if (action === 'main') {
        main = action;
        programArgs = args.slice(i + 1);
        break;
      }
      continue;
    }
    // The short form grants one OS-assigned listener. Emacs starts its
    // backend on stdin with a port file. nREPL starts immediately.
    const automaticServer = serverFlags.get(arg + '-port');
    if (automaticServer) {
      addServer(automaticServer, 0);
      continue;
    }
    const server = serverFlags.get(name);
    const key = server ?? {'--direct-linking': clojure && 'linking',
      '--directory': 'directory', '--bundle': 'bundle', '--optimize': 'optimize',
      '--entry': 'entryPoints', '--keep': 'keep', '--report': 'report', '--output': 'output', '--tcp-port': 'tcpPort',
      '--websocket-port': 'websocketPort', '--http-port': 'httpPort', '--editor-port': 'editorPorts'}[name];
    if (key) {
      if (key === 'directory') directoryArgs += arg.includes('=') ? 1 : 2;
      if (['directory', 'httpPort', 'websocketPort'].includes(key)) mcpArgs += arg.includes('=') ? 1 : 2;
      const value = arg.includes('=') ? arg.slice(name.length + 1) : args[++i];
      if (value === undefined) throw new Error(`Missing value for ${name}.`);
      if (key === 'bundle' && options.bundle) throw new Error('Specify --bundle only once.');
      if (key === 'linking') {
        directLinking = linkingModes.get(value);
        if (!directLinking) throw new Error('--direct-linking expects off, core or all.');
      } else if (clojure && key === 'bundle' && /\.clj[cs]?$/i.test(value)) {
        options.bundle = value;
        sources = [value];
        while (args[i + 1] && !args[i + 1].startsWith('-')) sources.push(args[++i]);
      } else if (['entryPoints', 'keep'].includes(key)) options[key].push(value);
      else if (['directory', 'bundle', 'optimize', 'output', 'report'].includes(key)) options[key] = value;
      else {
        if (!/^\d{1,5}$/.test(value) || Number(value) < 1 || Number(value) > 65535)
          throw new RangeError(`${name} must be an integer from 1 to 65535.`);
        if (server) addServer(server, Number(value));
        else if (key === 'editorPorts') options.editorPorts.push(Number(value));
        else options[key] = Number(value);
      }
      continue;
    }
    if (arg.startsWith('-')) throw new Error(`Unknown option: ${arg}`);
    if (image !== undefined) throw new Error(`Unexpected argument: ${arg}`);
    image = arg;
  }
  if (mcp) {
    if (args.length !== mcpArgs || (!options.devServer && (options.httpPort || options.websocketPort)))
      throw Error('Use --mcp with optional --directory and --dev-server, optionally with HTTP and WebSocket ports.');
    // Resolve the executable before switching to the MCP project root.
    process.argv[1] = path.resolve(process.argv[1]);
    if (options.directory !== undefined) process.chdir(options.directory);
    const {runMcp} = await import('data:text/javascript;base64,' + asset('mcp').toString('base64'));
    return runMcp(asset, options);
  }
  // Explicit images use the ordinary Node loader and their own matching libraries.
  const embedded = image === undefined ? asset : null;
  if (lspArgs && (!lsp || args.length !== lspArgs + directoryArgs))
    throw Error('Use --lsp [--stdio] [--clientProcessId PID] [--directory PATH] without other launcher options.');
  const hasCommand = actions.length > 0 || main || quitAfterInit || disableDebugger;
  const batch = clojure ? hasCommand && main !== 'repl' : quitAfterInit || main === 'script' || main === 'stdin';
  const editor = options.editorPorts.length || automatic;
  const dependencyCommand = updateDeps ? '--update-deps' : '--prepare-deps';
  if (dependencies.length && !prepareDeps) throw new Error('--js-entry requires --prepare-deps or --update-deps.');
  if (prepareDeps && !clojure && !dependencySystem && !dependencies.length)
    throw new Error(`${dependencyCommand} requires an ASDF system or at least one --js-entry.`);
  if (prepareDeps && (!embedded || hasCommand || commandArgs || browserRepl || options.devServer ||
      options.tcpBridge || options.bundle || options.optimize || editor))
    throw new Error(`${dependencyCommand} requires the embedded image without other commands or servers.`);
  if (hasCommand && (browserRepl || options.devServer || options.tcpBridge || options.bundle || options.optimize || commandArgs))
    throw new Error('Evaluation and scripts require a local terminal without build or program arguments.');
  if (batch && servers.size) throw new Error('Automatic editor servers require a REPL.');
  if (sources) {
    if (!embedded || sources.some(file => !/\.clj[cs]?$/i.test(file)))
      throw new Error('Expected .clj, .cljc or .cljs source files after --bundle.');
    if (!options.output) throw new Error('Clojure bundles require --output PATH.');
  } else if (directLinking) throw new Error('--direct-linking requires --bundle with Clojure sources.');
  if (commandArgs && (!image || browserRepl || options.devServer || options.tcpBridge || options.bundle || options.optimize))
    throw new Error('Program arguments require a local program image.');
  if (servers.size && !embedded)
    throw new Error('Automatic editor servers require the embedded image. Use --editor-port with an external image.');
  if (options.bundle && options.optimize) throw new Error('Choose --bundle or --optimize.');
  checkPorts(options.editorPorts, [], automatic);
  if (servers.size && (browserRepl || options.devServer || options.tcpBridge))
    throw new Error('Automatic editor servers require a local terminal REPL. Use --editor-port for a browser guest.');
  if ((options.bundle || options.optimize) && (browserRepl || options.devServer || options.tcpBridge || editor))
    throw new Error('Build operations cannot be combined with browser or server modes.');
  if (options.output && !(options.bundle || options.optimize)) throw new Error('--output requires --bundle or --optimize.');
  if (options.optimize && !options.noStrip && !options.entryPoints.length)
    throw new Error('--optimize requires --entry PACKAGE:FUNCTION or --no-strip.');
  if (!options.optimize && (options.entryPoints.length || options.keep.length || options.report || options.noStrip || (options.native && !sources)))
    throw new Error('--entry, --keep, --report, --native and --no-strip require --optimize.');
  if (help) {
    console.log(`Usage: ${language ?? 'node ' + path.basename(process.argv[1])} ${asset ? '[--node-arg FLAG]... ' : ''}[image.wasm] [options]

  -h, --help                 Show this help
  --version                  Show the runtime Git revision or unknown${asset ? `
  NODE                       Environment variable selecting the Node.js executable
  --node-arg FLAG            Pass one flag to Node.js before any other arguments
                             Repeat for more flags, e.g. --node-arg --stack-size=1024` : ''}
  image.wasm -- ARG ...      Pass arguments to an ASDF program

  (default)                  Local terminal REPL, without listeners${asset ? '\n  image.wasm                 Use an external image instead of the embedded runtime and libraries' : ''}
  Use ${clojure ? '(miriclj/exit) or (miriclj/quit)' : '(miricl:exit) or (miricl:quit)'} to leave the REPL.
  Both accept an optional integer status from 0 to 255 (default 0).
  ${!asset ? '' : clojure ? `
  -e, --eval EXPRS           Evaluate expressions and print each non-nil result
  -i, --init FILE            Load a file without printing its return value

  Repeat or mix -e and -i in order. Initialization alone exits.
  To continue, choose one action after the initialization options.

  -r, --repl [ARGS...]       Enter the interactive REPL
  -m, --main NS [ARGS...]    Call NS/-main with the remaining arguments
  FILE [ARGS...]             Run a script, skipping an initial #! line
  - [ARGS...]                Read a script from standard input

  *command-line-args* holds the remaining strings even during initialization,
  or nil if there are none. Scripts and -main print their own output.
  If -main is missing, search :paths for .clj, .cljc and .cljs
  files. Try demo/say-hello before demo/say_hello for demo.say-hello.
  A .wasm or .wasm.gz path selects an image.

  miriclj -e '(+ 20 22) nil false'
  miriclj -i setup.clj -r
  miriclj -m demo.say-hello Ada

  ` : `
  --eval FORM                Evaluate one form without printing its values
  --load FILE                Load a Lisp file
  --quit                     Exit after initialization
  --disable-debugger         Exit with status 1 on an unhandled error
  --non-interactive          Combine --quit and --disable-debugger
  --script [FILE [ARGS...]]  Run a file or, if omitted, standard input and exit

  Repeat or mix --eval and --load in order. The REPL starts afterward
  unless you use --quit, --non-interactive or --script.
  --script disables the debugger and skips an initial #! line. Arguments
  after FILE go to (uiop:command-line-arguments), including option names.
  With ASDF loaded, (uiop:quit 23) also exits with status 23.

  miricl --non-interactive --eval '(print (+ 20 22))'
  miricl --script task.lisp "two words" --verbose

  `}--browser-repl             Browser REPL over WebSocket
  --dev-server               Browser REPL and local HTTP server
  --repl-bridge              Browser REPL and TCP listener
  --dev-server --repl-bridge  Browser REPL, HTTP server, and TCP listener

  ${!asset ? 'Local evaluation defaults to miricl.wasm. Listener modes default to miricl-repl.wasm.' :
    clojure ? `--nrepl                    Start nREPL on an OS-assigned loopback port
  --nrepl-port PORT          Start nREPL on the specified loopback port` :
    `The embedded local REPL includes ASDF and Quicklisp.
  --swank                    Load Swank for SLIME to start on an OS-assigned port
  --slynk                    Load Slynk for SLY to start on an OS-assigned port
  --swank-port PORT          Load Swank and start its local server for SLIME
  --slynk-port PORT          Load Slynk and start its local server for SLY`}

  ${asset ? `--mcp                      Serve miricl-mcp on stdin/stdout in the current directory
  --dev-server --mcp         Also serve the browser app and attach its development VM
  --lsp [--stdio]            Serve LSP on stdin/stdout, optionally with --clientProcessId PID
  --lsp-port PORT            Serve LSP on loopback alongside the REPL
  --lint PATH...             Check files or recursively scan directories for ${JSON.parse(asset('lint')).extensions.join(', ')}
                             Use alone after any --node-arg flags. Exit status is
                             0 for clean, 1 for tool failure, 2 for warnings, 3 for errors.
  ` : ''}--full-trace               Print full local traces and expansion details
  ,details                   Show the last local reports until the next input

  ${!asset ? '' : `--prepare-deps${clojure ? '             Prepare deps.edn Git sources and JavaScript modules' : ' [SYSTEM]    Read ASDF entries or use --js-entry alone'}
                             Prepare the JavaScript bundle under deps/
  --update-deps${clojure ? '              Verify Git pins and refresh npm dependencies within ranges' : ' [SYSTEM]     Refresh Quicklisp distributions and npm dependencies'}
  --js-entry SPECIFIER       Add an entry to either dependency command (repeatable)
  `}${clojure ? `--bundle FILE.clj ...      Compile Clojure sources in order (requires --output, optional --native)
  --direct-linking MODE      Clojure linking policy: core (default), all or off
  ` : ''}--bundle SYSTEM            Compile one ASDF system and its dependencies, then exit
  --optimize SYSTEM          Remove unreachable definitions from an ASDF FASL bundle
  --entry PACKAGE:FUNCTION   Production entry point (repeatable)
  --native                   Compile retained application code to WASM
  --no-strip                 Compact all definitions; no entry points required
  --keep PACKAGE:NAME        Retain a dynamically accessed definition (repeatable)
  --report PATH              Explain retained and removed definitions
  --output PATH              Application FASL output (ASDF default if omitted)${clojure ? '\n  ASDF builds require miricl-asdf.wasm in the project directory.' : ''}

  Use .wasm.gz for gzip compression with --output or when saving an image.
  Launch compressed images directly. Decompress bundles before loading them.

  --websocket-port PORT       Browser connection port (4006)
  --tcp-port PORT             TCP REPL port for --repl-bridge (4005)
  --http-port PORT            HTTP port (8000)
  --editor-port PORT          Authorize guest loopback listen (repeatable, up to 8)
  --directory PATH           Terminal or LSP filesystem root, or directory to serve`);
  } else if (version) {
    const vm = await loadMiricl(embedded?.('image') ?? await fs.readFile(image ?? 'miricl.wasm'),
      {imports: {miriclCommand: {prepare() {}}}});
    try {
      const {output} = vm.evaluate('(format nil "~A ~A" (lisp-implementation-type) (or (lisp-implementation-version) "unknown"))');
      console.log((embedded && clojure ? 'miriclj on ' : '') + JSON.parse(output));
    } finally { vm.close(); }
  } else if (lsp) {
    await languageServer();
  } else if (lint) {
    const {lintPaths} = await import('./launcher-lint.mjs');
    process.exitCode = await lintPaths(embedded, loadEditor, lint);
  } else if (prepareDeps && !clojure && !dependencySystem) {
    // Explicit entries need only the project files, no guest or ASDF.
    await prepareModules();
  } else if (browserRepl || options.devServer || options.tcpBridge) {
    const {startReplBridge} = await import('./repl-bridge.mjs');
    const bridge = await startReplBridge(embedded?.('bridge') ?? image ?? 'miricl-repl.wasm', options);
    for (const signal of ['SIGINT', 'SIGTERM']) process.once(signal, () => bridge.close());
  } else {
    // Only unnamed explicit entries and Clojure projects have a startup graph.
    // Named systems select their graph through ASDF.
    const preload = embedded && !prepareDeps && (sources || !(options.bundle || options.optimize));
    await terminal(preload ? await readPreparedJs(options.directory) : undefined);
  }

  async function loadEditor(interpreter, kind) {
    const files = JSON.parse(embedded('editors'))[kind];
    // The guest loader deletes its temporary file. Only use it before
    // installing the terminal's mutation service in filesystem slot 2.
    const loader = kind === 'lsp' && !interpreter.vm['filesystem-services'].get(2)
      ? embedded('libraryLoader').toString() : null;
    for (const key of files) {
      if (loaded.has(key)) continue;
      const file = loader ? '/launcher-library.wasm' : '/' + language + '-' + key + '.wasm';
      interpreter.mountFile(file, embedded(key));
      await interpreter.evaluateAsync(loader ?? `(load ${lispString(file)})`, {eof: true});
      loaded.add(key);
    }
  }

  function project() {
    return nodeProject(options.directory, JSON.parse(embedded('lint')).extensions);
  }

  async function mountFilesystem(interpreter, terminalFiles, writable, command) {
    const {HostFilesystem} = await import('./host-filesystem.mjs');
    const nativePaths = terminalFiles && options.directory === undefined;
    const filesystem = new HostFilesystem(interpreter,
      nativePaths ? path.parse(process.cwd()).root : options.directory, writable);
    if (nativePaths) {
      const cwd = process.cwd().slice(path.parse(process.cwd()).root.length).split(path.sep).join('/');
      await interpreter.evaluateAsync(`(setq *default-pathname-defaults* (pathname ${lispString('/' + (cwd ? cwd + '/' : ''))})) (values)`, {eof: true});
    } else if (command) {
      await interpreter.evaluateAsync('(setq *default-pathname-defaults* (pathname "/")) (values)', {eof: true});
    }
    return filesystem;
  }

  // Read-only mount after the temporary editor library has been removed.
  // Stdio never executes project startup or loads prepared modules.
  async function languageServer() {
    let sockets, monitor, filesystem;
    function watch(pid) {
      if (!pid || monitor) return;
      monitor = setInterval(() => {
        try { process.kill(pid, 0); }
        catch (error) { if (error.code === 'ESRCH') sockets.close(); }
      }, 2000);
      monitor.unref();
    }
    const vm = await loadMiricl(embedded('image'), {
      imports: {miriclLsp: {claim: () => sockets.claimStdio(), watch, project}},
      onOutput: text => process.stderr.write(text),
      onThreadError: error => console.error(error.message),
    });
    try {
      sockets = new HostLoopback(vm, []);
      await loadEditor(vm, 'lsp');
      filesystem = await mountFilesystem(vm, true, false);
      watch(clientPid);
      const result = await vm.evaluateAsync('(miricl:exit (miricl-lsp:serve-stdio))', {eof: true});
      process.exitCode = result.quit ? result.exitCode : 1;
    } finally {
      clearInterval(monitor);
      filesystem?.close();
      sockets?.close();
      vm.close();
      // Guest shutdown drains stdout. An aborted write can keep Node
      // alive indefinitely if the client stopped reading its pipe.
      if (process.stdout.writableLength) process.exit(1);
      if (process.stdout.errored) process.exitCode = 1;
    }
  }

  async function terminal(jsBundle) {
    const fullTrace = options.fullTrace || !!(options.bundle || options.optimize);
    let reports = [];
    function remember(diagnostic, backtrace) {
      if (!diagnostic) return;
      // Warnings arrive with the result, after a live debugger stop. Do not
      // evict the stop that identifies an abort, even on warning overflow.
      if (reports.length >= 32) {
        const warning = reports.findIndex(item => item.diagnostic.severity === 'warning');
        if (warning !== -1) reports.splice(warning, 1);
        else if (diagnostic.severity === 'warning') return;
        else reports.shift();
      }
      reports.push({diagnostic, backtrace});
    }
    function warnings(result) {
      // WARN already wrote to the selected stream in program order. Keep
      // presentation data available separately without echoing that message.
      for (const warning of result.warnings ?? []) {
        remember(warning);
        if (fullTrace) {
          const details = [diagnosticUI.text(warning, {omitHeading: true}),
            diagnosticUI.text(warning, {details: 'all'})].filter(Boolean).join('\n');
          if (details) process.stderr.write(details + '\n');
        }
      }
    }
    function report(error) {
      if (error.output) process.stdout.write(error.output);
      warnings(error);
      const {diagnostic, backtrace} = error;
      if (diagnostic) {
        if (diagnostic.id !== undefined && reports.some(item => item.diagnostic.id === diagnostic.id)) return;
        remember(diagnostic, backtrace);
        process.stderr.write(diagnosticUI.format(diagnostic, fullTrace && 'all', backtrace) + '\n');
      } else {
        process.stderr.write(`Error: ${diagnosticUI.escape(error.message)}\n`);
        if (backtrace) process.stderr.write(diagnosticUI.trace(backtrace));
      }
    }
    const {replCompilerImage} = await import('./repl-bridge.mjs');
    const selectedImage = image ?? 'miricl.wasm';
    // Local REPL evaluation honors the selected core image's policy. Build
    // commands and an explicitly selected WASI component can reuse its Node core.
    const useComponent = options.bundle || options.optimize || path.basename(selectedImage) === 'miricl-repl.wasm';
    const compilerImage = embedded ? embedded('image') : useComponent ? await replCompilerImage(selectedImage) : undefined;
    const {TerminalDebugger} = await import('./terminal-debugger.mjs');
    const debuggerUI = prepareDeps || options.bundle || options.optimize ? undefined : new TerminalDebugger({fullTrace});
    let starting = Boolean(embedded || hasCommand);
    const argv = commandArgs ?? programArgs;
    const argv0 = main === 'stdin' ? '-' : main === 'script' || main === 'main' ? actions.at(-1).value : image ?? language ?? selectedImage;
    let command = false;
    const prepare = projectPreparation(runPreparation, () => {
      if (!filesystem.closed) filesystem.refresh();
    });
    const interpreter = await loadMiricl(compilerImage ?? await fs.readFile(selectedImage), {
      jsBundle,
      moduleDirectory: options.directory,
      imports: {miriclLsp: {project}, miriclCommand: {
        dependencyMode() {
          if (!embedded || clojure || options.bundle || options.optimize) throw Error('No dependency service.');
          return prepareDeps ? 'command' : 'interactive';
        },
        async prepareProject(entries, missing, update, key, system) {
          this.dependencyMode();
          const rows = entries.map(([specifier, version, system, kind, visibility]) =>
            ({specifier, version, source: 'ASDF system ' + system, tool: kind === 'tool', private: visibility === 'private'}));
          if (!missing) rows.push(...dependencies);
          const file = await prepare(asset, options.directory, rows, {update, key, system, definition: !!missing});
          if (prepareDeps && !missing && !filesystem.closed) console.log(file ?? 'No JavaScript modules selected.');
        },
        prepare() { command = true; },
        argc() { return 1 + argv.length; },
        arg(i) { return i === 0 ? argv0 : argv[i - 1]; },
        actionCount() { return actions.length; },
        kind(i) { return actions[i].kind; },
        value(i) { return actions[i].value; }
      }},
      onOutput: output => process.stdout.write(output), onThreadError: report,
      onDebugger: debuggerUI && !disableDebugger ? (event => {
        // Startup runs before the terminal can drive an interactive debugger.
        if (starting || command) {
          if (event.type === 'stopped') void event.stop.abort();
          return;
        }
        if (event.type === 'stopped' && !debuggerUI.sessions.has(event.stop.sessionId))
          remember(event.stop.diagnostic, event.stop.backtrace);
        debuggerUI.handle(event);
      }) : undefined
    });
    // LSP needs no project paths. Swank keeps its bundle pathname for
    // module lookup, so load it and Slynk after normal project startup.
    if (servers.has('lsp')) {
      try { await loadEditor(interpreter, 'lsp'); }
      catch (error) { interpreter.close(); throw error; }
    }
    const terminalFiles = !options.bundle && !options.optimize;
    const filesystem = await mountFilesystem(interpreter, terminalFiles, terminalFiles, command);
    const sockets = editor ? new HostLoopback(interpreter, options.editorPorts, automatic) : undefined;
    if (embedded) {
      try {
        if (!clojure) await interpreter.evaluateAsync(embedded('startup').toString(), {eof: true});
        for (const kind of servers.keys())
          if (kind === 'swank' || kind === 'slynk') await loadEditor(interpreter, kind);
        for (const [kind, port] of servers) {
          let bound = port;
          if (kind === 'lsp') {
            await interpreter.evaluateAsync(`(miricl-lsp:start-server :port ${port})`, {eof: true});
          } else if (clojure) {
            const result = await interpreter.evaluateClojure(embedded('startup').toString().replace('@PORT@', port));
            if (result.aborted) throw new Error(result.diagnostic?.message ?? 'Could not start nREPL.');
            bound = Number(result.value);
            if (!Number.isInteger(bound) || bound < 1 || bound > 65535 || (port && port !== bound))
              throw new Error('Invalid nREPL listener port.');
          } else {
            if (!port) continue;
            await interpreter.evaluateAsync(`(${kind}:create-server :port ${port} :style :spawn :dont-close t)`, {eof: true});
          }
          console.error(`${kind} listening on 127.0.0.1:${bound}`);
        }
      } catch (error) {
        sockets?.close();
        filesystem.close();
        interpreter.close();
        throw error;
      }
    }
    // Guest cleanup has run by the time an explicit exit reaches the host.
    // Publish its output and let the normal terminal teardown close resources.
    async function present(evaluation) {
      const result = await evaluation;
      if (result.output) process.stdout.write(result.output);
      warnings(result);
      await filesystem.publish();
      if (result.quit) process.exitCode = result.exitCode;
      return result;
    }
    let completed = batch;
    if (hasCommand) {
      try {
        if (command) throw new Error('A program image cannot run terminal initialization options.');
        if (main === 'stdin') {
          process.stdin.setEncoding('utf8');
          let source = '';
          for await (const chunk of process.stdin) source += chunk;
          actions.at(-1).value = source;
        }
        if (actions.length || main) {
          const result = await present(interpreter.evaluateAsync(asset('command').toString(), {eof: true, source: '<command-line>'}));
          completed = batch || result.quit;
        }
      } catch (error) { report(error); process.exitCode = 1; completed = true; }
    }
    starting = false;
    if (prepareDeps) {
      try {
        if (clojure) {
          const project = await prepareClojureProject(interpreter, options.directory, {update: updateDeps});
          for (const entry of project.entries) dependencies.push(entry);
          await prepareModules();
          await project.commit();
        } else {
          const operation = updateDeps ? 'update-deps' : 'prepare-deps';
          await present(interpreter.evaluateAsync(`(progn (miricl-asdf:${operation} ${lispString(dependencySystem)}) (values))`, {eof: true}));
        }
      } catch (error) { report(error); process.exitCode = 1; }
      finally { filesystem.close(); interpreter.close(); }
    } else if (completed) {
      sockets?.close();
      filesystem.close();
      interpreter.close();
    } else if (command || commandArgs) {
      try {
        if (!command) throw new Error('This image does not accept program arguments.');
        const result = await present(interpreter.evaluateAsync('(uiop/image::run-command)', {eof: true}));
        if (!result.quit) throw new Error('The program did not report an exit status.');
      } catch (error) { report(error); process.exitCode = 1; }
      finally { sockets?.close(); filesystem.close(); interpreter.close(); }
    } else if (options.bundle || options.optimize) {
      try {
        let operation, form;
        if (sources) {
          operation = 'miriclj:compile-library';
          const target = filesystem.resolve(options.output);
          if (sources.some(file => filesystem.resolve(file) === target))
            throw new Error('Bundle output must differ from its sources.');
          interpreter.mountFile('/load-core.lisp', embedded('compiler'));
          await interpreter.evaluateAsync('(load "/load-core.lisp")', {eof: true});
          const files = sources.map(file => lispString(file.split(path.sep).join('/'))).join(' ');
          form = `(${operation} '(${files}) "/portable.wasm" :direct-linking ${directLinking ?? ':core'}` +
            (options.native ? ' :native "/native.wasm")' : ')');
        } else {
          operation = options.optimize ? 'miricl-compiler:optimize-system' : 'miricl-bundle:dump-system';
          const system = lispString(options.bundle ?? options.optimize);
          const output = options.output ? ` :output ${lispString(options.output)}` : '';
          const optimization = options.optimize
            ? ` :entry-points '(${options.entryPoints.map(lispString).join(' ')}) :keep '(${options.keep.map(lispString).join(' ')})` +
              (options.noStrip ? ' :strip nil' : '') +
              (options.native ? ' :native t' : '') +
              (options.report ? ` :report ${lispString(options.report)}` : '')
            : '';
          form = `(${operation} ${system}${output}${optimization})`;
        }
        // A Clojure bundle has a source list. Identify it by project directory.
        const workload = sources ? path.basename(filesystem.root) || options.bundle : options.optimize ?? options.bundle;
        const workloadScope = 'application';
        const result = await collectCompilationStatistics(interpreter,
          {workload, workloadScope, phase: operation, compilationMode: options.native ? 'mixed' : 'portable',
            reason: options.native ? 'Collects portable and native compilation together.' : undefined},
          () => interpreter.evaluateAsync(form, {eof: true}));
        if (!sources || result.quit) {
          await present(result);
          if (result.quit) return;
        } else {
          warnings(result);
          await filesystem.publishFile(options.native ? '/native.wasm' : '/portable.wasm', options.output);
          console.log(options.output);
        }
        if (options.output && process.env.MIRICL_COMPILER_STATISTICS_DIRECTORY)
          await writeCompilationStatistics({workload, workloadScope, phase: 'application output',
            compilationMode: options.native ? 'native' : 'portable', status: 'complete', recordType: 'measurement', counters: [],
            runtimeBytes: compilerImage?.length ?? (await fs.stat(selectedImage)).size, outputBytes: (await fs.stat(filesystem.resolve(options.output))).size});
      } catch (error) { report(error); process.exitCode = 1; }
      finally { filesystem.close(); interpreter.close(); }
    } else if (interpreter.terminal) {
      // Application images own their reader, multiline input and prompts.
      const {start, readLine, end} = interpreter.terminal;
      const input = readline.createInterface({input: process.stdin, output: process.stdout});
      let quit = false;
      input.on('SIGINT', () => { quit = true; input.close(); });
      try {
        if ((await present(start())).quit) return;
        for await (const line of input) {
          if ((await present(readLine(line))).quit) return;
        }
        if (!quit && !(await present(end())).quit) await sockets?.wait();
      } finally { input.close(); sockets?.close(); filesystem.close(); interpreter.close(); }
    } else {
      const terminal = Boolean(process.stdin.isTTY && process.stdout.isTTY);
      const input = readline.createInterface({input: process.stdin, output: process.stdout, terminal});
      let pending = '', submission = 0, quit = false, ended = false, evaluating = false, finished = false;
      const lines = [];
      const commands = new Set();
      const inspections = [];
      interpreter.onInspect = page => new Promise(resolve => {
        const request = {page, resolve};
        const cancel = () => {
          const index = inspections.indexOf(request);
          if (index >= 0) inspections.splice(index, 1);
          resolve('q');
          pump();
        };
        request.cancel = cancel;
        page.signal.addEventListener('abort', cancel, {once: true});
        inspections.push(request);
        // Let the running form flush its output when it suspends.
        queueMicrotask(pump);
      });
      let finish;
      const done = new Promise(resolve => {finish = resolve;});
      function prompt() {
        if (ended || finished || inspections.length) return;
        const stop = debuggerUI.active;
        if (stop ? !debuggerUI.ready || commands.has(stop.stopId) : evaluating) return;
        const debugPrompt = debuggerUI.ready ? debuggerUI.prompt() : '';
        if (terminal) { input.setPrompt(debugPrompt || (pending ? '...> ' : 'miricl> ')); input.prompt(); }
        else if (debugPrompt) process.stdout.write(debugPrompt);
      }
      async function submit(source, eof = false) {
        evaluating = true;
        reports = [];
        try {
          const result = await interpreter.evaluateAsync(source,
            {eof, source: `<repl-${submission}>`, revision: submission});
          if (!result.incomplete) pending = '';
          // Even if publishing fails, an accepted exit ends terminal input.
          if (result.quit) {quit = true; lines.length = 0; input.close();}
          await present(result);
        } catch (error) {
          report(error);
          pending = '';
          if (quit || eof || disableDebugger) process.exitCode = 1;
          if (disableDebugger) {quit = true; lines.length = 0; input.close();}
        }
        finally {evaluating = false; pump(); prompt();}
      }
      function pump() {
        if (finished) return;
        // An inspector can own stdin inside a pending debugger evaluation.
        // Only hand it one line until the guest requests another page.
        if (inspections.length) {
          const request = inspections[0];
          const {header, rows, more, display, message, signal} = request.page;
          if (!request.shown) {
            request.shown = true;
            if (display) {
              console.log(diagnosticUI.escape(header));
              rows.forEach(({label, preview}, i) =>
                console.log(`  ${i}. ${label ? diagnosticUI.escape(label) + '  ' : ''}${diagnosticUI.escape(preview)}`));
              if (more) console.log('  ...');
            }
            if (message) process.stdout.write(diagnosticUI.trace(message));
            if (terminal && !ended) {input.setPrompt('> '); input.prompt();}
            else process.stdout.write('> ');
          }
          if (lines.length || ended) {
            inspections.shift();
            signal.removeEventListener('abort', request.cancel);
            request.resolve(lines.shift() ?? 'q');
            if (inspections.length) pump();
          }
          return;
        }
        const stop = debuggerUI.active;
        if (stop) {
          const local = /^(sessions?|threads|help|\?)\b/i.test(lines[0] ?? '');
          if ((!debuggerUI.ready && !local) || commands.has(stop.stopId)) return;
          const line = lines.length ? lines.shift() : ended ? 'abort' : undefined;
          if (line === undefined) return;
          commands.add(stop.stopId);
          debuggerUI.command(line).finally(() => {
            commands.delete(stop.stopId);
            // A replacement or closed stop already ran onReady. Local
            // commands such as LIST-LOCALS stay on the original stop.
            if (debuggerUI.sessions.get(stop.sessionId) === stop) {pump(); prompt();}
          });
          return;
        }
        if (evaluating) return;
        while (!pending && lines[0]?.trim() === ',details') {
          lines.shift();
          if (!reports.length) process.stderr.write('No diagnostic for the previous input.\n');
          for (const {diagnostic, backtrace} of reports)
            process.stderr.write(diagnosticUI.format(diagnostic, 'all', backtrace) + '\n');
          prompt();
        }
        if (lines.length) {
          if (!pending) submission++;
          pending += lines.shift() + '\n';
          void submit(pending);
          return;
        }
        if (ended) {
          if (pending && !quit) {const source = pending; pending = ''; void submit(source, true);}
          else {finished = true; finish();}
        }
      }
      debuggerUI.onReady = () => {pump(); prompt();};
      input.on('line', line => {lines.push(line); pump();});
      input.on('close', () => {ended = true; pump();});
      input.on('SIGINT', () => {
        if (inspections.length) {lines.unshift('q'); pump();}
        else if (debuggerUI.active) {lines.unshift('abort'); pump();}
        else if (pending) {pending = ''; process.stdout.write('\n'); prompt();}
        else {quit = true; input.close();}
      });
      try {
        prompt();
        await done;
        if (!quit) await sockets?.wait();
      } finally { input.close(); sockets?.close(); filesystem.close(); interpreter.close(); }
    }
  }
}
