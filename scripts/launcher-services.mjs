// Shared by the Common Lisp, Clojure and Emacs Lisp Node launchers.
import path from 'node:path';
import {loadMiricl} from './miricl-loader.mjs';
import {nodeProject} from './lsp-project.mjs';
import {HostLoopback} from './host-loopback.mjs';

export async function launchMcp(asset, options) {
  // Resolve the executable before switching to the MCP project root.
  process.argv[1] = path.resolve(process.argv[1]);
  if (options.directory !== undefined) process.chdir(options.directory);
  const {runMcp} = await import('data:text/javascript;base64,' + asset('mcp').toString('base64'));
  return runMcp(asset, options);
}

export function launcherServices(embedded, language, options, clientPid) {
  const loaded = new Set();
  const lispString = value => '"' + value.replace(/["\\]/g, '\\$&') + '"';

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

  return {project, loadEditor, mountFilesystem, languageServer};
}
