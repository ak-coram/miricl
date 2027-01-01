// The launcher owns the sockets for the lifetime of the editor VM.
// Both the terminal and the trusted NW.js host use this adapter.
import {HostLoopback} from '../scripts/host-loopback.mjs';
import {nodeProject} from '../scripts/lsp-project.mjs';

export function serverServices() {
  let sockets, monitor, stdio;
  function watch(pid) {
    if (!pid || monitor) return;
    monitor = setInterval(() => {
      try {process.kill(pid, 0);}
      catch (error) {if (error.code === 'ESRCH') sockets.close();}
    }, 2000);
    monitor.unref();
  }
  function project() {
    return nodeProject(undefined, ['.lisp', '.lsp', '.cl', '.asd']);
  }
  return {
    imports: {miriclLsp: {claim: () => sockets.claimStdio(), watch, project}},
    output: text => (stdio ? process.stderr : process.stdout).write(text),
    launch(editor, args, tty, exit, read, program = false) {
      const launch = editor.vm.elispFunction('mirimacs--launcher')();
      return launch(args, tty, exit, read, program, (ports, clientPid) => {
        if (sockets) throw Error('Editor servers are already configured.');
        const fixed = ports.filter(port => port !== 0);
        stdio = !ports.length;
        sockets = new HostLoopback(editor.vm, fixed, ports.length - fixed.length);
        if (stdio) watch(clientPid);
      });
    },
    close() {
      clearInterval(monitor);
      sockets?.close();
      if (stdio && process.stdout.errored) process.exitCode = 1;
    },
  };
}
