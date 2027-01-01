// The launcher owns the sockets for the lifetime of the editor VM.
// Both the terminal and the trusted NW.js host use this adapter.
import {HostLoopback, LoopbackSockets} from '../scripts/host-loopback.mjs';
import {nodeProject} from '../scripts/lsp-project.mjs';

let pagePeer = 0;
// Only the trusted window can request a bind. A page can exchange bytes
// with peers accepted on that listener, never select another destination.
export function pageListener(post, requested) {
  const sockets = new LoopbackSockets(requested ? [requested] : [], requested ? 0 : 1);
  const binding = Promise.withResolvers();
  let port;
  const stop = () => {
    binding.reject(Error('Page listener closed'));
    for (const handle of sockets.resources.keys()) sockets.close(handle);
  };
  sockets.service = {
    bound(_listener, value) {port = value; binding.resolve(port);},
    accept() {
      if (!sockets.resources.has(0)) return -1;
      post('accept', ++pagePeer, port);
      return pagePeer;
    },
    data(peer, bytes) {post('data', peer, bytes.toString('base64')); return true;},
    drain(peer) {post('drain', peer);},
    eof(peer) {post('eof', peer);},
    error(peer) {
      if (peer) post('error', peer);
      else {
        binding.reject(Error('Cannot bind page listener on 127.0.0.1:' + (requested || 0)));
        stop();
      }
    },
  };
  sockets.listen(0, requested || 0);
  return {
    bound: binding.promise, stop,
    receive({action, peer, data}) {
      const socket = sockets.resources.get(peer);
      if (!socket?.input) return;
      if (action === 'close') sockets.close(peer);
      else if (action === 'credit' && Number.isInteger(data) && data > 0 && data <= 16384 - socket.room)
        sockets.credit(peer, data);
      else if (action === 'write' && typeof data === 'string') {
        const bytes = Buffer.from(data, 'base64');
        if (!bytes.length || bytes.length > 16384 || sockets.write(peer, bytes) < 0)
          sockets.service.error(peer);
      }
    },
  };
}

export function serverServices(loadMiricl) {
  let sockets, monitor, stdio, clojure, nrepl;
  async function startNrepl(port) {
    clojure = await loadMiricl(new URL('./miriclj.wasm.gz', import.meta.url), {processDirectory: false});
    nrepl = new HostLoopback(clojure, port ? [port] : [], port ? 0 : 1);
    const bound = await clojure.clojureFunction('user/start-nrepl!')(port);
    if (!Number.isInteger(bound) || bound < 1 || bound > 65535 || (port && bound !== port))
      throw Error('Invalid nREPL listener port.');
    return bound;
  }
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
      return launch(args, tty, exit, read, program, async (ports, clientPid, cljPort) => {
        if (sockets || clojure) throw Error('Editor servers are already configured.');
        stdio = !ports.length && !Number.isInteger(cljPort);
        if (ports.length || stdio) {
          const fixed = ports.filter(port => port !== 0);
          sockets = new HostLoopback(editor.vm, fixed, ports.length - fixed.length);
          if (stdio) watch(clientPid);
        }
        if (Number.isInteger(cljPort)) return startNrepl(cljPort);
      });
    },
    close() {
      clearInterval(monitor);
      sockets?.close();
      nrepl?.close();
      clojure?.close();
      if (stdio && process.stdout.errored) process.exitCode = 1;
    },
  };
}
