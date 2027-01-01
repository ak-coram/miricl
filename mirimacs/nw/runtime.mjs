// This module runs only in a webview's isolated world. The editor sends
// the image over its private extension port. The site supplies no code,
// paths, Node imports or addresses to the launcher.
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {Loopback} from '../../scripts/loopback.mjs';

function sockets(vm, post) {
  const incoming = new Map(), outgoing = new Map(), listeners = new Map();
  const service = new Loopback(vm, {
    listen(handle, port) {
      if (port !== granted) return -4;
      granted = undefined;
      listeners.set(port, handle);
      service.bound(handle, port);
    },
    write(handle, bytes) {post('write', outgoing.get(handle), bytes.toBase64());},
    credit(handle, size) {post('credit', outgoing.get(handle), size);},
    close(handle) {
      const peer = outgoing.get(handle);
      if (peer !== undefined) {
        post('close', peer);
        incoming.delete(peer);
        outgoing.delete(handle);
      }
      for (const [port, listener] of listeners)
        if (listener === handle) {
          listeners.delete(port);
          post('stop', port);
        }
    },
  });
  let granted;
  return {
    async start(kind, port) {
      granted = port;
      try {
        const bound = await (kind === 'nrepl' ? vm.clojureFunction('user/start-nrepl!')(port) :
          vm.elispFunction('mirimacs--page-server')()(kind, port));
        if (bound !== port || !listeners.has(port)) throw Error('Page server failed to bind');
        return port;
      } finally {granted = undefined;}
    },
    receive({action, peer, data}) {
      if (action === 'accept') {
        const handle = service.accept(listeners.get(data));
        if (handle < 0) return post('close', peer);
        incoming.set(peer, handle);
        outgoing.set(handle, peer);
        return;
      }
      const handle = incoming.get(peer);
      if (handle === undefined) return;
      if (action === 'data') {
        if (!service.data(handle, Uint8Array.fromBase64(data))) service.error(handle);
      } else if (action === 'drain') service.drain(handle);
      else if (action === 'eof') service.eof(handle);
      else if (action === 'error') service.error(handle);
    },
  };
}

function diagnostic(error) {
  return (error.output ?? '') + (error.diagnostic?.text ?? error.message ?? String(error));
}

export function attach(port, initial) {
  const images = new Map(), pipes = new Map();
  let closed = false;
  const send = message => {if (!closed) port.postMessage(message);};

  async function connect({language, pipe, lsp}, vm) {
    const output = text => send({pipe, text});
    if (lsp) {
      const peer = await (language === 'clojure' ? vm.clojureFunction('mirimacs.internal/page-lsp')()(output) :
        vm.elispFunction('mirimacs--page-lsp')()(language, output));
      return text => peer(text === false ? JSON.stringify({jsonrpc: '2.0', method: 'exit'}) : text);
    }
    // Miriclj prints its current namespace or continuation prompt itself.
    const clojure = language === 'clojure';
    const prompt = language + '> ';
    const start = async () => clojure ? (await vm.terminal.start()).output : prompt;
    let source = '', first = !clojure;
    output(await start());
    return async text => {
      if (!text) return;
      source += text;
      if (!source.endsWith('\n')) return;
      try {
        const cl = language === 'common-lisp';
        const result = await (cl ? vm.evaluateAsync(source, {source: '<page-repl>'}) :
          vm.terminal.readLine(source.replace(/\r?\n$/u, ''), first));
        first = false;
        if (!cl || !result.incomplete) source = '';
        output(clojure ? result.output : result.output + (result.incomplete ? '...> ' : prompt));
      } catch (error) {
        source = '';
        output(diagnostic(error) + '\n' + await start());
      }
    };
  }

  function message(request) {
    const {runtime, image, id, pipe, language, text, lexical, action} = request;
    if (!runtime || closed) return;
    if (image) {
      const ready = loadMiricl(Uint8Array.fromBase64(image)).then(vm => {
        if (closed) {vm.close(); return;}
        const network = sockets(vm, (action, peer, data) => send({runtime, action, peer, data}));
        return {vm, network};
      });
      images.set(runtime, {ready, queue: Promise.resolve()});
    }
    const state = images.get(runtime);
    if (!state) return;
    // Socket acknowledgements must run while a server is suspended.
    if (action) return state.ready.then(instance => instance?.network.receive(request));
    state.queue = state.queue.then(async () => {
      const instance = await state.ready;
      if (!instance || closed) return;
      const {vm, network} = instance;
      if (image) return true;
      if (request.server) return network.start(request.server, request.port);
      if (pipe) {
        if (language) pipes.set(pipe, await connect(request, vm));
        else {
          const deliver = pipes.get(pipe);
          if (text === false) pipes.delete(pipe);
          if (deliver) await deliver(text);
        }
        return;
      }
      const result = await (language === 'common-lisp' ? vm.evaluateAsync(text, {eof: true}) :
        language === 'clojure' ? vm.evaluateClojure(text, {mode: 'native'}) :
        vm.evaluateElisp(text, {mode: 'native', lexical}));
      return result.output + (result.value ?? '');
    }).then(value => {
      if (id) send({id, value});
    }, error => {
      if (image) images.delete(runtime);
      if (id) send({id, error: diagnostic(error)});
      if (pipe) {
        pipes.delete(pipe);
        send({pipe, text: false});
      }
    });
  }
  port.onMessage.addListener(message);
  port.onDisconnect.addListener(() => {
    closed = true;
    for (const {ready} of images.values()) ready.then(instance => instance?.vm.close(), () => {});
    pipes.clear();
  });
  message(initial);
}
