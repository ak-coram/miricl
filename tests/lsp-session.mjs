// Exercise the same JSON transport used by the offline worksheet.
export async function withSession(loadMiricl, image, library, connect, encoding, push, run) {
  let handle, deliver, id = 0;
  const replies = [], errors = [];
  const worksheet = {
    listen(fn) {handle = fn;},
    send(text) {
      const msg = JSON.parse(text);
      if (deliver) deliver(msg);
      else replies.push(msg);
    },
  };
  const other = {get trigger() {errors.push('Completion read the trigger getter');}};
  const vm = await loadMiricl(image, {modules: {worksheet, 'other-api': other}, onThreadError: e => errors.push(e.message)});
  try {
    vm.mountFile('/worksheet-lsp.wasm', library);
    await vm.evaluateAsync(connect, {source: '/connect.lisp', eof: true});
    function send(method, params, id) {handle(JSON.stringify({jsonrpc: '2.0', method, params, id}));}
    async function receive() {
      if (replies.length) return replies.shift();
      return new Promise((resolve, reject) => {
        const timer = setTimeout(() => reject(Error('LSP timeout ' + JSON.stringify(errors))), 30000);
        deliver = msg => {deliver = null; clearTimeout(timer); resolve(msg);};
      });
    }
    async function request(method, params) {
      send(method, params, ++id);
      const msg = await receive();
      if (msg.id !== id || msg.error) throw Error(method + ' ' + JSON.stringify(msg));
      return msg.result;
    }
    const textDocument = push ? {publishDiagnostics: {versionSupport: true}} : {
      diagnostic: {}, formatting: {}, rangeFormatting: {rangesSupport: true}, onTypeFormatting: {},
    };
    const {capabilities} = await request('initialize',
      {capabilities: {general: {positionEncodings: [encoding]}, textDocument}});
    send('initialized', {});
    await run({vm, capabilities, send, request, receive,
      open(uri, text, version = 1) {
        send('textDocument/didOpen', {textDocument: {uri, version, text, languageId: 'common-lisp'}});
      },
      change(uri, text, version, range) {
        send('textDocument/didChange', {textDocument: {uri, version}, contentChanges: [{text, range}]});
      },
      close(uri) {send('textDocument/didClose', {textDocument: {uri}});},
      async pull(uri) {return (await request('textDocument/diagnostic', {textDocument: {uri}})).items;},
    });
    await request('shutdown', {});
    send('exit', {});
    if (errors.length) throw Error(JSON.stringify(errors));
  } finally {vm.close();}
}
