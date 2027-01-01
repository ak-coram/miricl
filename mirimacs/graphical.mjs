import {webReader} from './web-reader.mjs';

// The desktop calls this driver from its trusted window. The static site
// runs it in a Worker and transfers only changed lines to the surface.
export function graphicalSession({open, start, prepare, project, external, receive, webHost = webReader}) {
  let editor, columns, rows, ready = false, closed = false, revision = 0;
  let pending = Promise.resolve();

  function display(kind, frame) {
    receive({kind, frame, columns, rows, revision: ++revision});
  }

  async function close() {
    closed = true;
    web.close();
    if (editor) await editor.close();
  }

  function enqueue(command) {
    pending = pending.then(() => {
      if (!closed) return command();
    }).catch(async error => {
      if (!ready) await close();
      receive({error: String(error.message ?? error), fatal: !ready});
    });
    return pending;
  }

  const web = webHost({project, external, enqueue: complete => enqueue(async () => {
    await complete();
    await dispatch({kind: 'resize', columns, rows});
  })});

  async function dispatch(data) {
    let {kind, value, primary} = data;
    if (kind === 'help-echo') {
      // Never run a help function at coordinates from an older display.
      const {id, location} = value;
      if (value.revision !== revision) return receive({kind, id, stale: true});
      const title = await editor.dispatch(kind, location, columns, rows);
      return receive({kind, id, title});
    }
    columns = data.columns;
    rows = data.rows;
    let frame;
    if (kind === 'start') {
      editor = await open({columns, rows});
      editor.onRedisplay = view => display('redisplay', view);
      editor.vm.onProcessReady = () => enqueue(() => dispatch({kind: 'timer', columns, rows}));
      editor.vm.elispFunction('mirimacs--web-connect')(web);
      frame = start ? await start(editor, {columns, rows}) : editor.frame;
      // Desktop startup can consume earlier frames before the window is ready.
      if (!frame.quit) frame.colors ??= editor.vm.elispFunction('mirimacs--display-colors')();
      ready = true;
    } else {
      if (prepare && (kind === 'import' || kind === 'mcp')) {
        const event = await prepare(editor, data);
        if (!event) return;
        ({kind, value, primary} = event);
      }
      frame = await editor.dispatch(kind, value, columns, rows, primary);
    }
    if (frame.quit) await close();
    display(kind, frame);
  }

  return data => {
    // At a key prompt C-g is ordinary input and must still follow the
    // preceding keys. Only an accepted interrupt can bypass the queue.
    if (!closed && data.kind === 'key' && data.value === 'C-g' && editor?.interrupt()) return;
    return enqueue(() => dispatch(data));
  };
}
