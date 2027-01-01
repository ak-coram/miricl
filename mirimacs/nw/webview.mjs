import {webURL} from '../web-reader.mjs';

// A port belongs to one top-level document. Keep it in every endpoint
// closure so a late send cannot follow the webview across a navigation.
function pageSession(port, assets, listen) {
  const pending = new Map(), streams = new Map(), servers = new Map(), images = new Set();
  let live = true;
  function check() {
    if (!live) throw Error('The page session has ended');
  }
  function request(data) {
    check();
    const id = crypto.randomUUID();
    const reply = Promise.withResolvers();
    port.postMessage({...data, id});
    pending.set(id, reply);
    return reply.promise;
  }
  port.onMessage.addListener(message => {
    if (!live || typeof message !== 'object' || !message) return;
    const {id, pipe, text, error, value, action, runtime} = message;
    if (pending.has(id)) {
      const {reject, resolve} = pending.get(id);
      pending.delete(id);
      if (error !== undefined) reject(Error(error));
      else resolve(value);
    } else if (streams.has(pipe) && (typeof text === 'string' || text === false)) {
      const receive = streams.get(pipe);
      if (text === false) streams.delete(pipe);
      receive(text);
    } else if (action) {
      for (const [kind, server] of servers) {
        if (runtime !== server.runtime) continue;
        if (action === 'stop' && message.peer === server.port) {
          servers.delete(kind);
          server.listener.stop();
        } else server.listener.receive(message);
      }
    }
  });
  async function load(language) {
    const runtime = language === 'clojure' ? 'miriclj' : 'miriel';
    if (!images.has(runtime)) {
      await request({runtime, ...await assets(runtime, !images.size)});
      images.add(runtime);
    }
    check();
    return runtime;
  }
  return {
    async runtime(language) {
      const runtime = await load(language);
      return {
        evaluate(text, lexical) {return request({runtime, language, text, lexical});},
        connect(lsp, receive) {
          check();
          const pipe = crypto.randomUUID();
          port.postMessage({runtime, language, pipe, lsp});
          streams.set(pipe, receive);
          return text => {
            if (!streams.has(pipe)) return;
            if (text === false) streams.delete(pipe);
            port.postMessage({runtime, pipe, text});
          };
        },
      };
    },
    async start(kind, requested) {
      if (!['swank', 'slynk', 'nrepl'].includes(kind)) throw Error('Unknown page server');
      if (servers.has(kind)) {
        const {port} = servers.get(kind);
        if (requested && requested !== port) throw Error(kind + ' already runs on port ' + port);
        return port;
      }
      const runtime = await load(kind === 'nrepl' ? 'clojure' : 'common-lisp');
      const listener = listen((action, peer, data) => {
        if (live) port.postMessage({runtime, action, peer, data});
      }, requested);
      const server = {listener, runtime};
      servers.set(kind, server);
      try {
        server.port = await listener.bound;
        await request({runtime, server: kind, port: server.port});
        check();
        return server.port;
      } catch (error) {
        servers.delete(kind);
        listener.stop();
        throw error;
      }
    },
    close() {
      live = false;
      for (const server of servers.values()) server.listener.stop();
      for (const request of pending.values()) request.reject(Error('The page session has ended'));
      for (const receive of streams.values()) receive(false);
      streams.clear();
      servers.clear();
      pending.clear();
    },
  };
}

// Each buffer owns a guest until explicitly disposed, including while hidden.
// Only the trusted window sees the element. Neither URLs nor process IDs
// identify a guest, both can be shared or reused.
export function webViews(document, webInput, send) {
  const views = new Map();

  function webHost({external, enqueue, pageAssets, pageListener}) {
    function open(notify) {
      const guest = document.createElement('webview');
      guest.partition = 'persist:mirimacs';
      guest.tabIndex = -1;
      Object.assign(guest.style, {position: 'absolute', display: 'flex', visibility: 'hidden'});
      const searches = new Set();
      let disposeInput, session, page, loading, closed = false, revision = 0;

      function current() {
        if (closed || loading || !page || !session) throw Error('No live page available');
        return session;
      }

      function cancelSearches() {
        for (const resolve of searches)
          resolve({numberOfMatches: 0, activeMatchOrdinal: 0, canceled: true});
        searches.clear();
      }

      function close() {
        if (closed) return;
        closed = true;
        views.delete(handle);
        cancelSearches();
        try {disposeInput?.();}
        finally {guest.remove();}
      }

      function exit(reason) {
        if (closed) return;
        close();
        enqueue(() => notify('exit', false, reason));
      }

      function report(state, url, detail = '') {
        const current = revision;
        enqueue(() => {
          // A commit still invalidates the previous page's sessions if
          // another navigation started before the editor became idle.
          if (!closed && (state === 'commit' || current === revision))
            return notify(state, url, detail);
        });
      }

      function navigation(url) {
        try {return webURL(url);}
        catch {exit('Blocked non-HTTP(S) or credentialed page navigation');}
      }

      const handle = {
        runtime(language) {return current().runtime(language);},
        startServer(kind, port) {return current().start(kind, port);},
        navigate(url) {guest.src = webURL(url);},
        back() {if (!guest.canGoBack()) return false; guest.back(); return true;},
        forward() {if (!guest.canGoForward()) return false; guest.forward(); return true;},
        reload() {guest.reload();},
        stop() {
          ++revision;
          loading = undefined;
          guest.stop();
        },
        openDevTools() {
          if (closed || !page || typeof guest.showDevTools !== 'function') return false;
          guest.showDevTools(true);
          return true;
        },
        beginFind() {
          // NW.js uses an isolated world for executeScript by default.
          // No page values enter the editor or become generated code.
          if (page && !closed)
            guest.executeScript({code: 'globalThis.mirimacsScroll = [scrollX, scrollY]'});
        },
        find(text, backward, matchCase) {
          return new Promise((resolve, reject) => {
            searches.add(resolve);
            if (closed || !page) return cancelSearches();
            try {
              guest.find(text, {backward, matchCase}, result => {
                if (searches.delete(resolve)) resolve(result);
              });
            } catch (error) {
              searches.delete(resolve);
              reject(error);
            }
          });
        },
        stopFinding(action) {
          cancelSearches();
          if (closed || !page) return;
          guest.stopFinding(action);
          if (action === 'clear') guest.executeScript({
            code: 'if (globalThis.mirimacsScroll) scrollTo(...globalThis.mirimacsScroll)',
          });
        },
        close,
      };

      guest.addEventListener('newwindow', event => event.window.discard());
      guest.addEventListener('permissionrequest', event => event.request.deny());
      guest.addEventListener('dialog', event => event.dialog.cancel());
      guest.addEventListener('exit', event => exit('Page exited (' + event.reason + ')'));
      guest.addEventListener('loadstart', event => {
        if (!event.isTopLevel || closed) return;
        ++revision;
        cancelSearches();
        loading = navigation(event.url);
        if (loading) report('loading', loading);
      });
      guest.addEventListener('loadcommit', event => {
        if (!event.isTopLevel || closed) return;
        page = navigation(event.url);
        if (!page) return;
        report('commit', page);
        // Same-document navigations need not generate another loadstop.
        if (!loading) report('ready', page);
      });
      guest.addEventListener('loadabort', event => {
        if (!event.isTopLevel || closed || !loading) return;
        if (event.reason !== 'ERR_ABORTED') report('error', loading, event.reason);
        loading = undefined;
      });
      guest.addEventListener('loadstop', () => {
        if (closed || !loading || !page) return;
        loading = undefined;
        const current = revision;
        guest.executeScript({code: 'document.title'}, result => {
          if (current === revision && !closed) report('ready', page, result?.[0] ?? '');
        });
      });

      try {
        // Check redirects and user-initiated navigations before allowing
        // requests, and check commits too for non-network navigations.
        guest.request.onBeforeRequest.addListener(({url}) => {
          try {webURL(url);}
          catch {return {cancel: true};}
        }, {urls: ['<all_urls>'], types: ['main_frame']}, ['blocking']);
        document.getElementById('viewport').append(guest);
        disposeInput = webInput(guest, handle, send, address => {
          let url;
          try {url = webURL(address);}
          catch {return;}
          report('background', url);
        }, port => {
          session = pageSession(port, pageAssets, pageListener);
          return () => {
            session.close();
            session = undefined;
          };
        });
        views.set(handle, guest);
        return handle;
      } catch (error) {
        close();
        throw error;
      }
    }

    return {
      open,
      external(url) {external(webURL(url));},
      close() {for (const handle of views.keys()) handle.close();},
    };
  }

  function draw({frame, view, cell}) {
    if (!views.size) return;
    // A single guest cannot be displayed twice. Prefer the selected window,
    // leaving the buffer's address visible in any duplicate windows.
    const panes = new Map();
    for (const pane of [frame, ...(frame.windows ?? [])])
      if (pane.webView && !panes.has(pane.webView)) panes.set(pane.webView, pane);
    for (const [handle, guest] of views) {
      const pane = panes.get(handle);
      if (pane) {
        const {x = 0, y = 0, width = view.columns, height = view.screen.length - 1} = pane;
        const border = Number(x + width < view.columns);
        Object.assign(guest.style, {
          visibility: 'visible', pointerEvents: pane.webInput ? 'auto' : 'none',
          left: x * cell.width + 'px', top: y * cell.height + 'px',
          width: (width - border) * cell.width + 'px', height: (height - 1) * cell.height + 'px',
        });
      } else guest.style.visibility = 'hidden';
      handle.inputState(!!pane?.webInput);
    }
  }

  return {webHost, draw};
}
