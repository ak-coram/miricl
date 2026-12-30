import {WorksheetInput} from './input.mjs';
import {indentation} from './indentation.mjs';
import {structure} from './structure.mjs';
import {projectDefinitions} from './project-definitions.mjs';
import {Compartment} from '@codemirror/state';
import {keymap} from '@codemirror/view';
import {StreamLanguage, syntaxHighlighting} from '@codemirror/language';
import {closeBrackets, closeBracketsKeymap} from '@codemirror/autocomplete';
import {LSPClient, serverCompletion, hoverTooltips, signatureHelp, jumpToDefinitionKeymap,
  serverDiagnostics} from '@codemirror/lsp-client';
import {classHighlighter, highlightTree} from '@lezer/highlight';

// The page owns editing. Only complete JSON messages cross the worker
// boundary. The worker and its LSP session have the same lifetime.
function transport(worker) {
  const handlers = new Map();
  return {
    send(message) {worker.postMessage({type: 'lsp', message});},
    subscribe(handler) {
      const receive = ({data}) => {if (data.type === 'lsp') handler(data.message);};
      handlers.set(handler, receive);
      worker.addEventListener('message', receive);
    },
    unsubscribe(handler) {
      worker.removeEventListener('message', handlers.get(handler));
      handlers.delete(handler);
    },
  };
}

export function installEditor(config, syntax, clojure) {
  const language = StreamLanguage.define(syntax);
  // Transcript entries are inert, including imported sessions. Leave large
  // dumps as plain text rather than building an unbounded number of spans.
  config.highlight = (pre, text) => {
    if (!text || text.length > 65536) return;
    let pos = 0;
    const fragment = document.createDocumentFragment();
    highlightTree(language.parser.parse(text), classHighlighter, (from, to, classes) => {
      if (pos < from) fragment.append(text.slice(pos, from));
      const token = document.createElement('span');
      token.className = classes;
      token.textContent = text.slice(from, to);
      fragment.append(token);
      pos = to;
    });
    if (pos < text.length) fragment.append(text.slice(pos));
    pre.replaceChildren(fragment);
  };

  class LispInput extends WorksheetInput {
    server = new Compartment();
    extensions() {
      return [language, syntaxHighlighting(classHighlighter), closeBrackets(),
        keymap.of(closeBracketsKeymap), this.server.of([])];
    }
    connect(worker, projectUri) {
      const client = this.client = new LSPClient({
        extensions: [serverCompletion({override: true}), hoverTooltips(), signatureHelp(),
          projectUri ? projectDefinitions(worker, projectUri, language) : keymap.of(jumpToDefinitionKeymap),
          serverDiagnostics(), indentation, structure],
      }).connect(transport(worker));
      client.initializing.then(() => {
        if (this.client !== client) return;
        const plugin = clojure ? client.plugin('file:///repl.clj', 'clojure')
          : client.plugin('file:///repl.lisp', 'common-lisp');
        this.view.dispatch({effects: this.server.reconfigure(plugin)});
        this.dataset.lsp = 'ready';
      }, error => {
        if (this.client === client) this.disconnect(error.message);
      });
    }
    disconnect(message) {
      if (!this.client) return;
      this.view.dispatch({effects: this.server.reconfigure([])});
      this.client.disconnect();
      this.client = null;
      delete this.dataset.lsp;
      if (message) document.getElementById('status').textContent = 'Language server disconnected. ' + message;
    }
  }
  customElements.define('worksheet-input', LispInput);
  return document.getElementById('source');
}
