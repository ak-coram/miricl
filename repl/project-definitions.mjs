import {EditorState} from '@codemirror/state';
import {EditorView, ViewPlugin, keymap} from '@codemirror/view';
import {syntaxHighlighting} from '@codemirror/language';
import {LSPPlugin} from '@codemirror/lsp-client';
import {classHighlighter} from '@lezer/highlight';

function offset(doc, {line, character}) {
  if (Number.isInteger(line) && line >= 0 && line < doc.lines) {
    const row = doc.line(line + 1);
    if (Number.isInteger(character) && character >= 0 && character <= row.length)
      return row.from + character;
  }
  throw Error('The definition is outside the current file.');
}

// Keep project source out of the scratch editor, its undo history and
// the evaluator. There is no didOpen for this read-only snapshot.
function showDefinition(language, name, doc, {start, end}) {
  const anchor = offset(doc, start), head = offset(doc, end);
  if (head < anchor) throw Error('Invalid definition range.');
  const dialog = document.createElement('dialog');
  dialog.className = 'popup';
  dialog.id = 'project-definition';
  dialog.setAttribute('aria-labelledby', 'definition-name');
  const title = document.createElement('h2'), label = document.createElement('span');
  label.id = 'definition-name';
  label.textContent = name + ' · read only';
  const close = document.createElement('button');
  close.textContent = 'Close';
  close.onclick = () => dialog.close();
  title.append(label, close);
  dialog.append(title);
  const highlighting = /\.[cm]?[jt]sx?$/iu.test(name) ? [] : [language, syntaxHighlighting(classHighlighter)];
  const target = new EditorView({parent: dialog, doc, extensions: [
    highlighting, EditorView.lineWrapping,
    EditorState.readOnly.of(true), EditorView.editable.of(false),
    EditorView.contentAttributes.of({tabindex: '0', 'aria-labelledby': label.id, 'aria-readonly': 'true'}),
  ]});
  dialog.onclose = () => {target.destroy(); dialog.remove();};
  document.body.append(dialog);
  dialog.showModal();
  target.focus();
  target.dispatch({selection: {anchor, head}, scrollIntoView: true});
  return dialog;
}

// CodeMirror's stock F12 command puts the cursor at the start of a
// location. For another file, load and select the whole returned range.
export function projectDefinitions(worker, projectUri, language) {
  const navigation = ViewPlugin.define(view => {
    let serial = 0, pending, dialog;
    function receive({data}) {
      if (data.type !== 'project-read' || !pending || data.id !== serial || data.uri !== pending.uri) return;
      const {plugin, current, range} = pending;
      pending = null;
      if (!current()) return;
      try {
        if (typeof data.text !== 'string') throw Error(data.error || 'Cannot read project file.');
        const path = decodeURIComponent(data.uri.slice(projectUri.length));
        dialog = showDefinition(language, path, view.state.toText(data.text), range);
      } catch (error) {plugin.reportError('Open definition failed', error);}
    }
    worker.addEventListener('message', receive);
    return {
      async jump() {
        const plugin = LSPPlugin.get(view), id = ++serial;
        const {doc, selection} = view.state;
        const current = () => id === serial && view.state.doc === doc && view.state.selection.eq(selection);
        pending = null;
        try {
          plugin.client.sync();
          const result = await plugin.client.request('textDocument/definition', {
            textDocument: {uri: plugin.uri}, position: plugin.toPosition(selection.main.head),
          });
          const location = Array.isArray(result) ? result[0] : result;
          if (!location || !current()) return;
          const {uri, range} = location;
          if (uri === plugin.uri) {
            view.dispatch({selection: {anchor: offset(doc, range.start)}, scrollIntoView: true,
              userEvent: 'select.definition'});
          } else if (uri.startsWith(projectUri)) {
            pending = {plugin, current, uri, range};
            worker.postMessage({type: 'project-read', id, uri});
          }
        } catch (error) {if (current()) plugin.reportError('Find definition failed', error);}
      },
      destroy() {
        ++serial;
        worker.removeEventListener('message', receive);
        dialog?.close();
      },
    };
  });
  return [navigation, keymap.of([{key: 'F12', preventDefault: true,
    run(view) {view.plugin(navigation).jump(); return true;}}])];
}
