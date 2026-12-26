import {commonLisp as mode} from '@codemirror/legacy-modes/mode/commonlisp';
import {insertNewlineAndIndent, isolateHistory} from '@codemirror/commands';
import {getIndentUnit} from '@codemirror/language';
import {LSPPlugin} from '@codemirror/lsp-client';
import {EditorSelection, Prec, Transaction} from '@codemirror/state';
import {keymap, ViewPlugin} from '@codemirror/view';

// Keep Enter synchronous, including during startup and while evaluating.
// The stream mode normally aligns LET bodies under the binding list.
export const commonLisp = {
  ...mode,
  token(stream, state) {
    const head = state.lastType === 'open';
    const style = mode.token(stream, state);
    if (head && state.lastType === 'symbol' && /^(?:(?:cl|common-lisp)::?)?let\*?$/iu.test(stream.current()))
      state.ctx.indentTo = state.ctx.start + stream.indentUnit;
    return style;
  },
};

function indentationChanges(state, edits) {
  // Only accept replacements within the existing leading whitespace.
  return state.changes(edits.map(({range: {start, end}, newText}) => {
    if (!Number.isInteger(start.line) || start.line < 0 || start.line >= state.doc.lines)
      throw Error('Invalid indentation line.');
    const line = state.doc.line(start.line + 1);
    if (start.line !== end.line || !Number.isInteger(start.character) || !Number.isInteger(end.character) ||
        start.character < 0 || start.character > end.character || end.character > line.length ||
        !/^[ \t]*$/u.test(line.text.slice(0, end.character)) || typeof newText !== 'string' ||
        !/^[ \t]*$/u.test(newText))
      throw Error('Expected a leading whitespace edit.');
    return {from: line.from + start.character, to: line.from + end.character, insert: newText};
  }));
}

const pending = new WeakMap();

async function reindent(view, method) {
  const plugin = LSPPlugin.get(view);
  if (!plugin || view.state.readOnly) return;
  const {client, uri} = plugin, {doc, selection} = view.state;
  const params = {textDocument: {uri}, options: {tabSize: getIndentUnit(view.state), insertSpaces: true}};
  const typing = method === 'onTypeFormatting', time = Date.now();
  if (typing) {
    params.ch = '\n';
    params.position = plugin.toPosition(selection.main.head);
  } else if (method === 'rangeFormatting') {
    const ranges = selection.ranges.map(({from, to}) => ({
      start: plugin.toPosition(from), end: plugin.toPosition(to),
    }));
    if (ranges.length === 1) params.range = ranges[0];
    else {method = 'rangesFormatting'; params.ranges = ranges;}
  }
  const current = () => pending.get(plugin) === params && plugin === LSPPlugin.get(view) &&
    view.state.doc === doc && view.state.selection.eq(selection) && !view.state.readOnly;
  try {
    if (pending.has(plugin)) client.cancelRequest(pending.get(plugin));
    pending.set(plugin, params);
    client.sync();
    const edits = await client.request('textDocument/' + method, params);
    if (!current() || !edits?.length) return;
    const changes = indentationChanges(view.state, edits);
    // Map both endpoints forward, like CodeMirror's indentSelection. A
    // selection inside replaced whitespace can collapse to one cursor.
    const mapped = EditorSelection.create(selection.ranges.map(({anchor, head}) =>
      EditorSelection.range(changes.mapPos(anchor, 1), changes.mapPos(head, 1))), selection.mainIndex);
    // Keep an asynchronous correction in the newline's undo group, even
    // after a slow reply. An explicit command is its own undoable edit.
    view.dispatch({changes, selection: mapped, scrollIntoView: true,
      annotations: typing ? Transaction.time.of(time) : isolateHistory.of('full'),
      userEvent: typing ? undefined : 'format'});
  } catch (error) {
    if (!typing && current()) plugin.reportError('Reindent failed', error);
  } finally {
    if (pending.get(plugin) === params) pending.delete(plugin);
  }
}

function newline(view) {
  if (!insertNewlineAndIndent(view)) return false;
  reindent(view, 'onTypeFormatting');
  return true;
}

export const indentation = {
  clientCapabilities: {textDocument: {onTypeFormatting: {}, rangeFormatting: {rangesSupport: true}}},
  editorExtension: [
    // Completion acceptance has highest precedence. These bindings take
    // precedence over CodeMirror's standard indentation commands.
    Prec.high(keymap.of([
      {key: 'Enter', run: newline, shift: newline},
      {key: 'Mod-Alt-\\', run(view) {reindent(view, 'rangeFormatting'); return true;}},
      {key: 'Shift-Alt-f', run(view) {reindent(view, 'formatting'); return true;}},
    ])),
    ViewPlugin.define(view => {
      const button = document.createElement('button');
      button.type = 'button';
      button.id = 'reindent';
      button.textContent = 'Reindent';
      button.title = 'Reindent the whole input (Shift+Alt+F)';
      button.setAttribute('aria-keyshortcuts', 'Shift+Alt+F');
      button.onclick = () => {view.focus(); reindent(view, 'formatting');};
      document.querySelector('.editor-label [popovertarget="shelf"]').before(button);
      return {destroy() {button.remove();}};
    }),
  ],
};
